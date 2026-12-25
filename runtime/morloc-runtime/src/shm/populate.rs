#[cfg(target_os = "linux")]
use super::*;

/// Cross-platform file pre-allocation, used by the file-backed fallback
/// path. The tmpfs path no longer goes through here -- it uses
/// `ftruncate` + `parallel_reserve_pages` so the slow page-allocate
/// work can run across multiple CPUs.
///
/// Disk blocks are reserved up front, so a full disk fails here with an
/// error rather than later with SIGBUS on a write into an unbacked page.
/// Returns 0 or an errno value.
///
/// Linux: posix_fallocate. macOS has none: F_PREALLOCATE reserves the
/// blocks, then ftruncate sets the length.
#[cfg(target_os = "linux")]
pub(super) unsafe fn preallocate_fd(fd: i32, size: i64) -> i32 {
    libc::posix_fallocate(fd, 0, size)
}

#[cfg(target_os = "macos")]
pub(super) unsafe fn preallocate_fd(fd: i32, size: i64) -> i32 {
    let mut store = libc::fstore_t {
        fst_flags: libc::F_ALLOCATEALL,
        fst_posmode: libc::F_PEOFPOSMODE,
        fst_offset: 0,
        fst_length: size,
        fst_bytesalloc: 0,
    };
    if libc::fcntl(fd, libc::F_PREALLOCATE, &mut store) == -1
        || libc::ftruncate(fd, size) == -1
    {
        return crate::utility::errno_val();
    }
    0
}

/// System page size, cached on first use. Used to align the per-worker
/// sub-ranges in `parallel_madvise_populate_write` -- `madvise`
/// requires page-aligned offsets and lengths, and by the stream reader to
/// hand back pages it has read.
pub(crate) fn page_size() -> usize {
    static CACHED: morloc_runtime_types::publish_once::PublishOnce<usize> = morloc_runtime_types::publish_once::PublishOnce::new();
    *CACHED.get_or_init(|| {
        let v = unsafe { libc::sysconf(libc::_SC_PAGESIZE) };
        if v <= 0 { 4096 } else { v as usize }
    })
}

/// Worker count for parallel page reservation. Reuses the encoder's
/// `frame_workers()` cap so all parallel-CPU work in the runtime sees
/// the same `MORLOC_FRAME_WORKERS` override. Only the Linux
/// page-reservation path uses it (macOS reserves lazily).
#[cfg(target_os = "linux")]
fn fallocate_workers(size: usize) -> usize {
    // Below ~64 MiB there's no headroom for parallel reservation to
    // pay back the thread-spawn cost; stay serial.
    if size < (64 << 20) {
        return 1;
    }
    morloc_runtime_types::compression::frame_workers()
}

/// Linux Option 3 primary: ask the kernel to populate every page in
/// the mapped region writable. After this returns 0, every page is
/// allocated, zero-filled, AND mapped into the calling VMA's page
/// table -- so subsequent writes don't take minor page faults either.
/// Returns 0 on full success; on any per-worker error the first
/// non-zero errno is returned. A return of EINVAL means the kernel is
/// older than Linux 5.14 and the caller should retry with
/// `parallel_posix_fallocate`.
#[cfg(target_os = "linux")]
pub(super) unsafe fn parallel_madvise_populate_write(ptr: *mut u8, size: usize) -> i32 {
    let workers = fallocate_workers(size);
    // Below the parallel-payback threshold, skip the scope entirely
    // and call madvise inline. Avoids spawning one thread + joining
    // it just to do the same syscall.
    if workers == 1 {
        let r = libc::madvise(
            ptr as *mut libc::c_void,
            size,
            libc::MADV_POPULATE_WRITE,
        );
        return if r == 0 { 0 } else { *libc::__errno_location() };
    }
    let ps = page_size();
    let raw_chunk = size / workers;
    // Each worker's range must start on a page boundary.
    let chunk = if raw_chunk == 0 { ps } else { raw_chunk.div_ceil(ps) * ps };
    let ptr_addr = ptr as usize;
    let first_err = std::sync::atomic::AtomicI32::new(0);
    std::thread::scope(|s| {
        let mut handles = Vec::with_capacity(workers);
        for i in 0..workers {
            let off = i * chunk;
            if off >= size {
                break;
            }
            let len = (size - off).min(chunk);
            let first_err_ref = &first_err;
            let h = s.spawn(move || unsafe {
                let r = libc::madvise(
                    (ptr_addr as *mut libc::c_void).add(off),
                    len,
                    libc::MADV_POPULATE_WRITE,
                );
                if r != 0 {
                    let e = *libc::__errno_location();
                    let _ = first_err_ref.compare_exchange(
                        0,
                        e,
                        std::sync::atomic::Ordering::Relaxed,
                        std::sync::atomic::Ordering::Relaxed,
                    );
                }
            });
            handles.push(h);
        }
        for h in handles {
            let _ = h.join();
        }
    });
    first_err.load(std::sync::atomic::Ordering::Relaxed)
}

/// Linux fallback used when `MADV_POPULATE_WRITE` is unavailable
/// (kernel < 5.14, returns EINVAL). Splits `[0, size)` into N disjoint
/// sub-ranges and runs `posix_fallocate` on each in parallel.
/// `posix_fallocate` returns the error code directly (it does not
/// touch `errno`), so we collect the first non-zero return.
#[cfg(target_os = "linux")]
unsafe fn parallel_posix_fallocate(fd: i32, size: usize) -> i32 {
    let workers = fallocate_workers(size);
    if workers == 1 {
        return libc::posix_fallocate(fd, 0, size as i64);
    }
    let ps = page_size();
    let raw_chunk = size / workers;
    let chunk = if raw_chunk == 0 { ps } else { raw_chunk.div_ceil(ps) * ps };
    let first_err = std::sync::atomic::AtomicI32::new(0);
    std::thread::scope(|s| {
        let mut handles = Vec::with_capacity(workers);
        for i in 0..workers {
            let off = i * chunk;
            if off >= size {
                break;
            }
            let len = (size - off).min(chunk);
            let first_err_ref = &first_err;
            let h = s.spawn(move || unsafe {
                let r = libc::posix_fallocate(fd, off as i64, len as i64);
                if r != 0 {
                    let _ = first_err_ref.compare_exchange(
                        0,
                        r,
                        std::sync::atomic::Ordering::Relaxed,
                        std::sync::atomic::Ordering::Relaxed,
                    );
                }
            });
            handles.push(h);
        }
        for h in handles {
            let _ = h.join();
        }
    });
    first_err.load(std::sync::atomic::Ordering::Relaxed)
}

/// Reserve every page in `[ptr, ptr+size)` -- the same guarantee the
/// old single-threaded `posix_fallocate(fd, 0, size)` gave us, but
/// parallelized. On Linux 5.14+ uses `MADV_POPULATE_WRITE` (also
/// populates page tables, so no minor faults during the subsequent
/// data write); on older kernels falls back to parallel
/// `posix_fallocate` on the fd. Returns 0 on success; non-zero error
/// code (errno from madvise, return code from posix_fallocate) on
/// failure. macOS gets the noop path: tmpfs there is sparse by
/// default and lazy faulting is the convention.
#[cfg(target_os = "linux")]
pub(super) unsafe fn parallel_reserve_pages(fd: i32, ptr: *mut u8, size: usize) -> i32 {
    let t0 = std::time::Instant::now();
    let workers = fallocate_workers(size);

    // Note: do NOT advise MADV_HUGEPAGE here. We benchmarked it and
    // shmem (MAP_SHARED tmpfs) THP made BOTH populate and the
    // subsequent parallel-write decompress significantly slower:
    //   * populate: 241 ms -> 610 ms (kernel serializes inode-lock
    //     work and may invoke memory compaction per 2 MiB page).
    //   * decompress: 1.18 s -> 1.96 s (40% throughput drop, from
    //     cache-line bouncing on huge pages shared between adjacent
    //     workers whose 16 MiB frames straddle 2 MiB boundaries when
    //     the SHM data region is not 2 MiB-aligned).
    // The read-only phases (relocation, output walk+encode) saw
    // no benefit either -- single-threaded TLB pressure on the SHM
    // region is small enough that the savings get lost in noise.
    // If revisited, a hugetlbfs-backed mapping with explicit
    // MAP_HUGE_2MB would dodge the compaction + khugepaged paths but
    // require sysadmin setup. Not worth the complexity here.

    let err = parallel_madvise_populate_write(ptr, size);
    if err == 0 {
        crate::morloc_trace!(
            "[shmalloc] populate via madvise(POPULATE_WRITE), {} workers, {} in {:.2?}",
            workers,
            human_bytes(size),
            t0.elapsed()
        );
        return 0;
    }
    if err != libc::EINVAL {
        // ENOMEM (or anything else) -- propagate so the caller can
        // tear the tmpfs allocation down and fall back to file-backed.
        return err;
    }
    // EINVAL: kernel doesn't recognize MADV_POPULATE_WRITE (pre-5.14).
    // Retry with parallel posix_fallocate, which is functionally
    // identical for tmpfs (allocate + zero pages, mapped on first
    // fault).
    let t1 = std::time::Instant::now();
    let err = parallel_posix_fallocate(fd, size);
    if err == 0 {
        crate::morloc_trace!(
            "[shmalloc] populate via parallel posix_fallocate (madvise unsupported), {} workers, {} in {:.2?}",
            workers,
            human_bytes(size),
            t1.elapsed()
        );
    }
    err
}

#[cfg(target_os = "macos")]
pub(super) unsafe fn parallel_reserve_pages(_fd: i32, _ptr: *mut u8, _size: usize) -> i32 {
    // macOS tmpfs is sparse-by-default; `ftruncate` already extended
    // the file and the kernel will allocate pages on first write.
    // Lazy faulting is the macOS convention; no upfront reservation
    // needed.
    0
}
