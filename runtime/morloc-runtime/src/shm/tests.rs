// SHM-12: a process that runs out of room uses a volume another process
// made rather than making its own.
#[test]
fn a_process_out_of_room_uses_a_volume_another_made() {
    let _shm = crate::own_test_registry();
    let _general = GeneralOnly::new();
    const BIG: usize = 48 << 20;
    let primary = super::published_header(super::PRIMARY_VOLUME).unwrap();
    let count = || unsafe { (*primary).next_index.load(std::sync::atomic::Ordering::Acquire) };
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let p = super::shmalloc(BIG).unwrap();
        super::shfree(p).is_ok()
    }));
    let after_child = count();
    let p = super::shmalloc(BIG).unwrap();
    let after_parent = count();
    super::shfree(p).unwrap();
    assert!(after_child > super::PRIMARY_VOLUME as u32 + 1, "the child made no volume");
    assert_eq!(after_parent, after_child, "the parent made a volume of its own");
}

// SHM-12
#[test]
fn a_new_volume_is_sized_to_the_request_beyond_the_growth_step() {
    const MIB: usize = 1 << 20;
    let hdr = std::mem::size_of::<super::BlockHeader>();
    let size = super::new_volume_size;
    assert!(size(237 * MIB, 32 * MIB, 64 * MIB) >= 237 * MIB + hdr);
    assert!(size(237 * MIB, 0xffff, 0xffff) >= 237 * MIB + hdr);
    assert_eq!(size(16 * MIB, 255 * MIB, 495 * MIB), 495 * MIB / 4);
    assert_eq!(size(16 * MIB, 120 * MIB, 200 * MIB), super::GROWTH_STEP);
    assert_eq!(size(1, 237 * MIB, 237 * MIB), super::GROWTH_STEP);
    assert_eq!(size(1024, 0xffff, 0xffff), 2 * 0xffff);
    assert_eq!(size(1024, 20 * MIB, 30 * MIB), 40 * MIB);
    assert_eq!(size(100 * MIB, 255 * MIB, 300 * MIB), 100 * MIB + hdr);
    assert_eq!(size(16 * MIB, 1024 * MIB, 8192 * MIB), 2048 * MIB);
}

// SHM-12
#[test]
fn volumes_grow_in_number_slower_than_the_memory_they_hold() {
    const MIB: usize = 1 << 20;
    let (mut largest, mut total, mut count) = (0xffff, 0xffff, 1);
    while total < 10 * 1024 * MIB {
        let v = super::new_volume_size(16 * MIB, largest, total);
        largest = largest.max(v);
        total += v;
        count += 1;
    }
    assert!(count < 30, "{count} volumes to hold 10 GiB");
}

// SHM-10: mapping a volume this process already maps keeps the first
// mapping, so pointers made from it still convert.
#[test]
fn a_volume_mapped_twice_keeps_its_first_mapping() {
    let _shm = crate::own_test_registry();
    let p = super::shmalloc(64).unwrap();
    let (idx, base, _) = super::published_volume_of(p).unwrap();
    let name = super::volume_name(&super::get_common_basename(), idx);
    let again = super::open_and_register(&name, idx).unwrap().unwrap();
    let first = super::volume_header(base);
    let still = super::abs2rel(p).is_ok();
    super::shfree(p).unwrap();
    assert_eq!(again, first, "a second mapping replaced the first");
    assert!(still, "a pointer from the first mapping no longer converts");
}

// SHM-12: a volume this process made but could not initialise is
// removed, so no live creator leaves a name uncounted.
#[test]
fn a_volume_that_cannot_be_initialised_leaves_no_name() {
    let _arena = crate::own_test_shm();
    let _fallback = small_volume("uninit");
    let name = super::volume_name(&super::get_common_basename(), 7);
    let made = super::create_and_register(&name, 7, 8, super::VOLUME_GENERAL);
    let left = super::open_segment(&name).map(|r| r.is_ok()).unwrap_or(true);
    assert!(made.is_err(), "a volume too small for a block was made");
    assert!(!left, "the volume's name was left behind");
}

// SHM-6: without poisoning, a block made from freed and merged dirty
// blocks reads as zero, so shcalloc need not clear it.
#[test]
fn a_new_block_reads_as_zero_without_poisoning() {
    let _shm = crate::own_test_registry();
    if super::poison_on_free() {
        return;
    }
    let blocks: Vec<_> = (0..8).map(|_| super::shmalloc(200).unwrap()).collect();
    for &p in &blocks {
        unsafe { std::ptr::write_bytes(p, 0xAB, 200) };
    }
    for &p in &blocks {
        super::shfree(p).unwrap();
    }
    let big = super::shcalloc(1, 1500).unwrap();
    let bytes = unsafe { std::slice::from_raw_parts(big, 1500) };
    let dirty = bytes.iter().position(|&b| b != 0);
    super::shfree(big).unwrap();
    assert_eq!(dirty, None, "a new block held a released block's bytes");
}

// SHM-11: an allocation from a volume that has room waits on no process
// lock another thread holds.
#[test]
fn an_allocation_waits_on_no_process_lock() {
    let _shm = crate::own_test_registry();
    super::shfree(super::shmalloc(64).unwrap()).unwrap();
    let held = super::VOLUMES.lock();
    let (tx, rx) = std::sync::mpsc::channel();
    let worker = std::thread::spawn(move || {
        let ok = super::shmalloc(64).map(|p| super::shfree(p).is_ok()).unwrap_or(false);
        tx.send(ok).unwrap();
    });
    let done = rx.recv_timeout(std::time::Duration::from_secs(5));
    drop(held);
    worker.join().unwrap();
    assert_eq!(done, Ok(true), "an allocation waited on the volume list");
}

// SHM-10: none of them waits while another thread holds the volume list.
#[test]
fn a_release_a_new_reference_and_a_conversion_take_no_process_lock() {
    let _shm = crate::own_test_registry();
    let p = super::shmalloc(64).unwrap() as usize;
    let held = super::VOLUMES.lock();
    let (tx, rx) = std::sync::mpsc::channel();
    let worker = std::thread::spawn(move || {
        let p = p as super::AbsPtr;
        let rel = super::abs2rel(p).is_ok();
        let incref = unsafe { super::shincref(p) }.is_ok();
        let freed = super::shfree(p).is_ok() && super::shfree(p).is_ok();
        tx.send(rel && incref && freed).unwrap();
    });
    let done = rx.recv_timeout(std::time::Duration::from_secs(5));
    drop(held);
    worker.join().unwrap();
    assert_eq!(done, Ok(true), "a release, incref or abs2rel waited on the volume list");
}

#[test]
fn a_process_counts_the_references_it_holds() {
    let _shm = crate::own_test_registry();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let start = super::held_references() == 0;
        let p = super::shmalloc(32).unwrap();
        let one = super::held_references() == 1;
        unsafe { super::shincref(p) }.unwrap();
        let two = super::held_references() == 2;
        super::shfree(p).unwrap();
        super::shfree(p).unwrap();
        start && one && two && super::held_references() == 0
    }));
}

use super::*;

// Processes allocating from one volume at once must never be handed the
// same block. Each forked child stamps every block it holds with its own
// byte and checks the stamp before freeing; a block given to two owners
// is overwritten by the other and fails the check.
#[test]
fn processes_allocating_together_never_share_a_block() {
    const KIDS: usize = 8;
    const ROUNDS: usize = 200_000;
    const HELD: usize = 8;
    let _shm = crate::own_test_registry();
    unsafe {
        let mut kids = Vec::new();
        for k in 0..KIDS {
            let pid = libc::fork();
            assert!(pid >= 0);
            if pid == 0 {
                let stamp = k as u8 + 1;
                let mut gen = crate::test_support::Rng(0x9E37_79B9_7F4A_7C15 ^ (k as u64 + 1));
                let mut held: Vec<(AbsPtr, usize)> = Vec::new();
                for _ in 0..ROUNDS {
                    let rng = gen.next();
                    if held.len() == HELD || (rng & 1 == 1 && !held.is_empty()) {
                        let (p, n) = held.swap_remove((rng as usize >> 1) % held.len());
                        if std::slice::from_raw_parts(p, n).iter().any(|&b| b != stamp) {
                            libc::_exit(3);
                        }
                        if shfree(p).is_err() {
                            libc::_exit(4);
                        }
                    } else {
                        let n = 16 + (rng as usize >> 8) % 2048;
                        let Ok(p) = shmalloc(n) else { libc::_exit(2) };
                        std::ptr::write_bytes(p, stamp, n);
                        held.push((p, n));
                    }
                }
                for (p, n) in held {
                    if std::slice::from_raw_parts(p, n).iter().any(|&b| b != stamp) {
                        libc::_exit(3);
                    }
                    let _ = shfree(p);
                }
                libc::_exit(0);
            }
            kids.push(pid);
        }
        let statuses: Vec<i32> = kids
            .into_iter()
            .map(|k| {
                let mut status = 0;
                libc::waitpid(k, &mut status, 0);
                status
            })
            .collect();
        for status in statuses {
            assert!(
                libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 0,
                "child failed with status {status} (3 = a block it held was overwritten)"
            );
        }
    }
}

// Threads of one process allocating at once must never be handed the
// same block.
#[test]
fn threads_allocating_together_never_share_a_block() {
    const THREADS: usize = 8;
    const ROUNDS: usize = 100_000;
    const HELD: usize = 8;
    let _shm = crate::own_test_registry();
    let handles: Vec<_> = (0..THREADS)
        .map(|k| {
            std::thread::spawn(move || {
                let stamp = k as u8 + 1;
                let mut gen = crate::test_support::Rng(0x9E37_79B9_7F4A_7C15 ^ (k as u64 + 1));
                let mut held: Vec<(usize, usize)> = Vec::new();
                for _ in 0..ROUNDS {
                    let rng = gen.next();
                    if held.len() == HELD || (rng & 1 == 1 && !held.is_empty()) {
                        let (p, n) = held.swap_remove((rng as usize >> 1) % held.len());
                        let p = p as AbsPtr;
                        let bytes = unsafe { std::slice::from_raw_parts(p, n) };
                        assert!(bytes.iter().all(|&b| b == stamp), "a held block was overwritten");
                        shfree(p).unwrap();
                    } else {
                        let n = 16 + (rng as usize >> 8) % 2048;
                        let p = shmalloc(n).unwrap();
                        unsafe { std::ptr::write_bytes(p, stamp, n) };
                        held.push((p as usize, n));
                    }
                }
                for (p, _) in held {
                    shfree(p as AbsPtr).unwrap();
                }
            })
        })
        .collect();
    for h in handles {
        h.join().unwrap();
    }
}

// Creating a volume claims its name: of several processes creating one
// name at once, exactly one succeeds and the rest are told it is taken.
#[test]
fn volume_creation_has_one_winner() {
    // Forking runs the stream registry's fork handler, which must not
    // race a test that owns the registry.
    let _arena = crate::own_test_shm();
    const KIDS: usize = 4;
    const NAMES: usize = 40;
    let base = format!("/morloc-{}-test-excl", std::process::id());
    unsafe {
        let wins = libc::mmap(
            std::ptr::null_mut(),
            NAMES * 4,
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_SHARED | libc::MAP_ANONYMOUS,
            -1,
            0,
        ) as *const std::sync::atomic::AtomicU32;
        assert_ne!(wins as *mut libc::c_void, libc::MAP_FAILED);
        let mut kids = Vec::new();
        for _ in 0..KIDS {
            let pid = libc::fork();
            assert!(pid >= 0);
            if pid == 0 {
                for i in 0..NAMES {
                    match create_segment(&volume_name(&base, i), 8192) {
                        Ok(Some(v)) => {
                            (*wins.add(i)).fetch_add(1, Ordering::SeqCst);
                            libc::munmap(v.ptr as *mut libc::c_void, v.len);
                        }
                        Ok(None) => {}
                        Err(_) => libc::_exit(2),
                    }
                }
                libc::_exit(0);
            }
            kids.push(pid);
        }
        for k in kids {
            let mut status = 0;
            libc::waitpid(k, &mut status, 0);
            assert!(libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 0, "child failed: {status}");
        }
        for i in 0..NAMES {
            let name = std::ffi::CString::new(volume_name(&base, i)).unwrap();
            libc::shm_unlink(name.as_ptr());
        }
        for i in 0..NAMES {
            assert_eq!((*wins.add(i)).load(Ordering::SeqCst), 1, "name {i}");
        }
    }
}

/// The shared-memory objects named `<prefix>...` that exist. Markers
/// say which to look for; on Linux /dev/shm is listed too, so an object
/// made without a marker fails the comparison.
fn live_segments(dir: &std::path::Path, prefix: &str) -> Vec<String> {
    let mut live: Vec<String> = crate::marked_segments(dir)
        .into_iter()
        .filter(|n| n[1..].starts_with(prefix))
        .filter(|n| {
            let c = std::ffi::CString::new(n.as_str()).unwrap();
            let fd = unsafe { libc::shm_open(c.as_ptr(), libc::O_RDONLY, 0) };
            if fd >= 0 {
                unsafe { libc::close(fd) };
            }
            fd >= 0
        })
        .collect();
    live.sort();
    #[cfg(target_os = "linux")]
    {
        let mut listed: Vec<String> = std::fs::read_dir("/dev/shm")
            .map(|d| {
                d.flatten()
                    .filter_map(|e| e.file_name().into_string().ok())
                    .filter(|n| n.starts_with(prefix))
                    .map(|n| format!("/{n}"))
                    .collect()
            })
            .unwrap_or_default();
        listed.sort();
        assert_eq!(live, listed, "markers disagree with /dev/shm");
    }
    live
}

// Volumes live as long as the program, not as long as the process that
// happened to map or create one: a process that exits while others run
// unlinks nothing, and the program's owner -- the creator of the primary
// volume -- removes every volume of the program when it closes.
#[test]
fn only_the_owner_unlinks_volumes() {
    let _arena = crate::own_test_shm();
    shclose().unwrap();
    let fallback = crate::ScopedFallback::new("own");
    let test_dir = fallback.path().to_path_buf();
    let base = format!("/morloc-{}-test-own", std::process::id());
    let _ = shclose();
    shinit(&base, 4096).unwrap();
    unsafe {
        let slot = libc::mmap(
            std::ptr::null_mut(),
            8,
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_SHARED | libc::MAP_ANONYMOUS,
            -1,
            0,
        ) as *mut RelPtr;
        let pid = libc::fork();
        assert!(pid >= 0);
        if pid == 0 {
            // Larger than the primary volume, so this creates another.
            let Ok(p) = shmalloc(1 << 20) else { libc::_exit(2) };
            let Ok(r) = abs2rel(p) else { libc::_exit(3) };
            std::ptr::write_volatile(slot, r);
            let _ = shclose();
            libc::_exit(0);
        }
        let mut status = 0;
        libc::waitpid(pid, &mut status, 0);
        assert!(libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 0, "child failed: {status}");
        let r = std::ptr::read_volatile(slot);
        assert_ne!(relptr_volume_index(r), PRIMARY_VOLUME);
        let prefix = &base[1..];
        assert_eq!(live_segments(&test_dir, prefix).len(), 2, "a closing non-owner unlinked a volume");
        rel2abs(r).expect("the child's volume outlives the child");
    }
    shclose().unwrap();
    assert_eq!(live_segments(&test_dir, &base[1..]), Vec::<String>::new(), "the owner left volumes behind");
}

// DAEMON-5: the owner removes the names even when another thread is
// reading the program's basename as it closes.
#[test]
fn closing_while_the_basename_is_read_still_removes_the_volumes() {
    let _arena = crate::own_test_shm();
    shclose().unwrap();
    let fallback = crate::ScopedFallback::new("bb");
    let test_dir = fallback.path().to_path_buf();
    let base = format!("/morloc-{}-test-bb", std::process::id());
    shinit(&base, 4096).unwrap();
    assert_eq!(live_segments(&test_dir, &base[1..]).len(), 1);
    let (held_tx, held_rx) = std::sync::mpsc::channel();
    let reader = std::thread::spawn(move || {
        let cb = COMMON_BASENAME.lock();
        held_tx.send(()).unwrap();
        std::thread::sleep(std::time::Duration::from_millis(100));
        drop(cb);
    });
    held_rx.recv().unwrap();
    shclose().unwrap();
    reader.join().unwrap();
    assert_eq!(live_segments(&test_dir, &base[1..]), Vec::<String>::new(), "the owner left volumes behind");
}

// DAEMON-5: exiting removes the owner's names even when another thread
// is inside the volume table at that moment.
#[test]
fn exiting_while_the_volume_table_is_busy_still_removes_the_volumes() {
    let _arena = crate::own_test_shm();
    shclose().unwrap();
    let fallback = crate::ScopedFallback::new("be");
    let test_dir = fallback.path().to_path_buf();
    let base = format!("/morloc-{}-test-be", std::process::id());
    unsafe {
        let pid = libc::fork();
        assert!(pid >= 0);
        if pid == 0 {
            if shinit(&base, 4096).is_err() {
                libc::_exit(2);
            }
            if live_segments(&test_dir, &base[1..]).len() != 1 {
                libc::_exit(3);
            }
            let (held_tx, held_rx) = std::sync::mpsc::channel();
            std::thread::spawn(move || {
                let vols = VOLUMES.lock();
                let _ = held_tx.send(());
                std::thread::sleep(std::time::Duration::from_millis(100));
                drop(vols);
            });
            let _ = held_rx.recv();
            libc::exit(0);
        }
        let mut status = 0;
        libc::waitpid(pid, &mut status, 0);
        assert!(libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 0, "child failed: {status}");
    }
    assert_eq!(live_segments(&test_dir, &base[1..]), Vec::<String>::new(), "the owner left volumes behind");
}

// A file-backed segment lands inside the fallback directory whether or
// not its name starts with '/'.
#[test]
fn a_file_backed_segment_lands_in_the_fallback_directory() {
    let _arena = crate::own_test_shm();
    let fallback = crate::ScopedFallback::new("fbjoin");
    let dir = fallback.path().to_path_buf();
    let name = format!("morloc-{}-fbjoin-0001", std::process::id());
    let seg = create_file_segment(&name, 4096, "test").unwrap().expect("created");
    unsafe { libc::munmap(seg.ptr as *mut libc::c_void, seg.len) };
    let inside = dir.join(&name).exists();
    let beside = std::path::PathBuf::from(format!("{}{}", dir.display(), name)).exists();
    let _ = std::fs::remove_file(dir.join(&name));
    assert!(inside && !beside, "the file was not written inside {}", dir.display());
}

// DAEMON-5, SHM-12: discarding a file-backed segment this process made
// leaves the shared-memory object of that name, which it did not make.
#[test]
fn discarding_a_file_segment_leaves_the_object_of_its_name() {
    let _arena = crate::own_test_shm();
    let _fallback = crate::ScopedFallback::new("fbdiscard");
    let name = format!("/morloc-{}-fbdiscard-0001", std::process::id());
    let object = create_segment(&name, 4096).unwrap().expect("object created");
    let file = create_file_segment(&name, 4096, "test").unwrap().expect("file created");
    discard_segment(&file, &name);
    let left = open_segment(&name).map(|r| r.is_ok()).unwrap_or(false);
    unsafe { libc::munmap(object.ptr as *mut libc::c_void, object.len) };
    if let Ok(c) = std::ffi::CString::new(name.as_str()) {
        unlink_segment(&c);
    }
    assert!(left, "discarding the file segment removed another's object");
}

// Allocating with no shared memory initialised fails: growing would
// otherwise make a volume named for no program, which nothing removes.
#[test]
fn retiring_at_exit_leaves_memory_readable_to_threads_still_running() {
    let _shm = crate::own_test_registry();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let Ok(p) = shmalloc(64) else { return false };
        unsafe { *(p as *mut u64) = 0x5eed };
        if shretire().is_err() {
            return false;
        }
        unsafe { *(p as *const u64) == 0x5eed }
    }));
}

#[test]
fn no_segment_is_made_once_teardown_begins() {
    let _shm = crate::own_test_registry();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        morloc_refuse_new_segments();
        create_segment("/mlc-refused-segment-test", 1 << 16).is_err()
    }));
}

/// A program of one small volume, so that a freed block is soon the
/// only room left. The caller holds the exclusive test arena.
pub(crate) fn small_volume(tag: &str) -> SmallVolume {
    let _ = shclose();
    let fallback = crate::ScopedFallback::new(tag);
    shinit(&format!("/morloc-{}-test-{tag}", std::process::id()), 4096).unwrap();
    SmallVolume { _fallback: fallback }
}

pub(crate) struct SmallVolume {
    _fallback: crate::ScopedFallback,
}

impl Drop for SmallVolume {
    fn drop(&mut self) {
        let _ = shclose();
    }
}

#[test]
fn a_small_volume_is_closed_when_its_scope_ends() {
    let _arena = crate::own_test_shm();
    {
        let _fallback = small_volume("scope");
    }
    let left = get_common_basename();
    assert!(left.is_empty(), "the next test would allocate in {left}");
}

/// Allocate until `addr` is handed back; the other blocks taken on the way.
pub(crate) fn reallocate_at(addr: AbsPtr, size: usize) -> (AbsPtr, Vec<AbsPtr>) {
    let mut held = Vec::new();
    loop {
        let q = shmalloc(size).unwrap();
        if q == addr {
            return (q, held);
        }
        held.push(q);
        assert!(held.len() < 1000, "the allocator never reused {addr:p}");
    }
}

// SHM-13
#[test]
fn a_reclaimed_address_gets_a_new_generation() {
    let _arena = crate::own_test_shm();
    let _fallback = small_volume("gen");
    let p = shmalloc(64).unwrap();
    let first = unsafe { block_generation(p) }.unwrap();
    shfree(p).unwrap();
    let (again, held) = reallocate_at(p, 64);
    let second = unsafe { block_generation(again) }.unwrap();
    for q in held.into_iter().chain([again]) {
        shfree(q).unwrap();
    }
    shclose().unwrap();
    assert_ne!(first, 0);
    assert_ne!(second, 0);
    assert_ne!(first, second, "the same generation names two allocations");
}

// SHM-2, SHM-13: a claim that finds its block in use leaves the holder's
// count and generation as they were.
#[test]
fn a_claim_that_finds_its_block_in_use_changes_nothing() {
    let _arena = crate::own_test_shm();
    let _fallback = small_volume("claim");
    let p = shmalloc(64).unwrap();
    let g = unsafe { block_generation(p) }.unwrap();
    let (_, base, _) = published_volume_of(p).unwrap();
    let refused = unsafe {
        let shm = volume_header(base);
        let blk = header_of(p);
        let guard = (*shm).lock.lock_live().unwrap().unwrap();
        let r = claim(&guard, shm, blk, 16).is_err();
        guard.release();
        r
    };
    let after = unsafe { block_generation(p) };
    let count = unsafe { reference_count(p) };
    shfree(p).unwrap();
    shclose().unwrap();
    assert!(refused, "a block in use was claimed");
    assert_eq!(after, Some(g), "a failed claim changed the holder's generation");
    assert_eq!(count, Some(1), "a failed claim changed the holder's count");
}

// SHM-13
#[test]
fn a_block_reads_as_held_only_while_a_holder_holds_it() {
    let _arena = crate::own_test_shm();
    let _fallback = small_volume("state");
    let p = shmalloc(64).unwrap();
    let g = unsafe { block_generation(p) }.unwrap();
    let held = unsafe { block_state(p) };
    let interior = unsafe { block_state(p.add(16)) };
    let misaligned = unsafe { block_state(p.add(8)) };
    let blk = unsafe { &*header_of(p) };
    blk.reference_count.store(TEARING_DOWN, Ordering::Release);
    let tearing = unsafe { block_state(p) };
    blk.reference_count.store(1, Ordering::Release);
    shfree(p).unwrap();
    let free = unsafe { block_state(p) };
    shclose().unwrap();
    assert_eq!(held, BlockState::Held(g));
    assert_eq!(interior, BlockState::NoBlock);
    assert_eq!(misaligned, BlockState::NoBlock);
    assert_eq!(tearing, BlockState::Unheld);
    assert_eq!(free, BlockState::Unheld);
}

// SHM-18: the general path for every request while it lives.
pub(crate) struct GeneralOnly;
impl GeneralOnly {
    pub(crate) fn new() -> Self {
        LARGE_OFF.store(true, Ordering::Relaxed);
        GeneralOnly
    }
}
impl Drop for GeneralOnly {
    fn drop(&mut self) {
        LARGE_OFF.store(false, Ordering::Relaxed);
    }
}

// SHM-18: a large request takes a one-block volume of its own, which no
// small request shares, published with no size and reused once free.
#[test]
fn a_large_request_takes_a_volume_of_its_own() {
    let _arena = crate::own_test_shm();
    let _fallback = small_volume("large1");
    if !large_capable() {
        return;
    }
    let p = shmalloc(LARGE_BOUND).unwrap();
    let (idx, base, _) = published_volume_of(p).unwrap();
    let q = shmalloc(64).unwrap();
    let (qidx, _, _) = published_volume_of(q).unwrap();
    let table_size = MORLOC_VOL_TABLE[idx].data_size.load(Ordering::Relaxed);
    shfree(p).unwrap();
    let again = shmalloc(LARGE_BOUND).unwrap();
    let (again_idx, _, _) = published_volume_of(again).unwrap();
    shfree(again).unwrap();
    shfree(q).unwrap();
    shclose().unwrap();
    assert!(is_large(idx));
    assert_eq!(p as usize, base as usize + large_data_offset());
    assert_eq!(p as usize % page_size(), 0, "a large block's data is not page-aligned");
    assert!(!is_large(qidx), "a small request landed in a large volume");
    assert_eq!(table_size, 0, "a large volume was published with its size");
    assert_eq!(again_idx, idx, "a free large volume was not reused");
}

// SHM-13, SHM-18: no address inside a large block but its start heads a
// block, and nothing reads past the block's committed bytes.
#[test]
fn a_large_block_is_found_only_at_its_start_and_read_only_within_it() {
    let _arena = crate::own_test_shm();
    let _fallback = small_volume("large2");
    if !large_capable() {
        return;
    }
    let p = shmalloc(LARGE_BOUND).unwrap();
    let inner = unsafe { p.add(page_size()) };
    let inner_state = unsafe { block_state(inner) };
    let inner_count = unsafe { reference_count(inner) };
    let inner_incref = unsafe { shincref(inner) }.is_err();
    let inner_heads = heads_only_its_block(inner);
    let rel = abs2rel(p).unwrap();
    let whole = rel2abs_extent(rel, LARGE_BOUND).is_ok();
    let past = rel2abs_extent(rel, LARGE_BOUND + 1).is_err();
    shfree(p).unwrap();
    shclose().unwrap();
    assert_eq!(inner_state, BlockState::NoBlock);
    assert_eq!(inner_count, None);
    assert!(inner_incref, "an interior address of a large block took a reference");
    assert!(!inner_heads, "an interior address of a large block reads as a block");
    assert!(whole, "the block's own bytes could not be read");
    assert!(past, "a read past the block's committed bytes was allowed");
}

// SHM-6, SHM-18: a released large block reads as zero when it is used
// again, whether it was kept committed or its pages were removed.
#[test]
fn a_released_large_block_reads_as_zero_kept_or_removed() {
    let _arena = crate::own_test_shm();
    let _fallback = small_volume("large3");
    if !large_capable() {
        return;
    }
    let mut seen = Vec::new();
    for keep in [true, false] {
        LARGE_NO_KEEP.store(!keep, Ordering::Relaxed);
        let p = shmalloc(LARGE_BOUND).unwrap();
        unsafe { std::ptr::write_bytes(p, 0xAB, LARGE_BOUND) };
        let (idx, base, _) = published_volume_of(p).unwrap();
        shfree(p).unwrap();
        let shm = unsafe { base.sub(std::mem::size_of::<ShmHeader>()) } as *const ShmHeader;
        let committed = unsafe { (*shm).committed.load(Ordering::Acquire) };
        let q = shmalloc(LARGE_BOUND).unwrap();
        let zero = unsafe { std::slice::from_raw_parts(q, LARGE_BOUND) }.iter().all(|&b| b == 0);
        let (qidx, _, _) = published_volume_of(q).unwrap();
        shfree(q).unwrap();
        seen.push((keep, committed, zero, idx == qidx));
    }
    LARGE_NO_KEEP.store(false, Ordering::Relaxed);
    shclose().unwrap();
    for (keep, committed, zero, same) in seen {
        assert!(zero, "a reused large block (kept: {keep}) did not read as zero");
        assert!(same, "the free large volume was not reused (kept: {keep})");
        if keep {
            assert!(committed >= LARGE_BOUND, "a kept large block gave back its pages");
        } else {
            assert_eq!(committed, 0, "a removed large block kept its pages");
        }
    }
}

// SHM-17, SHM-18
#[test]
#[ignore]
fn large_requests_past_a_small_tmpfs_fall_back_cleanly() {
    let _arena = crate::own_test_shm();
    let _fallback = small_volume("large4");
    assert!(large_capable());
    let mut held = Vec::new();
    for _ in 0..8 {
        held.push(shmalloc(LARGE_BOUND).expect("a large request failed instead of falling back"));
    }
    let large = held.iter().filter(|&&p| published_volume_of(p).is_some_and(|(i, _, _)| is_large(i))).count();
    let mut st: libc::statvfs = unsafe { std::mem::zeroed() };
    let used = unsafe {
        libc::statvfs(c"/dev/shm".as_ptr(), &mut st);
        (st.f_blocks - st.f_bfree) as usize * st.f_frsize as usize
    };
    for p in held {
        shfree(p).unwrap();
    }
    shclose().unwrap();
    assert!(large >= 1 && large < 8, "{large} of 8 requests took large volumes");
    assert!(used <= 64 << 20, "tmpfs use {used} exceeds its size");
}

#[test]
fn allocating_after_close_fails_without_making_a_volume() {
    let _arena = crate::own_test_shm();
    shclose().unwrap();
    let got = shmalloc(1 << 20);
    if let Ok(p) = got {
        let _ = shfree(p);
    }
    let stray: Vec<String> = std::fs::read_dir("/dev/shm")
        .map(|d| d.flatten().filter_map(|e| e.file_name().into_string().ok()).filter(|n| n.starts_with('-')).collect())
        .unwrap_or_default();
    for n in &stray {
        let c = std::ffi::CString::new(format!("/{n}")).unwrap();
        unsafe { libc::shm_unlink(c.as_ptr()) };
    }
    assert!(got.is_err(), "an allocation with no shared memory initialised succeeded");
}

#[test]
fn a_volume_whose_lock_holder_died_does_not_stop_allocation() {
    let _arena = crate::own_test_shm();
    shclose().unwrap();
    let basename = format!("/morloc-{}-test-poison", std::process::id());
    let _ = shclose();
    let shm = shinit(&basename, 0x10000).unwrap();
    unsafe {
        let holder = libc::fork();
        assert!(holder >= 0);
        if holder == 0 {
            std::mem::forget((*shm).lock.lock());
            libc::_exit(0);
        }
        libc::waitpid(holder, std::ptr::null_mut(), 0);
    }
    let got = shmalloc(64);
    if let Ok(p) = got {
        let _ = shfree(p);
    }
    shclose().unwrap();
    assert!(got.is_ok(), "one dead process stopped all allocation: {:?}", got.err());
}

// A fork while another thread is inside the allocator hands the child a
// consistent allocator: the child, whose only thread is the forking one,
// can allocate at once instead of waiting forever on a lock held by a
// thread it does not have.
#[test]
fn a_child_forked_mid_allocation_can_allocate() {
    let _shm = crate::init_test_shm();
    let stop = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
    let churn = {
        let stop = stop.clone();
        std::thread::spawn(move || {
            while !stop.load(Ordering::Relaxed) {
                if let Ok(p) = shmalloc(64) {
                    let _ = shfree(p);
                }
                // The allocator's mutex is not fair: a thread relocking
                // at once starves its waiters -- here the fork handler,
                // and every test queued behind it -- for as long as it
                // loops. Paused, it still holds the lock at some of the
                // forks, which is all the test needs.
                std::thread::sleep(std::time::Duration::from_micros(20));
            }
        })
    };
    let mut hung = 0;
    for _ in 0..200 {
        unsafe {
            let pid = libc::fork();
            assert!(pid >= 0);
            if pid == 0 {
                let ok = shmalloc(64).and_then(shfree).is_ok();
                libc::_exit(if ok { 0 } else { 1 });
            }
            let mut status = 0;
            let mut waited = 0;
            while libc::waitpid(pid, &mut status, libc::WNOHANG) == 0 {
                if waited > 2000 {
                    crate::signal_test_child(pid, libc::SIGKILL);
                    libc::waitpid(pid, &mut status, 0);
                    hung += 1;
                    break;
                }
                std::thread::sleep(std::time::Duration::from_millis(1));
                waited += 1;
            }
        }
    }
    stop.store(true, Ordering::Relaxed);
    churn.join().unwrap();
    assert_eq!(hung, 0, "{hung} children forked mid-allocation hung");
}

// A buffer- or file-relative offset reads as volume 0. Copying such a
// value into SHM without rebasing it must fail at the first dereference,
// not resolve into whatever this process mapped at volume 0.
#[test]
fn an_unrebased_offset_does_not_resolve() {
    let _shm = crate::init_test_shm();
    let block = shmalloc(64).unwrap();
    assert_ne!(relptr_volume_index(abs2rel(block).unwrap()), 0, "SHM never uses volume 0");
    for off in [0isize, 8, 16] {
        let err = rel2abs(off).unwrap_err().to_string();
        assert!(err.contains("volume 0"), "{err}");
    }
    shfree(block).unwrap();
}

// Merging a free block into its predecessor turns the absorbed block's
// header into interior bytes of the survivor. A pointer to the absorbed
// block must stop validating at that moment: if its header still reads
// as a block, a stale pointer passes every check and the allocator acts
// on payload bytes as though they were a header.
#[test]
fn coalescing_invalidates_the_absorbed_block_header() {
    let hdr = std::mem::size_of::<BlockHeader>();
    let body = 256usize;

    // A synthetic volume holding two adjacent free blocks, so the merge
    // is exercised without depending on where the live allocator's
    // cursor happens to sit.
    let mut backing = vec![0u64; (2 * (hdr + body)) / 8 + 8];
    let base = backing.as_mut_ptr() as *mut u8;
    let end = unsafe { base.add(2 * (hdr + body)) } as *const u8;

    let first = base as *mut BlockHeader;
    let second = unsafe { base.add(hdr + body) as *mut BlockHeader };
    unsafe {
        (*first).set_magic(BLK_MAGIC);
        (*first).set_size(body);
        (*first).reference_count = std::sync::atomic::AtomicU32::new(0);
        (*second).set_magic(BLK_MAGIC);
        (*second).set_size(body);
        (*second).reference_count = std::sync::atomic::AtomicU32::new(0);
    }

    // Ask for more than either block alone can serve, forcing the merge.
    let found = unsafe { scan_volume(first, body + 8, end) };
    assert_eq!(found, Some(first), "expected the pair to merge");
    assert!(
        unsafe { (*first).size() } >= 2 * body,
        "merged block did not absorb its neighbour",
    );

    assert_ne!(
        unsafe { (*second).magic() }, BLK_MAGIC,
        "absorbed block still reads as a block, so a stale pointer to it \
             passes the header check and is acted on as live payload",
    );
    // SHM-6: a free block's bytes are zero, absorbed headers included.
    let data = unsafe { std::slice::from_raw_parts(base.add(hdr), (*first).size()) };
    assert!(data.iter().all(|b| *b == 0), "the merged block holds the absorbed header's bytes");

}

// The census must see what the allocator has handed out, since the
// volume files themselves only record what was ever allocated and never
// shrink -- they cannot distinguish a leak from a settled working set.
#[test]
fn live_block_stats_counts_what_is_held() {
    let _shm = crate::own_test_registry();
    let mut hist = [0usize; 40];
    let (base_blocks, base_bytes) = live_block_stats(&mut hist);

    let a = shmalloc(4096).expect("a");
    let b = shmalloc(4096).expect("b");
    let mut hist2 = [0usize; 40];
    let (held, bytes) = live_block_stats(&mut hist2);
    assert_eq!(
        held, base_blocks + 2,
        "census did not see two freshly allocated blocks",
    );
    assert!(
        bytes >= base_bytes + 8192,
        "census undercounted the bytes held: {} vs {}", bytes, base_bytes + 8192,
    );

    shfree(a).expect("free a");
    shfree(b).expect("free b");
    let mut hist3 = [0usize; 40];
    let (after, _) = live_block_stats(&mut hist3);
    assert_eq!(
        after, base_blocks,
        "census still counts blocks that were released",
    );
}

// A block whose last reference is being dropped is briefly marked with
// a sentinel that reads as in-use, so nothing can claim it while its
// bytes are being scrubbed. Acquiring a reference in that window must
// be refused: incrementing the sentinel wraps it to zero, which is the
// value the allocator reads as "free", so the block would be handed to
// a new owner while the previous owner is still zeroing it.
#[test]
fn incref_refuses_a_block_whose_last_reference_is_dropping() {
    let _shm = crate::own_test_registry();
    let p = shmalloc(64).expect("allocate");

    // Reproduce the state shfree publishes before it scrubs.
    unsafe {
        let blk = &*header_of(p);
        blk.reference_count.store(u32::MAX, Ordering::Release);
    }

    let res = unsafe { shincref(p) };
    let rc = unsafe { reference_count(p) };
    assert!(
        res.is_err(),
        "incref accepted a block that was being released (refcount now {:?})",
        rc,
    );
    assert_ne!(
        rc, Some(0),
        "incref wrapped the release sentinel to zero, publishing a block \
             the allocator will hand out while it is still being scrubbed",
    );

    // Leave the block in a state the arena can clean up.
    unsafe {
        let blk = &*header_of(p);
        blk.reference_count.store(1, Ordering::Release);
    }
    let _ = shfree(p);
}

// A block that is already free must not be resurrected: its bytes have
// been scrubbed and the allocator is entitled to hand it to anyone.
#[test]
fn incref_refuses_a_free_block() {
    let _shm = crate::own_test_registry();
    let p = shmalloc(64).expect("allocate");
    shfree(p).expect("free");
    assert_eq!(unsafe { reference_count(p) }, Some(0), "block should read as free");
    assert!(
        unsafe { shincref(p) }.is_err(),
        "incref accepted a block that was already free",
    );
}

#[test]
fn test_block_header_no_padding() {
    assert_eq!(
        std::mem::size_of::<BlockHeader>(),
        4 + 4 + std::mem::size_of::<usize>()
    );
}

#[test]
fn test_align_up() {
    assert_eq!(align_up(0, 8), 0);
    assert_eq!(align_up(1, 8), 8);
    assert_eq!(align_up(7, 8), 8);
    assert_eq!(align_up(8, 8), 8);
    assert_eq!(align_up(9, 8), 16);
}

#[test]
fn test_pointer_constants() {
    assert_eq!(RELNULL, -1);
    assert_eq!(VOLNULL, -1);
}

#[test]
fn vol_table_publication_roundtrip() {
    // Owns the process-global arena: shinit/shclose here would tear it
    // down under any test allocating in the shared arena.
    let _arena = crate::own_test_shm();
    // shinit / shopen_diag publish a (data_base, data_size) pair to
    // MORLOC_VOL_TABLE so the C-side resolve_relptr inline can do
    // its lookup without crossing FFI. Verify the publish helpers
    // expose the right values to an Acquire reader, and that the
    // unpublish step clears the slot.
    let _fallback = crate::ScopedFallback::new("vt");

    let basename = format!("morloc-{}-test-vt", std::process::id());
    let _ = shclose();
    let shm = shinit(&basename, 4096).unwrap();

    // shinit should have populated the primary volume's slot.
    let entry = &MORLOC_VOL_TABLE[PRIMARY_VOLUME];
    let base = entry.data_base.load(Ordering::Acquire);
    let size = entry.data_size.load(Ordering::Relaxed);
    assert!(!base.is_null(),
        "expected publish_vol to populate the primary slot's data_base");
    assert!(size > 0,
        "expected publish_vol to populate the primary slot's data_size");
    // data_base must point to the data region right after the header.
    let expected_base = unsafe {
        (shm as *mut u8).add(std::mem::size_of::<ShmHeader>())
    };
    assert_eq!(base, expected_base,
        "data_base must be header + sizeof::<ShmHeader>()");

    shclose().unwrap();

    // shclose drops the slot back to null.
    let base_after = MORLOC_VOL_TABLE[PRIMARY_VOLUME].data_base.load(Ordering::Acquire);
    assert!(base_after.is_null(),
        "expected shclose to publish a null data_base");

}

#[test]
fn test_array_struct_size() {
    assert_eq!(
        std::mem::size_of::<Array>(),
        std::mem::size_of::<usize>() + std::mem::size_of::<RelPtr>()
    );
}

#[test]
fn test_indexed_relptr_roundtrip_across_volumes() {
    // Owns the process-global arena: shinit/shclose here would tear it
    // down under any test allocating in the shared arena.
    let _arena = crate::own_test_shm();
    // Verify that rel2abs/abs2rel commute under the new indexed
    // encoding: every (slot_idx, offset) pair we allocate into can
    // be encoded to a relptr and decoded back to the same absolute
    // address. Stresses the multi-volume case where the old
    // flat-offset encoding required summing prior volume sizes.
    let _fallback = crate::ScopedFallback::new("idx");

    let basename = format!("morloc-{}-test-idx", std::process::id());
    let _ = shclose();
    shinit(&basename, 4096).unwrap();

    // Force grow into several randomly-allocated volumes by
    // allocating much more than the initial 4 KiB volume can hold.
    let mut allocs = Vec::new();
    for i in 0..128 {
        let p = shmalloc(2048).unwrap();
        unsafe {
            std::ptr::write_bytes(p, (i & 0xFF) as u8, 2048);
        }
        allocs.push(p);
    }
    // Confirm we actually exercised the multi-volume path.
    let used_count = VOLUMES.lock().used.len();
    assert!(
        used_count >= 2,
        "expected at least 2 volumes after 128 allocs of 2 KiB, got {}",
        used_count
    );

    // Round-trip each: abs -> rel -> abs must yield the original.
    for (i, &abs) in allocs.iter().enumerate() {
        let rel = abs2rel(abs).unwrap();
        assert!(!relptr_is_sentinel(rel), "alloc {}: rel had sentinel bit", i);
        assert!(relptr_volume_index(rel) < MAX_VOLUME_NUMBER);
        let round = rel2abs(rel).unwrap();
        assert_eq!(abs, round, "alloc {} round-trip mismatch", i);
        // Data still readable through the round-tripped pointer.
        unsafe {
            assert_eq!(*round, (i & 0xFF) as u8);
        }
    }

    // RELNULL must come back as an error from rel2abs.
    assert!(rel2abs(RELNULL).is_err());

    // Cleanup.
    for p in allocs {
        shfree(p).unwrap();
    }
    shclose().unwrap();
}

#[test]
fn a_size_past_the_address_space_is_refused() {
    let _shm = crate::init_test_shm();
    for size in [usize::MAX, usize::MAX - 7, isize::MAX as usize + 1] {
        assert!(shmalloc(size).is_err(), "{size}");
    }
}

#[test]
fn test_shinit_and_shmalloc() {
    // Owns the process-global arena: shinit/shclose here would tear it
    // down under any test allocating in the shared arena.
    let _arena = crate::own_test_shm();
    // Use file-backed SHM via tmpdir to avoid /dev/shm permission issues in test
    let _fallback = crate::ScopedFallback::new("plain");

    let basename = format!("morloc-{}-test-shm", std::process::id());
    let _ = shclose();
    let shm = shinit(&basename, 4096).unwrap();
    assert!(!shm.is_null());
    assert_eq!(unsafe { (*shm).magic.load(Ordering::Acquire) }, SHM_MAGIC);

    // Allocate some memory
    let ptr1 = shmalloc(64).unwrap();
    assert!(!ptr1.is_null());

    // Write and read back
    unsafe {
        std::ptr::write_bytes(ptr1, 0xAB, 64);
        assert_eq!(*ptr1, 0xAB);
    }

    // Convert to relptr and back
    let rel = abs2rel(ptr1).unwrap();
    assert!(rel >= 0);
    let abs = rel2abs(rel).unwrap();
    assert_eq!(abs, ptr1);

    // Free
    shfree(ptr1).unwrap();

    // Cleanup
    shclose().unwrap();
}

#[test]
fn large_alloc_writes_every_page_without_crashing() {
    // Owns the process-global arena: shinit/shclose here would tear it
    // down under any test allocating in the shared arena.
    let _arena = crate::own_test_shm();
    let _general = crate::shm::tests::GeneralOnly::new();
    // Smoke test for the parallel page-reservation path: allocate
    // a region larger than the 64 MiB serial-fallback cutoff in
    // `fallocate_workers`, then write every page. If the new
    // tmpfs-with-madvise path is correct, every page is backed
    // before our writes; if anything went wrong in `try_open_tmpfs`
    // we'd either crash on write (page-fault SIGBUS) or fall back
    // to the file-backed path (still correct, just slower).
    let _fallback = crate::ScopedFallback::new("large");

    let basename = format!("morloc-{}-test-large", std::process::id());
    // 128 MiB requested; that's > 64 MiB so `fallocate_workers`
    // returns >= 1 worker, and on Linux 5.14+ this exercises
    // `parallel_madvise_populate_write`.
    let alloc_size = 128 * 1024 * 1024;
    let _ = shclose();
    shinit(&basename, alloc_size).unwrap();
    let p = shmalloc(alloc_size).unwrap();
    let ps = page_size();
    let n_pages = alloc_size / ps;
    // Touch one byte per page across the whole region.
    unsafe {
        for i in 0..n_pages {
            std::ptr::write(p.add(i * ps), (i & 0xFF) as u8);
        }
        // Spot-check a few pages.
        for &i in &[0usize, n_pages / 2, n_pages - 1] {
            assert_eq!(*p.add(i * ps), (i & 0xFF) as u8);
        }
    }
    shfree(p).unwrap();
    shclose().unwrap();
}

#[cfg(target_os = "linux")]
#[test]
fn a_descendant_with_its_ancestors_pid_does_not_own_the_program() {
    let ran = crate::test_support::as_pid_one(|| {
        claim_program();
        crate::test_support::in_a_descendant_with_the_same_pid(|| !owns_program()) && owns_program()
    });
    assert_ne!(ran, Some(false), "a descendant sharing its ancestor's pid owned the program");
}
