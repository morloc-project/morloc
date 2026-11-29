use super::*;

/// Max concurrent open handles per process (low 16 bits of the handle).
/// Aligns with the architectural commitment of a 16-bit slot index.
pub const STREAM_SLOT_COUNT: usize = 65_536;

/// Default slot count for the shared SHM stream registry. Overridable
/// via `MORLOC_REGISTRY_SLOT_COUNT`. 4096 covers realistic workloads
/// (hundreds of concurrent open files at peak); the env override is
/// for niche cases where a single nexus invocation needs more.
pub const STREAM_REGISTRY_DEFAULT_SLOT_COUNT: usize = 4096;

/// Maximum slot count the registry will honour (16-bit slot index).
/// Hard cap mirrors `STREAM_SLOT_COUNT`; the user can request fewer
/// via the env var but never more.
pub const STREAM_REGISTRY_MAX_SLOT_COUNT: usize = STREAM_SLOT_COUNT;

/// Fixed on-disk size of one `RegistrySlot`. The actual struct carries
/// a `#[repr(C, align(64))]` annotation and a `const_assert!` so the
/// layout matches this constant; pinning the size as a constant
/// decouples the volume-size computation from the field-by-field
/// struct layout.
pub const STREAM_ENTRY_SIZE: usize = 512;

/// Default OStream write-buffer capacity in bytes. Each `@write`
/// appends its elements to this SHM-resident per-slot buffer; when
/// the buffer fills, contents are flushed as a single sub-packet.
/// Overridable via `MORLOC_WRITE_BUFFER_BYTES`.
///
/// 16 MiB matches the planfile's FRAME_CHUNK_SIZE: large enough for
/// zstd to build a useful compression dictionary, small enough that
/// a single buffer doesn't dominate per-slot memory. With 4096 slots
/// fully populated the worst-case total is 64 GiB -- normal workloads
/// have only a handful of OStreams open at once.
pub const WRITE_BUFFER_BYTES_DEFAULT: usize = 16 * 1024 * 1024;
const _: () = assert!(morloc_runtime_types::env::WRITE_BUFFER_BYTES.kind.default == WRITE_BUFFER_BYTES_DEFAULT as u64);

/// Initial capacity (number of elements) of the buffer's index
/// section. The index section is preallocated so growth happens by
/// doubling (amortised O(1) per element) rather than by reallocating
/// on every @write. 1024 covers most small @write call sequences
/// without resize; larger workloads pay the doubling cost a handful
/// of times to reach their working set.
pub const WRITE_BUFFER_INDEX_INITIAL_CAP: u64 = 1024;

/// Default cache capacity (bytes) for decompressed sub-packets per
/// handle. Overridable via `MORLOC_IFILE_CACHE_BYTES`.
pub(super) const DEFAULT_IFILE_CACHE_BYTES: u64 = 256 * 1024 * 1024;
const _: () = assert!(morloc_runtime_types::env::IFILE_CACHE_BYTES.kind.default == DEFAULT_IFILE_CACHE_BYTES);

//
// The registry is a `CompanionSegment` -- a dedicated shared mapping
// named `<basename>.reg` that lives outside the general allocator's
// `-<idx>` namespace. Layout:
//
//   offset 0:                 RegistryHeader (64 bytes)
//   offset 64:                slot[0]
//   offset 64 + N*512:        slot[N-1]
//
// All slot fields are atomically accessed. The header holds the `magic`
// gate that publishes "init is complete" to attaching processes plus the
// slot count.
//
// `registry_bootstrap()` opens (or attaches to) the segment; the CAS
// bootstrap on the magic gate arbitrates first-writer vs. attacher.
// `registry_teardown()` unmaps and unlinks; registered as a shclose hook
// so it runs on every normal-exit path.

/// Header at offset 0 of the registry volume's data region. Pinned at
/// 64 bytes (one cache line) so it doesn't share a line with slot[0].
///
/// `magic` is the publication gate: the bootstrap winner writes
/// `STREAM_REGISTRY_MAGIC` with `Release` ordering AFTER zero-init'ing
/// the slot array. Attaching processes Acquire-load `magic` in a spin
/// loop; once the magic is observed, all subsequent reads of slot
/// fields happen-after the winner's zeroing.
#[repr(C, align(64))]
pub(super) struct RegistryHeader {
    /// Publication gate. Zero until the bootstrap winner completes
    /// initialization, then `STREAM_REGISTRY_MAGIC`.
    pub(super) magic:        std::sync::atomic::AtomicU64,

    /// Number of slots in the slot array following this header.
    /// Written by the bootstrap winner BEFORE `magic`; readers see
    /// it as part of the happens-before established by the magic.
    pub(super) slot_count:   u64,

    pub(super) gen_salt:     u64,

    /// Singleton claim slots for the three stdio kinds. Sentinel
    /// `STDIO_UNCLAIMED = -1` means "no owner." Set via CAS at
    /// `@stdin` / `@stdout` / `@stderr` open; cleared via store at
    /// close. Second open of the same kind observes the winning
    /// handle and errors. Coordinates across every pool.
    pub(super) stdio_slot_stdin:   std::sync::atomic::AtomicI64,
    pub(super) stdio_slot_stdout:  std::sync::atomic::AtomicI64,
    pub(super) stdio_slot_stderr:  std::sync::atomic::AtomicI64,

    /// Bumped whenever a slot is released, so each process can tell when to
    /// drop its own slots for ended streams (SLOT-9).
    pub(super) release_doorbell:   std::sync::atomic::AtomicU32,

    /// SLOT-33: one more than the level stdout batches are written at; 0
    /// means the `@write` level.
    pub(super) stdout_level:       std::sync::atomic::AtomicU8,

    /// Reserved for future use.
    pub(super) _reserved:    [u8; 11],
}

const _: () = {
    assert!(std::mem::size_of::<RegistryHeader>() == 64);
};

/// Compute the byte count of the registry companion segment.
///
/// The layout is `RegistryHeader` at offset 0 (`#[repr(C, align(64))]`
/// so alignment is guaranteed) followed by `slot_count` slots of
/// `STREAM_ENTRY_SIZE` each. `mmap` will page-round this up silently;
/// the actual mapped size may be larger.
pub(super) const fn registry_volume_size(slot_count: usize) -> usize {
    std::mem::size_of::<RegistryHeader>() + slot_count * STREAM_ENTRY_SIZE
}

pub(super) fn read_registry_slot_count() -> usize {
    use morloc_runtime_types::env;
    env::REGISTRY_SLOT_COUNT.get().unwrap_or_else(|e| env::exit_on(e)) as usize
}

const _: () = {
    let k = &morloc_runtime_types::env::REGISTRY_SLOT_COUNT.kind;
    assert!(k.default == STREAM_REGISTRY_DEFAULT_SLOT_COUNT as u64 && k.max == STREAM_REGISTRY_MAX_SLOT_COUNT as u64);
};

/// Read 8 bytes of entropy from `/dev/urandom` for the per-nexus
/// generation-increment salt. ORs with 1 so the increment is never
/// zero (else a close+open cycle wouldn't bump generation). Falls
/// back to a time-mixed value if /dev/urandom is unavailable.
pub(super) fn read_gen_salt() -> u64 {
    use std::io::Read;
    if let Ok(mut f) = std::fs::File::open("/dev/urandom") {
        let mut buf = [0u8; 8];
        if f.read_exact(&mut buf).is_ok() {
            return u64::from_le_bytes(buf) | 1;
        }
    }
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_nanos() as u64)
        .unwrap_or(0xDEAD_BEEF);
    (now ^ 0xA5A5_A5A5_A5A5_A5A5) | 1
}

/// Lock-free fast-path check + slot count, populated on successful
/// bootstrap and cleared on teardown.
pub(super) static REGISTRY_BASE: std::sync::atomic::AtomicPtr<RegistryHeader> =
    std::sync::atomic::AtomicPtr::new(std::ptr::null_mut());
pub(super) static REGISTRY_SLOT_COUNT: std::sync::atomic::AtomicUsize =
    std::sync::atomic::AtomicUsize::new(0);

pub(crate) static REGISTRY_SEGMENT: crate::fork_policy::Held<Option<crate::shm_companion::CompanionSegment>> =
    crate::fork_policy::Held::new(7, None);

// DAEMON-5
pub(super) static REGISTRY_TORN_DOWN: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

// DAEMON-5
pub(crate) fn registry_reopen() {
    REGISTRY_TORN_DOWN.store(false, std::sync::atomic::Ordering::Release);
}

pub(super) fn registry_closed() -> MorlocError {
    MorlocError::Other("the stream registry was torn down; no stream can be opened now".into())
}

#[cfg(test)]
pub(super) static BOOTSTRAP_GAP_HOOK: Mutex<Option<fn()>> = Mutex::new(None);

/// Open (or attach to) the registry, run the CAS-arbitrated magic-gate
/// bootstrap, and register `registry_teardown` as an `shclose` hook so
/// normal-exit paths reach it automatically.
pub fn registry_bootstrap() -> Result<usize, MorlocError> {
    use std::sync::atomic::Ordering;

    let cached = REGISTRY_BASE.load(Ordering::Acquire);
    if !cached.is_null() {
        return Ok(REGISTRY_SLOT_COUNT.load(Ordering::Relaxed));
    }
    if REGISTRY_TORN_DOWN.load(Ordering::Acquire) {
        return Err(registry_closed());
    }
    #[cfg(test)]
    {
        let hook = *BOOTSTRAP_GAP_HOOK.lock().unwrap();
        if let Some(hook) = hook {
            hook();
        }
    }

    let slot_count = read_registry_slot_count();
    let volume_bytes = registry_volume_size(slot_count);

    // INIT-2: opened and published without the lock.
    // An attaching process maps what the creator made and takes its count.
    let seg = crate::shm_companion::CompanionSegment::open_min(
        morloc_runtime_types::shm_names::REGISTRY,
        volume_bytes,
        std::mem::size_of::<RegistryHeader>(),
    )?;
    let base = seg.base as *mut RegistryHeader;
    let slot_count = match publish_registry_header(base, slot_count)
        .and_then(|()| published_slot_count(base, seg.size))
    {
        Ok(n) => n,
        Err(e) => {
            seg.detach();
            return Err(e);
        }
    };

    let mut seg = seg;
    let mut segment = REGISTRY_SEGMENT.lock();
    if REGISTRY_TORN_DOWN.load(Ordering::Acquire) {
        drop(segment);
        if shm::owns_program() {
            seg.unlink();
        }
        seg.detach();
        return Err(registry_closed());
    }
    if !REGISTRY_BASE.load(Ordering::Acquire).is_null() {
        drop(segment);
        seg.detach();
        return Ok(REGISTRY_SLOT_COUNT.load(Ordering::Relaxed));
    }
    if let Err(e) = seg.register_for_sweep() {
        drop(segment);
        seg.detach();
        return Err(e);
    }
    *segment = Some(seg);
    REGISTRY_SLOT_COUNT.store(slot_count, Ordering::Relaxed);
    REGISTRY_BASE.store(base, Ordering::Release);
    drop(segment);

    // Register normal-exit teardown once per process. `register_shclose_hook`
    // runs on both nexus (via `clean_exit -> shclose`) and pool (via
    // DAEMON-1, SLOT-13: stream writers stop before the registry and the
    // volumes they read are unmapped.
    shm::register_shclose_hook(crate::custody::stop_before_unmap);
    shm::register_shclose_hook(registry_teardown);

    Ok(slot_count)
}

/// The slot count the registry was published with, which every attached
/// process uses whatever its own setting; `mapped` must cover it.
pub(super) fn published_slot_count(base: *const RegistryHeader, mapped: usize) -> Result<usize, MorlocError> {
    let n = unsafe { (*base).slot_count } as usize;
    if n == 0 || n > STREAM_REGISTRY_MAX_SLOT_COUNT || mapped < registry_volume_size(n) {
        return Err(MorlocError::Other(format!(
            "stream registry: published with {n} slots, which {mapped} mapped bytes do not cover"
        )));
    }
    Ok(n)
}

pub(super) fn publish_registry_header(base: *mut RegistryHeader, slot_count: usize) -> Result<(), MorlocError> {
    use std::sync::atomic::Ordering;
    let header = unsafe { &*base };

    let cas = header.magic.compare_exchange(
        0,
        shm_types_crate::STREAM_REGISTRY_MAGIC_INIT,
        Ordering::AcqRel,
        Ordering::Acquire,
    );
    match cas {
        Ok(_) => {
            // We won; fill the header. Plain u64 writes are safe here
            // because no other process can read these fields until we
            // Release-store the final magic below.
            unsafe {
                (*base).slot_count = slot_count as u64;
                (*base).gen_salt = read_gen_salt();
                (*base).stdio_slot_stdin.store(STDIO_UNCLAIMED, Ordering::Relaxed);
                (*base).stdio_slot_stdout.store(STDIO_UNCLAIMED, Ordering::Relaxed);
                (*base).stdio_slot_stderr.store(STDIO_UNCLAIMED, Ordering::Relaxed);
            }
            header.magic.store(
                shm_types_crate::STREAM_REGISTRY_MAGIC,
                Ordering::Release,
            );
        }
        Err(observed)
            if observed != shm_types_crate::STREAM_REGISTRY_MAGIC
                && observed != shm_types_crate::STREAM_REGISTRY_MAGIC_INIT
        => {
            return Err(MorlocError::Other(format!(
                "stream registry: unexpected magic {:#x} (expected {:#x} \
                 or init sentinel); concurrent libmorloc.so version mismatch?",
                observed,
                shm_types_crate::STREAM_REGISTRY_MAGIC,
            )));
        }
        Err(_) => {
            // Lost the race; another process is mid-bootstrap or done.
        }
    }

    let began = std::time::Instant::now();
    loop {
        if header.magic.load(Ordering::Acquire) == shm_types_crate::STREAM_REGISTRY_MAGIC {
            break;
        }
        if began.elapsed() > std::time::Duration::from_secs(5) {
            return Err(MorlocError::Other(
                "stream registry: magic never published within 5 s \
                 (bootstrapper stalled?)"
                    .into(),
            ));
        }
        std::thread::yield_now();
    }
    Ok(())
}

/// Reverse of `registry_bootstrap`: stop the writers, invalidate the base,
/// then drop the segment (its `Drop` runs `munmap` + `shm_unlink` +
/// sweep-list deregister). Idempotent.
pub fn registry_teardown() {
    use std::sync::atomic::Ordering;

    // DAEMON-1
    crate::custody::stop_before_unmap();
    // SLOT-27
    ahead_join_idle();

    let mut held = REGISTRY_SEGMENT.lock();
    REGISTRY_TORN_DOWN.store(true, Ordering::Release);
    if REGISTRY_BASE.swap(std::ptr::null_mut(), Ordering::AcqRel).is_null() {
        return;
    }
    REGISTRY_SLOT_COUNT.store(0, Ordering::Relaxed);
    let segment = held.take();
    drop(held);
    match segment {
        // DAEMON-5: every exit keeps the mapping.
        Some(mut seg) if shm::exiting() => {
            if shm::owns_program() {
                seg.unlink();
            }
            std::mem::forget(seg);
        }
        other => drop(other),
    }
}

#[inline]
pub(crate) fn registry_slots() -> &'static [RegistrySlot] {
    use std::sync::atomic::Ordering;
    let base = REGISTRY_BASE.load(Ordering::Acquire);
    if base.is_null() {
        return &[];
    }
    let count = REGISTRY_SLOT_COUNT.load(Ordering::Relaxed);
    // SAFETY: SLOT-17
    unsafe {
        std::slice::from_raw_parts(
            (base as *const u8).add(std::mem::size_of::<RegistryHeader>()) as *const RegistrySlot,
            count,
        )
    }
}

pub(super) fn slot_index(slot: &RegistrySlot) -> usize {
    (slot as *const RegistrySlot as usize - registry_slots().as_ptr() as usize) / STREAM_ENTRY_SIZE
}

/// Return the atomic claim slot for a given stdio kind. Callers CAS
/// this from `STDIO_UNCLAIMED` to the winning handle at open, and
/// store `STDIO_UNCLAIMED` back at close. Returns None if the
/// registry isn't attached yet.
#[inline]
pub(crate) fn stdio_claim_slot(
    stdio_kind: u8,
) -> Option<&'static std::sync::atomic::AtomicI64> {
    use std::sync::atomic::Ordering;
    let base = REGISTRY_BASE.load(Ordering::Acquire);
    if base.is_null() {
        return None;
    }
    // SAFETY: base is a stable pointer into the registry SHM region
    // for the lifetime of the process. The atomics live inside the
    // header struct at fixed offsets.
    let hdr = unsafe { &*base };
    Some(match stdio_kind {
        STDIO_KIND_STDIN  => &hdr.stdio_slot_stdin,
        STDIO_KIND_STDOUT => &hdr.stdio_slot_stdout,
        STDIO_KIND_STDERR => &hdr.stdio_slot_stderr,
        _ => return None,
    })
}

/// Element count of the process's @stdout OStream (its cumulative
/// `element_count`), or 0 if no @stdout is open. Read by @tell so the
/// offset-aware `@with`/`@render` synthesis can pass the per-batch element
/// offset to a handler. The count is already maintained for the stream
/// footers, so this is a plain field read.
pub fn stdout_element_count() -> Result<u64, MorlocError> {
    use std::sync::atomic::Ordering;
    // SLOT-36
    refuse_inside_txn()?;
    let handle = match stdio_claim_slot(STDIO_KIND_STDOUT) {
        Some(a) => a.load(Ordering::Acquire),
        None => return Ok(0),
    };
    if handle <= 0 {
        return Ok(0);
    }
    Ok(with_process_local_slot(handle, |_local, slot| Ok(slot.element_count.get())).unwrap_or(0))
}

/// How this process's nexus takes the run's stdout stream, from
/// `_MORLOC_STDOUT`: `stage` captures it batch by batch for replay; `refused`
/// takes none (DAEMON-15).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum StdoutMode {
    Direct,
    Stage,
    Refused,
}

// DAEMON-15
pub(crate) fn serving() -> bool {
    stdout_mode() == StdoutMode::Refused
}

pub(super) fn stdout_mode() -> StdoutMode {
    static MODE: morloc_runtime_types::publish_once::PublishOnce<StdoutMode> =
        morloc_runtime_types::publish_once::PublishOnce::new();
    *MODE.get_or_init(|| match morloc_runtime_types::env::STDOUT.get() {
        Ok("stage") => StdoutMode::Stage,
        Ok("refused") => StdoutMode::Refused,
        Ok(_) => StdoutMode::Direct,
        Err(e) => morloc_runtime_types::env::exit_on(e),
    })
}

/// Return the registry's per-nexus generation-increment salt. The salt
/// is set by the bootstrap winner and is the same value seen by every
/// attached process.
#[inline]
pub(crate) fn registry_gen_salt() -> u64 {
    use std::sync::atomic::Ordering;
    let base = REGISTRY_BASE.load(Ordering::Acquire);
    if base.is_null() {
        return 0;
    }
    unsafe { (*base).gen_salt }
}
