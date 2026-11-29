use super::*;

/// One VOLUMES entry. Holds a pointer to the slot's ShmHeader plus a
/// cached copy of `(*header).volume_size`. The cache exists so
/// `rel2abs` can do its bounds check without dereferencing the header
/// on every call -- `volume_size` lives at byte offset 136 of
/// ShmHeader (past the 128-byte name buffer), a separate cache line
/// from the slot pointer that the table walk has already loaded.
///
/// `data_base` is intentionally NOT cached: it is the compile-time
/// constant offset `header + sizeof::<ShmHeader>()`, so reading it
/// from the slot would only save a pointer add, no memory traffic.
///
/// Empty slots have `header.is_null()` and `data_size == 0`.
#[derive(Clone, Copy)]
pub(super) struct SendPtr {
    header: *mut ShmHeader,
    data_size: usize,
}

// SAFETY: ShmHeader lives in mmap'd shared memory that outlives all threads.
// Access is serialized via VOLUMES Mutex and per-volume AtomicU32 futex locks.
unsafe impl Send for SendPtr {}

impl SendPtr {
    pub(super) const fn null() -> Self {
        SendPtr { header: std::ptr::null_mut(), data_size: 0 }
    }
    pub(super) fn is_null(&self) -> bool { self.header.is_null() }
    pub(super) fn ptr(&self) -> *mut ShmHeader { self.header }
    pub(super) fn data_size(&self) -> usize { self.data_size }
    pub(super) fn set(&mut self, header: *mut ShmHeader, data_size: usize) {
        self.header = header;
        self.data_size = data_size;
    }
}

pub(super) fn get_cstr_buf(buf: &[u8; MAX_FILENAME_SIZE]) -> &str {
    get_cstr(buf.as_slice())
}

/// Per-process volume base+size table, exposed as a public symbol so
/// C/C++/Python/R bridges can do `rel2abs` inline without an FFI call.
///
/// Each slot is two atomics with naturally-aligned, naturally-lock-free
/// types. The publication protocol:
///
/// * **Populate** (`shinit`/`shopen_diag`): store `data_size` first
///   (Relaxed -- readers ignore it until the gate flips), then store
///   `data_base` with Release. The Release pairs with the reader's
///   Acquire of `data_base` and makes `data_size` visible.
/// * **Invalidate** (`shclose`): store `data_base = null`
///   with Release. Subsequent readers see null and fall through to the
///   FFI slow path, which will either find the segment unmapped or
///   trigger a fresh shopen.
/// * **Read** (C inline `resolve_relptr` in morloc.h): Acquire-load
///   `data_base`; if non-null, Relaxed-load `data_size`, bounds-check,
///   return `data_base + offset`. Else fall through to `rel2abs`.
///
/// Sized at MAX_VOLUME_NUMBER (32 768). With 16 bytes per entry that's
/// 512 KiB of process-local static data.
#[no_mangle]
pub static MORLOC_VOL_TABLE: [MorlocVolEntry; MAX_VOLUME_NUMBER] =
    [const { MorlocVolEntry::empty() }; MAX_VOLUME_NUMBER];

/// Publish a volume's mapping to the lock-free table so the C-side
/// `resolve_relptr` inline can resolve relptrs into it without FFI.
#[inline]
pub(super) fn publish_vol(idx: usize, header: *mut ShmHeader, data_size: usize) {
    if idx >= MAX_VOLUME_NUMBER {
        return;
    }
    let entry = &MORLOC_VOL_TABLE[idx];
    // SAFETY: header is a valid mmap'd ShmHeader pointer; data region
    // starts at header + sizeof::<ShmHeader>().
    let data_base = unsafe {
        (header as *mut u8).add(std::mem::size_of::<ShmHeader>())
    };
    // Store data_size before publishing data_base; readers gate on the
    // Release-store of data_base, so size is visible by the time they
    // observe a non-null base.
    entry.data_size.store(data_size, Ordering::Relaxed);
    entry.data_base.store(data_base, Ordering::Release);
}

/// Withdraw a volume's mapping from the lock-free table. Subsequent
/// `resolve_relptr` inline calls for this slot will fall through to
/// the FFI.
#[inline]
pub(super) fn unpublish_vol(idx: usize) {
    if idx >= MAX_VOLUME_NUMBER {
        return;
    }
    MORLOC_VOL_TABLE[idx]
        .data_base
        .store(std::ptr::null_mut(), Ordering::Release);
}

// SHM-10: the indices of published volumes, appended under VOLUMES and read
// without a lock; only a quiesced recovery empties it (DAEMON-1).
pub(super) static PUBLISHED: [std::sync::atomic::AtomicU16; MAX_VOLUME_NUMBER] =
    [const { std::sync::atomic::AtomicU16::new(0) }; MAX_VOLUME_NUMBER];
pub(super) static PUBLISHED_LEN: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

// SHM-10: the published volume holding `ptr`: its index and data region.
pub(super) fn published_volume_of(ptr: AbsPtr) -> Option<(usize, *mut u8, usize)> {
    let p = ptr as usize;
    let n = PUBLISHED_LEN.load(Ordering::Acquire);
    for slot in &PUBLISHED[..n] {
        let idx = slot.load(Ordering::Relaxed) as usize;
        let entry = &MORLOC_VOL_TABLE[idx];
        let base = entry.data_base.load(Ordering::Acquire);
        if base.is_null() {
            continue;
        }
        let size = match LARGE_SIZE[idx].load(Ordering::Acquire) {
            0 => entry.data_size.load(Ordering::Relaxed),
            large => large,
        };
        if p >= base as usize && p < base as usize + size {
            return Some((idx, base, size));
        }
    }
    None
}

/// Hint for `find_free_block`: the slot index where the last allocation
/// landed. Not load-bearing; if stale or null the allocator falls back
/// to the USED_VOLUMES walk.
pub(super) static CURRENT_VOLUME: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// Sparse 32 768-entry volume table.
///
/// `slots`: indexed directly by the relptr's volume-index field. Most
/// entries are null; `rel2abs` reads `slots[idx]` in O(1).
///
/// `used`: packed list of currently-occupied slot indices. Walks that
/// historically iterated `0..MAX_VOLUME_NUMBER` (shclose, abs2rel,
/// total_shm_size, etc) iterate `used` instead and visit only the
/// active K, not 32 K nulls. Maintained as a no-order Vec; on free
/// we swap_remove the slot's entry.
pub(crate) struct VolumeTable {
    pub(super) slots: [SendPtr; MAX_VOLUME_NUMBER],
    pub(super) used: Vec<u16>,
}

impl VolumeTable {
    pub(super) fn mark_used(&mut self, idx: usize) {
        // Caller has already verified slots[idx] is non-null. Avoid
        // a duplicate entry if the same slot is re-registered.
        if !self.used.iter().any(|&i| i as usize == idx) {
            self.used.push(idx as u16);
        }
    }
}

pub(crate) static VOLUMES: Held<VolumeTable> = Held::new(6, VolumeTable {
    slots: [SendPtr::null(); MAX_VOLUME_NUMBER],
    used: Vec::new(),
});

// SHM-11: one thread of a process grows the volumes at a time; fresh in a
// forked child, so a fork never waits for a growth.
pub(super) static GROW: crate::fork_policy::Reset<()> = crate::fork_policy::Reset::new(|| ());

pub(crate) static COMMON_BASENAME: Held<[u8; MAX_FILENAME_SIZE]> = Held::new(9, [0u8; MAX_FILENAME_SIZE]);

pub(crate) static FALLBACK_DIR: Held<[u8; MAX_FILENAME_SIZE]> = Held::new(10, [0u8; MAX_FILENAME_SIZE]);

/// Read the common SHM basename set by the first `shinit` call in
/// this process. Returns an empty string if no `shinit` has been
/// called yet. Used by callers that need to allocate additional
/// volumes (e.g. the stream registry) under the same session.
pub fn get_common_basename() -> String {
    let cb = COMMON_BASENAME.lock();
    get_cstr_buf(&cb).to_string()
}

/// Whether atexit handler has been registered (once per process).
pub(super) static ATEXIT_REGISTERED: AtomicBool = AtomicBool::new(false);

/// Hooks fired by `shclose` (and `shclose_atexit`) before the volumes
/// loop runs. Companion segments (stream registry, future trace
/// buffers, ...) register their teardown here so a caller of
/// `shclose` doesn't need to know which subsystems are alive.
pub type ShcloseHook = fn();

pub(crate) static SHCLOSE_HOOKS: Held<Vec<ShcloseHook>> = Held::new(11, Vec::new());

/// Register a function to run when `shclose` is called. Hooks run in
/// registration order, before the allocator volumes are unmapped.
/// Deduped by function-pointer identity, so callers don't need their
/// own "did I already register" guards.
pub fn register_shclose_hook(hook: ShcloseHook) {
    let mut hs = SHCLOSE_HOOKS.lock();
    let ptr = hook as usize;
    if !hs.iter().any(|h| *h as usize == ptr) {
        hs.push(hook);
    }
}

/// Run all registered `shclose` hooks. Blocking `lock`: normal-exit
/// callers must not silently skip a poisoned mutex.
pub(super) fn run_shclose_hooks() {
    let hooks: Vec<ShcloseHook> = SHCLOSE_HOOKS.lock().clone();
    for h in hooks {
        h();
    }
}

/// atexit callback: remove the volumes' names if this process owns the
/// program (see `OWNER_GENERATION`). Catches normal exit() calls that bypass
/// an explicit shretire. Other threads hold these locks only briefly, so it
/// waits for them; an exit from inside a runtime lock skips the cleanup.
// DAEMON-5: names only; the mappings go with the last thread.
pub(super) extern "C" fn shclose_atexit() {
    EXITING.store(true, Ordering::SeqCst);
    if !crate::fork_policy::holds_no_runtime_lock() {
        return;
    }
    run_shclose_hooks();
    let _vols = VOLUMES.lock();
    retire_names();
}

pub(super) fn set_cstr(buf: &mut [u8], s: &str) {
    let bytes = s.as_bytes();
    let len = bytes.len().min(buf.len() - 1);
    buf[..len].copy_from_slice(&bytes[..len]);
    buf[len] = 0;
}

fn get_cstr(buf: &[u8]) -> &str {
    let end = buf.iter().position(|&b| b == 0).unwrap_or(buf.len());
    std::str::from_utf8(&buf[..end]).unwrap_or("")
}

/// Set fallback directory for file-backed SHM when /dev/shm is too small.
pub fn shm_set_fallback_dir(dir: &str) {
    let mut fb = FALLBACK_DIR.lock();
    set_cstr(&mut *fb, dir);
}

/// Read the fallback directory previously set by `shm_set_fallback_dir`.
/// Returns `None` if never set or empty. Used by companion-segment
/// teardown to reach the file-backed path.
pub fn get_fallback_dir() -> Option<String> {
    let fb = FALLBACK_DIR.lock();
    let s = get_cstr_buf(&fb).to_string();
    if s.is_empty() { None } else { Some(s) }
}
