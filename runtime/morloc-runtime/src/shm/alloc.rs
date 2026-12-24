use super::*;
use crate::role::Role;

/// Allocate at least `size` bytes from shared memory and return a pointer
/// to the start of the data region.
///
/// **Size contract.** The returned block always has at least `BLOCK_ALIGN`
/// usable bytes; requests for any size in `0..=BLOCK_ALIGN` all yield a
/// `BLOCK_ALIGN`-byte block. Larger requests are rounded up to a multiple
/// of `BLOCK_ALIGN`. Callers that ship "zero bytes of payload" (e.g. nil
/// values, empty arrays whose width comes from `schema.width == 0`) get a
/// real, freeable block back -- there is no zero-byte sentinel. This is
/// load-bearing: the eval pipeline (`morloc_eval_r` shcalloc'ing the
/// top-level wrapper at width 0 for nil) and
/// `read_binary` all rely on receiving a non-null pointer for nil-shaped
/// allocations.
///
/// **Lifetime contract.** Every successful return must be paired with
/// either an `shfree` or, when active on the current thread, registration
/// in the per-eval arena (which auto-shfrees at scope drop). The arena
/// hook fires here unconditionally on success; callers outside the arena
/// see no behavioral difference.
pub fn shmalloc(size: usize) -> Result<AbsPtr, MorlocError> {
    if size > isize::MAX as usize {
        return Err(MorlocError::Shm(format!("cannot allocate {size} bytes of shared memory")));
    }
    let size = if size == 0 { BLOCK_ALIGN } else { align_up(size, BLOCK_ALIGN) };
    OUT_OF_SPACE.with(|f| f.set(false));
    let ptr = match shmalloc_unlocked(size) {
        Ok(p) => p,
        // FORK-15: blocks only gone children still lease may be released.
        Err(e) if crate::lease::any_created() && crate::lease::reclaim() > 0 => {
            match shmalloc_unlocked(size) {
                Ok(p) => p,
                Err(_) => return Err(out_of_shared_memory(size, e)),
            }
        }
        Err(e) => return Err(out_of_shared_memory(size, e)),
    };
    take_on_reference();
    crate::eval_arena::record_if_active(ptr);
    Ok(ptr)
}

thread_local! {
    // SHM-17
    pub(super) static OUT_OF_SPACE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

// SHM-17
pub(super) fn out_of_shared_memory(size: usize, e: MorlocError) -> MorlocError {
    let out_of_space = OUT_OF_SPACE.with(|f| f.replace(false));
    if !out_of_space || crate::role::role() == Role::Nexus || size > fallback_capacity() {
        return e;
    }
    lose_shared_memory(&format!("{}cannot allocate {size} bytes ({e})", morloc_runtime_types::SHARED_MEMORY_LOST))
}

pub(super) fn volume_was_made(vol_idx: usize) -> bool {
    published_header(PRIMARY_VOLUME)
        .is_some_and(|h| unsafe { (*h).next_index.load(Ordering::Acquire) } as usize > vol_idx)
}

// PANIC-14: the tag a lost-volume error carries to a pool's defect exit.
pub(super) fn lost(e: MorlocError) -> MorlocError {
    MorlocError::Shm(format!("{}{e}", morloc_runtime_types::SHARED_MEMORY_LOST))
}

// SHM-17, PANIC-14
pub(crate) fn exit_if_shared_memory_lost(msg: &str) {
    if msg.contains(morloc_runtime_types::SHARED_MEMORY_LOST) && crate::role::role() != Role::Nexus {
        lose_shared_memory(msg);
    }
}

// SHM-17
fn lose_shared_memory(why: &str) -> ! {
    // SOLO-6: no nexus is left to turn a pool's status into the run's.
    let (msg, status) = match crate::role::role() {
        Role::Standalone => (format!("Error: {why}\n"), 1),
        _ => (format!("morloc pool: {why}; every pool ends\n"), morloc_runtime_types::EXIT_SHARED_MEMORY_LOST),
    };
    unsafe { libc::write(2, msg.as_ptr() as *const libc::c_void, msg.len()) };
    crate::role::end_process(status)
}

// SHM-17: a request no volume could ever hold is not exhaustion.
fn fallback_capacity() -> usize {
    let Some(dir) = get_fallback_dir() else { return usize::MAX };
    let Ok(path) = std::ffi::CString::new(dir) else { return usize::MAX };
    let mut st: libc::statvfs = unsafe { std::mem::zeroed() };
    if unsafe { libc::statvfs(path.as_ptr(), &mut st) } != 0 {
        return usize::MAX;
    }
    (st.f_blocks as usize).saturating_mul(st.f_frsize as usize)
}

/// Copy data into a new SHM allocation.
///
/// # Safety
///
/// `src` must be readable for `size` bytes.
pub unsafe fn shmemcpy(src: *const u8, size: usize) -> Result<AbsPtr, MorlocError> {
    let dest = shmalloc(size)?;
    // SAFETY: dest is a freshly allocated SHM block of `size` bytes.
    // Caller guarantees src points to `size` readable bytes.
    unsafe { std::ptr::copy_nonoverlapping(src, dest, size) };
    Ok(dest)
}

/// Allocate and zero-fill.
pub fn shcalloc(nmemb: usize, size: usize) -> Result<AbsPtr, MorlocError> {
    let total = nmemb.checked_mul(size).ok_or_else(|| {
        MorlocError::Shm(format!("shcalloc: {nmemb} elements of {size} bytes overflows"))
    })?;
    // SHM-6: a new block already reads as zero.
    shmalloc(total)
}

/// Free a shared memory block (decrement reference count).
pub fn shfree(ptr: AbsPtr) -> Result<(), MorlocError> {
    // Remove this pointer from any active eval arena before freeing, so
    // guard-drop won't attempt a second free. No-op if no arena is active
    // or if `ptr` was never tracked.
    crate::eval_arena::forget_if_active(ptr);
    release(ptr)
}

/// Release one reference the caller took for itself, never one an eval
/// arena records (SHM-7).
pub fn release(ptr: AbsPtr) -> Result<(), MorlocError> {
    // SHM-10: a pointer into no published volume is from a namespace a
    // recovery discarded.
    if !ptr.is_null() && !ptr_is_in_any_volume(ptr) {
        return Ok(());
    }
    shfree_unlocked(ptr)
}

pub const POISON_BYTE: u8 = 0xDB;

pub(super) static POISON: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(0);

pub fn poison_on_free() -> bool {
    match POISON.load(Ordering::Relaxed) {
        1 => false,
        2 => true,
        _ => {
            let on = morloc_runtime_types::env::SHM_POISON.get().unwrap_or_else(|e| morloc_runtime_types::env::exit_on(e));
            POISON.store(if on { 2 } else { 1 }, Ordering::Relaxed);
            on
        }
    }
}

#[cfg(test)]
pub(crate) fn set_poison_on_free(on: bool) {
    POISON.store(if on { 2 } else { 1 }, Ordering::Relaxed);
}

fn shmalloc_unlocked(size: usize) -> Result<AbsPtr, MorlocError> {
    let blk = match large_alloc(size)? {
        Some(blk) => blk,
        None => find_free_block(size)?,
    };
    let data = data_of(blk);
    if poison_on_free() {
        // SAFETY: SHM-6: the claimed block's data.
        unsafe { std::ptr::write_bytes(data, 0, (*blk).size()) };
    }
    Ok(data)
}

pub(super) fn shfree_unlocked(ptr: AbsPtr) -> Result<(), MorlocError> {
    if ptr.is_null() {
        return Err(MorlocError::Shm("Cannot free NULL pointer".into()));
    }
    // SAFETY: ptr was returned by shmalloc, which places a BlockHeader
    // immediately before the data. Magic check validates correctness.
    if !heads_only_its_block(ptr) {
        refuse_free(ptr, "not a block in its large volume");
    }
    let blk = unsafe { &*header_of(ptr) };
    if blk.magic() != BLK_MAGIC {
        refuse_free(ptr, "no block header");
    }
    // Scrub before publishing, not after. A count of zero is precisely what
    // marks a block available, so a scrub that runs after the count drops
    // writes zeros over whatever its next owner has already stored there --
    // and on a machine with few cores that owner gets far enough to notice.
    // Dropping the last reference to a sentinel instead leaves the block
    // reading as in use, so no scanner will take it while the scrub runs, and
    // zero is published only once the bytes are actually gone.
    //
    // The whole transition is a compare-exchange loop because reading the
    // count and then acting on it are two separate steps: between them a
    // concurrent free of the same block can move it, and a decrement issued
    // on the strength of a stale read underflows a counter that everything
    // else treats as "in use".
    loop {
        let cur = blk.reference_count.load(Ordering::Acquire);
        if cur == 0 {
            refuse_free(ptr, "the block is already free");
        }
        if cur == TEARING_DOWN {
            // Another party is mid-scrub and owns the transition to zero.
            refuse_free(ptr, "the block is being released or claimed");
        }
        let next = if cur == 1 { TEARING_DOWN } else { cur - 1 };
        if blk
            .reference_count
            .compare_exchange_weak(cur, next, Ordering::AcqRel, Ordering::Acquire)
            .is_err()
        {
            continue;
        }
        hand_on_reference();
        if next == TEARING_DOWN {
            // SAFETY: ptr points to blk.size bytes of SHM data. This process
            // held the last reference and has replaced it with a value that
            // reads as in-use, so the block cannot be handed to anyone until
            // the store below.
            let scrub = if poison_on_free() { POISON_BYTE } else { 0 };
            if !unsafe { release_large(ptr, scrub, blk.size()) } {
                unsafe { scrub_block(ptr, scrub, blk.size()) };
            }
            crate::shm_stats::on_release(blk.size());
            blk.reference_count.store(0, Ordering::Release);
        }
        return Ok(());
    }
}

// SHM-19
fn refuse_free(ptr: AbsPtr, reason: &str) -> ! {
    lose_shared_memory(&format!("refused to free {ptr:p}: {reason}"))
}

// SHM-6: a fill this large leaves the cache to the next owner either way.
pub(super) const NONTEMPORAL_SCRUB_BYTES: usize = 8 << 20;

// SHM-6: every byte is stored before the caller's release store publishes
// the block; streaming stores are fenced to keep that order.
// SAFETY: SHM-6: `ptr` must address `len` writable bytes.
pub(super) unsafe fn scrub_block(ptr: *mut u8, byte: u8, len: usize) {
    #[cfg(target_arch = "x86_64")]
    if len >= NONTEMPORAL_SCRUB_BYTES {
        use std::arch::x86_64::{__m128i, _mm_set1_epi8, _mm_sfence, _mm_stream_si128};
        let head = ptr.align_offset(16).min(len);
        let body = (len - head) & !63;
        // SAFETY: SHM-6: head, body and tail partition the caller's bytes;
        // the body starts 16-aligned, as a streaming store requires.
        unsafe {
            std::ptr::write_bytes(ptr, byte, head);
            let v = _mm_set1_epi8(byte as i8);
            let mut p = ptr.add(head);
            let end = p.add(body);
            while p < end {
                _mm_stream_si128(p as *mut __m128i, v);
                _mm_stream_si128(p.add(16) as *mut __m128i, v);
                _mm_stream_si128(p.add(32) as *mut __m128i, v);
                _mm_stream_si128(p.add(48) as *mut __m128i, v);
                p = p.add(64);
            }
            std::ptr::write_bytes(end, byte, len - head - body);
            _mm_sfence();
        }
        return;
    }
    // SAFETY: SHM-6: the caller's bytes.
    unsafe { std::ptr::write_bytes(ptr, byte, len) };
}

// SHM-10: the header of published volume `idx`.
pub(super) fn published_header(idx: usize) -> Option<*mut ShmHeader> {
    let base = MORLOC_VOL_TABLE.get(idx)?.data_base.load(Ordering::Acquire);
    if base.is_null() {
        return None;
    }
    // SHM-10
    Some(volume_header(base))
}

// SIDE-11
pub(crate) fn draw_ordinal() -> Result<u64, MorlocError> {
    let h = published_header(PRIMARY_VOLUME)
        .ok_or_else(|| MorlocError::Shm("no shared memory to number this process in".into()))?;
    // SAFETY: SHM-10: a published header stays mapped.
    Ok(unsafe { (*h).next_ordinal.fetch_add(1, Ordering::Relaxed) })
}

// SHM-11: try the published volumes, the hinted one first, holding no
// process lock while each volume's own lock is awaited.
fn find_in_published(size: usize) -> Result<Option<*mut BlockHeader>, MorlocError> {
    let cv = CURRENT_VOLUME.load(Ordering::Relaxed);
    if let Some(shm) = published_header(cv).filter(|_| !is_large(cv)) {
        if let Some(blk) = find_free_block_in_volume(shm, size)? {
            return Ok(Some(blk));
        }
    }
    let n = PUBLISHED_LEN.load(Ordering::Acquire);
    for slot in &PUBLISHED[..n] {
        let i = slot.load(Ordering::Relaxed) as usize;
        if i == cv || is_large(i) {
            continue;
        }
        let Some(shm) = published_header(i) else { continue };
        if let Some(blk) = find_free_block_in_volume(shm, size)? {
            CURRENT_VOLUME.store(i, Ordering::Relaxed);
            return Ok(Some(blk));
        }
    }
    Ok(None)
}

fn find_free_block(size: usize) -> Result<*mut BlockHeader, MorlocError> {
    if let Some(blk) = find_in_published(size)? {
        return Ok(blk);
    }
    let mut new_size = None;
    let found = grow(
        size,
        || find_in_published(size),
        |name, idx| {
            let new_size = *new_size.get_or_insert_with(|| {
                let (largest, total) = {
                    let n = PUBLISHED_LEN.load(Ordering::Acquire);
                    let sizes = PUBLISHED[..n]
                        .iter()
                        .map(|i| i.load(Ordering::Relaxed) as usize)
                        .filter(|&i| !is_large(i))
                        .map(|i| MORLOC_VOL_TABLE[i].data_size.load(Ordering::Relaxed));
                    sizes.fold((0usize, 0usize), |(m, t), z| (m.max(z), t.saturating_add(z)))
                };
                let largest = if largest == 0 { 0xffff } else { largest };
                // SHM-17, SHM-18: pages free large volumes keep are given back
                // before tmpfs is asked for a new volume.
                remove_free_large();
                new_volume_size(size, largest, total)
            });
            let minimal = size.saturating_add(std::mem::size_of::<BlockHeader>());
            match create_and_register(name, idx, new_size, VOLUME_GENERAL) {
                Err(_) if new_size > minimal => {
                    OUT_OF_SPACE.with(|f| f.set(false));
                    create_and_register(name, idx, minimal, VOLUME_GENERAL)
                }
                r => r,
            }
        },
        |idx, shm| {
            let blk = find_free_block_in_volume(shm, size)?;
            if blk.is_some() {
                CURRENT_VOLUME.store(idx, Ordering::Relaxed);
            }
            Ok(blk)
        },
    )?;
    if found.is_none() && new_size.is_none() {
        // SHM-17, SHM-18
        remove_free_large();
    }
    found.ok_or_else(|| {
        OUT_OF_SPACE.with(|f| f.set(true));
        MorlocError::Shm(format!(
            "Could not find suitable block for {} bytes: all {} volume numbers are used",
            size, MAX_VOLUME_NUMBER
        ))
    })
}

// SHM-11, SHM-12: look again under this process's growth lock, then with
// the volumes others made mapped, then under the program's growth lock;
// then make the next volume and take from it. `None` when every volume
// number is used.
pub(super) fn grow<T>(
    size: usize,
    find: impl Fn() -> Result<Option<T>, MorlocError>,
    mut make: impl FnMut(&str, usize) -> Result<Option<*mut ShmHeader>, MorlocError>,
    mut take: impl FnMut(usize, *mut ShmHeader) -> Result<Option<T>, MorlocError>,
) -> Result<Option<T>, MorlocError> {
    // SHM-11: a thread that grew meanwhile may have made room.
    let _grow = GROW.lock().unwrap_or_else(|p| p.into_inner());
    if let Some(t) = find()? {
        return Ok(Some(t));
    }
    let basename = get_common_basename();
    // No program to grow: shared memory is not initialised, or was closed.
    // A volume made now would be named for nothing and outlive the process.
    let Some(primary) = published_header(PRIMARY_VOLUME).filter(|_| !basename.is_empty()) else {
        return Err(MorlocError::Shm(format!(
            "cannot allocate {} bytes: shared memory is not initialised",
            size
        )));
    };
    // SHM-12: the volumes other processes made may have room.
    map_numbered(&basename, primary);
    if let Some(t) = find()? {
        return Ok(Some(t));
    }
    // SAFETY: SHM-10: the primary volume stays mapped.
    let header = unsafe { &*primary };
    // SHM-12: nothing under the lock is left torn by a holder's death.
    let _ns = header.grow_lock.lock()?;
    map_numbered(&basename, primary);
    if let Some(t) = find()? {
        return Ok(Some(t));
    }
    loop {
        let idx = header.next_index.load(Ordering::Acquire) as usize;
        if idx >= MAX_VOLUME_NUMBER {
            return Ok(None);
        }
        let name = volume_name(&basename, idx);
        // SHM-12: a name that exists was made by a creator that died before
        // counting it: used if initialised, skipped otherwise, never removed.
        let shm = match make(&name, idx)? {
            Some(shm) => Some(shm),
            None => open_and_register(&name, idx).ok().and_then(|r| r.ok()),
        };
        header.next_index.store(idx as u32 + 1, Ordering::Release);
        if let Some(shm) = shm {
            if let Some(t) = take(idx, shm)? {
                return Ok(Some(t));
            }
        }
    }
}

// SHM-12
pub(super) const GROWTH_STEP: usize = 64 << 20;

// SHM-12
pub(super) fn new_volume_size(request: usize, largest: usize, total: usize) -> usize {
    let step = std::cmp::min(largest.saturating_mul(2), request.max(GROWTH_STEP).max(total / 4));
    std::cmp::max(request.saturating_add(std::mem::size_of::<BlockHeader>()), step)
}

// SHM-12: map every initialised volume numbered below the primary's count.
fn map_numbered(basename: &str, primary: *mut ShmHeader) {
    // SAFETY: SHM-10: the primary volume stays mapped.
    let next = unsafe { (*primary).next_index.load(Ordering::Acquire) } as usize;
    for idx in PRIMARY_VOLUME + 1..next.min(MAX_VOLUME_NUMBER) {
        if published_header(idx).is_none() {
            let _ = open_and_register(&volume_name(basename, idx), idx);
        }
    }
}

/// Take ownership of a free block, found and sized under the volume lock
/// that `_held` proves is still held.
///
/// A block is "free" precisely when its reference count reads zero, and that
/// count lives in shared memory where every process can see it. Handing a
/// block back to a caller while it still reads zero publishes it as
/// available to every other process for as long as it takes the caller to
/// claim it, and the pools are separate processes allocating from these
/// same volumes. Two of them would be given
/// the same block, then write over each other's data, split the same block
/// in two different ways, and each free it once.
///
/// Only the lock holder moves a count up from zero, and a free never moves
/// one down from zero, so the exchange cannot fail unless the block list
/// is corrupt.
///
/// # Safety
/// `blk` must be a valid BlockHeader in the volume `_held` locks.
#[inline]
// SHM-2, SHM-13: tla:ShmClaim; on a failed split the block is free again.
pub(super) unsafe fn claim(
    held: &ShmGuard<'_>,
    shm: *mut ShmHeader,
    blk: *mut BlockHeader,
    size: usize,
) -> Result<*mut BlockHeader, MorlocError> {
    reserve(held, blk)?;
    if let Err(e) = split_block(held, shm, blk, size) {
        (*blk).reference_count.store(0, Ordering::Release);
        return Err(e);
    }
    Ok(publish_claim(held, blk))
}

// SHM-2, SHM-13: tla:ShmClaim; a block in use is left as it is.
unsafe fn reserve(_held: &ShmGuard<'_>, blk: *mut BlockHeader) -> Result<(), MorlocError> {
    (*blk)
        .try_reserve()
        .map_err(|n| MorlocError::Shm(format!("the allocator chose a block already in use (count {n})")))
}

// SHM-13: tla:ShmClaim; never 0, which no packet may record.
unsafe fn publish_claim(_held: &ShmGuard<'_>, blk: *mut BlockHeader) -> *mut BlockHeader {
    (*blk).bump_generation();
    (*blk).reference_count.store(1, Ordering::Release);
    crate::shm_stats::on_claim((*blk).size());
    blk
}

/// Find a free block of at least `size` bytes, split off the remainder, and
/// claim it, all in one critical section.
fn find_free_block_in_volume(
    shm: *mut ShmHeader,
    size: usize,
) -> Result<Option<*mut BlockHeader>, MorlocError> {
    unsafe {
        let shm_end = volume_data(shm).add((*shm).volume_size);

        let Some(held) = (*shm).lock.lock_live()? else {
            return Ok(None);
        };

        let cursor = (*shm).cursor;
        let found = 'found: {
            // Try cursor position first
            if cursor != VOLNULL {
                let blk = vol2abs_raw(cursor, shm) as *mut BlockHeader;
                if (*blk).magic() == BLK_MAGIC
                    && (*blk).reference_count.load(Ordering::Acquire) == 0
                    && (*blk).size() >= size
                {
                    break 'found Some(blk);
                }
            }

            // Scan from cursor forward
            let start_blk = if cursor != VOLNULL {
                vol2abs_raw(cursor, shm) as *mut BlockHeader
            } else {
                vol2abs_raw(0, shm) as *mut BlockHeader
            };
            if let Some(blk) = scan_volume(start_blk, size, shm_end as *const u8) {
                break 'found Some(blk);
            }

            // Wrap around: scan from beginning to cursor
            if cursor > 0 {
                let first_blk = vol2abs_raw(0, shm) as *mut BlockHeader;
                let cursor_end = vol2abs_raw(cursor, shm);
                if let Some(blk) = scan_volume(first_blk, size, cursor_end as *const u8) {
                    break 'found Some(blk);
                }
            }
            None
        };

        let claimed = match found {
            Some(blk) => match claim(&held, shm, blk, size) {
                Ok(b) => Some(b),
                Err(e) if (*blk).reference_count.load(Ordering::Acquire) == 0 => {
                    held.release();
                    return Err(e);
                }
                Err(e) => return Err(e),
            },
            None => None,
        };
        held.release();
        Ok(claimed)
    }
}

/// Scan a volume region for a free block of at least `size` bytes, merging adjacent free blocks.
///
/// # Safety
/// `blk` must point to a valid BlockHeader within an mmap'd SHM volume.
/// `end` must point to the byte past the end of the volume's data region.
pub(super) unsafe fn scan_volume(
    mut blk: *mut BlockHeader,
    size: usize,
    end: *const u8,
) -> Option<*mut BlockHeader> {
    let hdr_size = std::mem::size_of::<BlockHeader>();
    while (blk as *const u8).add(hdr_size + size) <= end {
        if blk.is_null() || (*blk).magic() != BLK_MAGIC {
            return None;
        }

        // Merge adjacent free blocks
        while (*blk).reference_count.load(Ordering::Acquire) == 0 {
            let next = block_after(blk);
            // The whole header must lie inside the region: starting inside it
            // is not enough, since the next thing done is a 16-byte read.
            if (next as *const u8) >= end
                || (end as usize) - (next as usize) < hdr_size
                || (*next).magic() != BLK_MAGIC
                || (*next).reference_count.load(Ordering::Acquire) != 0
            {
                break;
            }
            // SHM-6: the absorbed header becomes interior bytes of the
            // survivor, zero like the rest of a free block. A zero magic also
            // stops a stale pointer to the absorbed block reading as a block.
            let next_size = (*next).size();
            // SHM-13: a header made here later starts past both generations.
            let g = (*blk).generation().max((*next).generation());
            (*blk).set_generation(g);
            (*next).zero();
            (*blk).set_size((*blk).size() + hdr_size + next_size);
        }

        if (*blk).reference_count.load(Ordering::Acquire) == 0 && (*blk).size() >= size {
            return Some(blk);
        }

        blk = block_after(blk);
    }
    None
}

/// Cut `blk` down to `size` bytes, leaving the remainder as a free block
/// when it is large enough to carry a header.
///
/// # Safety
/// `blk` must be a BlockHeader in `shm` reserved for a claim (SHM-13), in
/// the volume `_held` locks.
unsafe fn split_block(
    _held: &ShmGuard<'_>,
    shm: *mut ShmHeader,
    blk: *mut BlockHeader,
    size: usize,
) -> Result<(), MorlocError> {
    if (*blk).size() == size {
        return Ok(());
    }
    // A block smaller than the request would underflow the remainder and
    // send the split below to write a header outside the mapping. The
    // search is supposed to return only blocks large enough; refuse rather
    // than trust it.
    if (*blk).size() < size {
        return Err(MorlocError::Shm(
            "Block smaller than the request reached the split".into(),
        ));
    }
    let remaining = (*blk).size() - size;
    (*blk).set_size(size);

    let hdr_size = std::mem::size_of::<BlockHeader>();
    let new_free = data_of(blk).add(size) as *mut BlockHeader;

    if remaining > hdr_size {
        (*new_free).reference_count.store(0, Ordering::Relaxed);
        (*new_free).set_size(remaining - hdr_size);
        // SHM-13
        (*new_free).set_generation((*blk).generation());
        (*new_free).set_magic(BLK_MAGIC);

        // Update cursor
        (*shm).cursor = (new_free as *const u8).offset_from(volume_data(shm)) as VolPtr;
    } else {
        // SHM-6: too small to head, so it becomes interior bytes of the
        // block, zeroed as the merge zeroes an absorbed header.
        std::ptr::write_bytes(new_free as *mut u8, 0, remaining);
        (*blk).set_size((*blk).size() + remaining);
        (*shm).cursor = VOLNULL;
    }
    Ok(())
}
