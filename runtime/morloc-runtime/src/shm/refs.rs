use super::*;

// SHM-8: the references this process holds, net of those it has handed on.
static HELD_REFERENCES: std::sync::atomic::AtomicI64 = std::sync::atomic::AtomicI64::new(0);

pub fn held_references() -> i64 {
    HELD_REFERENCES.load(Ordering::Relaxed)
}

// SHM-8: a reference leaves this process (a donation, a registry slot).
pub(crate) fn hand_on_reference() {
    HELD_REFERENCES.fetch_sub(1, Ordering::Relaxed);
}

// SHM-8: a reference arrives in this process (a reply, a block out of a slot).
pub(crate) fn take_on_reference() {
    HELD_REFERENCES.fetch_add(1, Ordering::Relaxed);
}

pub(crate) fn hand_on_references(n: usize) {
    HELD_REFERENCES.fetch_sub(n as i64, Ordering::Relaxed);
}

// FORK-15: a reference taken by the fork handler, which holds the volume
// table; `ptr` names a block some view holds a reference on.
pub(crate) unsafe fn incref_held(vols: &VolumeTable, ptr: AbsPtr) -> bool {
    if !ptr_in_volumes(vols, ptr) || !heads_only_its_block(ptr) {
        return false;
    }
    let blk = &*header_of(ptr);
    if blk.magic() != BLK_MAGIC || blk.try_take().is_err() {
        return false;
    }
    take_on_reference();
    true
}

// SHM-8: release a block no process counts. No eval arena tracks it, so
// none is consulted.
pub(crate) fn free_uncounted(abs: AbsPtr) {
    if ptr_is_in_any_volume(abs) {
        take_on_reference();
        if shfree_unlocked(abs).is_err() {
            hand_on_reference();
        }
    }
}

// FORK-1: a child holds none of its parent's references.
pub(crate) fn forget_held_references() {
    HELD_REFERENCES.store(0, Ordering::Relaxed);
}

/// Increment reference count on a shared memory block.
///
/// # Safety
///
/// `ptr` must be null or a block returned by the SHM allocator.
pub unsafe fn shincref(ptr: AbsPtr) -> Result<(), MorlocError> {
    if ptr.is_null() {
        return Err(MorlocError::Shm("Cannot incref NULL pointer".into()));
    }
    // A pointer into a volume that has since been unmapped (pool-crash
    // recovery calls `shclose`) must not be dereferenced. `shfree` takes
    // the same guard.
    if !ptr_is_in_any_volume(ptr) {
        return Err(MorlocError::Shm(
            "Cannot incref a pointer outside every mapped volume".into(),
        ));
    }
    if !heads_only_its_block(ptr) {
        return Err(MorlocError::Shm("Corrupted memory - not a block in its large volume".into()));
    }
    // SAFETY: ptr was returned by shmalloc, which places a BlockHeader immediately before
    // the returned data pointer. Magic check below validates the header.
    let blk = unsafe { &*header_of(ptr) };
    if blk.magic() != BLK_MAGIC {
        return Err(MorlocError::Shm("Corrupted memory - invalid magic".into()));
    }
    // Refuse the same two states `shfree` refuses. Zero means the block is
    // free and its bytes are gone; the teardown sentinel means another
    // party owns the transition to zero and is scrubbing right now. A
    // reference taken in either state describes nothing, and taking one on
    // the sentinel is destructive: incrementing it wraps to zero, which is
    // the value the allocator reads as free, so the block is handed to a
    // new owner while the previous one is still zeroing it.
    match blk.try_take() {
        Ok(()) => {
            take_on_reference();
            Ok(())
        }
        Err(0) => Err(MorlocError::Shm("Cannot incref a free block".into())),
        Err(TEARING_DOWN) => Err(MorlocError::Shm(
            "Cannot incref a block that is being released or claimed".into(),
        )),
        Err(_) => Err(MorlocError::Shm("Cannot incref a block whose reference count is full".into())),
    }
}

/// Current reference count of a shared memory block, or `None` when no
/// block heads `ptr` (`header_at`). A count of 0 means the block is free
/// and its bytes have been scrubbed.
///
/// # Safety
///
/// `ptr` must be null or point into a mapped volume's data.
pub unsafe fn reference_count(ptr: AbsPtr) -> Option<u32> {
    header_at(ptr).map(|blk| blk.reference_count.load(Ordering::Acquire))
}

/// SHM-13: the header of the block `ptr` heads, if one does.
///
/// # Safety
/// `ptr` must be null or point into a mapped volume's data.
unsafe fn header_at<'a>(ptr: AbsPtr) -> Option<&'a BlockHeader> {
    if ptr.is_null() {
        return None;
    }
    let header_ptr = header_of(ptr);
    if (header_ptr as usize) % std::mem::align_of::<BlockHeader>() != 0 {
        return None;
    }
    match published_volume_of(header_ptr as AbsPtr) {
        None => return None,
        Some((idx, base, _)) if is_large(idx) && ptr as usize != base as usize + large_data_offset() => return None,
        Some(_) => {}
    }
    let blk = &*header_ptr;
    (blk.magic() == BLK_MAGIC).then_some(blk)
}

/// Return the allocation size of an SHM block, in O(1), reading the
/// `BlockHeader` placed immediately before `ptr` by `shmalloc`.
///
/// Returns `None` when `ptr` is null, not within any mapped SHM volume,
/// or carries a corrupted/missing block magic -- conditions under which
/// the header bytes cannot be trusted (the pointer may be heap/stack,
/// an interior sub-pointer that doesn't sit at the start of an
/// allocation, or memory from a torn-down volume). Callers can use a
/// `None` return to fall back to a full walk.
///
/// The returned size is the rounded-up allocation size (aligned to
/// `BLOCK_ALIGN`), not the original `shmalloc(size)` request -- callers
/// that need the exact serialized voidstar size still have to walk the
/// structure. The block size is suitable for use as an upper bound in
/// inline-vs-RPTR and streaming-threshold decisions, where the encoder
/// later computed `pledgedSrcSize` from the same `calc_voidstar_size_inner`
/// that this block was sized from.
pub unsafe fn shm_block_size(ptr: AbsPtr) -> Option<usize> {
    header_at(ptr).map(|h| h.size())
}

/// SHM-13: the generation of the block `ptr` heads, or `None` when no block
/// heads it.
///
/// # Safety
/// `ptr` must be null or point into a mapped volume's data.
pub unsafe fn block_generation(ptr: AbsPtr) -> Option<u16> {
    header_at(ptr).map(|h| h.generation())
}

/// SHM-13: what heads `ptr`, read from one header.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BlockState {
    NoBlock,
    Unheld,
    Held(u16),
}

/// SHM-13: whether a block heads `ptr`, and if a holder holds it, its
/// generation.
///
/// # Safety
/// `ptr` must be null or point into a mapped volume's data.
pub unsafe fn block_state(ptr: AbsPtr) -> BlockState {
    let Some(blk) = header_at(ptr) else {
        return BlockState::NoBlock;
    };
    // SHM-13: count before generation.
    let n = blk.reference_count.load(Ordering::Acquire);
    let g = blk.generation();
    if n == 0 || n == TEARING_DOWN {
        BlockState::Unheld
    } else {
        BlockState::Held(g)
    }
}
