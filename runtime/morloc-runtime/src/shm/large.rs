use super::*;

// SHM-18
pub(crate) const LARGE_BOUND: usize = 16 << 20;
// SHM-18
const LARGE_KEEP_BUDGET: usize = 256 << 20;

// SHM-18: the data size of each large volume this process maps, 0 for others.
pub(super) static LARGE_SIZE: [std::sync::atomic::AtomicUsize; MAX_VOLUME_NUMBER] =
    [const { std::sync::atomic::AtomicUsize::new(0) }; MAX_VOLUME_NUMBER];

// SHM-18: a test that needs the general path takes it.
#[cfg(test)]
pub(crate) static LARGE_OFF: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);
// SHM-18: a test of the remove path sets the budget to nothing.
#[cfg(test)]
pub(crate) static LARGE_NO_KEEP: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

pub(super) fn is_large(idx: usize) -> bool {
    idx < MAX_VOLUME_NUMBER && LARGE_SIZE[idx].load(Ordering::Acquire) != 0
}

// SHM-18: where a large volume's block data starts in its data region: one
// page from the volume's start, after a header that ends the first page.
pub(super) fn large_data_offset() -> usize {
    page_size() - std::mem::size_of::<ShmHeader>()
}

// SHM-18: whether a request may take a large volume here.
pub(super) fn large_capable() -> bool {
    #[cfg(test)]
    if LARGE_OFF.load(Ordering::Relaxed) {
        return false;
    }
    static CAPABLE: morloc_runtime_types::publish_once::PublishOnce<bool> =
        morloc_runtime_types::publish_once::PublishOnce::new();
    *CAPABLE.get_or_init(|| {
        #[cfg(target_os = "linux")]
        {
            if std::mem::size_of::<ShmHeader>() + std::mem::size_of::<BlockHeader>() > page_size() {
                return false;
            }
            // SAFETY: SHM-18: a private anonymous page, mapped and unmapped here.
            unsafe {
                let p = libc::mmap(
                    std::ptr::null_mut(),
                    page_size(),
                    libc::PROT_READ | libc::PROT_WRITE,
                    libc::MAP_SHARED | libc::MAP_ANONYMOUS,
                    -1,
                    0,
                );
                if p == libc::MAP_FAILED {
                    return false;
                }
                let ok = libc::madvise(p, page_size(), libc::MADV_POPULATE_WRITE) == 0;
                libc::munmap(p, page_size());
                ok
            }
        }
        #[cfg(not(target_os = "linux"))]
        {
            false
        }
    })
}

// SHM-18: the block of the large volume whose header is `shm`.
pub(super) fn large_block(shm: *mut ShmHeader) -> *mut BlockHeader {
    header_of(volume_data(shm).wrapping_add(large_data_offset()))
}

// SHM-13, SHM-18: in a large volume only its block's own data address heads a block.
pub(super) fn heads_only_its_block(ptr: AbsPtr) -> bool {
    match published_volume_of(ptr) {
        Some((idx, base, _)) if is_large(idx) => ptr as usize == base as usize + large_data_offset(),
        _ => true,
    }
}

// SHM-18: a region of a large volume is readable only within its block's
// committed bytes.
pub(super) fn large_region(idx: usize, base: *mut u8, offset: usize, extent: usize) -> Result<AbsPtr, MorlocError> {
    let start = large_data_offset();
    // SAFETY: SHM-10: a mapped volume's header precedes its data region.
    let committed = unsafe { (*volume_header(base)).committed.load(Ordering::Acquire) };
    if offset < start || !region_fits(offset - start, extent, committed) {
        return Err(MorlocError::Shm(format!(
            "rel2abs offset {} is outside the {} committed bytes of large volume {}",
            offset, committed, idx
        )));
    }
    // SAFETY: SHM-18: the region lies in the block's committed data.
    Ok(unsafe { base.add(offset) })
}

// SHM-6, SHM-18: give the pages of `len` bytes at `data` back; false when
// the file system refused, and they still hold their bytes.
unsafe fn remove_pages(data: *mut u8, len: usize) -> bool {
    #[cfg(target_os = "linux")]
    {
        libc::madvise(data as *mut libc::c_void, len, libc::MADV_REMOVE) == 0
    }
    #[cfg(not(target_os = "linux"))]
    {
        let _ = (data, len);
        false
    }
}

// SHM-18: the block of a large volume for `size` bytes, or `None` when the
// general path must serve the request.
pub(super) fn large_alloc(size: usize) -> Result<Option<*mut BlockHeader>, MorlocError> {
    if size < LARGE_BOUND || !large_capable() {
        return Ok(None);
    }
    for attempt in 0..2 {
        let reserved = reserve_large(size).or_else(|| grow_large(size));
        let Some((shm, blk)) = reserved else { return Ok(None) };
        // SAFETY: SHM-18: the block is reserved for this call.
        if unsafe { commit_large(shm, blk, size) } {
            // SAFETY: SHM-13: tla:ShmClaim; the reserved block is published.
            unsafe {
                (*blk).set_size(size);
                (*blk).bump_generation();
                (*blk).reference_count.store(1, Ordering::Release);
            }
            crate::shm_stats::on_claim(size);
            return Ok(Some(blk));
        }
        if attempt == 0 {
            remove_free_large();
        }
    }
    Ok(None)
}

// SHM-18: reserve a free large volume's block that can hold `size` bytes,
// one already committed for it first.
fn reserve_large(size: usize) -> Option<(*mut ShmHeader, *mut BlockHeader)> {
    let n = PUBLISHED_LEN.load(Ordering::Acquire);
    for committed_first in [true, false] {
        for slot in &PUBLISHED[..n] {
            let i = slot.load(Ordering::Relaxed) as usize;
            let cap = LARGE_SIZE[i].load(Ordering::Acquire);
            if cap == 0 || cap - large_data_offset() < size {
                continue;
            }
            let Some(shm) = published_header(i) else { continue };
            // SAFETY: SHM-10: a published volume stays mapped.
            unsafe {
                if committed_first && (*shm).committed.load(Ordering::Acquire) < size {
                    continue;
                }
                let blk = large_block(shm);
                if (*blk).try_reserve().is_ok() {
                    return Some((shm, blk));
                }
            }
        }
    }
    None
}

// SHM-11, SHM-12, SHM-18: make a large volume for `size` bytes and reserve
// its block, or `None` when tmpfs cannot hold one.
fn grow_large(size: usize) -> Option<(*mut ShmHeader, *mut BlockHeader)> {
    let data_size = size
        .checked_add(page_size())
        .and_then(|n| n.checked_add(large_data_offset()))
        .and_then(usize::checked_next_power_of_two)
        .filter(|n| n.checked_add(std::mem::size_of::<ShmHeader>()).is_some_and(|f| f <= isize::MAX as usize))?;
    let found = grow(
        size,
        || Ok(reserve_large(size)),
        |name, idx| create_and_register(name, idx, data_size, VOLUME_LARGE),
        |idx, shm| {
            if !is_large(idx) {
                return Ok(None);
            }
            let blk = large_block(shm);
            // SAFETY: SHM-13, SHM-18: the reservation of a mapped volume's block.
            let free = unsafe { (*blk).try_reserve() }.is_ok();
            if free && LARGE_SIZE[idx].load(Ordering::Acquire) - large_data_offset() >= size {
                return Ok(Some((shm, blk)));
            }
            if free {
                // SAFETY: SHM-18: a block too small for the request is freed again.
                unsafe { (*blk).reference_count.store(0, Ordering::Release) };
            }
            Ok(None)
        },
    );
    found.ok().flatten()
}

// SHM-18: commit the reserved block's first `size` bytes; on failure give
// back every page of its data and free the block.
unsafe fn commit_large(shm: *mut ShmHeader, blk: *mut BlockHeader, size: usize) -> bool {
    let data = data_of(blk);
    let cap = (*shm).volume_size - large_data_offset();
    let need = align_up(size, page_size()).min(cap);
    let have = (*shm).committed.load(Ordering::Acquire);
    if have > need && have - need >= LARGE_BOUND {
        if remove_pages(data.add(need), have - need) {
            (*shm).committed.store(need, Ordering::Release);
        }
    } else if have < need {
        #[cfg(target_os = "linux")]
        // SOLO-2
        let failed = match room_for(&volume_name(&get_common_basename(), (*shm).volume_index as usize), need - have) {
            Some(_room) => parallel_madvise_populate_write(data.add(have), need - have) != 0,
            None => true,
        };
        #[cfg(not(target_os = "linux"))]
        let failed = true;
        if failed {
            if remove_pages(data, cap) {
                (*shm).committed.store(0, Ordering::Release);
            }
            (*blk).reference_count.store(0, Ordering::Release);
            return false;
        }
        (*shm).committed.store(need, Ordering::Release);
    }
    true
}

// SHM-18: give back the pages of every free large volume.
pub(super) fn remove_free_large() {
    let n = PUBLISHED_LEN.load(Ordering::Acquire);
    for slot in &PUBLISHED[..n] {
        let i = slot.load(Ordering::Relaxed) as usize;
        if !is_large(i) {
            continue;
        }
        let Some(shm) = published_header(i) else { continue };
        // SAFETY: SHM-10, SHM-18: a free block reserved here is emptied and freed again.
        unsafe {
            let blk = large_block(shm);
            if (*blk).try_reserve().is_ok() {
                if remove_pages(data_of(blk), (*shm).volume_size - large_data_offset()) {
                    (*shm).committed.store(0, Ordering::Release);
                }
                (*blk).reference_count.store(0, Ordering::Release);
            }
        }
    }
}

// SHM-6, SHM-18: empty a released large block, keeping it committed while
// the committed bytes of free large volumes stay within the budget; false
// when `ptr` is not a large block.
pub(super) unsafe fn release_large(ptr: AbsPtr, scrub: u8, size: usize) -> bool {
    if size < LARGE_BOUND {
        return false;
    }
    let Some((idx, base, _)) = published_volume_of(ptr) else { return false };
    if !is_large(idx) || ptr as usize != base as usize + large_data_offset() {
        return false;
    }
    let shm = volume_header(base);
    let mine = (*shm).committed.load(Ordering::Acquire);
    let kept: usize = {
        let n = PUBLISHED_LEN.load(Ordering::Acquire);
        PUBLISHED[..n]
            .iter()
            .map(|s| s.load(Ordering::Relaxed) as usize)
            .filter(|&i| i != idx && is_large(i))
            .filter_map(published_header)
            .filter(|&h| (*large_block(h)).reference_count.load(Ordering::Acquire) == 0)
            .map(|h| (*h).committed.load(Ordering::Acquire))
            .sum()
    };
    #[cfg(test)]
    let budget = if LARGE_NO_KEEP.load(Ordering::Relaxed) { 0 } else { LARGE_KEEP_BUDGET };
    #[cfg(not(test))]
    let budget = LARGE_KEEP_BUDGET;
    if scrub != 0 || kept + mine > budget && remove_pages(ptr, (*shm).volume_size - large_data_offset()) {
        if scrub != 0 {
            scrub_block(ptr, scrub, size);
        } else {
            (*shm).committed.store(0, Ordering::Release);
        }
    } else {
        scrub_block(ptr, 0, size);
    }
    true
}
