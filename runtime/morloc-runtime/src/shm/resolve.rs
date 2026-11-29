use super::*;

/// Convert relative pointer to absolute pointer. O(1) under the
/// indexed-relptr encoding: a relptr packs `(volume_index, offset)`
/// into a 64-bit word, so we read the index, look up VOLUMES[idx],
/// and add the offset.
///
/// If the volume is not yet mapped in this process (cross-process
/// reader), `shopen_diag(idx)` lazily mmaps `<basename>-<idx>` and
/// records it.
pub fn rel2abs(ptr: RelPtr) -> Result<AbsPtr, MorlocError> {
    rel2abs_extent(ptr, 0)
}

/// `rel2abs` for a region of `extent` bytes: the whole region, not only its
/// first byte, must lie inside the volume.
pub fn rel2abs_extent(ptr: RelPtr, extent: usize) -> Result<AbsPtr, MorlocError> {
    if relptr_is_sentinel(ptr) {
        // RELNULL and any future reserved sentinel are not addressable.
        return Err(MorlocError::Shm(format!(
            "rel2abs called on sentinel relptr {}",
            ptr
        )));
    }
    let vol_idx = relptr_volume_index(ptr);
    let offset = relptr_offset(ptr);
    if vol_idx == 0 {
        return Err(MorlocError::Shm(format!(
            "rel2abs: relptr {} is in volume 0, which is never mapped: either a \
             buffer-relative offset was not rebased, or the word was read with the \
             wrong layout",
            ptr
        )));
    }

    // Fast path: the volume is mapped in this process and published to the
    // lock-free table, as the C resolver reads it. No lock is taken.
    let entry = &MORLOC_VOL_TABLE[vol_idx];
    let data_base = entry.data_base.load(Ordering::Acquire);
    if !data_base.is_null() {
        return resolve_in(vol_idx, data_base, || entry.data_size.load(Ordering::Relaxed), offset, extent);
    }

    // Not published: look the slot up under the lock (it may be mapped but
    // not yet published), then drop the lock before computing the address.
    let mut slot = VOLUMES.lock().slots[vol_idx];
    if slot.is_null() {
        // SHM-10
        if let Err(miss) = shopen_diag(vol_idx)? {
            let e = rel2abs_miss_error(ptr, vol_idx, 0, miss);
            return Err(if volume_was_made(vol_idx) { lost(e) } else { e });
        }
        slot = VOLUMES.lock().slots[vol_idx];
        if slot.is_null() {
            return Err(MorlocError::Shm(format!(
                "rel2abs: shopen_diag claimed success for volume {} but slot is null",
                vol_idx
            )));
        }
    }
    // SHM-10: a mapped slot's data region follows its header.
    resolve_in(vol_idx, volume_data(slot.ptr()), || slot.data_size(), offset, extent)
}

#[inline]
fn resolve_in(
    vol_idx: usize,
    base: *mut u8,
    data_size: impl FnOnce() -> usize,
    offset: usize,
    extent: usize,
) -> Result<AbsPtr, MorlocError> {
    if LARGE_SIZE[vol_idx].load(Ordering::Acquire) != 0 {
        return large_region(vol_idx, base, offset, extent);
    }
    let data_size = data_size();
    if !region_fits(offset, extent, data_size) {
        return Err(MorlocError::Shm(format!(
            "rel2abs offset {} exceeds volume {}'s size {}",
            offset, vol_idx, data_size
        )));
    }
    // SAFETY: SHM-10: the region check keeps the add inside the mapped data region.
    Ok(unsafe { base.add(offset) })
}

/// A region of `extent` bytes at `offset` lies inside `size` bytes. An empty
/// region still needs a valid start.
pub(super) fn region_fits(offset: usize, extent: usize, size: usize) -> bool {
    offset < size && offset.checked_add(extent).is_some_and(|end| end <= size)
}

/// Build a user-facing error for an `shopen` miss inside `rel2abs`. Each
/// `ShopenMiss` variant has a different root cause and a different fix,
/// so they get different messages instead of the legacy generic
/// "Failed to find volume". The indexed-relptr encoding makes the
/// decoded `(vol_idx, offset)` pair the actionable piece of information,
/// since `rel2abs` is now O(1) and doesn't iterate over a population
/// of mapped volumes.
fn rel2abs_miss_error(
    ptr: RelPtr,
    volume_index: usize,
    _already_mapped_bytes: usize,
    miss: ShopenMiss,
) -> MorlocError {
    let basename_now = {
        let cb = COMMON_BASENAME.lock();
        get_cstr_buf(&cb).to_string()
    };
    let offset = relptr_offset(ptr);
    match miss {
        ShopenMiss::NotInitialized => MorlocError::Shm(format!(
            "cannot resolve relptr {} (decoded as vol_idx={}, offset={}) -- SHM is \
             not initialized in this process (COMMON_BASENAME is empty). Caller \
             reached rel2abs before any shinit; if you see this after the \
             rlib-removal refactor it most likely means a foreign caller bypassed \
             the dispatch path.",
            ptr, volume_index, offset
        )),
        ShopenMiss::FileMissing {
            basename,
            volume_index: vi,
            fallback_dir,
            shm_errno,
        } => {
            let errno_msg = unsafe {
                let s = libc::strerror(shm_errno);
                if s.is_null() {
                    format!("errno={}", shm_errno)
                } else {
                    std::ffi::CStr::from_ptr(s).to_string_lossy().into_owned()
                }
            };
            let basename_note = if basename_now == basename {
                String::new()
            } else {
                format!(
                    " (current COMMON_BASENAME is now '{}'; basename may have \
                     changed after pool-crash recovery)",
                    basename_now
                )
            };
            let fallback_note = if fallback_dir.is_empty() {
                "no file-backed fallback directory was configured".to_string()
            } else {
                format!("file-backed fallback '{}' also missing", fallback_file(&fallback_dir, &volume_name(&basename, vi)))
            };
            MorlocError::Shm(format!(
                "cannot resolve relptr {} (decoded as vol_idx={}, offset={}) -- \
                 SHM volume '{}' does not exist (shm_open: {}).{} {}. \
                 Likely causes: writer never created this volume, writer crashed \
                 before sending, basename mismatch between writer and reader, or \
                 another process (or shared-memory cleanup) unlinked it.",
                ptr, vi, offset, volume_name(&basename, vi), errno_msg, basename_note, fallback_note
            ))
        }
    }
}

/// Convert absolute pointer to relative pointer.
pub fn abs2rel(ptr: AbsPtr) -> Result<RelPtr, MorlocError> {
    // SHM-10
    if let Some((idx, base, _)) = published_volume_of(ptr) {
        return Ok(encode_relptr(idx, ptr as usize - base as usize));
    }
    Err(MorlocError::Shm(format!(
        "Failed to find absptr {:?} in shared memory",
        ptr
    )))
}

/// Bytes across every allocator volume plus every attached companion.
pub fn total_shm_size() -> usize {
    let mut total = 0;
    {
        let vols = VOLUMES.lock();
        for &slot_idx in &vols.used {
            let slot = vols.slots[slot_idx as usize];
            if slot.is_null() {
                continue;
            }
            total += if is_large(slot_idx as usize) {
                // SAFETY: SHM-18: a mapped volume's header stays mapped.
                unsafe { (*slot.ptr()).committed.load(Ordering::Acquire) + page_size() }
            } else {
                slot.data_size()
            };
        }
    }
    total + crate::shm_companion::total_companion_bytes()
}

/// Format a byte count as "N.N GiB" / "N.N MiB" / "N KiB" / "N B" for
/// user-facing diagnostics. Cutoffs match the obvious thresholds.
pub(super) fn human_bytes(n: usize) -> String {
    const KIB: usize = 1024;
    const MIB: usize = 1024 * KIB;
    const GIB: usize = 1024 * MIB;
    if n >= GIB {
        format!("{:.1} GiB", n as f64 / GIB as f64)
    } else if n >= MIB {
        format!("{:.1} MiB", n as f64 / MIB as f64)
    } else if n >= KIB {
        format!("{} KiB", n / KIB)
    } else {
        format!("{} B", n)
    }
}

/// Convert a volume-local offset to an absolute pointer.
///
/// # Safety
/// `shm` must be a valid mmap'd ShmHeader. `ptr` must be within the volume's data region.
#[inline]
pub(super) unsafe fn vol2abs_raw(ptr: VolPtr, shm: *const ShmHeader) -> *mut u8 {
    volume_data(shm).add(ptr as usize)
}

#[inline]
pub(super) fn data_of(blk: *const BlockHeader) -> AbsPtr {
    (blk as *mut u8).wrapping_add(std::mem::size_of::<BlockHeader>())
}

#[inline]
pub(super) fn header_of(ptr: AbsPtr) -> *mut BlockHeader {
    ptr.wrapping_sub(std::mem::size_of::<BlockHeader>()) as *mut BlockHeader
}

#[inline]
pub(super) unsafe fn block_after(blk: *const BlockHeader) -> *mut BlockHeader {
    data_of(blk).wrapping_add((*blk).size()) as *mut BlockHeader
}

#[inline]
pub(super) fn volume_data(shm: *const ShmHeader) -> *mut u8 {
    (shm as *mut u8).wrapping_add(std::mem::size_of::<ShmHeader>())
}

#[inline]
pub(super) fn volume_header(data: *const u8) -> *mut ShmHeader {
    data.wrapping_sub(std::mem::size_of::<ShmHeader>()) as *mut ShmHeader
}
