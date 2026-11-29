use super::*;

/// `@next handle` on an IStream slot. Reads the next sub-packet's
/// header at the slot's current cursor (via this pool's mmap),
/// materialises it, advances the cursor, and returns an SHM
/// `Array<a>` AbsPtr.
///
/// The cursor advance is under the slot lock, so concurrent
/// readers from multiple pools each pull a distinct sub-packet
/// (the multi-reader IStream work-queue pattern). On EOF (cursor
/// at or past the file's footer / end-of-data) returns an empty
/// `Array<a>`.
pub fn next_subpacket(handle: i64) -> Result<AbsPtr, MorlocError> {
    if channel_slot(handle)?.is_some() {
        return match channel_pop(handle)? {
            Some(p) => Ok(p),
            None => empty_shm_array(),
        };
    }
    if let Some(stdio_kind) = shared_handle_stdio_kind(handle)? {
        verify_stdio_opener_pid(handle)?;
        return stdio_next_via_rpc(handle, stdio_kind);
    }
    match next_file_subpacket(handle)? {
        Some(p) => Ok(p),
        None => empty_shm_array(),
    }
}

/// Read the next sub-packet of a file-backed IStream as one frame, telling
/// the end of the stream (`None`) apart from an empty frame. `@next`
/// cannot: it answers both with an empty list.
///
/// Standard input carries no footer to tell them apart by, so there an
/// empty sub-packet still ends the stream, as with `@next`.
pub fn shared_next_frame(handle: i64) -> Result<Option<AbsPtr>, MorlocError> {
    if channel_slot(handle)?.is_some() {
        return channel_pop(handle);
    }
    if let Some(stdio_kind) = shared_handle_stdio_kind(handle)? {
        verify_stdio_opener_pid(handle)?;
        let p = stdio_next_via_rpc(handle, stdio_kind)?;
        if unsafe { (*(p as *const shm_types_crate::Array)).size } == 0 {
            let _ = crate::shm::shfree(p);
            return Ok(None);
        }
        return Ok(Some(p));
    }
    next_file_subpacket(handle)
}

// SLOT-25
pub fn shared_next_with(
    handle: i64,
    decode: &mut dyn FnMut(*const u8, voidstar::MorlocSpace),
) -> Result<(), MorlocError> {
    let block = if channel_slot(handle)?.is_some() {
        Some(match channel_pop(handle)? {
            Some(p) => p,
            None => empty_shm_array()?,
        })
    } else if let Some(stdio_kind) = shared_handle_stdio_kind(handle)? {
        verify_stdio_opener_pid(handle)?;
        Some(stdio_next_via_rpc(handle, stdio_kind)?)
    } else {
        None
    };
    if let Some(p) = block {
        decode(p as *const u8, voidstar::MorlocSpace::SHM);
        return shm::shfree(p).map(|_| ());
    }
    with_process_local_slot(handle, |local, slot| {
        let Some((claim_cursor, on_disk_size, end)) = claim_next_subpacket(handle, local, slot)? else {
            let empty = shm_types_crate::Array { size: 0, data: shm::RELNULL };
            let base = &empty as *const shm_types_crate::Array as *const u8;
            decode(base, voidstar::MorlocSpace { base, len: std::mem::size_of::<shm_types_crate::Array>() });
            return Ok(());
        };
        let src = claimed_subpacket(local, claim_cursor, on_disk_size, end)?;
        match &src {
            &SubpacketSrc::File { payload_base, payload_len, vol_idx_hint, .. } => {
                // SLOT-25: checked as the copy into shared memory checks it.
                let bytes = unsafe { std::slice::from_raw_parts(payload_base as *const u8, payload_len as usize) };
                voidstar::check_in_place(bytes, &array_schema(&local.elem_schema), vol_idx_hint, local.origin)?;
                decode(
                    payload_base as *const u8,
                    voidstar::MorlocSpace { base: payload_base as *const u8, len: payload_len as usize },
                );
            }
            SubpacketSrc::Shm { arr_base, .. } => decode(*arr_base as *const u8, voidstar::MorlocSpace::SHM),
        }
        match src {
            // SLOT-25: the decoder has returned and kept nothing of the block.
            SubpacketSrc::Shm { .. } => ahead_recycle(local, src.into_block()),
            SubpacketSrc::File { .. } => drop(src),
        }
        drop_read_pages(local, claim_cursor + on_disk_size);
        Ok(())
    })
}

// SLOT-23
pub(super) fn claim_next_subpacket(
    handle: i64,
    local: &mut ProcessLocalSlot,
    slot: &RegistrySlot,
) -> Result<Option<(u64, u64, u64)>, MorlocError> {
    if slot.kind.get() != MLC_KIND_ISTREAM {
        return Err(MorlocError::Other(format!(
            "@next on non-IStream handle (kind = {})",
            handle_kind_name(slot.kind.get()),
        )));
    }
    let _guard = SlotGuard::lock(slot)?;
    if !slot_generation_is(slot, local.cached_generation) {
        return Err(MorlocError::Other(format!(
            "stream handle {:#x}: the stream was closed", handle,
        )));
    }
    let cursor = slot.cursor.get();
    let end = if slot.data_end.get() != 0 { slot.data_end.get().min(local.mmap_size) } else { local.mmap_size };
    if cursor >= end {
        return Ok(None);
    }
    let Some(header) = crate::stream_format::header_at(local.mmap_ptr, end, cursor) else {
        return Ok(None);
    };
    let header = header?;
    if !header.is_data() {
        return Ok(None);
    }
    let Some(size) = header.packet_len().filter(|&size| size <= end - cursor) else {
        return Err(MorlocError::Packet(format!(
            "stream handle {:#x}: a sub-packet runs past the end of the stream", handle,
        )));
    };
    // SLOT-23: the cursor moves under the lock, so another reader claims
    // the next sub-packet.
    slot.cursor.set(cursor + size);
    Ok(Some((cursor, size, end)))
}

pub(super) fn next_file_subpacket(handle: i64) -> Result<Option<AbsPtr>, MorlocError> {
    with_process_local_slot(handle, |local, slot| {
        let Some((claim_cursor, on_disk_size, end)) = claim_next_subpacket(handle, local, slot)? else {
            return Ok(None);
        };
        let arr = materialize_and_finalise_subpacket(local, claim_cursor, on_disk_size, end)?;
        drop_read_pages(local, claim_cursor + on_disk_size);
        Ok(Some(arr))
    })
}

/// The source of the sub-packet this slot has claimed at `off`. A
/// compressed one comes from the sub-packets decoded ahead, or is decoded
/// with the compressed sub-packets that follow it in the file, all at once
/// on the frame workers; those are kept for this slot's later claims
/// (ZIP-10). The claim is not extended: a sub-packet decoded ahead and
/// claimed by another reader is released unused.
pub(super) fn claimed_subpacket(
    local: &mut ProcessLocalSlot,
    off: u64,
    size: u64,
    end: u64,
) -> Result<SubpacketSrc, MorlocError> {
    // A slot whose claims follow one another reads the stream alone; one
    // whose claims interleave with other readers' would decode for them.
    let alone = local.cache.last_claim_end == 0 || local.cache.last_claim_end == off;
    local.cache.last_claim_end = off + size;
    if !alone {
        spare_release(&mut local.cache);
    }
    ahead_join(&mut local.cache);
    if let Some(block) = ahead_take(&mut local.cache, off) {
        // SHM-14: the cache held the block alone; its reference becomes the arena's.
        crate::eval_arena::record_if_active(block);
        if alone {
            ahead_schedule(local, off + size, end);
        }
        return Ok(SubpacketSrc::Shm { arr_base: block, acquired: false });
    }
    let (header, _, _) = read_subpacket_header(local, off)?;
    let compressed = unsafe { header.command.data }.compression == PACKET_COMPRESSION_ZSTD;
    if !alone || !compressed || local.cache.capacity_bytes == 0 || crate::compression::frame_workers() < 2 {
        return Ok(materialize_subpacket_at_offset(local, off)?.0);
    }
    let src = materialize_subpacket_at_offset(local, off)?.0;
    ahead_schedule(local, off + size, end);
    Ok(src)
}

/// Hand back to the kernel the pages of an IStream's mapping that lie wholly
/// before `read_end`. A stream is read forward and each sub-packet is copied
/// out once, so nothing reads those bytes again; left mapped they are counted
/// against this process until the stream closes. The pages are replaced by a
/// fresh mapping of the same file range, so a page dropped here could only
/// fault back in from the file. Only this process's mapping is touched: the
/// page cache, which other pools reading the stream share, is left alone.
/// `madvise(MADV_DONTNEED)` is not used: on macOS it leaves the pages resident.
pub(super) fn drop_read_pages(local: &mut ProcessLocalSlot, read_end: u64) {
    let page = crate::shm::page_size() as u64;
    let end = (read_end.min(local.mmap_size) / page) * page;
    if local.mmap_ptr.is_null() || end <= local.pages_dropped {
        return;
    }
    let Some(file) = local.map_file.as_ref() else { return };
    let start = local.pages_dropped;
    let ptr = unsafe {
        libc::mmap(
            (local.mmap_ptr as *mut u8).add(start as usize) as *mut libc::c_void,
            (end - start) as usize,
            libc::PROT_READ,
            libc::MAP_PRIVATE | libc::MAP_FIXED,
            file.as_raw_fd(),
            start as libc::off_t,
        )
    };
    if ptr != libc::MAP_FAILED {
        local.pages_dropped = end;
    }
}

/// Read the sub-packet at the given byte offset in this pool's mmap
/// and produce a fresh SHM `Array<a>` to return to the caller.
/// Decompresses if needed, walks relptrs, deep-copies.
pub(super) fn materialize_and_finalise_subpacket(
    local: &mut ProcessLocalSlot,
    subpacket_off: u64,
    on_disk_size: u64,
    end: u64,
) -> Result<AbsPtr, MorlocError> {
    let src = claimed_subpacket(local, subpacket_off, on_disk_size, end)?;
    let arr_base = src.arr_base();
    let arr = unsafe { &*(arr_base as *const shm_types_crate::Array) };
    let arr_size = arr.size as u64;

    match &src {
        &SubpacketSrc::File { payload_base, payload_len, vol_idx_hint, .. } => {
            if arr_size == 0 {
                return empty_shm_array();
            }
            // SAFETY: the payload lies inside this pool's mmap of the file.
            let bytes = unsafe {
                std::slice::from_raw_parts(payload_base as *const u8, payload_len as usize)
            };
            payload_into_shm(bytes, &local.elem_schema, vol_idx_hint, local.origin)
        }
        SubpacketSrc::Shm { .. } => Ok(src.into_block()),
    }
}
