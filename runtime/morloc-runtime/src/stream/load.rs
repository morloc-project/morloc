use super::*;

/// Copy a sub-packet payload -- its `Array` header, records and every
/// sub-allocation -- into one fresh SHM block and relocate it there. The
/// whole payload moves as one piece, so no relptr can be left pointing
/// into the source and no assumption about where sub-allocations sit is
/// needed; the rebase is bounded by the new block, so a relptr that
/// leaves the payload is an error. For a flat element type the rebase
/// touches only the header's data pointer.
pub(super) fn payload_into_shm(
    bytes: &[u8],
    elem_schema: &Schema,
    vol_idx_hint: u16,
    origin: crate::origin::Origin,
) -> Result<AbsPtr, MorlocError> {
    voidstar::read_binary_with_hint(bytes, &array_schema(elem_schema), vol_idx_hint, origin)
}

/// Allocate and return a SHM `Array` of size 0, the EOF return value
/// of `next_subpacket`.
pub(super) fn empty_shm_array() -> Result<AbsPtr, MorlocError> {
    let arr_ptr = shm::shcalloc(1, std::mem::size_of::<shm_types_crate::Array>())?;
    let arr = unsafe { &mut *(arr_ptr as *mut shm_types_crate::Array) };
    arr.size = 0;
    arr.data = shm::RELNULL;
    Ok(arr_ptr)
}

/// Materialise an entire STREAM_PACKET file into a single self-contained
/// SHM `Array<a>` voidstar (the `[a]` list value).
///
/// `@load` on a stream file needs the whole list in one value, but a
/// constant-memory gather writes the list across MANY sub-packets. This
/// opens the file as an IStream, drains every sub-packet, and deep-copies
/// every element into one fresh element buffer. Because each element is
/// deep-copied (its variable-length sub-allocations are re-allocated in
/// fresh SHM blocks), the returned value is self-contained: the
/// per-sub-packet chunk buffers are freed before returning and nothing in
/// the result points back into them.
#[cfg(test)]
pub fn shared_load_stream_file_as_array(path: &str, requested: Option<&Arc<SchemaRoot>>) -> Result<AbsPtr, MorlocError> {
    let named = |r: &Arc<SchemaRoot>| -> Result<String, MorlocError> { Ok(r.text().to_string()) };
    match requested {
        Some(r) => shared_load_stream_file_as(path, Some((r.tree(), &|| named(r)))),
        None => shared_load_stream_file_as(path, None),
    }
}

/// As `shared_load_stream_file_as_array`, for a requested type given as a
/// tree and a function naming it, called only to report a mismatch.
pub fn shared_load_stream_file_as(path: &str, requested: Option<Requested<'_>>) -> Result<AbsPtr, MorlocError> {
    let handle = open_istream(path)?;
    let result = check_stream_schema(handle, path, requested).and_then(|()| collect_istream_into_array(handle));
    // The stream is fully consumed here; release the slot and munmap the
    // backing file regardless of success so the handle never leaks.
    let _ = shared_discard_handle(handle);
    result
}

/// Copy one sub-packet's `sz` records and the `tail` bytes of
/// sub-allocations after them to `dst_rec` and `dst_tail`, then shift the
/// records' relptrs by however far the tail moved. Every relptr in the
/// records addresses that tail and nothing else, so one delta covers them.
///
/// # Safety
/// Both destinations must have room, and `records` must be followed by
/// its `tail` bytes within one block.
pub(super) unsafe fn place_subpacket(
    records: AbsPtr,
    sz: usize,
    tail: usize,
    dst_rec: *mut u8,
    dst_tail: *mut u8,
    elem_schema: &Schema,
) -> Result<(), MorlocError> {
    let elem_width = elem_schema.width;
    let src_tail = (records as *const u8).add(sz * elem_width);
    std::ptr::copy_nonoverlapping(records as *const u8, dst_rec, sz * elem_width);
    // With no tail there is nothing to shift into, and the tail's address,
    // one past the block, may lie past the end of its volume.
    if tail == 0 {
        return Ok(());
    }
    std::ptr::copy_nonoverlapping(src_tail, dst_tail, tail);
    let delta = match (shm::abs2rel(src_tail as AbsPtr), shm::abs2rel(dst_tail as AbsPtr)) {
        (Ok(a), Ok(b)) => (b as i64).wrapping_sub(a as i64) as RelPtr,
        _ => return Err(MorlocError::Shm("@load: sub-packet is outside every volume".into())),
    };
    let window = voidstar::RelWindow::of_block(dst_tail, tail)?;
    voidstar::adjust_records_within(dst_rec as AbsPtr, sz, elem_schema, delta, window)
}

/// What went wrong with the sized route.
pub(super) enum CollectSized {
    /// The index did not describe this file. The caller may read it the
    /// slow way instead; nothing has been allocated or consumed that it
    /// needs to know about beyond the cursor.
    Mismatch,
    /// A real failure, to be reported as is.
    Failed(MorlocError),
}

impl From<MorlocError> for CollectSized {
    fn from(e: MorlocError) -> Self {
        CollectSized::Failed(e)
    }
}

/// Put an IStream back at its first sub-packet.
pub(super) fn reset_istream_cursor(handle: i64) -> Result<(), MorlocError> {
    with_process_local_slot(handle, |local, slot| {
        ahead_join(&mut local.cache);
        let _guard = SlotGuard::lock(slot)?;
        if !slot_generation_is(slot, local.cached_generation) {
            return Err(MorlocError::Other(format!(
                "stream handle {:#x}: the stream was closed", handle,
            )));
        }
        slot.cursor.set(slot.body_start.get());
        ahead_release(&mut local.cache, |_| true);
        spare_release(&mut local.cache);
        local.cache.last_claim_end = 0;
        Ok(())
    })
}

pub(super) struct ReadSubpacket {
    pub(super) block: AbsPtr,
    pub(super) records: AbsPtr,
    pub(super) elems: usize,
    pub(super) tail: usize,
}

pub(super) fn read_next_batch(handle: i64, elem_width: usize) -> Result<Option<ReadSubpacket>, MorlocError> {
    loop {
        let Some(block) = shared_next_frame(handle)? else { return Ok(None) };
        let arr = unsafe { &*(block as *const shm_types_crate::Array) };
        let elems = arr.size;
        if elems == 0 {
            let _ = shm::shfree(block);
            continue;
        }
        let records = match shm::rel2abs(arr.data) {
            Ok(p) => p,
            Err(e) => {
                let _ = shm::shfree(block);
                return Err(e);
            }
        };
        // The tail is whatever the block holds past its records, the
        // allocator's rounding included. Reading that size is not optional:
        // the records' relptrs are shifted to wherever the tail lands, so a
        // tail that is not copied leaves them addressing uninitialized bytes.
        let used = (records as usize) - (block as usize) + elems * elem_width;
        let block_size = unsafe { shm::shm_block_size(block) }.unwrap_or(0);
        if block_size < used {
            let _ = shm::shfree(block);
            return Err(MorlocError::Shm(format!(
                "@load: sub-packet block of {} bytes is smaller than the {} \
                 its own header describes", block_size, used,
            )));
        }
        return Ok(Some(ReadSubpacket { block, records, elems, tail: block_size - used }));
    }
}

/// Drain a stream into one block whose size the index already gave.
///
/// Each sub-packet is copied in and released before the next is read, so
/// the payload is resident once rather than twice. Every write is checked
/// against the regions the size bought: an index that describes more than
/// the file holds is answered with `Mismatch`, never with a write past the
/// block; a sub-packet whose block is smaller than its header describes is
/// answered with `Failed`.
pub(super) fn collect_sized(
    handle: i64,
    elem_schema: &Schema,
    elems: usize,
    payload: usize,
) -> Result<AbsPtr, CollectSized> {
    let hdr_size = std::mem::size_of::<shm_types_crate::Array>();
    let elem_width = elem_schema.width;
    let records_size = elems.checked_mul(elem_width)
        .ok_or(CollectSized::Mismatch)?;
    // A sub-packet's payload is its own header, its records and their
    // sub-allocations. The result drops the per-sub-packet headers, so the
    // sum is an upper bound on what it needs, never a short one.
    if payload < records_size {
        return Err(CollectSized::Mismatch);
    }
    let tail_cap = payload - records_size;
    if elems == 0 {
        return Ok(empty_shm_array()?);
    }
    let out = shm::shmalloc(hdr_size + records_size + tail_cap)?;
    let out_records = unsafe { (out as *mut u8).add(hdr_size) };
    let out_tails = unsafe { out_records.add(records_size) };

    let mut rec_at = 0usize;
    let mut tail_at = 0usize;
    let finish = |out: AbsPtr, e: CollectSized| -> CollectSized {
        let _ = shm::shfree(out);
        e
    };
    loop {
        let sp = match read_next_batch(handle, elem_width) {
            Ok(Some(sp)) => sp,
            Ok(None) => break,
            Err(e) => return Err(finish(out, e.into())),
        };
        // The index promised room for this; if it did not, stop before
        // writing rather than grow into whatever follows.
        if rec_at + sp.elems > elems || tail_at + sp.tail > tail_cap {
            let _ = shm::shfree(sp.block);
            return Err(finish(out, CollectSized::Mismatch));
        }
        // SAFETY: the bound above proves both destinations have room, and
        // each source range lies inside the sub-packet's own block.
        let moved = unsafe {
            place_subpacket(
                sp.records, sp.elems, sp.tail,
                out_records.add(rec_at * elem_width), out_tails.add(tail_at),
                elem_schema,
            )
        };
        let _ = shm::shfree(sp.block);
        if let Err(e) = moved {
            return Err(finish(out, e.into()));
        }
        rec_at += sp.elems;
        tail_at += sp.tail;
    }
    if rec_at != elems {
        return Err(finish(out, CollectSized::Mismatch));
    }
    let records_rel = match shm::abs2rel(out_records as AbsPtr) {
        Ok(r) => r,
        Err(e) => return Err(finish(out, e.into())),
    };
    let a = unsafe { &mut *(out as *mut shm_types_crate::Array) };
    a.size = elems;
    a.data = records_rel;
    Ok(out)
}

/// How much a stream's sub-packets hold, read from the index alone.
///
/// Returns `(element count, payload bytes)`, where the payload of a
/// sub-packet is its `Array` header plus its records plus their
/// sub-allocations -- the number its own header carries, or, when it is
/// compressed, the sum its frame index carries. Neither touches a payload
/// byte, so this costs a header read per sub-packet.
///
/// This is a HINT, and None without an index: an IStream keeps one only from
/// a final footer (SLOT-29). A file can be appended to between this and the
/// read that follows, so a caller sizes from it and then bound-checks what it
/// actually writes.
pub(super) fn stream_payload_hint(handle: i64) -> Option<(u64, u64)> {
    with_process_local_slot(handle, |local, _| {
        if local.subpacket_entries_local.is_empty() {
            return Err(MorlocError::Other("no index".into()));
        }
        let mut elems = 0u64;
        let mut payload = 0u64;
        for e in &local.subpacket_entries_local {
            elems += e.elem_count;
            payload += subpacket_uncompressed_size(local, e.offset)?;
        }
        Ok((elems, payload))
    }).ok()
}

/// A requested type: its tree and a function naming it.
pub type Requested<'a> = (&'a Schema, &'a dyn Fn() -> Result<String, MorlocError>);

pub(super) fn check_stream_schema(handle: i64, path: &str, requested: Option<Requested<'_>>) -> Result<(), MorlocError> {
    let Some((tree, named)) = requested else { return Ok(()) };
    let stored = local_root(handle)?;
    // FMT-9, FMT-12, STRM-1
    match reads_as(stored.tree(), tree) {
        Ok(landing) => super::local::land_handle(handle, &stored, tree, landing),
        Err(m) => Err(MorlocError::UserThrow(format!(
            "@load: schema mismatch reading '{path}': file has schema `{}`, requested `{}`: {m}",
            stored.text(),
            named()?,
        ))),
    }
}

pub(super) fn local_root(handle: i64) -> Result<Arc<SchemaRoot>, MorlocError> {
    with_process_local_slot(handle, |local, _| Ok(local.root.clone()))
}

/// Drain every sub-packet of an open IStream `handle` into one combined
/// SHM `Array<a>`. Split out from `shared_load_stream_file_as_array` so
/// the handle cleanup runs on every exit path.
pub(super) fn collect_istream_into_array(handle: i64) -> Result<AbsPtr, MorlocError> {
    // The slot caches the file's full list schema `[a]`; its element
    // schema drives the per-element deep copy of each sub-packet chunk.
    // Using the file's own schema (not the caller's) is what keeps the
    // element width and layout consistent with the bytes the sub-packet
    // materialiser wrote.
    let elem_schema = with_process_local_slot(handle, |local, _| Ok(local.elem_schema.clone()))?;
    let elem_width = elem_schema.width;

    // Drain every sub-packet, holding each chunk alive until its bytes have
    // been copied into the combined value.
    //
    // A sub-packet is one self-contained block laid out `[Array][records]
    // [sub-allocations]`, with every relptr in the records pointing into its
    // own sub-allocation region. So combining K of them is two memcpys and
    // one bounded relptr shift per sub-packet, into a single destination
    // block laid out the same way. It replaces an element-by-element deep
    // copy that
    // allocated a fresh block for every variable-length field -- blocks the
    // caller's single `shfree` could never reach.
    let hdr_size = std::mem::size_of::<shm_types_crate::Array>();

    // Preferred route: the index says how many elements there are and how
    // many bytes their sub-packets hold, so the result can be sized before
    // anything is read. Each sub-packet is then copied in and released
    // immediately, and the stream's whole payload is never resident twice.
    if let Some((elems, payload)) = stream_payload_hint(handle) {
        match collect_sized(handle, &elem_schema, elems as usize, payload as usize) {
            Ok(p) => return Ok(p),
            // The index described a stream this file does not contain --
            // it was written by a process that did not finish, or the file
            // grew after it was read. Fall through and measure by reading.
            Err(CollectSized::Mismatch) => {
                reset_istream_cursor(handle)?;
            }
            Err(CollectSized::Failed(e)) => return Err(e),
        }
    }

    let mut chunks: Vec<ReadSubpacket> = Vec::new();
    let mut total: usize = 0;
    let mut tail_total: usize = 0;

    let free_chunks = |chunks: &Vec<ReadSubpacket>| {
        for c in chunks {
            let _ = shm::shfree(c.block);
        }
    };

    loop {
        match read_next_batch(handle, elem_width) {
            Ok(Some(sp)) => {
                total += sp.elems;
                tail_total += sp.tail;
                chunks.push(sp);
            }
            Ok(None) => break,
            Err(e) => {
                free_chunks(&chunks);
                return Err(e);
            }
        }
    }

    if total == 0 {
        free_chunks(&chunks);
        return empty_shm_array();
    }

    let records_size = total * elem_width;
    let out = match shm::shmalloc(hdr_size + records_size + tail_total) {
        Ok(p) => p,
        Err(e) => {
            free_chunks(&chunks);
            return Err(e);
        }
    };
    let out_records = unsafe { (out as *mut u8).add(hdr_size) };
    let out_tails = unsafe { out_records.add(records_size) };

    let mut rec_at = 0usize;   // elements already placed
    let mut tail_at = 0usize;  // sub-allocation bytes already placed
    for c in &chunks {
        // SAFETY: the destination was sized as the sum of these two regions
        // over every sub-packet, and each source range lies inside its own
        // block.
        let moved = unsafe {
            place_subpacket(
                c.records, c.elems, c.tail,
                out_records.add(rec_at * elem_width), out_tails.add(tail_at),
                &elem_schema,
            )
        };
        if let Err(e) = moved {
            let _ = shm::shfree(out);
            free_chunks(&chunks);
            return Err(e);
        }
        rec_at += c.elems;
        tail_at += c.tail;
    }

    free_chunks(&chunks);

    let records_rel = match shm::abs2rel(out_records as AbsPtr) {
        Ok(r) => r,
        Err(e) => {
            let _ = shm::shfree(out);
            return Err(e);
        }
    };
    let a = unsafe { &mut *(out as *mut shm_types_crate::Array) };
    a.size = total;
    a.data = records_rel;
    Ok(out)
}
