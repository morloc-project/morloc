use super::*;

/// `@flen handle`: return the element_count from the slot. Works on
/// IFile (count comes from the final footer's StreamDiag at @open)
/// and IStream (count comes from whichever footer was present).
pub fn handle_length(handle: i64) -> Result<u64, MorlocError> {
    use std::sync::atomic::Ordering;
    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "handle_length: slot index {} out of range", slot_idx,
    )))?;
    let (state, kind, count) = versioned_read(slot, gen_claim, |s| {
        Ok((s.state.load(Ordering::Acquire), s.kind.get(), s.element_count.get()))
    })?
    .ok_or_else(|| MorlocError::Other(format!(
        "handle_length: handle {:#x} names a closed stream", handle,
    )))?;
    if state != SLOT_STATE_OPEN_SHARED {
        return Err(MorlocError::Other("handle_length: slot is not OPEN".into()));
    }
    if kind != MLC_KIND_IFILE && kind != MLC_KIND_ISTREAM {
        return Err(MorlocError::Other(format!(
            "@flen is only defined on IFile / IStream handles (got kind = {})",
            handle_kind_name(kind),
        )));
    }
    Ok(count)
}

/// Per-sub-packet layout of an IFile, for parallel planning.
///
/// Returns one `(element_offset, element_count, uncompressed_size)` triple
/// per sub-packet, in file order:
///   - `element_offset`   -- cumulative element index at which the sub-packet
///                           starts (prefix-sum of the counts).
///   - `element_count`    -- number of elements in the sub-packet.
///   - `uncompressed_size`-- uncompressed payload byte count, recovered WITHOUT
///                           decompression: the header length for uncompressed
///                           sub-packets, the sum of the FRAME_INDEX frame sizes
///                           for compressed ones.
///
/// A DATA packet is the degenerate single-chunk case: exactly one triple
/// `(0, element_count, payload_length)` (IFile only accepts uncompressed DATA
/// packets, so the header length is the uncompressed size). An empty stream
/// returns an empty vec. The only failure is a malformed/corrupt packet.
pub fn shared_stream_layout(handle: i64) -> Result<Vec<(u64, u64, u64)>, MorlocError> {
    with_process_local_slot(handle, |local, slot| {
        if slot.kind.get() != MLC_KIND_IFILE {
            return Err(MorlocError::Other(format!(
                "@streamLayout is only defined on IFile handles (got kind = {})",
                handle_kind_name(slot.kind.get()),
            )));
        }

        // DATA packet: one chunk spanning the whole file. Its single
        // synthesized index entry carries the element count; the uncompressed
        // size is the outer packet's payload length (uncompressed by the IFile
        // open guarantee). Read the outer header directly rather than via
        // read_subpacket_header, which enforces the MESG source that stream
        // sub-packets -- but not necessarily a monolithic DATA packet -- carry.
        if local.is_data_packet {
            // is_data_packet is defined as exactly one synthesized entry;
            // guard rather than index blindly so a broken invariant surfaces
            // as an error instead of a slice-index panic.
            let elem_count = local
                .subpacket_entries_local
                .first()
                .ok_or_else(|| MorlocError::Packet(
                    "@streamLayout: DATA packet has no synthesized index entry".into(),
                ))?
                .elem_count;
            let header = header_at(local.mmap_ptr, local.mmap_size, 0).ok_or_else(|| MorlocError::Packet(
                "@streamLayout: DATA packet is shorter than a packet header".into(),
            ))??;
            // IFile only opens uncompressed DATA packets (open_data_packet
            // rejects compressed monoliths), so header.length is the
            // uncompressed payload size. Assert it rather than trust the
            // distant open-time guarantee silently.
            let data = unsafe { header.command.data };
            if data.compression != PACKET_COMPRESSION_NONE {
                return Err(MorlocError::Packet(
                    "@streamLayout: DATA packet is compressed; cannot report an \
                     uncompressed size (IFile should have refused it at open)".into(),
                ));
            }
            return Ok(vec![(0u64, elem_count, header.length)]);
        }

        // Stream packet: walk the sub-packet index. element_offset is the
        // cached cumulative-count prefix sum (cum[i] is sub-packet i's start
        // index); uncompressed_size is derived per sub-packet without decompression.
        ensure_elem_cum(local)?;
        let n = local.subpacket_entries_local.len();
        let mut out = Vec::with_capacity(n);
        for i in 0..n {
            let entry_off = local.subpacket_entries_local[i].offset;
            let entry_cnt = local.subpacket_entries_local[i].elem_count;
            let element_offset = local.subpacket_elem_cum.as_ref().unwrap()[i];
            let uncompressed_size = subpacket_uncompressed_size(local, entry_off)
                .map_err(|e| match e {
                    MorlocError::Packet(m) => MorlocError::Packet(format!("@streamLayout: {m}")),
                    e => e,
                })?;
            out.push((element_offset, entry_cnt, uncompressed_size));
        }
        Ok(out)
    })
}

/// Versioned-pointer read of `kind` from a shared slot. Used by the
/// cross-pool wire codec to know which `open_dispatch` arm to call on
/// the receiving side.
pub fn handle_kind(handle: i64) -> Result<u8, MorlocError> {
    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "handle_kind: slot index {} out of range", slot_idx,
    )))?;
    versioned_read(slot, gen_claim, |s| Ok(s.kind.get()))?.ok_or_else(|| MorlocError::Other(format!(
        "handle_kind: handle {:#x} names a closed stream", handle,
    )))
}

/// Versioned-pointer read of the file path bound to an open handle.
/// Used by the cross-pool wire codec (`mlc_handle_pack_path` /
/// `mlc_handle_path_len`).
pub fn handle_path(handle: i64) -> Result<String, MorlocError> {
    use std::sync::atomic::Ordering;
    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "handle_path: slot index {} out of range", slot_idx,
    )))?;
    let (state, kind, path) = versioned_read(slot, gen_claim, |s| {
        Ok((s.state.load(Ordering::Acquire), s.kind.get(), copy_slot_bytes(s.file_path.get(), s.file_path_len.get() as usize)?))
    })?
    .ok_or_else(|| MorlocError::Other(format!(
        "handle_path: handle {:#x} names a closed stream", handle,
    )))?;
    if state != SLOT_STATE_OPEN_SHARED {
        return Err(MorlocError::Other("handle_path: slot is not OPEN".into()));
    }
    if kind == MLC_KIND_CHANNEL {
        return Err(MorlocError::Other(CHANNEL_HAS_NO_PATH.into()));
    }
    if path.is_empty() {
        return Err(MorlocError::Other("handle_path: slot has empty file_path".into()));
    }
    String::from_utf8(path)
        .map_err(|_| MorlocError::Other("handle_path: file_path is not valid UTF-8".into()))
}

/// Snapshot the slot's `schema_str` UTF-8 string. Same versioned-
/// pointer discipline as `handle_path`. Used by the stdio
/// server bridge to build the STREAM_PACKET header on first write.
pub fn shared_handle_schema_str(handle: i64) -> Result<String, MorlocError> {
    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "shared_handle_schema_str: slot index {} out of range", slot_idx,
    )))?;
    let bytes = versioned_read(slot, gen_claim, |s| copy_slot_bytes(s.schema_str.get(), s.schema_str_len.get() as usize))?
        .ok_or_else(|| MorlocError::Other(format!(
            "shared_handle_schema_str: handle {:#x} names a closed stream", handle,
        )))?;
    if bytes.is_empty() {
        return Err(MorlocError::Other("shared_handle_schema_str: slot has empty schema_str".into()));
    }
    String::from_utf8(bytes)
        .map_err(|_| MorlocError::Other("shared_handle_schema_str: schema_str is not valid UTF-8".into()))
}

/// Sentinel path for STDIN (IStream) / STDOUT (OStream). Matches the
/// `-` convention shared by cat/sort/etc.
pub const STDIO_SENTINEL_STD: &str = "-";
/// Sentinel path for STDERR (OStream).
pub const STDIO_SENTINEL_ERR: &str = "-2";

/// `@stream :: IFile [a] -> <IO> IStream a`: open a fresh IStream slot
/// at the same path as the given IFile handle. The two handles have
/// independent cursors (the new IStream walks from `body_start`).
pub fn derive_istream(ifile_handle: i64) -> Result<i64, MorlocError> {
    let kind = handle_kind(ifile_handle)?;
    if kind != MLC_KIND_IFILE {
        return Err(MorlocError::Other(format!(
            "@stream expects an IFile handle (got kind = {})",
            handle_kind_name(kind),
        )));
    }
    let path = handle_path(ifile_handle)?;
    let opened_on = handle_file_identity(ifile_handle)?;
    let h = open_istream(&path)?;
    let found = handle_file_identity(h)?;
    if opened_on.1 != 0 && found != opened_on {
        let _ = close_handle(h);
        return Err(MorlocError::Other(format!(
            "@stream: the file '{}' was replaced after it was opened", path,
        )));
    }
    Ok(h)
}

/// The device and inode a handle's file had when it was opened.
pub(crate) fn handle_file_identity(handle: i64) -> Result<(u64, u64), MorlocError> {
    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "stream handle {:#x}: slot index {} out of range", handle, slot_idx,
    )))?;
    versioned_read(slot, gen_claim, |s| Ok((s.file_dev.get(), s.file_ino.get())))?.ok_or_else(|| {
        MorlocError::Other(format!("stream handle {:#x}: the stream was closed", handle))
    })
}

/// Run `f` on the bytes this process maps for an open file handle.
pub(crate) fn with_mapped_file<R>(handle: i64, f: impl FnOnce(AbsPtr, u64) -> Result<R, MorlocError>) -> Result<R, MorlocError> {
    with_process_local_slot(handle, |local, _| f(local.mmap_ptr, local.mmap_size))
}

/// Batched suballoc-size lookup over a slice of shared-registry handles.
/// Since bridges now uniformly emit TAG_HANDLE for stream-handle
/// fields (see `mlc_write_handle_voidstar`), no suballoc bytes are
/// needed and the sum is always 0. Kept for ABI parity: callers that
/// pre-size their output buffers from this result get a clean 0 and
/// the bridge writes only the 16-byte inline field per handle.
pub fn handles_path_lens(
    handles: &[i64],
    mut out_lens: Option<&mut [i64]>,
) -> Result<u64, MorlocError> {
    if let Some(ref outs) = out_lens {
        debug_assert_eq!(handles.len(), outs.len());
    }
    if let Some(ref mut outs) = out_lens {
        for slot in outs.iter_mut() { *slot = 0; }
    }
    let _ = handles; // no-op: TAG_HANDLE has no per-handle suballoc.
    Ok(0)
}

/// Batched voidstar write for a `[stream-handle a]` pack pass. Every
/// handle is written in TAG_HANDLE form (bare slot id in the inline
/// 16-byte field). Cursor is not advanced -- there are no suballocs.
///
/// # Safety
///
/// `dest_base` must be writable for `handles.len()` slots of `elem_stride` bytes.
pub unsafe fn write_handles_voidstar(
    handles: &[i64],
    dest_base: *mut u8,
    elem_stride: usize,
    _cursor: &mut *mut u8,
) -> Result<(), MorlocError> {
    use morloc_runtime_types::stream_handle as sh;
    for (i, &h) in handles.iter().enumerate() {
        let slot = unsafe { dest_base.add(i * elem_stride) };
        unsafe { sh::write_field(slot, sh::TAG_HANDLE, sh::handle_payload(h)); }
    }
    Ok(())
}
