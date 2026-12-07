use super::*;

/// `@concat :: [Str] -> Str -> <IO> ()`: the first source's header, the
/// sub-packets of every source in order, and one final footer indexing
/// them all. FMT-12: every sub-packet carries the first header's text.
pub fn concat_files(paths: &[&str], dest: &str) -> Result<(), MorlocError> {
    if paths.is_empty() {
        return Err(MorlocError::Other("@concat: paths list is empty".into()));
    }

    // Built beside the destination and renamed onto it at the end, so a
    // source that is also the destination is read from its original bytes
    // and a merge that fails leaves the destination as it was. The rename
    // refuses a destination a stream is writing.
    let staged = crate::utility::AtomicFile::create(std::path::Path::new(dest))
        .map_err(MorlocError::Io)?;
    let dest_fd = staged.as_raw_fd();
    let mut dest_cursor: u64 = 0;
    let mut merged_entries: Vec<morloc_runtime_types::packet::SubpacketEntry> = Vec::new();
    let mut total_element_count: u64 = 0;
    let mut reference_schema: Option<Arc<SchemaRoot>> = None;
    let mut any_repaired = false;

    for (i, &p) in paths.iter().enumerate() {
        let (src, mmap_ptr, mmap_size) = crate::stream_format::mmap_file_readonly_keep(p)?;
        let mapping = crate::stream_format::Mapping::new(mmap_ptr, mmap_size);
        let parsed = parse_stream_file(p, mmap_ptr, mmap_size)?;
        let reference = reference_schema.get_or_insert_with(|| parsed.root.clone()).clone();
        // FMT-12
        if !schemas_equivalent(reference.tree(), parsed.root.tree()) {
            return Err(MorlocError::Other(format!(
                "@concat: schema mismatch -- '{}' has '{}', earlier had '{}'",
                p, parsed.root.text(), reference.text()
            )));
        }
        if parsed.is_data_packet {
            return Err(MorlocError::Packet(format!(
                "file is not a stream packet (cmd_type = {})",
                morloc_runtime_types::packet::PACKET_TYPE_DATA,
            )));
        }
        let body_start = parsed.body_start;
        if !parsed.final_footer && !parsed.footer_damaged {
            return Err(MorlocError::Other(format!(
                "@concat: '{p}' is not cleanly closed (no final footer); its writer is still \
                 running, failed or was discarded"
            )));
        }
        // SLOT-30
        parsed.refuse_failed(p)?;
        any_repaired |= parsed.footer_status == Some(morloc_runtime_types::packet::FOOTER_STATUS_REPAIRED);
        let walked = crate::stream_format::verified_index(p, &parsed, mmap_ptr, mmap_size)?;
        let (entries, elements, body_end) = (walked.entries, walked.element_count, walked.end);
        // FMT-12: every sub-packet carries the output header's text.
        let schema_body = reference.c_text().to_bytes_with_nul();
        let mut heads = Vec::new();
        for entry in &entries {
            if let Some(head) = crate::stream_format::subpacket_head_with_schema(mmap_ptr, mmap_size, entry.offset, schema_body)? {
                heads.push((entry.offset, head));
            }
        }
        drop(mapping);
        let src_fd = src.as_raw_fd();

        if i == 0 {
            sendfile_range(dest_fd, src_fd, 0, body_start, dest_cursor)?;
            dest_cursor += body_start;
        }

        let (end, moved) = copy_body(dest_fd, src_fd, body_start, body_end, dest_cursor, &entries, &heads)?;
        merged_entries.extend(moved);
        dest_cursor = end;
        total_element_count = total_element_count.checked_add(elements).ok_or_else(|| {
            MorlocError::Other("@concat: the sources' element counts overflow".into())
        })?;
    }

    // Write the merged final footer (small, fine to pwrite from userspace).
    let mut diag = morloc_runtime_types::packet::StreamDiag::new();
    diag.subpacket_count = merged_entries.len() as u64;
    diag.element_count = total_element_count;
    // SLOT-30
    let status = if any_repaired {
        morloc_runtime_types::packet::FOOTER_STATUS_REPAIRED
    } else {
        morloc_runtime_types::packet::FOOTER_STATUS_CLOSED
    };
    let footer = morloc_runtime_types::packet::make_final_footer_packet(&diag, &merged_entries, status)?;
    pwrite_all_fd(dest_fd, &footer, dest_cursor)?;
    staged.commit().map_err(MorlocError::Io)
}


//
// These three functions back the runtime FFI entries used by
// `morloc-nexus view` for packet-type conversion and pattern-walker
// dispatch on footer-less streams. They compose existing shared_*
// primitives (open, next/slice, write, close) so the authoritative
// footer writer stays in one place.

/// Materialise a sub-packet (already read into a byte buffer) into a
/// fresh SHM voidstar `Array<T>`. Given the sub-packet's full bytes
/// (32-byte header + metadata + payload; decompressed by the caller
/// or done here for zstd) and the element schema, returns the AbsPtr
/// of the newly-allocated SHM block. Caller is responsible for
/// freeing via `shm::shfree` (or letting the `eval_arena` sweep on
/// scope drop).
///
/// Used by `morloc-nexus view -` when streaming stdin: nexus reads a
/// sub-packet at a time off fd 0, calls this to materialise it, then
/// hands the voidstar to the appropriate emitter (`print_voidstar_jsonl`,
/// `mlc_write` for OStream output, or `mlc_save_voidstar` for the
/// buffered `-d` arm). Mirrors the compressed-path branch of
/// `materialize_subpacket_at_offset`, but works from a byte slice
/// instead of a mmap region so it can back a pipe/fd-based reader.
/// `origin` is `Program` for a frame of this run's own output streams.
pub fn shared_materialize_subpacket_from_bytes(
    subpacket_bytes: &[u8],
    elem_schema: &morloc_runtime_types::schema::Schema,
    origin: crate::origin::Origin,
) -> Result<AbsPtr, MorlocError> {
    if subpacket_bytes.len() < PKT_HEADER_SIZE {
        return Err(MorlocError::Packet(format!(
            "materialise sub-packet: {} bytes < 32-byte header",
            subpacket_bytes.len(),
        )));
    }
    let hdr_arr: [u8; PKT_HEADER_SIZE] = subpacket_bytes[..PKT_HEADER_SIZE].try_into().unwrap();
    let header = PacketHeader::from_bytes(&hdr_arr)?;
    if !header.is_data() {
        return Err(MorlocError::Packet(format!(
            "materialise sub-packet: header cmd_type = {}; expected DATA",
            unsafe { header.command.cmd_type.cmd_type },
        )));
    }
    let data = unsafe { header.command.data };
    if data.format != PACKET_FORMAT_VOIDSTAR {
        return Err(MorlocError::Packet(format!(
            "materialise sub-packet: format = {}; expected voidstar",
            packet_format_name(data.format),
        )));
    }
    let meta_len = header.offset as usize;
    let payload_len = header.length as usize;
    let total = PKT_HEADER_SIZE + meta_len + payload_len;
    if subpacket_bytes.len() < total {
        return Err(MorlocError::Packet(format!(
            "materialise sub-packet: buffer holds {} bytes but header \
             declares {}+{}+{}={}",
            subpacket_bytes.len(), PKT_HEADER_SIZE, meta_len, payload_len, total,
        )));
    }

    // Decompress (if needed), then copy the payload into one SHM block and
    // relocate it there, by the producer's vol_idx hint.
    let vol_idx_hint = morloc_runtime_types::packet::read_vol_index_from_meta(
        &subpacket_bytes[..PKT_HEADER_SIZE + meta_len],
    )
    .ok()
    .flatten()
    .unwrap_or(0);
    match data.compression {
        PACKET_COMPRESSION_NONE => {
            payload_into_shm(&subpacket_bytes[PKT_HEADER_SIZE + meta_len..total], elem_schema, vol_idx_hint, origin)
        }
        PACKET_COMPRESSION_ZSTD => {
            compressed_payload_into_shm(&subpacket_bytes[..total], &header, elem_schema, vol_idx_hint, origin)
        }
        other => Err(MorlocError::Packet(format!(
            "materialise sub-packet: unknown compression byte {}",
            other,
        ))),
    }
}

/// Convert a MORLOC_STREAM_PACKET file to another MORLOC_STREAM_PACKET
/// file. Drains the input via IStream `@next` and rewrites each
/// element batch via OStream `@write`, so recompression, schema
/// override, and footer normalisation all happen through the same
/// authoritative writers used by `@write` / `@close`.
///
/// Handles footer-less input as a first-class case (IStream forward-
/// walks regardless of footer state).
///
/// Returns the number of sub-packets emitted to the output. The size
/// guardrail check (`--force` gate) is applied by the caller before
/// invoking this function; the runtime does not have a policy on
/// output size.
pub fn shared_view_stream_to_stream(
    in_path: &str,
    out_path: &str,
    compression_level: u8,
    schema_override: Option<&str>,
) -> Result<u64, MorlocError> {
    let compression_level = crate::compression::CompressionLevel::from_u8(compression_level)?;
    let in_handle = open_istream(in_path)?;
    let close_in_on_err = |e: MorlocError| -> MorlocError {
        let _ = shared_discard_handle(in_handle);
        e
    };
    let root = local_root(in_handle).map_err(close_in_on_err)?;
    if let Some(text) = schema_override {
        check_schema_override(in_path, &root, text).map_err(close_in_on_err)?;
    }

    // FMT-12: the output keeps the input's header.
    let out_handle = open_ostream_with_schema(out_path, &root)
        .map_err(close_in_on_err)?;

    let cleanup = |e: MorlocError| -> MorlocError {
        let _ = shared_discard_handle(out_handle);
        let _ = shared_discard_handle(in_handle);
        e
    };

    // Drain: pull one sub-packet from the IStream and hand it to
    // the OStream, until the end of the stream. An empty sub-packet is
    // an empty frame and is dropped, as `@write` of an empty list is.
    let mut n_written: u64 = 0;
    loop {
        let sub_ptr = match shared_next_frame(in_handle).map_err(cleanup)? {
            Some(p) => p,
            None => break,
        };
        let size = unsafe { *(sub_ptr as *const u64) };
        if size == 0 {
            let _ = crate::shm::shfree(sub_ptr);
            continue;
        }
        if let Err(e) = write_subpacket(out_handle, compression_level, sub_ptr) {
            let _ = crate::shm::shfree(sub_ptr);
            return Err(cleanup(e));
        }
        let _ = crate::shm::shfree(sub_ptr);
        n_written += 1;
    }

    close_handle(out_handle).map_err(|e| {
        let _ = shared_discard_handle(in_handle);
        e
    })?;
    close_handle(in_handle)?;
    Ok(n_written)
}

/// Convert a MORLOC_DATA_PACKET file to a MORLOC_STREAM_PACKET file.
/// Opens the input as an IFile so element access uses the existing
/// mmap + bracket-slice discipline, iterates in chunks sized by a
/// per-file heuristic (~1/10 of one OStream frame per chunk), and
/// writes each chunk to a fresh OStream. The OStream's own buffering
/// coalesces chunks into full-size sub-packets.
///
/// Chunk size heuristic (per plan): target ~`FRAME_CHUNK_SIZE / 10`
/// bytes per read range, computed from the input's average element
/// size. Clamped to `[1, 1 << 20]`. Tiny-element degenerate cases
/// (`[Bool]`, `[Unit]`) get the upper clamp so a billion-element
/// chunk doesn't overflow the bracket-slice i64.
///
/// Returns the number of sub-packets emitted. Refuses compressed
/// DATA inputs (matches `open_data_packet`).
pub fn shared_view_data_to_stream(
    in_path: &str,
    out_path: &str,
    compression_level: u8,
) -> Result<u64, MorlocError> {
    let compression_level = crate::compression::CompressionLevel::from_u8(compression_level)?;
    let in_handle = open_ifile(in_path)?;
    let root = local_root(in_handle).map_err(|e| {
        let _ = shared_discard_handle(in_handle);
        e
    })?;

    // Element count for the loop bound.
    let elem_count = handle_length(in_handle)?;
    // File size for the average-element heuristic.
    let file_size = std::fs::metadata(in_path)
        .map(|m| m.len())
        .unwrap_or(0);

    let chunk_elems = compute_view_chunk_elems(elem_count, file_size);

    // FMT-12: the output keeps the input's header.
    let out_handle = open_ostream_with_schema(out_path, &root)
        .map_err(|e| {
            let _ = shared_discard_handle(in_handle);
            e
        })?;

    let cleanup_on_err = |e: MorlocError| -> MorlocError {
        let _ = shared_discard_handle(out_handle);
        let _ = shared_discard_handle(in_handle);
        e
    };

    let mut n_written: u64 = 0;
    let mut i: u64 = 0;
    while i < elem_count {
        let stop = std::cmp::min(i + chunk_elems, elem_count);
        let slice_ptr = ifile_bracket_slice_with_tail(
            in_handle,
            Some(i as i64),
            Some(stop as i64),
            None,
            &[],
        ).map_err(cleanup_on_err)?;
        if let Err(e) = write_subpacket(out_handle, compression_level, slice_ptr) {
            let _ = crate::shm::shfree(slice_ptr);
            return Err(cleanup_on_err(e));
        }
        let _ = crate::shm::shfree(slice_ptr);
        n_written += 1;
        i = stop;
    }

    close_handle(out_handle).map_err(|e| {
        let _ = shared_discard_handle(in_handle);
        e
    })?;
    close_handle(in_handle)?;
    Ok(n_written)
}

/// Chunk-size heuristic for `shared_view_data_to_stream`. Aims for
/// ~1/10 of an OStream frame per read range so the OStream buffer
/// coalesces about 10 chunks into a full-size sub-packet. Clamped to
/// `[1, 1 << 20]` -- the upper bound prevents tiny-element degenerate
/// cases (`[Bool]`, `[Unit]`) from overflowing the bracket-slice i64
/// or putting a billion elements into one chunk.
pub(super) fn compute_view_chunk_elems(elem_count: u64, file_size: u64) -> u64 {
    const TARGET_CHUNK_BYTES: u64 = (16u64 << 20) / 10;
    const MIN_CHUNK: u64 = 1;
    const MAX_CHUNK: u64 = 1 << 20;
    if elem_count == 0 {
        return MIN_CHUNK;
    }
    let per_elem = (file_size / elem_count).max(1);
    let raw = TARGET_CHUNK_BYTES / per_elem;
    raw.clamp(MIN_CHUNK, MAX_CHUNK)
}

// FMT-12: a schema given on the command line must mean the input's type.
pub(crate) fn check_schema_override(in_path: &str, root: &SchemaRoot, text: &str) -> Result<(), MorlocError> {
    let given = parse_schema(text)
        .map_err(|e| MorlocError::Schema(format!("--schema '{text}' does not parse: {e}")))?;
    if schemas_compatible(root.tree(), &given) {
        Ok(())
    } else {
        Err(MorlocError::Schema(format!(
            "--schema '{text}' does not mean the type of '{in_path}', whose schema is '{}'",
            root.text()
        )))
    }
}

// FMT-12
fn copy_body(
    dest_fd: i32,
    src_fd: i32,
    start: u64,
    end: u64,
    at: u64,
    entries: &[morloc_runtime_types::packet::SubpacketEntry],
    heads: &[(u64, (Vec<u8>, u64))],
) -> Result<(u64, Vec<morloc_runtime_types::packet::SubpacketEntry>), MorlocError> {
    let mut src = start;
    let mut dest = at;
    let mut shift: i128 = at as i128 - start as i128;
    let mut moved = Vec::with_capacity(entries.len());
    let mut next = heads.iter().peekable();
    for entry in entries {
        let new_offset = (entry.offset as i128 + shift) as u64;
        if let Some((_, (head, old_len))) = next.next_if(|(off, _)| *off == entry.offset) {
            if entry.offset > src {
                sendfile_range(dest_fd, src_fd, src, entry.offset - src, dest)?;
                dest += entry.offset - src;
            }
            pwrite_all_fd(dest_fd, head, dest)?;
            dest += head.len() as u64;
            src = entry.offset + old_len;
            shift += head.len() as i128 - *old_len as i128;
        }
        moved.push(morloc_runtime_types::packet::SubpacketEntry { offset: new_offset, elem_count: entry.elem_count });
    }
    if end > src {
        sendfile_range(dest_fd, src_fd, src, end - src, dest)?;
        dest += end - src;
    }
    Ok((dest, moved))
}
