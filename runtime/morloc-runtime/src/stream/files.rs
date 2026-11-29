use super::*;

/// `@concat :: [Str] -> Str -> <IO> ()`: byte-level concat of N stream
/// files into one. Exploits the stream-packet concat invariant: take
/// src[0] from its stream header through its last sub-packet, then
/// each subsequent src[i] from its FIRST sub-packet through its LAST
/// sub-packet (dropping headers and footers). Finally write one final
/// footer with the merged subpacket index over the dest's tail.
pub fn concat_files(paths: &[&str], dest: &str) -> Result<(), MorlocError> {
    use std::ffi::CString;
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
    let mut reference_schema: Option<String> = None;
    let mut any_repaired = false;

    for (i, &p) in paths.iter().enumerate() {
        // The index is read through the mapping; the bulk copy below uses
        // sendfile() on a separate fd.
        let (mmap_ptr, mmap_size) = mmap_file_readonly(p)?;
        let mapping = crate::stream_format::Mapping::new(mmap_ptr, mmap_size);
        let parsed = parse_stream_file(p, mmap_ptr, mmap_size)?;
        match &reference_schema {
            None => {
                reference_schema = Some(parsed.schema_str.clone());
            }
            Some(ref_str)
                if !morloc_runtime_types::schema::schema_strings_compatible(
                    ref_str, &parsed.schema_str,
                ) =>
            {
                return Err(MorlocError::Other(format!(
                    "@concat: schema mismatch -- '{}' has '{}', earlier had '{}'",
                    p, parsed.schema_str, ref_str
                )));
            }
            _ => {}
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

        // Done with mmap (parsing complete); release it before sendfile.
        drop(mapping);

        // Reopen the source RDONLY for sendfile. The previous fd that
        // mmap was built on was dropped in mmap_file_readonly; sendfile
        // needs its own fd anyway.
        let c_src = match CString::new(p) {
            Ok(c) => c,
            Err(e) => {
                                return Err(MorlocError::Other(format!(
                    "@concat: source path '{}' contains NUL: {}", p, e
                )));
            }
        };
        let src_fd = unsafe {
            libc::open(c_src.as_ptr(), libc::O_RDONLY | libc::O_CLOEXEC, 0)
        };
        if src_fd < 0 {
            let e = std::io::Error::last_os_error();
                        return Err(MorlocError::Io(e));
        }

        if i == 0 {
            // Preserve the source's stream header verbatim so the
            // merged file's schema metadata block matches.
            if let Err(e) = sendfile_range(dest_fd, src_fd, 0, body_start, dest_cursor) {
                unsafe { libc::close(src_fd); }
                return Err(e);
            }
            dest_cursor += body_start;
        }

        // Remap each source's entries into the dest cursor space.
        for entry in &entries {
            let delta = entry.offset - body_start;
            merged_entries.push(morloc_runtime_types::packet::SubpacketEntry {
                offset: dest_cursor + delta,
                elem_count: entry.elem_count,
            });
        }
        if body_end > body_start {
            let body_len = body_end - body_start;
            if let Err(e) = sendfile_range(dest_fd, src_fd, body_start, body_len, dest_cursor) {
                unsafe { libc::close(src_fd); }
                return Err(e);
            }
            dest_cursor += body_len;
        }
        unsafe { libc::close(src_fd); }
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
    // Determine the OStream's element schema. Prefer the caller's
    // override; otherwise pull the stored element schema from the
    // input file's stream header.
    let schema_str = if let Some(s) = schema_override {
        s.to_string()
    } else {
        read_schema_from_file(in_path)?
    };

    let in_handle = open_istream(in_path)?;
    let close_in_on_err = |e: MorlocError| -> MorlocError {
        let _ = shared_discard_handle(in_handle);
        e
    };

    let out_handle = open_ostream_with_schema(out_path, &schema_str)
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
    use morloc_runtime_types::schema::schema_to_string;

    let in_handle = open_ifile(in_path)?;

    // Pull the value schema `[a]` from the process-local slot. Streams
    // are list-shaped so the OStream we open takes the same schema as
    // the input's on-disk value schema.
    let value_schema_str = with_process_local_slot(in_handle, |local, _slot| {
        Ok(schema_to_string(&local.value_schema))
    })?;

    // Element count for the loop bound.
    let elem_count = handle_length(in_handle)?;
    // File size for the average-element heuristic.
    let file_size = std::fs::metadata(in_path)
        .map(|m| m.len())
        .unwrap_or(0);

    let chunk_elems = compute_view_chunk_elems(elem_count, file_size);

    let out_handle = open_ostream_with_schema(out_path, &value_schema_str)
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
