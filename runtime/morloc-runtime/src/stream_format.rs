//! The stream file format: parsing a file's header, footer and sub-packet
//! index, mapping files, and framing sub-packets for writing. Pure: no
//! registry, lock or process state.

use std::fs::OpenOptions;
use std::os::unix::io::AsRawFd;
use std::path::Path;

use morloc_runtime_types::packet::{
    decode_stream_tail, iter_packet_metadata, read_schema_from_meta, PacketHeader, PKT_HEADER_SIZE,
    METADATA_TYPE_FOOTER_FINAL, METADATA_TYPE_FOOTER_STATUS, METADATA_TYPE_STREAM_DIAG,
    METADATA_TYPE_SUBPACKET_INDEX, PACKET_COMPRESSION_NONE,
    PACKET_FORMAT_VOIDSTAR, StreamDiag, STREAM_TAIL_SIZE, packet_format_name,
};
use morloc_runtime_types::schema::{Schema, SerialType};
use morloc_runtime_types::shm_types::{self as shm_types_crate};
use morloc_runtime_types::width;

use crate::error::MorlocError;
use crate::shm::AbsPtr;
use crate::stream::*;

/// Parsed form of a stream/data packet file ready to populate a
/// `ProcessLocalSlot` + SHM `RegistrySlot`. Shared by `open_ifile`
/// and `open_istream` since the on-disk format is identical for
/// both kinds; only post-open access semantics differ.
pub(crate) struct ParsedStreamFile {
    pub(crate) root: std::sync::Arc<morloc_runtime_types::schema::SchemaRoot>,
    pub(crate) elem_schema: Schema,
    pub(crate) subpacket_entries: Vec<morloc_runtime_types::packet::SubpacketEntry>,
    pub(crate) element_count: u64,
    /// True iff the file is a STREAM_PACKET that carries a
    /// `METADATA_TYPE_FOOTER_FINAL` block. False for STREAM_PACKET files
    /// that only have a temp footer (or none at all), and false for
    /// DATA_PACKET files (which inherently have no footer concept; see
    /// `is_data_packet` for that signal).
    pub(crate) final_footer: bool,
    /// A footer is present but corrupt, or a final footer's index fails the
    /// checks made at open (SLOT-30); the file was read by forward scan.
    pub(crate) footer_damaged: bool,
    /// True iff the file is a single DATA_PACKET (the `@save` shape),
    /// false for STREAM_PACKET. DATA-packet files are self-contained
    /// and inherently complete: they have no header / footer concept,
    /// and IFile can always open them for random access.
    pub(crate) is_data_packet: bool,
    /// Byte offset of the first sub-packet header (i.e. end of the
    /// stream header). For DATA-packet files (single-packet shape) this
    /// is 0: the whole file IS the sub-packet. IStream uses this as the
    /// initial cursor position; IFile ignores it.
    pub(crate) body_start: u64,
    /// End of the last complete sub-packet: where a reader stops.
    pub(crate) data_end: u64,
    /// The status of a final footer (`FOOTER_STATUS_*`); None without one.
    pub(crate) footer_status: Option<u8>,
}

impl ParsedStreamFile {
    /// SLOT-29: a stream file whose final footer says its writer failed is
    /// not read.
    pub(crate) fn refuse_failed(&self, path: &str) -> Result<(), MorlocError> {
        if self.footer_status != Some(morloc_runtime_types::packet::FOOTER_STATUS_FAILED) {
            return Ok(());
        }
        Err(MorlocError::Other(format!(
            "stream file '{path}' is not read: its writer failed (the final footer says FAILED). \
             `morloc-nexus file --repair {path}` keeps its complete batches and marks it repaired"
        )))
    }
}

/// The packet header at `off` in the `size` bytes mapped at `mmap_ptr`,
/// or `None` when a header does not fit there.
#[inline]
pub(crate) fn header_at(mmap_ptr: AbsPtr, size: u64, off: u64) -> Option<Result<PacketHeader, MorlocError>> {
    if off.checked_add(PKT_HEADER_SIZE as u64)? > size {
        return None;
    }
    // SAFETY: the header lies inside the mapping (checked above).
    let bytes = unsafe { std::slice::from_raw_parts((mmap_ptr as *const u8).add(off as usize), PKT_HEADER_SIZE) };
    Some(PacketHeader::from_bytes(bytes.try_into().unwrap()))
}

/// Parse a mmap'd stream or data packet file into a `ParsedStreamFile`.
/// Caller is responsible for munmap on error.
pub(crate) fn parse_stream_file(
    path: &str,
    mmap_ptr: AbsPtr,
    mmap_size: u64,
) -> Result<ParsedStreamFile, MorlocError> {
    let outer_header = header_at(mmap_ptr, mmap_size, 0).ok_or_else(|| MorlocError::Packet(format!(
        "file too short for a packet header\n{}",
        morloc_runtime_types::packet::NOT_A_PACKET,
    )))??;

    let is_data_packet = outer_header.is_data();
    let mut footer_start: Option<u64> = None;
    let mut footer_status: Option<u8> = None;
    let mut footer_damaged = false;
    let mut scanned_end: Option<u64> = None;
    let (root, subpacket_entries, element_count, final_footer, body_start):
        (std::sync::Arc<morloc_runtime_types::schema::SchemaRoot>, Vec<morloc_runtime_types::packet::SubpacketEntry>, u64, bool, u64) = if is_data_packet {
        let (schema, entries, count) = open_data_packet(path, mmap_ptr, mmap_size)?;
        // DATA-packet files have no stream header; the whole file is a
        // single sub-packet that starts at offset 0. IStream's forward
        // walker reads this as one sub-packet, then sees EOF. There is
        // no footer of either kind, so final_footer = false; the IFile gate
        // uses is_data_packet separately to know this branch is still
        // random-access safe.
        (schema, entries, count, false, 0u64)
    } else if outer_header.is_stream() {
        let StreamHeader { schema: schema_str, body_start } =
            parse_stream_header(mmap_ptr, mmap_size)?;
        let root = morloc_runtime_types::schema::SchemaRoot::read_header(&schema_str, &format!("file '{path}'"))?;
        // An empty stream (opened + closed with no writes) has its final
        // footer at body_start and no data sub-packets, so read_subpacket_format
        // returns None; only validate the format when a DATA sub-packet exists.
        if body_start < mmap_size {
            if let Some(fmt) = read_subpacket_format(mmap_ptr, mmap_size, body_start)? {
                if fmt != PACKET_FORMAT_VOIDSTAR {
                    return Err(MorlocError::Other(format!(
                        "file '{}' has {}-format sub-packets; only voidstar is supported",
                        path, packet_format_name(fmt)
                    )));
                }
            }
        }
        // IStream walks forward from body_start without an index; IFile's
        // open path refuses a file without a final footer.
        let footer = match try_read_footer(mmap_ptr, mmap_size) {
            Ok(Some(f)) if f.final_footer => morloc_runtime_types::packet::check_subpacket_index(
                &f.subpacket_entries,
                body_start,
                f.footer_start,
                f.element_count,
                |off| read_subpacket_size(mmap_ptr, mmap_size, off),
            )
            .map(|()| Some(f)),
            other => other,
        };
        footer_damaged = footer.is_err();
        let (subpacket_entries, element_count, final_footer) =
            match footer {
                Ok(Some(parsed)) => {
                    footer_start = Some(parsed.footer_start);
                    footer_status = parsed.final_footer.then_some(parsed.footer_status);
                    (
                    parsed.subpacket_entries,
                    parsed.element_count,
                    parsed.final_footer,
                    )
                }
                Ok(None) | Err(_) => {
                    // No footer, or a corrupt one: scanned offsets only, so
                    // the file reads as an IStream.
                    let scanned = forward_scan_subpackets(mmap_ptr, mmap_size, body_start)?;
                    scanned_end = Some(body_start + scanned.bytes_scanned);
                    let entries = scanned.subpacket_offsets.into_iter().map(|offset|
                        morloc_runtime_types::packet::SubpacketEntry { offset, elem_count: 0 }
                    ).collect();
                    (entries, scanned.element_count, false)
                }
            };
        (root, subpacket_entries, element_count, final_footer, body_start)
    } else {
        return Err(MorlocError::Packet(format!(
            "file '{}' is neither a STREAM_PACKET nor a DATA_PACKET (cmd_type = {})",
            path,
            unsafe { outer_header.command.cmd_type.cmd_type }
        )));
    };

    let parsed_schema = root.tree();
    // STREAM_PACKET is always list-shaped; DATA_PACKET (IFile) may
    // hold any single value.
    if !is_data_packet {
        reject_non_list_stream_schema(parsed_schema, "STREAM_PACKET read", path)?;
    }
    let elem_schema = stream_elem(parsed_schema);
    // Every footer, temp or final, follows the last complete sub-packet.
    // A file without one (its writer died mid-flush) is scanned forward.
    let data_end = if is_data_packet {
        match subpacket_entries.last() {
            Some(last) => read_subpacket_size(mmap_ptr, mmap_size, last.offset)
                .map_or(mmap_size, |size| (last.offset + size).min(mmap_size)),
            None => body_start,
        }
    } else if let Some(start) = footer_start {
        start
    } else {
        scanned_end.unwrap_or(body_start)
    };

    Ok(ParsedStreamFile {
        root,
        elem_schema,
        subpacket_entries,
        element_count,
        final_footer,
        footer_damaged,
        is_data_packet,
        body_start,
        data_end,
        footer_status,
    })
}

/// Map an already-open descriptor read-only. Used where the caller must
/// hold a lock across both the mapping and whatever it decides from it, so
/// reopening the path would defeat the lock.
pub(crate) fn mmap_fd_readonly(
    fd: std::os::unix::io::RawFd,
    size: u64,
    path: &str,
) -> Result<(AbsPtr, u64), MorlocError> {
    if size == 0 {
        return Err(MorlocError::Packet(format!(
            "file '{}' is empty (cannot be a stream packet)", path
        )));
    }
    let ptr = unsafe {
        libc::mmap(
            std::ptr::null_mut(),
            size as usize,
            libc::PROT_READ,
            libc::MAP_PRIVATE,
            fd,
            0,
        )
    };
    if ptr == libc::MAP_FAILED {
        return Err(MorlocError::Other(format!(
            "mmap failed for '{}': {}", path, std::io::Error::last_os_error()
        )));
    }
    Ok((ptr as AbsPtr, size))
}

/// A read-only mapping of a file, unmapped when dropped unless its owner
/// takes it with `into_raw`.
pub(crate) struct Mapping {
    ptr: AbsPtr,
    len: u64,
}

impl Mapping {
    pub(crate) fn new(ptr: AbsPtr, len: u64) -> Mapping {
        Mapping { ptr, len }
    }

    pub(crate) fn into_raw(self) -> (AbsPtr, u64) {
        let raw = (self.ptr, self.len);
        std::mem::forget(self);
        raw
    }
}

impl Drop for Mapping {
    fn drop(&mut self) {
        // SAFETY: the mapping was made with this length and is still owned here.
        unsafe { libc::munmap(self.ptr as *mut libc::c_void, self.len as usize) };
    }
}

#[cfg(test)]
pub(crate) fn mmap_file_readonly(path: &str) -> Result<(AbsPtr, u64), MorlocError> {
    mmap_file_readonly_keep(path).map(|(_, ptr, size)| (ptr, size))
}

/// 'mmap_file_readonly', also returning the open file.
pub(crate) fn mmap_file_readonly_keep(path: &str) -> Result<(std::fs::File, AbsPtr, u64), MorlocError> {
    let named = |e: std::io::Error| MorlocError::Other(format!("cannot open '{}': {}", path, e));
    let f = OpenOptions::new()
        .read(true)
        .open(Path::new(path))
        .map_err(named)?;
    let fd = f.as_raw_fd();
    let size = f.metadata().map_err(named)?.len();
    if size == 0 {
        return Err(MorlocError::Packet(format!(
            "file '{}' is empty (cannot be a stream packet)", path
        )));
    }

    // SAFETY: fd is open; PROT_READ + MAP_PRIVATE is the standard
    // read-only mapping. We hold the file handle until mmap returns.
    let ptr = unsafe {
        libc::mmap(
            std::ptr::null_mut(),
            size as usize,
            libc::PROT_READ,
            libc::MAP_PRIVATE,
            fd,
            0,
        )
    };
    if ptr == libc::MAP_FAILED {
        return Err(MorlocError::Other(format!(
            "mmap failed for '{}': {}", path, std::io::Error::last_os_error()
        )));
    }

    // No explicit MADV_RANDOM here: in practice IFile traffic is a mix
    // of bulk slices (sequential access through the records section
    // and the string tail -- benefits from default ~128 KB readahead)
    // and single-element index lookups (.[k] f). MADV_RANDOM disables
    // readahead entirely and turns a 200K-element slice into 200K
    // single-page synchronous reads, dominating the walker cost.
    // Default kernel heuristics handle both patterns acceptably; the
    // slice walker also issues MADV_WILLNEED over the projected
    // sub-packet range below to prefault the bulk-read section.

    // The mapping pins the inode whether or not the caller keeps `f`.
    Ok((f, ptr as AbsPtr, size))
}

#[derive(Debug)]
pub(crate) struct StreamHeader {
    /// Schema string of the stream's element type.
    pub(crate) schema: String,
    /// Byte offset where the first sub-packet starts (immediately after
    /// the stream header's 32-byte header + metadata block).
    pub(crate) body_start: u64,
}

/// Open a single DATA_PACKET file as a one-sub-packet IFile.
/// Returns `(root, subpacket_entries, element_count)`
/// where `subpacket_entries` is a single-element vec `[SubpacketEntry
/// { offset: 0, elem_count: <Array size> }]`. `root` is the file's full
/// payload schema.
///
/// For files whose payload is `[a]` (a list), element_count is the
/// array's length and bracket access on the IFile is valid. For
/// files whose payload is anything else (tuple, record, primitive),
/// element_count is 0 and only PatternStruct access is valid.
///
/// Rejects compressed DATA_PACKET files: decompressing the whole
/// payload defeats IFile's purpose. The user can rewrite the file
/// as a STREAM_PACKET (per-sub-packet compression) or use `@load` to
/// materialise the whole thing.
pub(crate) fn open_data_packet(
    path: &str,
    mmap_ptr: AbsPtr,
    mmap_size: u64,
) -> Result<(std::sync::Arc<morloc_runtime_types::schema::SchemaRoot>, Vec<morloc_runtime_types::packet::SubpacketEntry>, u64), MorlocError> {
    let header = header_at(mmap_ptr, mmap_size, 0)
        .ok_or_else(|| MorlocError::Packet("file too short for a packet header".into()))??;
    if !header.is_data() {
        return Err(MorlocError::Packet(
            "open_data_packet called on non-DATA file".into(),
        ));
    }
    // SAFETY: is_data() implies the data variant of the command union.
    let data = unsafe { header.command.data };
    if data.format != PACKET_FORMAT_VOIDSTAR {
        return Err(MorlocError::Packet(format!(
            "file '{}' is {}-format; only voidstar is supported for IFile (use @load instead)",
            path, packet_format_name(data.format)
        )));
    }
    if data.compression != PACKET_COMPRESSION_NONE {
        return Err(MorlocError::Packet(format!(
            "file '{}' is a compressed DATA_PACKET; IFile cannot \
             random-access compressed monolithic payloads. Either rewrite \
             as a STREAM_PACKET (compression then applies per sub-packet) \
             or use `@load path` to materialise the whole file.",
            path
        )));
    }
    let meta_end = (PKT_HEADER_SIZE as u64).checked_add(header.offset as u64)
        .ok_or_else(|| MorlocError::Packet("DATA header offset overflow".into()))?;
    if meta_end > mmap_size {
        return Err(MorlocError::Packet(
            "DATA metadata block extends past file end".into(),
        ));
    }
    let payload_off = meta_end;
    let payload_len = header.length as u64;
    if payload_off.checked_add(payload_len)
        .map(|end| end > mmap_size)
        .unwrap_or(true)
    {
        return Err(MorlocError::Packet(
            "DATA payload extends past file end".into(),
        ));
    }
    // Schema string from the metadata block.
    // SAFETY: meta_end <= mmap_size.
    let prefix = unsafe {
        std::slice::from_raw_parts(mmap_ptr as *const u8, meta_end as usize)
    };
    let value_schema_str = read_schema_from_meta(prefix)?
        .ok_or_else(|| MorlocError::Packet(format!(
            "file '{}' is a DATA packet without a SCHEMA_STRING metadata block. \
             This file was either produced by a pre-Stage-2 morloc version (which did \
             not embed schemas in @save output) or was hand-crafted. Regenerate it \
             with the current `@save` to embed the schema, or use `@load` instead of \
             `@open` (load does not require a self-describing schema).",
            path,
        )))?;
    let root = morloc_runtime_types::schema::SchemaRoot::read_header(&value_schema_str, &format!("file '{path}'"))?;
    let value_schema = root.tree();
    // element_count is meaningful only when the file's value is a
    // list -- it's the array's size. For non-list values it's 0 (no
    // "length" concept).
    let element_count: u64 =
        if value_schema.serial_type == SerialType::Array {
            if payload_len < std::mem::size_of::<shm_types_crate::Array>() as u64 {
                return Err(MorlocError::Packet(
                    "DATA payload too short for Array header".into(),
                ));
            }
            // SAFETY: bounds verified.
            let size_bytes = unsafe {
                std::slice::from_raw_parts(
                    (mmap_ptr as *const u8).add(payload_off as usize),
                    8,
                )
            };
            u64::from_le_bytes(size_bytes.try_into().unwrap())
        } else {
            0
        };
    // subpacket_entries = [{ offset: 0, elem_count }]: the "sub-packet"
    // is the whole file packet, whose header begins at byte 0. The
    // element count is the Array header's size field when the value is
    // list-shaped, 0 otherwise.
    Ok((
        root,
        vec![morloc_runtime_types::packet::SubpacketEntry {
            offset: 0,
            elem_count: element_count,
        }],
        element_count,
    ))
}

pub(crate) fn parse_stream_header(mmap_ptr: AbsPtr, size: u64) -> Result<StreamHeader, MorlocError> {
    let header = header_at(mmap_ptr, size, 0)
        .ok_or_else(|| MorlocError::Packet("file too short for a stream header".into()))??;
    if !header.is_stream() {
        return Err(MorlocError::Packet(format!(
            "file is not a stream packet (cmd_type = {})",
            unsafe { header.command.cmd_type.cmd_type }
        )));
    }
    let meta_end = (PKT_HEADER_SIZE as u64).checked_add(header.offset as u64)
        .ok_or_else(|| MorlocError::Packet("stream offset overflow".into()))?;
    if meta_end > size {
        return Err(MorlocError::Packet(
            "stream metadata block extends past file end".into(),
        ));
    }
    // Read schema from the stream-header metadata block.
    // SAFETY: meta_end <= size.
    let stream_prefix = unsafe {
        std::slice::from_raw_parts(mmap_ptr as *const u8, meta_end as usize)
    };
    let schema = read_schema_from_meta(stream_prefix)?
        .ok_or_else(|| MorlocError::Packet(
            "stream header missing schema metadata block".into(),
        ))?;
    Ok(StreamHeader { schema, body_start: meta_end })
}

/// Read the format byte of a sub-packet whose header begins at
/// `off` within the mmap'd region.
/// Format byte of the sub-packet at `off`, or `None` when that packet is
/// the final footer -- an empty stream (writer opened + closed with no
/// writes) has its footer at `body_start` with no data sub-packets, so the
/// caller has nothing to format-validate.
pub(crate) fn read_subpacket_format(
    mmap_ptr: AbsPtr,
    size: u64,
    off: u64,
) -> Result<Option<u8>, MorlocError> {
    let header = header_at(mmap_ptr, size, off)
        .ok_or_else(|| MorlocError::Packet("sub-packet header extends past file end".into()))??;
    if header.is_footer() {
        return Ok(None); // empty stream: footer at body_start, no sub-packets
    }
    if !header.is_data() {
        return Err(MorlocError::Packet(format!(
            "sub-packet at offset {} is not a DATA packet", off
        )));
    }
    // SAFETY: header is_data() implies the data variant of the command.
    let data = unsafe { header.command.data };
    if data.source != morloc_runtime_types::packet::PACKET_SOURCE_MESG {
        return Err(MorlocError::Packet(format!(
            "sub-packet at offset {} has source byte 0x{:02x}; stream \
             files require MESG-source sub-packets",
            off, data.source,
        )));
    }
    Ok(Some(data.format))
}

#[derive(Debug)]
pub(crate) struct ParsedFooter {
    /// Offset of the footer packet: where the stream's data ends.
    pub(crate) footer_start: u64,
    pub(crate) subpacket_entries: Vec<morloc_runtime_types::packet::SubpacketEntry>,
    pub(crate) element_count: u64,
    pub(crate) final_footer: bool,
    /// Status byte from `METADATA_TYPE_FOOTER_STATUS` if present, or
    /// `FOOTER_STATUS_CLOSED` when the block is absent (legacy footer).
    pub(crate) footer_status: u8,
}

/// Try to read the footer at EOF; returns `Ok(None)` if no footer tail
/// magic is present (writer crashed mid-stream, or live tail). Returns
/// `Err` on corrupt footer.
pub(crate) fn try_read_footer(
    mmap_ptr: AbsPtr,
    size: u64,
) -> Result<Option<ParsedFooter>, MorlocError> {
    if size < (STREAM_TAIL_SIZE as u64) {
        return Ok(None);
    }
    // SAFETY: size >= STREAM_TAIL_SIZE; read the last 8 bytes.
    let tail_bytes = unsafe {
        std::slice::from_raw_parts(
            (mmap_ptr as *const u8)
                .add((size - STREAM_TAIL_SIZE as u64) as usize),
            STREAM_TAIL_SIZE,
        )
    };
    let tail_arr: [u8; STREAM_TAIL_SIZE] = tail_bytes.try_into().unwrap();
    let footer_len = match decode_stream_tail(&tail_arr) {
        Some(n) => n as u64,
        None => return Ok(None),
    };
    let footer_start = size
        .checked_sub(STREAM_TAIL_SIZE as u64)
        .and_then(|x| x.checked_sub(footer_len))
        .ok_or_else(|| MorlocError::Packet(
            "footer length tail is past file start".into(),
        ))?;
    // SAFETY: footer_start + footer_len + STREAM_TAIL_SIZE <= size.
    let footer_slice = unsafe {
        std::slice::from_raw_parts(
            (mmap_ptr as *const u8).add(footer_start as usize),
            footer_len as usize,
        )
    };
    let footer_hdr = PacketHeader::from_prefix(footer_slice)
        .map_err(|e| MorlocError::Packet(format!("stream footer: {e}")))?;
    if !footer_hdr.is_footer() {
        return Ok(None);
    }

    let mut subpacket_entries: Vec<morloc_runtime_types::packet::SubpacketEntry> =
        Vec::new();
    let mut diag: Option<StreamDiag> = None;
    let mut final_footer = false;
    let mut footer_status =
        morloc_runtime_types::packet::FOOTER_STATUS_CLOSED;
    for (kind, body) in iter_packet_metadata(footer_slice)? {
        match kind {
            METADATA_TYPE_FOOTER_FINAL => { final_footer = true; }
            METADATA_TYPE_STREAM_DIAG => {
                diag = Some(StreamDiag::from_bytes(body)?);
            }
            METADATA_TYPE_SUBPACKET_INDEX => {
                subpacket_entries =
                    morloc_runtime_types::packet::decode_subpacket_index(body)?;
            }
            METADATA_TYPE_FOOTER_STATUS => {
                footer_status =
                    morloc_runtime_types::packet::decode_footer_status(body);
            }
            _ => {}  // unknown blocks are tolerated
        }
    }

    // Derive element_count from the diag if present; otherwise leave
    // zero (caller may fall back to scanning sub-packet headers).
    let element_count = diag.as_ref()
        .map(|d| { let n = d.element_count; n })
        .unwrap_or(0);

    Ok(Some(ParsedFooter {
        footer_start,
        subpacket_entries,
        element_count,
        final_footer,
        footer_status,
    }))
}

pub(crate) fn forward_scan_subpackets(
    mmap_ptr: AbsPtr,
    size: u64,
    body_start: u64,
) -> Result<morloc_runtime_types::packet::ForwardScan, MorlocError> {
    // SAFETY: caller guarantees mmap_ptr..mmap_ptr+size is a valid,
    // read-only mapping for the file's full length. The slice is only
    // consumed within this call; no external references escape.
    let mmap = unsafe {
        std::slice::from_raw_parts(mmap_ptr as *const u8, size as usize)
    };
    morloc_runtime_types::packet::forward_scan_subpackets(mmap, body_start)
}

/// Parse a sub-packet's header at `subpacket_off` and return it with the
/// payload's offset and length, having checked that the header, metadata and
/// payload all lie inside the mmap.
pub(crate) fn read_subpacket_header(
    local: &ProcessLocalSlot,
    subpacket_off: u64,
) -> Result<(PacketHeader, u64 /*payload_off*/, u64 /*payload_len*/), MorlocError> {
    let header = header_at(local.mmap_ptr, local.mmap_size, subpacket_off)
        .ok_or_else(|| MorlocError::Packet("sub-packet header past EOF".into()))??;
    let data = unsafe { header.command.data };
    if data.format != PACKET_FORMAT_VOIDSTAR {
        return Err(MorlocError::Packet(format!(
            "sub-packet at {} is {}-format; IFile requires voidstar",
            subpacket_off,
            packet_format_name(data.format),
        )));
    }
    // Stream files carry embedded voidstar payloads by construction.
    // RPTR (payload is an SHM relptr) is meaningless once the writer
    // exits; FILE (payload is a filename) is meaningless for
    // sub-packets. A non-MESG source is either a producer bug or a
    // corrupt file -- fail loud rather than misinterpret the body.
    if data.source != morloc_runtime_types::packet::PACKET_SOURCE_MESG {
        return Err(MorlocError::Packet(format!(
            "sub-packet at {} has source byte 0x{:02x}; stream files \
             require MESG-source sub-packets (embedded voidstar body)",
            subpacket_off, data.source,
        )));
    }
    let payload_off = subpacket_off + PKT_HEADER_SIZE as u64 + header.offset as u64;
    let payload_len = header.length as u64;
    if payload_off.checked_add(payload_len).map_or(true, |end| end > local.mmap_size) {
        return Err(MorlocError::Packet(
            "sub-packet payload past EOF".into(),
        ));
    }
    Ok((header, payload_off, payload_len))
}

/// The bytes a sub-packet's payload decodes to, read from its header alone:
/// its length when uncompressed, else the sum of its frame index.
pub(crate) fn subpacket_uncompressed_size(local: &ProcessLocalSlot, off: u64) -> Result<u64, MorlocError> {
    let (header, payload_off, payload_len) = read_subpacket_header(local, off)?;
    if unsafe { header.command.data }.compression == PACKET_COMPRESSION_NONE {
        return Ok(payload_len);
    }
    // SAFETY: read_subpacket_header checked the header and its metadata lie
    // inside the mapping.
    let hdr_meta = unsafe {
        std::slice::from_raw_parts((local.mmap_ptr as *const u8).add(off as usize), (payload_off - off) as usize)
    };
    match morloc_runtime_types::packet::read_frame_index_from_meta(hdr_meta)? {
        Some(frames) => Ok(width::u64_from_usize(morloc_runtime_types::packet::frame_totals(&frames)?.0)),
        None => Err(MorlocError::Packet(format!(
            "compressed sub-packet at offset {} carries no frame index", off,
        ))),
    }
}

/// Read the on-disk byte size of a sub-packet at `offset`. Used by
/// `@append` to advance past the last complete sub-packet to the
/// resume cursor.
pub(crate) fn read_subpacket_size(
    mmap_ptr: AbsPtr,
    mmap_size: u64,
    offset: u64,
) -> Result<u64, MorlocError> {
    let hdr = header_at(mmap_ptr, mmap_size, offset)
        .ok_or_else(|| MorlocError::Packet("sub-packet header past EOF in @append".into()))??;
    hdr.packet_len()
        .filter(|&size| size <= mmap_size - offset)
        .ok_or_else(|| MorlocError::Packet("sub-packet runs past EOF".into()))
}

/// The index of a stream, read from its sub-packets.
pub(crate) struct WalkedIndex {
    pub(crate) entries: Vec<morloc_runtime_types::packet::SubpacketEntry>,
    pub(crate) element_count: u64,
    /// Where the last complete sub-packet ends.
    pub(crate) end: u64,
    /// The file has a final footer and its index and count equal these.
    pub(crate) footer_agrees: bool,
}

/// Walk the complete sub-packets of a parsed stream, up to its footer when
/// it has a final one and otherwise to the end of its data, counting each
/// sub-packet's elements, and compare a final footer's index with the walk.
/// The footer's index is the writer's claim; the walk is what the file holds.
pub(crate) fn walked_index(
    path: &str,
    parsed: &ParsedStreamFile,
    mmap_ptr: AbsPtr,
    mmap_size: u64,
) -> Result<WalkedIndex, MorlocError> {
    if parsed.is_data_packet {
        return Ok(WalkedIndex {
            entries: parsed.subpacket_entries.clone(),
            element_count: parsed.element_count,
            end: parsed.data_end,
            footer_agrees: false,
        });
    }
    let (entries, element_count, end) =
        walk_subpackets(mmap_ptr, mmap_size, parsed.body_start, parsed.data_end)
            .map_err(|e| MorlocError::Packet(format!("file '{path}': {e}")))?;
    let footer_agrees = parsed.final_footer
        && end == parsed.data_end
        && element_count == parsed.element_count
        && entries == parsed.subpacket_entries;
    Ok(WalkedIndex { entries, element_count, end, footer_agrees })
}

/// `walked_index` for a reader that trusts the index: a final footer that
/// disagrees with the sub-packets is a corrupt file.
pub(crate) fn verified_index(
    path: &str,
    parsed: &ParsedStreamFile,
    mmap_ptr: AbsPtr,
    mmap_size: u64,
) -> Result<WalkedIndex, MorlocError> {
    let w = walked_index(path, parsed, mmap_ptr, mmap_size)?;
    if parsed.footer_damaged || (parsed.final_footer && !w.footer_agrees) {
        return Err(MorlocError::Packet(format!(
            "file '{path}' has a corrupt sub-packet index: its footer does not match its \
             sub-packets. Open it as IStream to drain forward."
        )));
    }
    Ok(w)
}

/// The complete sub-packets in `[body_start, data_end)` with their element
/// counts, and where the last of them ends.
fn walk_subpackets(
    mmap_ptr: AbsPtr,
    mmap_size: u64,
    body_start: u64,
    data_end: u64,
) -> Result<(Vec<morloc_runtime_types::packet::SubpacketEntry>, u64, u64), MorlocError> {
    let data_end = data_end.min(mmap_size);
    let scan = forward_scan_subpackets(mmap_ptr, data_end, body_start)?;
    // SAFETY: the mapping covers mmap_size bytes; reads stop at data_end.
    let file = unsafe { std::slice::from_raw_parts(mmap_ptr as *const u8, data_end as usize) };
    let mut total = 0u64;
    let mut entries = Vec::with_capacity(scan.subpacket_offsets.len());
    for offset in scan.subpacket_offsets {
        let elem_count = morloc_runtime_types::compression::subpacket_elem_count(file, offset)?;
        total = total.checked_add(elem_count)
            .ok_or_else(|| MorlocError::Packet("the sub-packets' element counts overflow".into()))?;
        entries.push(morloc_runtime_types::packet::SubpacketEntry { offset, elem_count });
    }
    Ok((entries, total, body_start + scan.bytes_scanned))
}

/// Push a sub-packet offset into the diag's tail-window. The window is
/// length-prefixed; once full, slide forward by overwriting the oldest.
///
/// Manipulates the packed struct via local copies because `StreamDiag`
/// is `#[repr(C, packed)]` -- direct field references are unaligned.
pub(crate) fn push_tail_window(d: &mut StreamDiag, offset: u64) {
    let cap = morloc_runtime_types::packet::STREAM_DIAG_TAIL_MAX as u32;
    let len = d.tail_len;
    if len < cap {
        let mut tail = d.tail;
        tail[len as usize] = offset;
        d.tail = tail;
        d.tail_len = len + 1;
    } else {
        let mut tail = d.tail;
        for i in 1..cap as usize {
            tail[i - 1] = tail[i];
        }
        tail[cap as usize - 1] = offset;
        d.tail = tail;
    }
}

pub(crate) fn unix_micros_now() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_micros() as u64)
        .unwrap_or(0)
}

/// A sub-packet ready to write: its header and metadata block, and its
/// payload kept where it already is.
///
/// The payload is the whole sub-packet but for a few hundred bytes, and at
/// level 0 it is the caller's buffer unchanged, so it is carried by
/// reference. Assembling one contiguous `Vec` instead would copy it -- and
/// the old shape copied it twice, once to own it and once to append it.
pub(crate) struct SubpacketBytes<'a> {
    pub(crate) head: Vec<u8>,
    pub(crate) payload: std::borrow::Cow<'a, [u8]>,
    /// Zero bytes written after an uncompressed payload, counted in the
    /// header's length, so the next sub-packet -- and so its payload,
    /// whose metadata block is padded too -- starts 8-byte aligned and
    /// a reader can use the mapped bytes in place.
    pub(crate) pad: usize,
    /// On-disk payload region size (post-compression if applicable).
    /// Tracked separately so diag counters see the true bytes written
    /// rather than the assembled packet length (which also carries
    /// the header + metadata block).
    pub(crate) compressed_payload_len: usize,
    /// The payload's size before compression.
    pub(crate) uncompressed_len: usize,
}

impl SubpacketBytes<'_> {
    pub(crate) fn len(&self) -> usize {
        self.head.len() + self.payload.len() + self.pad
    }
}

/// A sub-packet payload ready to frame: the bytes to write and, when they
/// are zstd frames, their index.
pub(crate) struct PreparedPayload<'a> {
    pub(crate) bytes: std::borrow::Cow<'a, [u8]>,
    pub(crate) frames: Option<Vec<morloc_runtime_types::packet::FrameEntry>>,
    pub(crate) uncompressed_len: usize,
}

/// The head (packet header and metadata block) of the sub-packet at `off`
/// carrying `schema_body` (NUL included) as its schema text, and the length
/// of the head it replaces; None when it already carries it.
pub(crate) fn subpacket_head_with_schema(
    mmap_ptr: AbsPtr,
    size: u64,
    off: u64,
    schema_body: &[u8],
) -> Result<Option<(Vec<u8>, u64)>, MorlocError> {
    use morloc_runtime_types::packet::{append_metadata_entry, iter_metadata, METADATA_TYPE_SCHEMA_STRING};
    let header = header_at(mmap_ptr, size, off)
        .ok_or_else(|| MorlocError::Packet(format!("sub-packet at {off} runs past the end of the file")))??;
    let head_len = PKT_HEADER_SIZE as u64 + { header.offset } as u64;
    if off.checked_add(head_len).is_none_or(|end| end > size) {
        return Err(MorlocError::Packet(format!("sub-packet at {off}: metadata runs past the end of the file")));
    }
    // SAFETY: the head lies inside the mapping (checked above).
    let head = unsafe { std::slice::from_raw_parts((mmap_ptr as *const u8).add(off as usize), head_len as usize) };
    let entries: Vec<(u8, &[u8])> = iter_metadata(&head[PKT_HEADER_SIZE..]).collect();
    if entries.iter().any(|&(kind, data)| kind == METADATA_TYPE_SCHEMA_STRING && data == schema_body) {
        return Ok(None);
    }
    let mut meta = append_metadata_entry(&[], METADATA_TYPE_SCHEMA_STRING, schema_body);
    for (kind, data) in entries {
        if kind != METADATA_TYPE_SCHEMA_STRING {
            meta = append_metadata_entry(&meta, kind, data);
        }
    }
    let mut out = head[..PKT_HEADER_SIZE].to_vec();
    let at = std::mem::offset_of!(PacketHeader, offset);
    let meta_len = u32::try_from(meta.len())
        .map_err(|_| MorlocError::Packet(format!("sub-packet at {off}: metadata over 4 GiB")))?;
    out[at..at + 4].copy_from_slice(&meta_len.to_le_bytes());
    out.extend_from_slice(&meta);
    Ok(Some((out, head_len)))
}

/// Assemble a `MORLOC_DATA_PACKET` around a prepared payload: build the
/// SCHEMA_STRING (+ FRAME_INDEX when compressed) metadata block and
/// prepend the 32-byte header. Returns the wire bytes ready to write to
/// any transport (disk pwrite, RPC send-into-SHM). Format-only work -- no
/// cursor, no diag, no I/O.
pub(crate) fn build_subpacket_bytes<'a>(
    schema_body: &[u8],
    prepared: PreparedPayload<'a>,
) -> Result<SubpacketBytes<'a>, MorlocError> {
    use morloc_runtime_types::packet::{
        PacketHeader, METADATA_TYPE_SCHEMA_STRING, METADATA_TYPE_FRAME_INDEX,
        METADATA_BLOCK_ALIGNMENT, PACKET_COMPRESSION_NONE, PACKET_COMPRESSION_ZSTD,
    };
    let uncompressed_len = prepared.uncompressed_len;
    let final_payload = prepared.bytes;
    let (compression_byte, frame_index_body) = match &prepared.frames {
        None => (PACKET_COMPRESSION_NONE, None),
        Some(frames) => (
            PACKET_COMPRESSION_ZSTD,
            Some(crate::packet::encode_frame_index_entry(frames)),
        ),
    };
    let base_meta = crate::packet::append_metadata_entry(
        &[], METADATA_TYPE_SCHEMA_STRING, schema_body,
    );
    let meta_unpadded = match &frame_index_body {
        Some(body) => crate::packet::append_metadata_entry(
            &base_meta, METADATA_TYPE_FRAME_INDEX, body,
        ),
        None => base_meta,
    };
    let padded_meta_len = meta_unpadded.len()
        .div_ceil(METADATA_BLOCK_ALIGNMENT)
        * METADATA_BLOCK_ALIGNMENT;
    let mut meta = meta_unpadded;
    meta.resize(padded_meta_len, 0);
    // SOURCE_MESG: the packet body is the voidstar bytes themselves.
    // The file-OStream reader ignores the source byte and dispatches
    // on the payload directly; the stdio reader routes through the
    // generic `get_morloc_data_packet_value`, which reads a leading
    // relptr on SOURCE_RPTR -- catastrophic when the payload is raw
    // voidstar bytes rather than an SHM pointer.
    let pad = if compression_byte == PACKET_COMPRESSION_NONE {
        final_payload.len().next_multiple_of(8) - final_payload.len()
    } else {
        0
    };
    let mut hdr = PacketHeader::data_mesg(
        morloc_runtime_types::packet::PACKET_FORMAT_VOIDSTAR,
        (final_payload.len() + pad) as u64,
    );
    hdr.offset = padded_meta_len as u32;
    let mut hdr_bytes = hdr.to_bytes();
    hdr_bytes[15] = compression_byte;

    let compressed_payload_len = final_payload.len();
    let mut head = Vec::with_capacity(hdr_bytes.len() + meta.len());
    head.extend_from_slice(&hdr_bytes);
    head.extend_from_slice(&meta);
    Ok(SubpacketBytes { head, payload: final_payload, pad, compressed_payload_len, uncompressed_len })
}

/// Record a completed sub-packet flush into a slot's `StreamDiag`.
/// Reads the packed struct into an aligned stack copy, updates every
/// counter in one place, then writes it back -- one `read_unaligned`
/// plus one `write_unaligned` per flush regardless of how many fields
/// change. Pass `tail_offset` when the sub-packet has a stable on-disk
/// position to record in the tail window (disk writers); pass `None`
/// for transports without one (RPC).
pub(crate) unsafe fn record_subpacket_flush(
    diag_ptr: *mut StreamDiag,
    uncompressed: u64,
    compressed: u64,
    tail_offset: Option<u64>,
) {
    let mut d = std::ptr::read_unaligned(diag_ptr);
    d.subpacket_count += 1;
    d.bytes_compressed_total += compressed;
    d.bytes_uncompressed_total += uncompressed;
    if uncompressed > d.largest_packet_uncompressed {
        d.largest_packet_uncompressed = uncompressed;
        d.largest_packet_idx = d.subpacket_count - 1;
    }
    let now_us = unix_micros_now();
    if d.first_flush_time == 0 { d.first_flush_time = now_us; }
    d.last_flush_time = now_us;
    if let Some(off) = tail_offset {
        push_tail_window(&mut d, off);
    }
    std::ptr::write_unaligned(diag_ptr, d);
}

/// Debug-only guard: the writer's declared element count must equal
/// the count already stamped into the payload's Array header
/// (first 8 bytes = `Array.size`). Divergence would desync the
/// footer's per-sub-packet counts from the on-disk sub-packet payloads.
/// No-op in release builds.
#[inline]
pub(crate) fn debug_assert_payload_elem_count(elem_count: u64, payload: &[u8], site: &str) {
    if cfg!(debug_assertions) {
        let payload_count = if payload.len() < 8 {
            0
        } else {
            u64::from_le_bytes(payload[..8].try_into().unwrap())
        };
        assert_eq!(
            elem_count, payload_count,
            "{}: caller elem_count = {} but payload Array.size = {}",
            site, elem_count, payload_count,
        );
    }
}

/// `e`, with a closed pipe as the IO error `EPIPE`.
pub(crate) fn pipe_closed_as_io(e: MorlocError) -> MorlocError {
    match e {
        MorlocError::PipeClosed => MorlocError::Io(std::io::Error::from_raw_os_error(libc::EPIPE)),
        e => e,
    }
}

/// `pwrite_all`: positional write that loops past EINTR / partials.
pub(crate) fn pwrite_all_fd(fd: i32, mut buf: &[u8], mut offset: u64) -> Result<(), MorlocError> {
    while !buf.is_empty() {
        let n = unsafe {
            libc::pwrite(
                fd,
                buf.as_ptr() as *const libc::c_void,
                buf.len(),
                offset as libc::off_t,
            )
        };
        if n < 0 {
            let e = std::io::Error::last_os_error();
            if e.kind() == std::io::ErrorKind::Interrupted { continue; }
            return Err(MorlocError::Io(e));
        }
        if n == 0 {
            return Err(MorlocError::Other("pwrite_all_fd: zero-byte write".into()));
        }
        buf = &buf[n as usize..];
        offset += n as u64;
    }
    Ok(())
}

/// Write `parts` back to back at `offset`, as one system call where the
/// platform has one.
pub(crate) fn pwritev_all_fd(fd: i32, parts: &[&[u8]], offset: u64) -> Result<(), MorlocError> {
    #[cfg(target_os = "linux")]
    {
        let mut iov: Vec<libc::iovec> = parts
            .iter()
            .filter(|p| !p.is_empty())
            .map(|p| libc::iovec { iov_base: p.as_ptr() as *mut libc::c_void, iov_len: p.len() })
            .collect();
        let mut first = 0usize;
        let mut offset = offset;
        while first < iov.len() {
            // SAFETY: every iovec names a live slice of `parts`.
            let n = unsafe { libc::pwritev(fd, iov[first..].as_ptr(), (iov.len() - first) as libc::c_int, offset as libc::off_t) };
            if n < 0 {
                let e = std::io::Error::last_os_error();
                if e.kind() == std::io::ErrorKind::Interrupted { continue; }
                return Err(MorlocError::Io(e));
            }
            if n == 0 {
                return Err(MorlocError::Other("pwritev_all_fd: zero-byte write".into()));
            }
            let mut n = n as usize;
            offset += n as u64;
            while first < iov.len() && n >= iov[first].iov_len {
                n -= iov[first].iov_len;
                first += 1;
            }
            if first < iov.len() {
                // SAFETY: n < iov_len, so the advanced base stays in its slice.
                iov[first].iov_base = unsafe { (iov[first].iov_base as *mut u8).add(n) } as *mut libc::c_void;
                iov[first].iov_len -= n;
            }
        }
        Ok(())
    }
    #[cfg(not(target_os = "linux"))]
    {
        let mut offset = offset;
        for p in parts {
            pwrite_all_fd(fd, p, offset)?;
            offset += p.len() as u64;
        }
        Ok(())
    }
}

/// Copy `count` bytes from `src_fd[src_off..src_off+count]` to
/// `dest_fd[dest_off..]` using `sendfile()` for zero-copy via the
/// kernel pagecache. Loops past EINTR + partial transfers; advances
/// dest_fd's file offset by the bytes written.
///
/// Used by `@concat` to glue stream files together without crossing
/// the data through userspace.
///
/// The non-Linux path falls back to a userspace `pread`/`write` loop:
/// BSD `sendfile` is socket-oriented and can't do file-to-file, and
/// `fcopyfile` doesn't accept a subrange. Correctness is preserved;
/// only the zero-copy fast path is lost off Linux.
pub(crate) fn sendfile_range(
    dest_fd: i32, src_fd: i32,
    src_off: u64, count: u64, dest_off: u64,
) -> Result<(), MorlocError> {
    // sendfile writes at dest_fd's current file offset; seek to where
    // we want this slice to land. lseek is also needed when the caller
    // mixed pwrite and sendfile on the same fd, since pwrite leaves the
    // file offset untouched.
    let s = unsafe {
        libc::lseek(dest_fd, dest_off as libc::off_t, libc::SEEK_SET)
    };
    if s < 0 {
        return Err(MorlocError::Io(std::io::Error::last_os_error()));
    }

    #[cfg(target_os = "linux")]
    {
        let mut offset = src_off as libc::off_t;
        let mut remaining = count;
        while remaining > 0 {
            let n = unsafe {
                libc::sendfile(dest_fd, src_fd, &mut offset, remaining as libc::size_t)
            };
            if n < 0 {
                let e = std::io::Error::last_os_error();
                if e.kind() == std::io::ErrorKind::Interrupted { continue; }
                return Err(MorlocError::Io(e));
            }
            if n == 0 {
                return Err(MorlocError::Other(
                    "sendfile_range: zero-byte transfer (source truncated?)".into(),
                ));
            }
            remaining = remaining.saturating_sub(n as u64);
        }
        Ok(())
    }

    #[cfg(not(target_os = "linux"))]
    {
        let mut buf = [0u8; 64 * 1024];
        let mut src_pos = src_off;
        let mut remaining = count;
        while remaining > 0 {
            let want = std::cmp::min(remaining as usize, buf.len());
            let n = unsafe {
                libc::pread(
                    src_fd,
                    buf.as_mut_ptr() as *mut libc::c_void,
                    want,
                    src_pos as libc::off_t,
                )
            };
            if n < 0 {
                let e = std::io::Error::last_os_error();
                if e.kind() == std::io::ErrorKind::Interrupted { continue; }
                return Err(MorlocError::Io(e));
            }
            if n == 0 {
                return Err(MorlocError::Other(
                    "sendfile_range: zero-byte transfer (source truncated?)".into(),
                ));
            }
            let got = n as usize;
            crate::utility::write_all_to_fd(dest_fd, &buf[..got]).map_err(pipe_closed_as_io)?;
            src_pos += got as u64;
            remaining = remaining.saturating_sub(got as u64);
        }
        Ok(())
    }
}

#[cfg(test)]
mod footer_bounds_tests {
    use super::*;
    use morloc_runtime_types::packet::encode_stream_tail;

    /// A tail naming a footer shorter than a packet header is a corrupt file.
    #[test]
    fn a_footer_shorter_than_a_header_is_refused() {
        for footer_len in [1u32, 24, 31] {
            let mut file = vec![0u8; 40 + footer_len as usize];
            file.extend_from_slice(&encode_stream_tail(footer_len));
            let r = try_read_footer(file.as_mut_ptr(), file.len() as u64);
            assert!(r.is_err(), "footer length {footer_len}: {:?}", r.map(|f| f.is_some()));
        }
    }
}

#[cfg(test)]
pub(crate) mod index_tests {
    use super::*;
    use morloc_runtime_types::packet::{
        make_stream_header_block, StreamDiag as TStreamDiag, METADATA_HEADER_MAGIC, METADATA_TYPE_SCHEMA_STRING,
        PACKET_FORMAT_VOIDSTAR as VOIDSTAR,
    };
    use morloc_runtime_types::schema::{schema_to_string, Schema as TSchema, SerialType as TSerialType};
    use morloc_runtime_types::shm_types::{encode_relptr, Array as ShmArray};

    /// Build a single voidstar DATA sub-packet for `[i64]` containing
    /// `values`. The payload layout is:
    ///   - 16 B Array { size: usize, data: RelPtr -> offset 16 }
    ///   - 8 * len bytes of contiguous i64 element data
    /// Metadata block carries the element-type schema string "ai8"
    /// (Array of Sint64).
    pub(crate) fn build_int_voidstar_subpacket(values: &[i64]) -> Vec<u8> {
        // Element schema = Array Sint64. The metadata's schema string
        // describes the sub-packet's payload type, which is [a].
        let mut elem_inner = TSchema::primitive(TSerialType::Sint64);
        elem_inner.width = 8;
        let array_schema = TSchema {
            serial_type: TSerialType::Array,
            size: 1,
            width: std::mem::size_of::<ShmArray>(),
            offsets: Vec::new(),
            hint: None,
            parameters: vec![elem_inner],
            keys: Vec::new(),
            name: None,
            storage: None,
        };
        let schema_str = schema_to_string(&array_schema).unwrap();
        let schema_bytes = schema_str.as_bytes();
        let schema_len = schema_bytes.len() + 1; // null terminator

        let meta_header_size = 8usize; // mmh+type+size
        let raw_meta_len = meta_header_size + schema_len;
        let padded_meta_len = raw_meta_len.div_ceil(morloc_runtime_types::packet::METADATA_BLOCK_ALIGNMENT) * morloc_runtime_types::packet::METADATA_BLOCK_ALIGNMENT;

        // Payload: 16 B Array struct + 8 B * N elements
        let payload_size = 16 + 8 * values.len();
        let mut payload = vec![0u8; payload_size];

        // size (usize / u64 on 64-bit)
        payload[0..8].copy_from_slice(&(values.len() as u64).to_le_bytes());
        // data: buffer-relative relptr pointing at offset 16
        let data_relptr = encode_relptr(0, 16);
        payload[8..16].copy_from_slice(&(data_relptr as i64).to_le_bytes());
        // element data
        for (i, &v) in values.iter().enumerate() {
            let off = 16 + 8 * i;
            payload[off..off + 8].copy_from_slice(&v.to_le_bytes());
        }

        // Header: DATA + MESG + VOIDSTAR. The IFile walker rejects
        // non-voidstar sub-packets, so set format explicitly.
        let mut hdr = PacketHeader::data_mesg(VOIDSTAR, payload_size as u64);
        hdr.offset = padded_meta_len as u32;
        let mut packet = hdr.to_bytes().to_vec();

        // Metadata block: schema string.
        let mut meta = vec![0u8; padded_meta_len];
        meta[0..3].copy_from_slice(&METADATA_HEADER_MAGIC);
        meta[3] = METADATA_TYPE_SCHEMA_STRING;
        meta[4..8].copy_from_slice(&(schema_len as u32).to_le_bytes());
        meta[8..8 + schema_bytes.len()].copy_from_slice(schema_bytes);
        // null terminator at meta[8 + schema_bytes.len()] is already 0.

        packet.extend_from_slice(&meta);
        packet.extend_from_slice(&payload);
        packet
    }

    // A stream header carries the list-shaped value schema `[a]`, not the
    // bare element `a`. Production always builds it from the parsed `[a]`
    // (open_ostream/open_stdio enforce Array via reject_non_list_stream_schema);
    // tests must mirror that so the header is well-formed. The `a` prefix is
    // the Array schema-string form.
    pub(crate) fn list_schema(elem: &TSchema) -> TSchema {
        morloc_runtime_types::schema::parse_schema(&format!(
            "a{}",
            morloc_runtime_types::schema::schema_to_string(elem).unwrap(),
        )).unwrap()
    }

    pub(crate) fn stream_file_with_index(
        edit: impl FnOnce(&mut Vec<morloc_runtime_types::packet::SubpacketEntry>, &mut u64),
    ) -> Vec<u8> {
        let elem_schema = morloc_runtime_types::schema::parse_schema("i8").unwrap();
        let mut out = make_stream_header_block(&crate::test_support::root_of(&list_schema(&elem_schema))).unwrap();
        let mut entries = Vec::new();
        let mut element_count = 0u64;
        for values in [&[1i64, 2][..], &[3i64][..]] {
            entries.push(morloc_runtime_types::packet::SubpacketEntry {
                offset: out.len() as u64,
                elem_count: values.len() as u64,
            });
            out.extend_from_slice(&build_int_voidstar_subpacket(values));
            element_count += values.len() as u64;
        }
        edit(&mut entries, &mut element_count);
        let mut diag = TStreamDiag::new();
        diag.subpacket_count = entries.len() as u64;
        diag.element_count = element_count;
        out.extend_from_slice(&morloc_runtime_types::packet::final_footer_packet_as_given(
            &diag, &entries, morloc_runtime_types::packet::FOOTER_STATUS_CLOSED,
        ).unwrap());
        out
    }

    fn parse_bytes(mut bytes: Vec<u8>) -> Result<ParsedStreamFile, MorlocError> {
        let size = bytes.len() as u64;
        parse_stream_file("t.idx", bytes.as_mut_ptr(), size)
    }

    #[test]
    fn a_well_formed_index_opens() {
        let parsed = parse_bytes(stream_file_with_index(|_, _| {})).unwrap();
        assert!(parsed.final_footer);
        assert_eq!(parsed.element_count, 3);
        assert_eq!(parsed.subpacket_entries.len(), 2);
    }

    fn assert_read_by_scan(bytes: Vec<u8>) {
        let parsed = parse_bytes(bytes).ok().unwrap();
        assert!(!parsed.final_footer, "a corrupt index was trusted");
        assert_eq!(parsed.subpacket_entries.len(), 2);
        assert_eq!(parsed.element_count, 3);
    }

    #[test]
    fn an_index_out_of_order_is_not_trusted() {
        assert_read_by_scan(stream_file_with_index(|e, _| e.swap(0, 1)));
    }

    #[test]
    fn an_index_entry_before_the_body_is_not_trusted() {
        assert_read_by_scan(stream_file_with_index(|e, _| e[0].offset = 0));
    }

    #[test]
    fn an_index_entry_past_the_footer_is_not_trusted() {
        assert_read_by_scan(stream_file_with_index(|e, _| e[1].offset = 1 << 40));
    }

    #[test]
    fn an_index_entry_inside_the_previous_sub_packet_is_not_trusted() {
        assert_read_by_scan(stream_file_with_index(|e, _| e[1].offset = e[0].offset + 40));
    }

    fn index_walk_error(mut bytes: Vec<u8>) -> String {
        let size = bytes.len() as u64;
        let ptr = bytes.as_mut_ptr();
        let parsed = parse_stream_file("t.idx", ptr, size).unwrap();
        match crate::stream_format::verified_index("t.idx", &parsed, ptr, size) {
            Ok(_) => String::new(),
            Err(e) => e.to_string(),
        }
    }

    #[test]
    fn an_ifile_refuses_permuted_counts() {
        let msg = index_walk_error(stream_file_with_index(|e, _| {
            let c = e[0].elem_count;
            e[0].elem_count = e[1].elem_count;
            e[1].elem_count = c;
        }));
        assert!(msg.contains("corrupt sub-packet index"), "{msg}");
    }

    #[test]
    fn an_ifile_refuses_an_index_that_skips_the_first_sub_packet() {
        let msg = index_walk_error(stream_file_with_index(|e, n| {
            *n -= e[0].elem_count;
            e.remove(0);
        }));
        assert!(msg.contains("corrupt sub-packet index"), "{msg}");
    }

    #[test]
    fn an_ifile_refuses_an_index_that_skips_the_last_sub_packet() {
        let msg = index_walk_error(stream_file_with_index(|e, n| {
            *n -= e[1].elem_count;
            e.pop();
        }));
        assert!(msg.contains("corrupt sub-packet index"), "{msg}");
    }

    #[test]
    fn index_counts_that_disagree_with_the_footer_are_not_trusted() {
        assert_read_by_scan(stream_file_with_index(|_, n| *n += 1));
    }
}
