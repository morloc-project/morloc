//! C ABI wrappers for packet functions.

use std::ffi::{c_char, c_void, CStr};
use std::ptr;

use crate::cschema::CSchema;
use crate::error::{clear_errmsg, set_errmsg, MorlocError};
use crate::intrinsics::wrap_c_call;
use crate::packet::*;
use crate::shm::{self, AbsPtr, RelPtr};

/// Matches C `morloc_call_t` layout.
#[repr(C)]
pub struct MorlocCall {
    pub midx: u32,
    pub args: *mut *mut u8,
    pub nargs: usize,
    pub owns_args: i32,
}

pub(crate) unsafe fn read_morloc_packet_header(msg: *const u8) -> Result<*mut PacketHeader, MorlocError> {
    if msg.is_null() {
        return Err(MorlocError::Other("Cannot make packet from NULL pointer".into()));
    }
    let header = &*(msg as *const PacketHeader);
    if !header.is_valid() {
        return Err(MorlocError::Packet("Malformed morloc packet".into()));
    }
    if header.is_data() {
        if let Some(e) = morloc_runtime_types::packet::retired_format(header.command.data.format) {
            return Err(e);
        }
    }
    let length = header.length;
    if length > (isize::MAX as u64) - 32 - u64::from(u32::MAX) {
        return Err(MorlocError::Packet(format!(
            "a packet header claims a {length}-byte payload, more than any packet can hold"
        )));
    }
    Ok(msg as *mut PacketHeader)
}

pub(crate) unsafe fn packet_is_ping(packet: *const u8, errmsg: *mut *mut c_char) -> bool {
    wrap_c_call(errmsg, false, || Ok((*read_morloc_packet_header(packet)?).is_ping()))
}

pub(crate) unsafe fn packet_is_local_call(packet: *const u8, errmsg: *mut *mut c_char) -> bool {
    wrap_c_call(errmsg, false, || Ok((*read_morloc_packet_header(packet)?).is_local_call()))
}

pub(crate) unsafe fn packet_is_remote_call(packet: *const u8, errmsg: *mut *mut c_char) -> bool {
    wrap_c_call(errmsg, false, || Ok((*read_morloc_packet_header(packet)?).is_remote_call()))
}

pub(crate) unsafe fn morloc_packet_size_from_header(
    header: *const PacketHeader,
) -> usize {
    if header.is_null() { return 0; }
    PKT_HEADER_SIZE + (*header).offset as usize + (*header).length as usize
}

pub(crate) unsafe fn morloc_packet_size(
    packet: *const u8,
    errmsg: *mut *mut c_char,
) -> usize {
    wrap_c_call(errmsg, 0, || Ok(morloc_packet_size_from_header(read_morloc_packet_header(packet)?)))
}

/// Finish with a reply received over a socket: give back the shared-memory
/// reference its sender donated, if it names a block, and free the packet.
pub(crate) unsafe fn release_received_packet(packet: *mut u8) {
    if packet.is_null() {
        return;
    }
    match packet_rptr_block(packet) {
        Ok(Some(block)) => {
            let _ = shm::shfree(block);
        }
        Ok(None) => {}
        Err(e) => report_refused_release(&e),
    }
    libc::free(packet as *mut c_void);
}

// SHM-13: a release through a refused packet gives back nothing; the slip is
// reported, and lost shared memory ends the process (SHM-17).
pub(crate) fn report_refused_release(e: &MorlocError) {
    crate::shm::exit_if_shared_memory_lost(&e.to_string());
    eprintln!("morloc: a release was refused: {e}");
}

/// A copy of `packet` a pool can return as its own result when the result
/// is one of its arguments, unchanged. A packet naming a shared-memory
/// block gets a reference of its own, and `block_out` receives the block
/// for the pool's tracker (null when the packet names none).
pub(crate) unsafe fn morloc_dup_packet(
    packet: *const u8,
    block_out: *mut *mut c_void,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);
    if !block_out.is_null() {
        *block_out = ptr::null_mut();
    }
    let header = match read_morloc_packet_header(packet) {
        Ok(h) => h,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return ptr::null_mut();
        }
    };
    let size = morloc_packet_size_from_header(header);
    let source = (*header).command.data.source;
    if source != PACKET_SOURCE_MESG && source != PACKET_SOURCE_FILE && source != PACKET_SOURCE_RPTR {
        set_errmsg(errmsg, &MorlocError::Packet(format!(
            "cannot return an argument packet of unknown source 0x{source:02x} unchanged"
        )));
        return ptr::null_mut();
    }
    let block = match packet_rptr_block(packet)
        .and_then(|b| b.map_or(Ok(ptr::null_mut()), |b| shm::shincref(b).map(|()| b)))
    {
        Ok(b) => b,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return ptr::null_mut();
        }
    };
    let copy = libc::malloc(size) as *mut u8;
    if copy.is_null() {
        if !block.is_null() {
            let _ = shm::release(block);
        }
        set_errmsg(errmsg, &MorlocError::Other("morloc_dup_packet: out of memory".into()));
        return ptr::null_mut();
    }
    ptr::copy_nonoverlapping(packet, copy, size);
    if !block_out.is_null() {
        *block_out = block as *mut c_void;
    }
    copy
}

pub(crate) unsafe fn return_ping(
    packet: *const u8,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);
    if !packet_is_ping(packet, errmsg) {
        if (*errmsg).is_null() {
            set_errmsg(errmsg, &MorlocError::Packet("Not a ping packet".into()));
        }
        return ptr::null_mut();
    }
    let size = morloc_packet_size(packet, errmsg);
    if size == 0 { return ptr::null_mut(); }
    let buf = libc::calloc(size, 1) as *mut u8;
    if buf.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("Failed to allocate ping response".into()));
        return ptr::null_mut();
    }
    ptr::copy_nonoverlapping(packet, buf, size);
    // NET-7: the echo must not claim the callee keeps the connection; a
    // callee that keeps sets the bit on its reply itself.
    crate::ipc_ffi::take_keep_bit(buf);
    buf
}

/// Build metadata section: metadata header + schema string, padded to METADATA_BLOCK_ALIGNMENT.
/// Returns (metadata_buffer, padded_length), or (null, 0) if schema is
/// null; None, with the reason printed, when the schema is not a root.
///
/// # Safety
/// `schema` must be null or a valid CSchema pointer.
unsafe fn build_schema_metadata(schema: *const CSchema) -> Option<(*mut u8, usize)> {
    if schema.is_null() {
        return Some((ptr::null_mut(), 0));
    }
    match CSchema::root(schema) {
        Ok(root) => Some(build_schema_metadata_text(root.text())),
        Err(e) => {
            eprintln!("morloc: a packet was not built: {e}");
            None
        }
    }
}

/// The runtime's form of a schema, converted once per schema (INIT-3); a
/// null schema is Nil.
///
/// # Safety
/// `schema` must be null or valid for the result's lifetime.
pub(crate) unsafe fn rust_schema<'a>(schema: *const CSchema) -> std::borrow::Cow<'a, crate::schema::Schema> {
    if schema.is_null() {
        std::borrow::Cow::Owned(CSchema::to_rust(schema))
    } else {
        std::borrow::Cow::Borrowed(CSchema::tree(schema))
    }
}

/// The metadata text of a schema: its root's text (FMT-12), or None for a
/// null schema.
///
/// # Safety
/// As [`rust_schema`].
#[track_caller]
pub(crate) unsafe fn schema_text<'a>(schema: *const CSchema) -> Result<Option<&'a str>, MorlocError> {
    if schema.is_null() {
        Ok(None)
    } else {
        CSchema::root(schema).map(|r| Some(r.text()))
    }
}

/// The text a data packet's header names: its root's (FMT-12). A null
/// schema names no type, so a writer given one is a binding defect.
///
/// # Safety
/// As [`rust_schema`].
#[track_caller]
pub(crate) unsafe fn root_text<'a>(schema: *const CSchema) -> Result<&'a str, MorlocError> {
    if schema.is_null() {
        let at = std::panic::Location::caller();
        return Err(MorlocError::Schema(format!(
            "internal error at {at}: a null schema has no text, and a data packet names its type"
        )));
    }
    CSchema::root(schema).map(|r| r.text())
}

unsafe fn build_schema_metadata_text(schema_str: &str) -> (*mut u8, usize) {
    let schema_bytes = schema_str.as_bytes();
    let schema_len = schema_bytes.len() + 1; // +1 for null terminator
    let meta_header_size = 8; // sizeof(morloc_metadata_header_t)
    let raw_meta_len = meta_header_size + schema_len;
    let padded_meta_len = raw_meta_len.div_ceil(METADATA_BLOCK_ALIGNMENT) * METADATA_BLOCK_ALIGNMENT;

    let metadata = libc::calloc(padded_meta_len, 1) as *mut u8;
    if metadata.is_null() {
        return (ptr::null_mut(), 0);
    }

    *metadata = b'm';
    *metadata.add(1) = b'm';
    *metadata.add(2) = b'h';
    *metadata.add(3) = METADATA_TYPE_SCHEMA_STRING;
    *(metadata.add(4) as *mut u32) = schema_len as u32;

    ptr::copy_nonoverlapping(schema_bytes.as_ptr(), metadata.add(meta_header_size), schema_bytes.len());
    // Null terminator already zeroed by calloc

    (metadata, padded_meta_len)
}

/// Generic data packet builder.
///
/// # Safety
/// If non-null, `data` must point to `data_length` readable bytes.
/// If non-null, `metadata` must point to `metadata_length` readable bytes.
unsafe fn make_data_packet_raw(
    data: *const u8,
    data_length: usize,
    metadata: *const u8,
    metadata_length: usize,
    src: u8,
    fmt: u8,
    cmpr: u8,
    encr: u8,
    status: u8,
) -> *mut u8 {
    let total = PKT_HEADER_SIZE + metadata_length + data_length;
    let packet = libc::calloc(total, 1) as *mut u8;
    if packet.is_null() { return ptr::null_mut(); }

    // Build command
    let cmd = CommandData {
        cmd_type: PACKET_TYPE_DATA,
        source: src,
        format: fmt,
        compression: cmpr,
        encryption: encr,
        status,
        generation: [0; 2],
    };
    let header = PacketHeader {
        magic: PACKET_MAGIC,
        plain: THIS_PLAIN,
        version: THIS_VERSION,
        flavor: DEFAULT_FLAVOR,
        mode: DEFAULT_MODE,
        command: PacketCommand { data: cmd },
        offset: metadata_length as u32,
        length: data_length as u64,
    };
    let hdr_bytes = header.to_bytes();
    ptr::copy_nonoverlapping(hdr_bytes.as_ptr(), packet, PKT_HEADER_SIZE);

    if !metadata.is_null() && metadata_length > 0 {
        ptr::copy_nonoverlapping(metadata, packet.add(PKT_HEADER_SIZE), metadata_length);
    }
    if !data.is_null() && data_length > 0 {
        ptr::copy_nonoverlapping(data, packet.add(PKT_HEADER_SIZE + metadata_length), data_length);
    }

    packet
}

/// Generic data packet with schema metadata.
unsafe fn make_data_packet_with_schema(
    data: *const u8,
    data_length: usize,
    schema: *const CSchema,
    src: u8,
    fmt: u8,
    cmpr: u8,
    encr: u8,
    status: u8,
) -> *mut u8 {
    let Some((metadata, metadata_length)) = build_schema_metadata(schema) else { return ptr::null_mut() };
    packet_with_metadata(data, data_length, metadata, metadata_length, src, fmt, cmpr, encr, status)
}

/// [`make_data_packet_with_schema`] for a schema already converted.
unsafe fn make_data_packet_with_schema_rs(
    data: *const u8,
    data_length: usize,
    meta: Option<&str>,
    src: u8,
    fmt: u8,
    cmpr: u8,
    encr: u8,
    status: u8,
) -> *mut u8 {
    let (metadata, metadata_length) = meta.map_or((ptr::null_mut(), 0), |text| build_schema_metadata_text(text));
    packet_with_metadata(data, data_length, metadata, metadata_length, src, fmt, cmpr, encr, status)
}

/// Build the packet, then free the metadata buffer it was given.
#[allow(clippy::too_many_arguments)]
unsafe fn packet_with_metadata(
    data: *const u8,
    data_length: usize,
    metadata: *mut u8,
    metadata_length: usize,
    src: u8,
    fmt: u8,
    cmpr: u8,
    encr: u8,
    status: u8,
) -> *mut u8 {
    let result = make_data_packet_raw(
        data, data_length, metadata, metadata_length, src, fmt, cmpr, encr, status,
    );
    if !metadata.is_null() {
        libc::free(metadata as *mut c_void);
    }
    result
}

pub(crate) unsafe fn make_standard_data_packet(
    relptr: RelPtr,
    schema: *const CSchema,
) -> *mut u8 {
    reported_rptr_packet(relptr, schema, PACKET_FORMAT_VOIDSTAR)
}

pub(crate) unsafe fn make_arrow_data_packet(
    relptr: RelPtr,
    schema: *const CSchema,
) -> *mut u8 {
    reported_rptr_packet(relptr, schema, PACKET_FORMAT_ARROW)
}

// The C ABI builders have no errmsg; a refusal is printed so its reason is not lost.
unsafe fn reported_rptr_packet(relptr: RelPtr, schema: *const CSchema, format: u8) -> *mut u8 {
    make_rptr_data_packet(relptr, schema, format).unwrap_or_else(|e| {
        crate::shm::exit_if_shared_memory_lost(&e.to_string());
        eprintln!("morloc: a reference packet was not built: {e}");
        ptr::null_mut()
    })
}

// SHM-13: the packet names the allocation the block at `relptr` holds now;
// refused when no held block begins there.
pub(crate) unsafe fn make_rptr_data_packet(relptr: RelPtr, schema: *const CSchema, format: u8) -> Result<*mut u8, MorlocError> {
    make_rptr_data_packet_rs(relptr, schema_text(schema)?, format)
}

// SHM-13: as make_rptr_data_packet.
pub(crate) unsafe fn make_rptr_data_packet_rs(relptr: RelPtr, meta: Option<&str>, format: u8) -> Result<*mut u8, MorlocError> {
    let abs = shm::rel2abs(relptr)?;
    let shm::BlockState::Held(generation @ 1..) = shm::block_state(abs) else {
        return Err(MorlocError::Shm(
            "a reference packet was asked for an address no held shared-memory block begins at".into(),
        ));
    };
    let packet = make_data_packet_with_schema_rs(
        ptr::null(),
        std::mem::size_of::<RelPtr>(),
        meta,
        PACKET_SOURCE_RPTR,
        format,
        PACKET_COMPRESSION_NONE,
        PACKET_ENCRYPTION_NONE,
        PACKET_STATUS_PASS,
    );
    if packet.is_null() {
        return Err(MorlocError::Other("failed to allocate a reference packet".into()));
    }
    let header = &*(packet as *const PacketHeader);
    *(packet.add(PKT_HEADER_SIZE + header.offset as usize) as *mut RelPtr) = relptr;
    ptr::copy_nonoverlapping(generation.to_le_bytes().as_ptr(), packet.add(PKT_GENERATION_OFF), 2);
    Ok(packet)
}

// SHM-13: why a reference packet may not be read.
enum RptrRefusal {
    Unstamped,
    Unresolvable(MorlocError),
    Stale { stamp: u16, state: shm::BlockState },
}

impl RptrRefusal {
    fn into_error(self) -> MorlocError {
        match self {
            RptrRefusal::Unstamped => MorlocError::Shm("a reference packet records no block generation".into()),
            RptrRefusal::Unresolvable(e) => e,
            RptrRefusal::Stale { stamp, state } => {
                let what = match state {
                    shm::BlockState::Held(g) => format!("a block released and claimed again (now generation {g})"),
                    shm::BlockState::Unheld => "a block that was released".to_string(),
                    shm::BlockState::NoBlock => "no block (a stale or corrupt reference)".to_string(),
                };
                MorlocError::Shm(format!("a reference packet stamped with generation {stamp} names {what} in shared memory"))
            }
        }
    }
}

// SHM-13: the block a reference packet names, provided it is still the
// allocation the packet was made for.
unsafe fn rptr_check(packet: *const u8, payload: *const u8) -> Result<AbsPtr, RptrRefusal> {
    let stamp = u16::from_le_bytes([*packet.add(PKT_GENERATION_OFF), *packet.add(PKT_GENERATION_OFF + 1)]);
    if stamp == 0 {
        return Err(RptrRefusal::Unstamped);
    }
    let abs = shm::rel2abs(ptr::read_unaligned(payload as *const RelPtr)).map_err(RptrRefusal::Unresolvable)?;
    match shm::block_state(abs) {
        shm::BlockState::Held(g) if g == stamp => Ok(abs),
        state => Err(RptrRefusal::Stale { stamp, state }),
    }
}

unsafe fn checked_rptr_block(packet: *const u8, payload: *const u8) -> Result<AbsPtr, MorlocError> {
    rptr_check(packet, payload).map_err(RptrRefusal::into_error)
}

/// FILE-source indirection whose referenced file is itself a morloc
/// data packet (`PACKET_FORMAT_DATA`). The outer packet's `compression`
/// byte refers to the filename bytes (always NONE); the referenced
/// file carries its own header and compression byte.
pub(crate) unsafe fn make_data_indirection_packet(
    dat_filename: *const c_char,
    schema: *const CSchema,
) -> *mut u8 {
    if dat_filename.is_null() { return ptr::null_mut(); }
    let filename = CStr::from_ptr(dat_filename);
    let bytes = filename.to_bytes();
    make_data_packet_with_schema(
        bytes.as_ptr(),
        bytes.len(),
        schema,
        PACKET_SOURCE_FILE,
        PACKET_FORMAT_DATA,
        PACKET_COMPRESSION_NONE,
        PACKET_ENCRYPTION_NONE,
        PACKET_STATUS_PASS,
    )
}

/// A packet naming a file this program wrote: its cache, or a value one
/// pool hands another. Its metadata marks the file as the program's own, so
/// a reader treats it as a value the program built.
pub(crate) unsafe fn make_program_file_packet(
    filename: *const c_char,
    schema: *const CSchema,
    fmt: u8,
) -> *mut u8 {
    if filename.is_null() { return ptr::null_mut(); }
    let bytes = CStr::from_ptr(filename).to_bytes();
    let Some((metadata, metadata_length)) = build_schema_metadata(schema) else { return ptr::null_mut() };
    let existing: &[u8] = if metadata.is_null() { &[] } else { std::slice::from_raw_parts(metadata, metadata_length) };
    let meta = morloc_runtime_types::packet::append_metadata_entry(
        existing,
        morloc_runtime_types::packet::METADATA_TYPE_PROGRAM_FILE,
        &[],
    );
    if !metadata.is_null() {
        libc::free(metadata as *mut c_void);
    }
    make_data_packet_raw(
        bytes.as_ptr(),
        bytes.len(),
        meta.as_ptr(),
        meta.len(),
        PACKET_SOURCE_FILE,
        fmt,
        PACKET_COMPRESSION_NONE,
        PACKET_ENCRYPTION_NONE,
        PACKET_STATUS_PASS,
    )
}

/// A table argument that names its file; the receiving pool reads it.
pub(crate) unsafe fn make_table_file_packet(
    path: *const c_char,
    schema: *const CSchema,
) -> *mut u8 {
    if path.is_null() { return ptr::null_mut(); }
    let bytes = CStr::from_ptr(path).to_bytes();
    make_data_packet_with_schema(
        bytes.as_ptr(),
        bytes.len(),
        schema,
        PACKET_SOURCE_FILE,
        PACKET_FORMAT_ARROW,
        PACKET_COMPRESSION_NONE,
        PACKET_ENCRYPTION_NONE,
        PACKET_STATUS_PASS,
    )
}

/// A packet carrying `flat`, the flat voidstar form of a value of `schema`.
pub(crate) unsafe fn make_data_packet_from_flat(
    flat: *const u8,
    flat_size: usize,
    schema: *const CSchema,
) -> *mut u8 {
    make_data_packet_with_schema(
        flat,
        flat_size,
        schema,
        PACKET_SOURCE_MESG,
        PACKET_FORMAT_VOIDSTAR,
        PACKET_COMPRESSION_NONE,
        PACKET_ENCRYPTION_NONE,
        PACKET_STATUS_PASS,
    )
}

/// The schema string in a packet's metadata, or null when it has none.
pub(crate) unsafe fn read_schema_from_packet_meta(packet: *const u8) -> Result<*mut c_char, MorlocError> {
    let header = read_morloc_packet_header(packet)?;

    let offset = (*header).offset as usize;
    if offset < 8 { return Ok(ptr::null_mut()); } // no room for metadata header

    let meta_start = PKT_HEADER_SIZE;
    let meta_end = meta_start + offset;
    let mut pos = meta_start;
    while pos + 8 <= meta_end {
        if *packet.add(pos) == b'm' && *packet.add(pos + 1) == b'm' && *packet.add(pos + 2) == b'h' {
            let meta_type = *packet.add(pos + 3);
            let meta_size = std::ptr::read_unaligned(packet.add(pos + 4) as *const u32) as usize;
            if meta_type == METADATA_TYPE_SCHEMA_STRING {
                let body = pos + 8;
                if meta_size > meta_end - body
                    || !std::slice::from_raw_parts(packet.add(body), meta_size).contains(&0)
                {
                    return Err(MorlocError::Packet("a packet's schema metadata is not a string inside its metadata".into()));
                }
                return Ok(packet.add(body) as *mut c_char);
            }
            pos += 8 + meta_size;
        } else {
            break;
        }
    }
    Ok(ptr::null_mut())
}

pub(crate) unsafe fn make_fail_packet(
    failure_message: *const c_char,
) -> *mut u8 {
    if failure_message.is_null() { return ptr::null_mut(); }
    make_status_packet(CStr::from_ptr(failure_message).to_bytes(), PACKET_STATUS_FAIL)
}

/// A fail packet saying the call ended because its downstream reader
/// closed the pipe; a caller re-raises it rather than handing it to `@try`.
pub(crate) unsafe fn make_pipe_closed_packet(
    failure_message: *const c_char,
) -> *mut u8 {
    if failure_message.is_null() { return ptr::null_mut(); }
    make_status_packet(
        CStr::from_ptr(failure_message).to_bytes(),
        morloc_runtime_types::packet::PACKET_STATUS_PIPE_CLOSED,
    )
}

/// A fail packet saying a value could not be converted between languages; a
/// caller re-raises it rather than handing it to `@try` (FMT-15).
pub(crate) fn make_conversion_failure_packet(failure_message: &[u8]) -> *mut u8 {
    make_status_packet(failure_message, morloc_runtime_types::packet::PACKET_STATUS_CONVERSION_FAILED)
}

/// A fail packet saying a pool the call depended on ended (LIFE-5).
pub(crate) fn make_peer_died_packet(failure_message: &str) -> *mut u8 {
    make_status_packet(failure_message.as_bytes(), morloc_runtime_types::packet::PACKET_STATUS_PEER_DIED)
}

/// A text packet carrying `msg` with failure `status`.
fn make_status_packet(msg: &[u8], status: u8) -> *mut u8 {
    unsafe {
        make_data_packet_raw(
            msg.as_ptr(),
            msg.len(),
            ptr::null(),
            0,
            PACKET_SOURCE_MESG,
            PACKET_FORMAT_TEXT,
            PACKET_COMPRESSION_NONE,
            PACKET_ENCRYPTION_NONE,
            status,
        )
    }
}

pub(crate) unsafe fn morloc_packet_is_pipe_closed(packet: *const u8) -> bool {
    if packet.is_null() { return false; }
    read_morloc_packet_header(packet).is_ok_and(|h| (*h).is_pipe_closed())
}

pub(crate) unsafe fn morloc_packet_is_conversion_failure(packet: *const u8) -> bool {
    if packet.is_null() { return false; }
    read_morloc_packet_header(packet).is_ok_and(|h| (*h).is_conversion_failure())
}

pub(crate) unsafe fn get_morloc_data_packet_error_message(
    data: *const u8,
    errmsg: *mut *mut c_char,
) -> *mut c_char {
    wrap_c_call(errmsg, ptr::null_mut(), || {
        let header = read_morloc_packet_header(data)?;
        if !(*header).is_fail() {
            return Ok(ptr::null_mut());
        }
        let payload_start = PKT_HEADER_SIZE + (*header).offset as usize;
        let payload_len = (*header).length as usize;
        let buf = libc::calloc(payload_len + 1, 1) as *mut c_char;
        if buf.is_null() {
            return Err(MorlocError::Other("Failed to allocate error message".into()));
        }
        ptr::copy_nonoverlapping(data.add(payload_start), buf as *mut u8, payload_len);
        Ok(buf)
    })
}

/// The path a file packet's payload names, its trailing NULs dropped. A
/// path past 4096 bytes is refused before it is read, as is one that is not
/// UTF-8.
///
/// # Safety
/// `payload` holds `len` bytes when `len` is at most 4096.
pub(crate) unsafe fn file_path<'a>(payload: *const u8, len: usize) -> Result<&'a str, MorlocError> {
    if len > 4096 {
        return Err(MorlocError::Packet(format!(
            "a file packet's path is {len} bytes; a path is at most 4096"
        )));
    }
    match std::str::from_utf8(std::slice::from_raw_parts(payload, len)) {
        Ok(path) => Ok(path.trim_end_matches('\0')),
        Err(_) => Err(MorlocError::Packet("a file packet's path is not UTF-8".into())),
    }
}

pub(crate) unsafe fn get_morloc_data_packet_value(
    data: *const u8,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    get_morloc_data_packet_value_from(data, schema, errmsg, None)
}

/// [`get_morloc_data_packet_value`] for a packet of a known origin. With
/// none, a value carried inline or by reference is taken as one the program
/// built, and a file the packet names as outside data unless the packet
/// marks it as the program's own (FMT-3). A packet file is always outside
/// data.
pub(crate) unsafe fn get_morloc_data_packet_value_from(
    data: *const u8,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
    origin: Option<crate::origin::Origin>,
) -> *mut u8 {
    use crate::origin::Origin;
    clear_errmsg(errmsg);
    let header = match read_morloc_packet_header(data) {
        Ok(h) => h,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return ptr::null_mut();
        }
    };

    if (*header).command_type() != PACKET_TYPE_DATA {
        set_errmsg(errmsg, &MorlocError::Packet("Expected a data packet".into()));
        return ptr::null_mut();
    }

    let packet_error = get_morloc_data_packet_error_message(data, errmsg);
    if !packet_error.is_null() {
        let err_str = CStr::from_ptr(packet_error).to_string_lossy().into_owned();
        libc::free(packet_error as *mut c_void);
        set_errmsg(errmsg, &MorlocError::UserThrow(err_str));
        return ptr::null_mut();
    }
    clear_errmsg(errmsg);

    let compression = (*header).command.data.compression;
    if compression == morloc_runtime_types::packet::PACKET_COMPRESSION_ZSTD {
        let packet_size = morloc_packet_size_from_header(header);
        let packet_bytes = std::slice::from_raw_parts(data, packet_size);
        let decompressed = match morloc_runtime_types::compression::decompress_packet(packet_bytes) {
            Ok(v) => v,
            Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
        };
        return get_morloc_data_packet_value_from(decompressed.as_ptr(), schema, errmsg, origin);
    }

    let rs = rust_schema(schema);
    let source = (*header).command.data.source;
    let format = (*header).command.data.format;
    let payload_start = PKT_HEADER_SIZE + (*header).offset as usize;
    let payload_len = (*header).length as usize;

    match source {
        PACKET_SOURCE_MESG => {
            if format == PACKET_FORMAT_VOIDSTAR {
                let payload = std::slice::from_raw_parts(data.add(payload_start), payload_len);
                let packet = std::slice::from_raw_parts(data, payload_start + payload_len);
                let hint = morloc_runtime_types::packet::read_vol_index_from_meta(packet).ok().flatten().unwrap_or(0);
                match crate::voidstar::read_binary_with_hint(payload, &rs, hint, origin.unwrap_or(Origin::Program)) {
                    Ok(abs) => abs,
                    Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
                }
            } else if format == PACKET_FORMAT_ARROW {
                // A table written out as a self-contained packet carries
                // Arrow IPC bytes.
                crate::arrow_ipc_reader::ipc_payload_to_block(
                    data.add(payload_start), payload_len, schema, errmsg,
                ) as *mut u8
            } else {
                set_errmsg(errmsg, &MorlocError::Packet(
                    format!("Invalid format from mesg: 0x{:02x}", format)
                ));
                ptr::null_mut()
            }
        }
        PACKET_SOURCE_FILE => {
            let origin = origin.unwrap_or_else(|| {
                let meta = std::slice::from_raw_parts(data.add(PKT_HEADER_SIZE), (*header).offset as usize);
                if morloc_runtime_types::packet::marks_program_file(meta) { Origin::Program } else { Origin::Outside }
            });
            let filename = match file_path(data.add(payload_start), payload_len) {
                Ok(f) => f,
                Err(e) => {
                    set_errmsg(errmsg, &e);
                    return ptr::null_mut();
                }
            };
            if format == PACKET_FORMAT_VOIDSTAR {
                match std::fs::read(filename) {
                    Ok(file_data) => {
                        match crate::voidstar::read_binary_with_hint(&file_data, &rs, 0, origin) {
                            Ok(abs) => abs,
                            Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
                        }
                    }
                    Err(e) => {
                        set_errmsg(errmsg, &MorlocError::Io(e));
                        ptr::null_mut()
                    }
                }
            } else if format == PACKET_FORMAT_ARROW {
                let path_cstr = match std::ffi::CString::new(filename) {
                    Ok(c) => c,
                    Err(_) => {
                        set_errmsg(errmsg, &MorlocError::Packet(
                            "FILE+ARROW payload has embedded NUL".into()
                        ));
                        return ptr::null_mut();
                    }
                };
                let rel = crate::arrow_ipc_reader::read_table_file_to_shm(
                    path_cstr.as_ptr(), schema, errmsg,
                );
                if rel == shm::RELNULL {
                    return ptr::null_mut();
                }
                match shm::rel2abs(rel) {
                    Ok(abs) => abs,
                    Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
                }
            } else if format == PACKET_FORMAT_DATA {
                // The file at `filename` is a complete morloc data packet.
                let filename_cstr = match std::ffi::CString::new(filename) {
                    Ok(c) => c,
                    Err(_) => {
                        set_errmsg(errmsg, &MorlocError::Packet(
                            "FILE+DATA payload has embedded NUL".into()
                        ));
                        return ptr::null_mut();
                    }
                };
                match crate::cli::load_packet_file(filename_cstr.as_ptr(), schema) {
                    Ok(p) => p as *mut u8,
                    Err(e) => { set_errmsg(errmsg, &e.humanized()); ptr::null_mut() }
                }
            } else {
                set_errmsg(errmsg, &MorlocError::Packet(
                    format!("Invalid format from file: 0x{:02x}", format)
                ));
                ptr::null_mut()
            }
        }
        PACKET_SOURCE_RPTR => {
            if payload_len < 8 {
                set_errmsg(errmsg, &MorlocError::Packet(format!(
                    "a shared-memory reference packet carries {payload_len} payload bytes, not 8"
                )));
                ptr::null_mut()
            } else if format == PACKET_FORMAT_VOIDSTAR || format == PACKET_FORMAT_ARROW {
                match checked_rptr_block(data, data.add(payload_start)) {
                    Ok(abs) => abs,
                    Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
                }
            } else {
                set_errmsg(errmsg, &MorlocError::Packet(
                    format!("For RPTR source, expected voidstar or arrow format, found: 0x{:02x}", format)
                ));
                ptr::null_mut()
            }
        }
        _ => {
            set_errmsg(errmsg, &MorlocError::Packet("Invalid source".into()));
            ptr::null_mut()
        }
    }
}

/// Take a reference on the shared block a data packet names, held on
/// behalf of whoever receives the packet. A no-op for packets whose
/// payload travels inside them. Fails when the block can no longer be
/// referenced.
pub(crate) unsafe fn donate_packet_reference(
    packet: *const u8,
) -> Result<(), MorlocError> {
    match packet_rptr_block(packet)? {
        Some(abs) => {
            crate::shm::shincref(abs)?;
            crate::shm::hand_on_reference();
            Ok(())
        }
        None => Ok(()),
    }
}

/// Count a reply's donated reference as this process's own (SHM-8); a
/// reply naming a block it may not read is refused (SHM-13).
pub(crate) unsafe fn inherit_reply(packet: *const u8) -> Result<(), MorlocError> {
    if packet_rptr_block(packet)?.is_some() {
        crate::shm::take_on_reference();
    }
    Ok(())
}

/// 'inherit_reply' for the C ABI: 0, or 1 with `errmsg` set.
pub(crate) unsafe fn mlc_inherit_reply(packet: *const u8, errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    match inherit_reply(packet) {
        Ok(()) => 0,
        Err(e) => {
            set_errmsg(errmsg, &e);
            1
        }
    }
}

/// The block a received data packet names by reference, checked (SHM-13),
/// for the C ABI: null for a packet that names none, and null with `errmsg`
/// set for one that may not be read.
pub(crate) unsafe fn mlc_packet_block(packet: *const u8, errmsg: *mut *mut c_char) -> AbsPtr {
    clear_errmsg(errmsg);
    match packet_rptr_block(packet) {
        Ok(b) => b.unwrap_or(ptr::null_mut()),
        Err(e) => {
            set_errmsg(errmsg, &e);
            ptr::null_mut()
        }
    }
}

/// SHM-13: the block a binding's tracker may release for a packet it has
/// finished with; null for a packet that names none or whose check fails.
pub(crate) unsafe fn mlc_tracked_block(packet: *const u8) -> AbsPtr {
    let Some(payload) = rptr_payload_of(packet) else {
        return ptr::null_mut();
    };
    match rptr_check(packet, payload) {
        Ok(block) => block,
        Err(RptrRefusal::Stale { .. }) => ptr::null_mut(),
        Err(refusal) => {
            report_refused_release(&refusal.into_error());
            ptr::null_mut()
        }
    }
}

/// Give back a reference taken by `donate_packet_reference` when the packet
/// it was taken for never reached anyone.
pub(crate) unsafe fn revoke_packet_reference(packet: *const u8) {
    match packet_rptr_block(packet) {
        Ok(Some(abs)) => {
            crate::shm::take_on_reference();
            let _ = crate::shm::release(abs);
        }
        Ok(None) => {}
        Err(e) => report_refused_release(&e),
    }
}

/// The payload of a data packet by reference, or `None` for one whose
/// payload travels inside it.
unsafe fn rptr_payload_of(packet: *const u8) -> Option<*const u8> {
    if packet.is_null() {
        return None;
    }
    let header = packet as *const PacketHeader;
    if (*header).command_type() != PACKET_TYPE_DATA
        || (*header).command.data.source != PACKET_SOURCE_RPTR
        || ((*header).length as usize) < std::mem::size_of::<RelPtr>()
    {
        return None;
    }
    Some(packet.add(PKT_HEADER_SIZE + (*header).offset as usize))
}

/// The shared-memory block a data packet names by reference, or `None` for
/// a packet whose payload travels inside it.
pub(crate) unsafe fn packet_rptr_block(packet: *const u8) -> Result<Option<AbsPtr>, MorlocError> {
    match rptr_payload_of(packet) {
        Some(payload) => checked_rptr_block(packet, payload).map(Some),
        None => Ok(None),
    }
}

unsafe fn make_call_packet_gen(
    midx: u32,
    entrypoint: u8,
    arg_packets: *const *const u8,
    nargs: usize,
) -> Result<*mut u8, MorlocError> {
    let too_large = || MorlocError::Packet(format!("a call's {nargs} arguments are too large for one packet"));
    let mut data_length: usize = 0;
    for i in 0..nargs {
        let size = morloc_packet_size_from_header(read_morloc_packet_header(*arg_packets.add(i))?);
        data_length = data_length.checked_add(size).ok_or_else(too_large)?;
    }

    let total = PKT_HEADER_SIZE.checked_add(data_length).ok_or_else(too_large)?;
    let packet = libc::calloc(total, 1) as *mut u8;
    if packet.is_null() {
        return Err(MorlocError::Other("Failed to allocate call packet".into()));
    }

    let cmd = CommandCall {
        cmd_type: PACKET_TYPE_CALL,
        entrypoint,
        padding: [0; 2],
        midx,
    };
    let header = PacketHeader {
        magic: PACKET_MAGIC,
        plain: THIS_PLAIN,
        version: THIS_VERSION,
        flavor: DEFAULT_FLAVOR,
        mode: DEFAULT_MODE,
        command: PacketCommand { call: cmd },
        offset: 0,
        length: data_length as u64,
    };
    let hdr_bytes = header.to_bytes();
    ptr::copy_nonoverlapping(hdr_bytes.as_ptr(), packet, PKT_HEADER_SIZE);

    let mut pos = PKT_HEADER_SIZE;
    for i in 0..nargs {
        let arg_size = morloc_packet_size_from_header(*arg_packets.add(i) as *const PacketHeader);
        ptr::copy_nonoverlapping(*arg_packets.add(i), packet.add(pos), arg_size);
        pos += arg_size;
    }

    Ok(packet)
}

pub(crate) unsafe fn make_morloc_local_call_packet(
    midx: u32,
    arg_packets: *const *const u8,
    nargs: usize,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    wrap_c_call(errmsg, ptr::null_mut(), || make_call_packet_gen(midx, PACKET_ENTRYPOINT_LOCAL, arg_packets, nargs))
}

pub(crate) unsafe fn make_morloc_remote_call_packet(
    midx: u32,
    arg_packets: *const *const u8,
    nargs: usize,
) -> Result<*mut u8, MorlocError> {
    make_call_packet_gen(midx, PACKET_ENTRYPOINT_REMOTE_SFS, arg_packets, nargs)
}

/// The arguments of the call packet at `packet`, whose header is `header`.
pub(crate) unsafe fn call_args<'a>(packet: *const u8, header: *const PacketHeader) -> morloc_runtime_types::packet::CallArgs<'a> {
    morloc_runtime_types::packet::CallArgs::over(
        std::slice::from_raw_parts(packet, morloc_packet_size_from_header(header)),
        &*header,
    )
}

pub(crate) unsafe fn read_morloc_call_packet(
    packet: *const u8,
    errmsg: *mut *mut c_char,
) -> *mut MorlocCall {
    clear_errmsg(errmsg);

    let call = libc::calloc(1, std::mem::size_of::<MorlocCall>()) as *mut MorlocCall;
    if call.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("calloc failed".into()));
        return ptr::null_mut();
    }

    let header = match read_morloc_packet_header(packet) {
        Ok(h) => h,
        Err(e) => {
            set_errmsg(errmsg, &e);
            libc::free(call as *mut c_void);
            return ptr::null_mut();
        }
    };
    if (*header).command_type() != PACKET_TYPE_CALL {
        set_errmsg(errmsg, &MorlocError::Packet("Expected packet to be a call".into()));
        libc::free(call as *mut c_void);
        return ptr::null_mut();
    }

    (*call).midx = (*header).command.call.midx;
    (*call).nargs = 0;
    (*call).args = ptr::null_mut();
    (*call).owns_args = 0; // borrowing pointers into packet

    let nargs = match call_args(packet, header).try_fold(0usize, |n, a| a.map(|_| n + 1)) {
        Ok(n) => n,
        Err(e) => {
            set_errmsg(errmsg, &e);
            libc::free(call as *mut c_void);
            return ptr::null_mut();
        }
    };
    (*call).nargs = nargs;
    (*call).args = libc::calloc(nargs, std::mem::size_of::<*mut u8>()) as *mut *mut u8;
    if (*call).args.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("calloc failed for args".into()));
        libc::free(call as *mut c_void);
        return ptr::null_mut();
    }

    for (i, span) in call_args(packet, header).enumerate() {
        let span = match span {
            Ok(s) => s,
            Err(e) => {
                set_errmsg(errmsg, &e);
                free_morloc_call(call);
                return ptr::null_mut();
            }
        };
        let arg_header = &*(packet.add(span.start) as *const PacketHeader);
        if arg_header.command_type() != PACKET_TYPE_DATA {
            set_errmsg(errmsg, &MorlocError::Packet(
                format!("Argument #{} is not a DATA packet (type={})", i, arg_header.command_type())
            ));
            free_morloc_call(call);
            return ptr::null_mut();
        }
        *(*call).args.add(i) = packet.add(span.start) as *mut u8;
    }

    call
}

pub(crate) unsafe fn free_morloc_call(call: *mut MorlocCall) {
    if call.is_null() { return; }
    let c = &*call;
    if !c.args.is_null() {
        if c.owns_args != 0 {
            for i in 0..c.nargs {
                let arg = *c.args.add(i);
                if !arg.is_null() {
                    libc::free(arg as *mut c_void);
                }
            }
        }
        libc::free(c.args as *mut c_void);
    }
    libc::free(call as *mut c_void);
}

pub(crate) unsafe fn make_data_packet_auto(
    voidstar: *mut c_void,
    relptr: RelPtr,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    wrap_c_call(errmsg, ptr::null_mut(), || make_data_packet_with(voidstar, relptr, schema, false))
}

/// [`make_data_packet_auto`]; when `whole`, a value sent by reference that
/// spans several blocks is first copied into one (SHM-15).
pub(crate) unsafe fn make_data_packet_with(
    voidstar: *mut c_void,
    relptr: RelPtr,
    schema: *const CSchema,
    whole: bool,
) -> Result<*mut u8, MorlocError> {
    make_data_packet_with_rs(voidstar, relptr, schema, &rust_schema(schema), schema_text(schema)?, whole)
}

/// [`make_data_packet_with`] given `schema` already converted as `rs`.
pub(crate) unsafe fn make_data_packet_with_rs(
    voidstar: *mut c_void,
    relptr: RelPtr,
    schema: *const CSchema,
    rs: &crate::schema::Schema,
    meta: Option<&str>,
    whole: bool,
) -> Result<*mut u8, MorlocError> {
    let threshold = crate::packet::inline_threshold();
    let t_sz = crate::log::trace_enabled().then(std::time::Instant::now);
    // Capped at threshold + 1: only whether the value fits inline matters.
    let flat_size = crate::ffi::calc_voidstar_size_bounded(
        voidstar as *const u8,
        rs,
        threshold.saturating_add(1),
    )?;
    crate::morloc_trace!(
        "[make_data_packet_auto] calc_voidstar_size_bounded ({} KiB cap) = {} bytes in {:.2?}",
        threshold / 1024,
        flat_size,
        t_sz.map(|t| t.elapsed()).unwrap_or_default()
    );

    if flat_size <= threshold {
        return make_inline_data_packet_rs(voidstar, rs, meta);
    }

    if crate::packet::shm_enabled() {
        if whole && !crate::voidstar::within_its_block(voidstar as crate::shm::AbsPtr, rs) {
            let copy = crate::voidstar::deep_copy_to_block(voidstar as *const u8, rs)?;
            return crate::shm::abs2rel(copy)
                .and_then(|rel| make_rptr_data_packet_rs(rel, meta, PACKET_FORMAT_VOIDSTAR))
                .inspect_err(|_| {
                    let _ = crate::shm::shfree(copy);
                });
        }
        make_rptr_data_packet_rs(relptr, meta, PACKET_FORMAT_VOIDSTAR)
    } else {
        make_file_data_packet_voidstar(voidstar, schema, rs)
    }
}

/// A packet that carries the value's flat form inside it, whatever its
/// size. A table's flat form is its block.
pub(crate) unsafe fn make_inline_data_packet(
    voidstar: *mut c_void,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    wrap_c_call(errmsg, ptr::null_mut(), || {
        make_inline_data_packet_rs(voidstar, &rust_schema(schema), schema_text(schema)?)
    })
}

/// [`make_inline_data_packet`] for a schema already converted.
pub(crate) unsafe fn make_inline_data_packet_rs(
    voidstar: *mut c_void,
    rs: &crate::schema::Schema,
    meta: Option<&str>,
) -> Result<*mut u8, MorlocError> {
    let blob = crate::voidstar::flatten_to_buffer(voidstar as AbsPtr, rs)?;
    let packet = make_data_packet_with_schema_rs(
        blob.as_ptr(),
        blob.len(),
        meta,
        PACKET_SOURCE_MESG,
        PACKET_FORMAT_VOIDSTAR,
        PACKET_COMPRESSION_NONE,
        PACKET_ENCRYPTION_NONE,
        PACKET_STATUS_PASS,
    );
    if packet.is_null() {
        return Err(MorlocError::Other("Failed to create inline data packet".into()));
    }
    Ok(packet)
}

//
// Produce a self-contained packet for writing to disk: an RPTR or FILE
// payload is inlined (source MESG) and, when `compression_level > 0` and
// the packet is uncompressed, zstd-compressed. An already-ZSTD payload
// is not recompressed: its level is not recoverable from the frame
// header. FAIL and non-DATA packets pass through.
pub(crate) unsafe fn normalize_data_packet_for_output(
    packet: *const u8,
    packet_size: usize,
    compression_level: u8,
    out_buf: *mut *mut u8,
    out_size: *mut usize,
    errmsg: *mut *mut c_char,
) -> i32 {
    *out_buf = ptr::null_mut();
    *out_size = 0;
    wrap_c_call(errmsg, 1, || {
        (*out_buf, *out_size) = normalized_packet(packet, packet_size, compression_level)?;
        Ok(0)
    })
}

/// [`normalize_data_packet_for_output`]: the malloc'd packet and its size.
pub(crate) unsafe fn normalized_packet(
    packet: *const u8,
    packet_size: usize,
    compression_level: u8,
) -> Result<(*mut u8, usize), MorlocError> {
    let header = read_morloc_packet_header(packet)?;

    if !(*header).is_data() || (*header).is_fail() {
        return Ok((alloc_out(packet, packet_size)?, packet_size));
    }

    let source = (*header).command.data.source;
    let format = (*header).command.data.format;
    let compression = (*header).command.data.compression;
    let metadata_size = (*header).offset as usize;
    let payload_start = PKT_HEADER_SIZE + metadata_size;
    let payload_len = (*header).length as usize;

    if payload_start + payload_len > packet_size {
        return Err(MorlocError::Packet("packet payload extends past packet bounds".into()));
    }

    let materialized: Option<Vec<u8>> = match source {
        PACKET_SOURCE_MESG => None,
        PACKET_SOURCE_RPTR => Some(read_rptr_payload(packet, payload_start, format)?),
        PACKET_SOURCE_FILE => Some(read_file_payload(packet, payload_start, payload_len, format)?),
        _ => {
            return Err(MorlocError::Packet(format!("unsupported packet source 0x{:02x}", source)));
        }
    };
    let raw_payload: &[u8] = match materialized.as_deref() {
        Some(slice) => slice,
        None => std::slice::from_raw_parts(packet.add(payload_start), payload_len),
    };

    let compressed: Option<(Vec<u8>, Vec<crate::packet::FrameEntry>)> =
        if compression_level > 0 && compression == PACKET_COMPRESSION_NONE {
            let lvl = crate::compression::CompressionLevel::from_u8(compression_level)?;
            if lvl.is_none() {
                None
            } else {
                Some(crate::compression::compress_payload_zstd(raw_payload, lvl)?)
            }
        } else {
            None
        };
    let new_metadata: Vec<u8> = match &compressed {
        Some((_, frames)) => {
            let body = crate::packet::encode_frame_index_entry(frames);
            let original = std::slice::from_raw_parts(packet.add(PKT_HEADER_SIZE), metadata_size);
            crate::packet::append_metadata_entry(
                original,
                crate::packet::METADATA_TYPE_FRAME_INDEX,
                &body,
            )
        }
        None => std::slice::from_raw_parts(packet.add(PKT_HEADER_SIZE), metadata_size).to_vec(),
    };
    let (final_payload, final_compression): (&[u8], u8) = match &compressed {
        Some((bytes, _)) => (bytes.as_slice(), PACKET_COMPRESSION_ZSTD),
        None => (raw_payload, compression),
    };

    let new_metadata_size = new_metadata.len();
    let total = PKT_HEADER_SIZE + new_metadata_size + final_payload.len();
    let mem = libc::malloc(total) as *mut u8;
    if mem.is_null() {
        return Err(MorlocError::Other("malloc failed".into()));
    }

    let mut new_header = *header;
    new_header.command.data.set_inline();
    new_header.command.data.compression = final_compression;
    new_header.offset = new_metadata_size as u32;
    let mut hdr_bytes = new_header.to_bytes();
    let new_len = final_payload.len() as u64;
    hdr_bytes[PKT_LENGTH_OFF..PKT_HEADER_SIZE].copy_from_slice(&new_len.to_le_bytes());

    ptr::copy_nonoverlapping(hdr_bytes.as_ptr(), mem, PKT_HEADER_SIZE);
    if new_metadata_size > 0 {
        ptr::copy_nonoverlapping(
            new_metadata.as_ptr(),
            mem.add(PKT_HEADER_SIZE),
            new_metadata_size,
        );
    }
    if !final_payload.is_empty() {
        ptr::copy_nonoverlapping(
            final_payload.as_ptr(),
            mem.add(PKT_HEADER_SIZE + new_metadata_size),
            final_payload.len(),
        );
    }

    Ok((mem, total))
}

unsafe fn read_file_payload(
    packet: *const u8,
    payload_start: usize,
    payload_len: usize,
    format: u8,
) -> Result<Vec<u8>, MorlocError> {
    if format != PACKET_FORMAT_VOIDSTAR {
        return Err(MorlocError::Packet(format!(
            "FILE source with unsupported format 0x{:02x}", format
        )));
    }
    let filename = file_path(packet.add(payload_start), payload_len)?;
    Ok(std::fs::read(filename)?)
}

/// The schema a reference packet's metadata names.
unsafe fn packet_schema(packet: *const u8) -> Result<crate::schema::Schema, MorlocError> {
    let schema_ptr = read_schema_from_packet_meta(packet)?;
    if schema_ptr.is_null() {
        return Err(MorlocError::Packet("RPTR+VOIDSTAR packet missing schema metadata".into()));
    }
    let schema_str = CStr::from_ptr(schema_ptr)
        .to_str()
        .map_err(|_| MorlocError::Packet("schema metadata is not valid UTF-8".into()))?;
    crate::schema::parse_schema(schema_str)
}

unsafe fn read_rptr_payload(
    packet: *const u8,
    payload_start: usize,
    format: u8,
) -> Result<Vec<u8>, MorlocError> {
    let abs_ptr = checked_rptr_block(packet, packet.add(payload_start))?;

    match format {
        PACKET_FORMAT_VOIDSTAR => crate::voidstar::flatten_to_buffer(abs_ptr, &packet_schema(packet)?),
        PACKET_FORMAT_ARROW => {
            let mut arrow_buf: *mut u8 = ptr::null_mut();
            let mut arrow_len: usize = 0;
            let mut err: *mut c_char = ptr::null_mut();
            let rc = crate::arrow_ipc_reader::write_arrow_ipc_to_buffer(
                abs_ptr as *const _,
                &mut arrow_buf,
                &mut arrow_len,
                &mut err,
            );
            if rc != 0 {
                return Err(crate::error::take_reason(err));
            }
            let v = std::slice::from_raw_parts(arrow_buf, arrow_len).to_vec();
            libc::free(arrow_buf as *mut c_void);
            Ok(v)
        }
        _ => Err(MorlocError::Packet(format!(
            "RPTR source with unsupported format 0x{:02x}", format
        ))),
    }
}

//
// Writes the normalized packet to `fd`; returns total bytes written, or a
// negative value on error. A large payload named by reference (RPTR or
// FILE, but not an RPTR table) bound for a positionally writable fd is
// streamed.
pub(crate) unsafe fn normalize_data_packet_to_fd(
    packet: *const u8,
    packet_size: usize,
    compression_level: u8,
    fd: libc::c_int,
    errmsg: *mut *mut c_char,
) -> i64 {
    clear_errmsg(errmsg);
    match packet_to_fd(packet, packet_size, compression_level, fd) {
        Ok(n) => n,
        Err(MorlocError::PipeClosed) => morloc_runtime_types::PACKET_TO_FD_PIPE_CLOSED,
        Err(e) => {
            set_errmsg(errmsg, &e);
            -1
        }
    }
}

unsafe fn packet_to_fd(
    packet: *const u8,
    packet_size: usize,
    compression_level: u8,
    fd: libc::c_int,
) -> Result<i64, MorlocError> {
    let header = read_morloc_packet_header(packet)?;

    let is_data = (*header).is_data();
    let is_fail = (*header).is_fail();
    let source = if is_data { (*header).command.data.source } else { 0 };
    let format = if is_data { (*header).command.data.format } else { 0 };

    let stream_eligible = is_data
        && !is_fail
        && source != PACKET_SOURCE_MESG
        && !(source == PACKET_SOURCE_RPTR && format == PACKET_FORMAT_ARROW)
        && positionally_writable(fd);

    if stream_eligible {
        let est = estimate_payload_size(packet, packet_size, source, format)?;
        if est >= STREAMING_THRESHOLD {
            return stream_packet_to_fd(packet, packet_size, compression_level, fd, est);
        }
    }

    buffered_packet_to_fd(packet, packet_size, compression_level, fd)
}

// Below 1 MiB the buffered alloc + memcpy beats the streaming setup cost.
const STREAMING_THRESHOLD: u64 = 1 << 20;

unsafe fn buffered_packet_to_fd(
    packet: *const u8,
    packet_size: usize,
    compression_level: u8,
    fd: libc::c_int,
) -> Result<i64, MorlocError> {
    let (out_buf, out_size) = normalized_packet(packet, packet_size, compression_level)?;
    let r = crate::utility::write_all_to_fd(fd, std::slice::from_raw_parts(out_buf, out_size));
    libc::free(out_buf as *mut c_void);
    r.map(|()| out_size as i64)
}

/// Write `bytes` to a new file `morloc-pkt-<pid>-<seq>.bin` in `dir`,
/// created exclusively and never through a symlink, so a name another user
/// planted in a shared directory is skipped rather than written through.
fn create_packet_file(
    dir: &std::path::Path,
    pid: u32,
    mut next_seq: impl FnMut() -> u64,
    bytes: &[u8],
) -> std::io::Result<std::path::PathBuf> {
    use std::io::Write;
    use std::os::unix::fs::OpenOptionsExt;
    for _ in 0..64 {
        let path = dir.join(format!("morloc-pkt-{}-{}.bin", pid, next_seq()));
        let opened = std::fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .mode(0o600)
            .custom_flags(libc::O_NOFOLLOW)
            .open(&path);
        match opened {
            Ok(mut f) => {
                if let Err(e) = f.write_all(bytes) {
                    let _ = std::fs::remove_file(&path);
                    return Err(e);
                }
                return Ok(path);
            }
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => continue,
            Err(e) => return Err(e),
        }
    }
    Err(std::io::Error::new(std::io::ErrorKind::AlreadyExists, "no free name for a file packet"))
}

// Whether a write at a chosen offset lands there: true for a regular file
// not opened for appending. The streaming path patches the packet's length
// and frame index in place once the payload is written; pipes and sockets
// cannot seek, and an O_APPEND descriptor (a `>>` redirect) appends every
// pwrite regardless of its offset.
unsafe fn positionally_writable(fd: libc::c_int) -> bool {
    let mut st: libc::stat = std::mem::zeroed();
    if libc::fstat(fd, &mut st) != 0 || (st.st_mode & libc::S_IFMT) != libc::S_IFREG {
        return false;
    }
    let flags = libc::fcntl(fd, libc::F_GETFL);
    flags != -1 && flags & libc::O_APPEND == 0
}

// Estimated on-disk payload size, used to choose streaming and to size
// the frame-index reservation. An error when the relptr does not resolve;
// other failures give 0, which selects buffering.
unsafe fn estimate_payload_size(
    packet: *const u8,
    packet_size: usize,
    source: u8,
    format: u8,
) -> Result<u64, MorlocError> {
    let header = packet as *const PacketHeader;
    let metadata_size = (*header).offset as usize;
    let payload_start = PKT_HEADER_SIZE + metadata_size;
    let payload_len = (*header).length as usize;

    match source {
        PACKET_SOURCE_RPTR => {
            if format != PACKET_FORMAT_VOIDSTAR {
                return Ok(0);
            }
            let abs_ptr = checked_rptr_block(packet, packet.add(payload_start))?;
            let t_est = std::time::Instant::now();
            // The size of the block the value heads bounds its serialized size when
            // the value lies within that block.
            if let Some(sz) = unsafe { shm::shm_block_size(abs_ptr) } {
                crate::morloc_trace!(
                    "[estimate_payload_size] shm_block_size = {} MiB in {:.2?}",
                    sz / (1 << 20),
                    t_est.elapsed()
                );
                return Ok(sz as u64);
            }
            let Ok(rs) = packet_schema(packet) else {
                return Ok(0);
            };
            let r = crate::ffi::calc_voidstar_size_inner(abs_ptr, &rs).map_or(0, |sz| sz as u64);
            crate::morloc_trace!(
                "[estimate_payload_size] calc_voidstar_size_inner = {} MiB in {:.2?}",
                r / (1 << 20),
                t_est.elapsed()
            );
            Ok(r)
        }
        PACKET_SOURCE_FILE => {
            if payload_start.checked_add(payload_len).map_or(true, |end| end > packet_size) {
                return Ok(0);
            }
            let Ok(filename) = file_path(packet.add(payload_start), payload_len) else {
                return Ok(0);
            };
            Ok(std::fs::metadata(filename).map_or(0, |md| md.len()))
        }
        _ => Ok(payload_len as u64),
    }
}

// Streaming path: write header + metadata + payload directly to the fd.
// Returns total bytes written.
unsafe fn stream_packet_to_fd(
    packet: *const u8,
    packet_size: usize,
    compression_level: u8,
    fd: libc::c_int,
    estimated_payload_bytes: u64,
) -> Result<i64, MorlocError> {
    let t_stream = std::time::Instant::now();
    crate::morloc_trace!(
        "[stream_packet_to_fd] entering: est_payload={} MiB, lvl={}",
        estimated_payload_bytes / (1 << 20),
        compression_level
    );
    let header_in = packet as *const PacketHeader;
    let metadata_size = (*header_in).offset as usize;
    let payload_start = PKT_HEADER_SIZE + metadata_size;
    let payload_len = (*header_in).length as usize;
    let source = (*header_in).command.data.source;
    let format = (*header_in).command.data.format;

    if payload_start + payload_len > packet_size {
        return Err(MorlocError::Packet("packet payload extends past packet bounds".into()));
    }

    let lvl_opt = if compression_level > 0 {
        Some(crate::compression::CompressionLevel::from_u8(compression_level)?).filter(|l| !l.is_none())
    } else {
        None
    };

    let start_pos = libc::lseek(fd, 0, libc::SEEK_CUR);
    if start_pos < 0 {
        return Err(MorlocError::Io(std::io::Error::last_os_error()));
    }

    let mut new_header = *header_in;
    new_header.command.data.set_inline();
    new_header.command.data.compression = if lvl_opt.is_some() {
        PACKET_COMPRESSION_ZSTD
    } else {
        PACKET_COMPRESSION_NONE
    };

    // The payload's relptrs are written buffer-relative (volume 0), never
    // with the producer's volume index: a file whose offsets matched live
    // SHM relptrs would resolve silently if a reader forgot to rebase it,
    // where a buffer-relative offset fails to resolve.
    // When compressing, the frame-index entry is reserved at its worst-case
    // size for `estimated_payload_bytes` and patched in once the payload is
    // written. Decoders read the entry's `frame_count`, not its size field,
    // so trailing zero padding is fine.
    let original_meta = std::slice::from_raw_parts(packet.add(PKT_HEADER_SIZE), metadata_size);
    let frame_index_reserved_body: usize = if lvl_opt.is_some() {
        let max_frames =
            crate::compression::max_frames_for(estimated_payload_bytes as usize);
        crate::compression::frame_index_entry_max_bytes(max_frames)
    } else {
        0
    };
    let original = original_meta.to_vec();
    let new_meta: Vec<u8> = if frame_index_reserved_body > 0 {
        let zeros = vec![0u8; frame_index_reserved_body];
        crate::packet::append_metadata_entry(
            &original,
            METADATA_TYPE_FRAME_INDEX,
            &zeros,
        )
    } else {
        original
    };

    let extended_offset = new_meta.len();
    new_header.offset = extended_offset as u32;
    let mut hdr_bytes = new_header.to_bytes();
    hdr_bytes[PKT_LENGTH_OFF..PKT_HEADER_SIZE].copy_from_slice(&0u64.to_le_bytes());

    crate::utility::write_all_to_fd(fd, &hdr_bytes[..PKT_HEADER_SIZE])?;
    let frame_index_body_start = if frame_index_reserved_body > 0 {
        let entry_total = 8 + frame_index_reserved_body;
        let entries_end_in_new = crate::packet::metadata_entries_end(&new_meta);
        let body_offset_in_meta = entries_end_in_new - entry_total + 8;
        Some(start_pos + PKT_HEADER_SIZE as i64 + body_offset_in_meta as i64)
    } else {
        None
    };
    crate::utility::write_all_to_fd(fd, &new_meta)?;

    let payload_origin = start_pos + PKT_HEADER_SIZE as i64 + extended_offset as i64;
    let t_walk = std::time::Instant::now();
    let stream_result = match source {
        PACKET_SOURCE_RPTR => stream_rptr_payload(packet, payload_start, format, fd, lvl_opt),
        PACKET_SOURCE_FILE => stream_file_payload(packet, payload_start, payload_len, format, fd, lvl_opt),
        _ => {
            return Err(MorlocError::Packet(format!(
                "stream_packet_to_fd called with unstreamable source 0x{:02x}", source
            )));
        }
    };
    crate::morloc_trace!(
        "[stream_packet_to_fd] walk+encode took {:.2?}",
        t_walk.elapsed()
    );
    let frame_index = stream_result?;

    let end_pos = libc::lseek(fd, 0, libc::SEEK_CUR);
    if end_pos < 0 {
        return Err(MorlocError::Io(std::io::Error::last_os_error()));
    }
    let payload_size = (end_pos - payload_origin) as u64;
    let length_le = payload_size.to_le_bytes();
    let rc = libc::pwrite(
        fd,
        length_le.as_ptr() as *const c_void,
        8,
        start_pos + 24,
    );
    if rc != 8 {
        return Err(MorlocError::Io(std::io::Error::last_os_error()));
    }

    if let Some(body_start) = frame_index_body_start {
        if frame_index.is_empty() {
            return Err(MorlocError::Packet(
                "stream encoder returned empty frame index for compressed packet".into(),
            ));
        }
        let body = crate::packet::encode_frame_index_entry(&frame_index);
        if body.len() > frame_index_reserved_body {
            return Err(MorlocError::Packet(format!(
                "frame index ({} bytes) exceeds reserved space ({} bytes); \
                 estimated payload was {} bytes",
                body.len(),
                frame_index_reserved_body,
                estimated_payload_bytes,
            )));
        }
        let rc = libc::pwrite(
            fd,
            body.as_ptr() as *const c_void,
            body.len(),
            body_start,
        );
        if rc as usize != body.len() {
            return Err(MorlocError::Io(std::io::Error::last_os_error()));
        }
    }

    crate::morloc_trace!(
        "[stream_packet_to_fd] total: {:.2?} (compressed payload {} MiB, {} frames)",
        t_stream.elapsed(),
        payload_size / (1 << 20),
        frame_index.len()
    );
    Ok(end_pos - start_pos)
}

struct FdWriter(libc::c_int);

impl std::io::Write for FdWriter {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        loop {
            let n = unsafe {
                libc::write(self.0, buf.as_ptr() as *const c_void, buf.len())
            };
            if n < 0 {
                let err = std::io::Error::last_os_error();
                if err.kind() == std::io::ErrorKind::Interrupted {
                    continue;
                }
                return Err(err);
            }
            return Ok(n as usize);
        }
    }
    fn flush(&mut self) -> std::io::Result<()> { Ok(()) }
}

// Write the bytes `flatten_to_buffer` gives for the value at `data`, `total`
// of them, to `fd` without materialising them. A closed reader is
// `PipeClosed`.
pub(crate) unsafe fn write_flat_voidstar_to_fd(
    fd: libc::c_int,
    data: AbsPtr,
    schema: &crate::schema::Schema,
    total: usize,
) -> Result<(), MorlocError> {
    let r = crate::compression::stream_encode_with(FdWriter(fd), None, |sink| {
        crate::voidstar::write_flat_padded(sink, data, schema, total)
    });
    match r {
        Ok(_) => Ok(()),
        Err(MorlocError::Io(e)) if e.raw_os_error() == Some(libc::EPIPE) => Err(MorlocError::PipeClosed),
        Err(e) => Err(e),
    }
}

// Returns the frame index; empty when uncompressed.
unsafe fn stream_rptr_payload(
    packet: *const u8,
    payload_start: usize,
    format: u8,
    fd: libc::c_int,
    lvl: Option<crate::compression::CompressionLevel>,
) -> Result<Vec<crate::packet::FrameEntry>, MorlocError> {
    if format != PACKET_FORMAT_VOIDSTAR {
        return Err(MorlocError::Packet(format!(
            "stream_rptr_payload: expected VOIDSTAR, got 0x{:02x}", format
        )));
    }
    let abs_ptr = checked_rptr_block(packet, packet.add(payload_start))?;
    let rs = packet_schema(packet)?;

    let writer = FdWriter(fd);
    let t_total = std::time::Instant::now();
    let mut walker_elapsed: Option<std::time::Duration> = None;
    let walker_ref = &mut walker_elapsed;
    let result = crate::compression::stream_encode_with(
        writer,
        lvl,
        |sink| {
            let r = crate::voidstar::write_flat_to_writer_with_vol_idx(
                sink, abs_ptr, &rs, 0,
            ).map(|_| ());
            *walker_ref = Some(t_total.elapsed());
            r
        },
    );
    let total = t_total.elapsed();
    if let Some(walker) = walker_elapsed {
        crate::morloc_trace!(
            "[stream_rptr_payload] walker took {:.2?}, drain took {:.2?}",
            walker,
            total.saturating_sub(walker)
        );
    }
    result.map(|(_writer, frames)| frames)
}

// Returns the frame index; empty when uncompressed.
unsafe fn stream_file_payload(
    packet: *const u8,
    payload_start: usize,
    payload_len: usize,
    format: u8,
    fd: libc::c_int,
    lvl: Option<crate::compression::CompressionLevel>,
) -> Result<Vec<crate::packet::FrameEntry>, MorlocError> {
    if format != PACKET_FORMAT_VOIDSTAR {
        return Err(MorlocError::Packet(format!(
            "stream_file_payload: expected VOIDSTAR, got 0x{:02x}", format
        )));
    }
    let filename = file_path(packet.add(payload_start), payload_len)?;
    let mut src = std::fs::File::open(filename)?;

    let mut writer = FdWriter(fd);
    match lvl {
        Some(lvl) => crate::compression::stream_encode_reader(writer, &mut src, lvl).map(|(_writer, frames)| frames),
        None => {
            std::io::copy(&mut src, &mut writer)?;
            Ok(Vec::new())
        }
    }
}

unsafe fn alloc_out(src: *const u8, len: usize) -> Result<*mut u8, MorlocError> {
    let mem = libc::malloc(len) as *mut u8;
    if mem.is_null() {
        return Err(MorlocError::Other("malloc failed".into()));
    }
    if len > 0 {
        ptr::copy_nonoverlapping(src, mem, len);
    }
    Ok(mem)
}

//
// A FILE+VOIDSTAR packet for a value when shared memory is disabled: the
// value's flat form is written to a new file the packet names.
unsafe fn make_file_data_packet_voidstar(
    voidstar: *mut c_void,
    schema: *const CSchema,
    rs: &crate::schema::Schema,
) -> Result<*mut u8, MorlocError> {
    use std::sync::atomic::{AtomicU64, Ordering};
    static SEQ: AtomicU64 = AtomicU64::new(0);

    let flat = crate::voidstar::flatten_to_buffer(voidstar as AbsPtr, rs)?;

    let persistent = crate::packet::keep_file_packets();
    let dir: std::path::PathBuf = match crate::packet::file_packet_tmpdir() {
        Some(d) => std::path::PathBuf::from(d),
        None => morloc_runtime_types::env::temp_base(),
    };
    std::fs::create_dir_all(&dir)?;
    let pid = std::process::id();
    let path = create_packet_file(&dir, pid, || SEQ.fetch_add(1, Ordering::Relaxed), &flat)?;

    let refuse = |msg: &str| {
        let _ = std::fs::remove_file(&path);
        Err(MorlocError::Other(msg.into()))
    };
    let Some(path_str) = path.to_str() else {
        return refuse("Non-UTF8 temp path for file packet");
    };
    let Ok(path_cstr) = std::ffi::CString::new(path_str) else {
        return refuse("Embedded NUL in temp path for file packet");
    };

    let packet = make_program_file_packet(path_cstr.as_ptr(), schema, PACKET_FORMAT_VOIDSTAR);
    if packet.is_null() {
        return refuse("Failed to create FILE data packet");
    }

    if !persistent {
        crate::eval_arena::record_file_if_active(path);
    }
    Ok(packet)
}

pub(crate) unsafe fn print_morloc_data_packet(
    packet: *const u8,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> i32 {
    write_data_packet_to_fd(packet, schema, libc::STDOUT_FILENO, errmsg)
}

/// [`print_morloc_data_packet`] to `fd`.
unsafe fn write_data_packet_to_fd(
    packet: *const u8,
    schema: *const CSchema,
    fd: libc::c_int,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    match write_data_packet(packet, schema, fd) {
        Ok(()) => 0,
        Err(e) => {
            set_errmsg(errmsg, &e);
            if matches!(e, MorlocError::PipeClosed) { crate::ipc_ffi::note_pipe_closed() } else { 1 }
        }
    }
}

unsafe fn write_data_packet(packet: *const u8, schema: *const CSchema, stdout: libc::c_int) -> Result<(), MorlocError> {
    use crate::utility::write_all_to_fd;
    let header = read_morloc_packet_header(packet)?;

    if (*header).command_type() != PACKET_TYPE_DATA {
        return Err(MorlocError::Packet("Expected a data packet".into()));
    }

    let mut err: *mut c_char = ptr::null_mut();
    let packet_error = get_morloc_data_packet_error_message(packet, &mut err);
    if !packet_error.is_null() {
        let err_str = CStr::from_ptr(packet_error).to_string_lossy().into_owned();
        libc::free(packet_error as *mut c_void);
        return Err(MorlocError::UserThrow(err_str));
    }
    if !err.is_null() {
        libc::free(err as *mut c_void);
    }

    let source = (*header).command.data.source;
    let format = (*header).command.data.format;
    let packet_size = morloc_packet_size_from_header(header);

    match source {
        PACKET_SOURCE_RPTR if format == PACKET_FORMAT_VOIDSTAR => {
            let rs = rust_schema(schema);
            let payload_start = PKT_HEADER_SIZE + (*header).offset as usize;
            let voidstar_ptr = checked_rptr_block(packet, packet.add(payload_start))?;
            let flat_size = crate::ffi::calc_voidstar_size_inner(voidstar_ptr, &rs)?;

            let mut new_header = *header;
            new_header.command.data.set_inline();
            new_header.command.data.format = PACKET_FORMAT_VOIDSTAR;
            new_header.length = flat_size as u64;

            write_all_to_fd(stdout, std::slice::from_raw_parts(&new_header as *const PacketHeader as *const u8, PKT_HEADER_SIZE))?;
            write_all_to_fd(stdout, std::slice::from_raw_parts(packet.add(PKT_HEADER_SIZE), (*header).offset as usize))?;
            write_flat_voidstar_to_fd(stdout, voidstar_ptr, &rs, flat_size)
        }
        PACKET_SOURCE_MESG | PACKET_SOURCE_FILE | PACKET_SOURCE_RPTR => {
            write_all_to_fd(stdout, std::slice::from_raw_parts(packet, packet_size))
        }
        _ => Err(MorlocError::Packet("Invalid source".into())),
    }
}

#[cfg(test)]
mod schema_metadata_tests {
    use super::*;

    unsafe fn metadata_length(packet: *const u8) -> u32 {
        (*(packet as *const PacketHeader)).offset
    }

    #[test]
    fn a_packet_built_without_a_schema_carries_no_schema_metadata() {
        let _shm = crate::own_test_registry();
        let abs = crate::shm::shmalloc(8).expect("allocate");
        let rel = crate::shm::abs2rel(abs).expect("relptr");
        let mut errmsg: *mut c_char = ptr::null_mut();
        unsafe {
            let inline = make_inline_data_packet(abs as *mut c_void, ptr::null(), &mut errmsg);
            assert!(!inline.is_null() && errmsg.is_null());
            assert_eq!(metadata_length(inline), 0);
            let auto = make_data_packet_with(abs as *mut c_void, rel, ptr::null(), false).expect("auto");
            assert_eq!(metadata_length(auto), 0);
            let rptr = make_rptr_data_packet(rel, ptr::null(), PACKET_FORMAT_VOIDSTAR).expect("rptr");
            assert_eq!(metadata_length(rptr), 0);

            let cs = CSchema::from_root(&crate::test_support::root("u1"));
            let with = make_inline_data_packet(abs as *mut c_void, cs, &mut errmsg);
            assert!(metadata_length(with) > 0);
            for p in [inline, auto, rptr, with] {
                libc::free(p as *mut c_void);
            }
            CSchema::free(cs);
        }
        crate::shm::shfree(abs).expect("release");
    }
}

#[cfg(test)]
mod bounds_tests {
    use super::*;

    unsafe fn with_metadata(meta: &[u8]) -> *mut u8 {
        make_data_packet_raw(
            ptr::null(), 0, meta.as_ptr(), meta.len(),
            PACKET_SOURCE_MESG, PACKET_FORMAT_VOIDSTAR, PACKET_COMPRESSION_NONE, PACKET_ENCRYPTION_NONE, PACKET_STATUS_PASS,
        )
    }

    fn entry(size: u32, body: &[u8]) -> Vec<u8> {
        let mut m = vec![b'm', b'm', b'h', METADATA_TYPE_SCHEMA_STRING];
        m.extend_from_slice(&size.to_le_bytes());
        m.extend_from_slice(body);
        m
    }

    #[test]
    fn a_schema_entry_must_end_in_a_nul_inside_the_metadata() {
        unsafe {
            for meta in [entry(8, b"aaaaaaaa"), entry(64, b"s\0\0\0\0\0\0\0"), entry(4, b"aaaa\0\0\0\0")] {
                let p = with_metadata(&meta);
                let r = read_schema_from_packet_meta(p);
                libc::free(p as *mut c_void);
                assert!(matches!(r, Err(MorlocError::Packet(_))), "{meta:?}");
            }
            let p = with_metadata(&entry(8, b"s\0\0\0\0\0\0\0"));
            let r = read_schema_from_packet_meta(p).expect("schema");
            assert_eq!(CStr::from_ptr(r).to_bytes(), b"s");
            libc::free(p as *mut c_void);
        }
    }

    #[test]
    fn a_call_whose_arguments_overflow_its_size_is_refused() {
        unsafe {
            let arg = make_status_packet(b"", PACKET_STATUS_PASS);
            let huge = (isize::MAX as u64) - 32 - u64::from(u32::MAX);
            ptr::copy_nonoverlapping(huge.to_le_bytes().as_ptr(), arg.add(PKT_LENGTH_OFF), 8);
            let args = [arg as *const u8; 3];
            let r = make_call_packet_gen(0, PACKET_ENTRYPOINT_LOCAL, args.as_ptr(), args.len());
            libc::free(arg as *mut c_void);
            assert!(matches!(r, Err(MorlocError::Packet(_))));
        }
    }
}

#[cfg(test)]
mod print_tests {
    use super::*;

    unsafe fn written(packet: *const u8, schema: *const CSchema) -> Vec<u8> {
        let mut fds = [0i32; 2];
        assert_eq!(libc::pipe(fds.as_mut_ptr()), 0);
        let rd = fds[0];
        let reader = std::thread::spawn(move || {
            use std::io::Read;
            use std::os::unix::io::FromRawFd;
            let mut v = Vec::new();
            std::fs::File::from_raw_fd(rd).read_to_end(&mut v).unwrap();
            v
        });
        let mut err: *mut c_char = ptr::null_mut();
        assert_eq!(write_data_packet_to_fd(packet, schema, fds[1], &mut err), 0);
        assert!(err.is_null());
        libc::close(fds[1]);
        reader.join().unwrap()
    }

    /// FMT-12: a packet carries its root's text; a part of a schema has
    /// none, and the refusal names it by its path in its root.
    #[test]
    fn a_packet_of_a_part_is_refused_naming_the_part() {
        let _shm = crate::init_test_shm();
        let cs = CSchema::from_root(&crate::test_support::root("t2asi4"));
        unsafe {
            let part = *(*cs).parameters;
            let abs = crate::json::read_json_with_schema("[\"a\"]", CSchema::tree(part)).unwrap();
            let e = make_data_packet_with(abs as *mut c_void, shm::abs2rel(abs).unwrap(), part, false).unwrap_err().to_string();
            assert!(e.contains("part 0 of `t2asi4`"), "{e}");
            CSchema::free(cs);
        }
    }

    #[test]
    fn a_data_packet_is_written_self_contained_and_failures_are_told_apart() {
        let _shm = crate::init_test_shm();
        let rs = crate::schema::parse_schema("as").unwrap();
        let cs = CSchema::from_root(&crate::test_support::root("as"));
        unsafe {
            let abs = crate::json::read_json_with_schema("[\"ab\",\"cde\"]", &rs).unwrap();
            let flat = crate::voidstar::flatten_to_buffer(abs, &rs).unwrap();
            let mesg = make_inline_data_packet_rs(abs as *mut c_void, &rs, schema_text(cs).unwrap()).unwrap();
            let mesg_size = morloc_packet_size_from_header(mesg as *const PacketHeader);
            assert_eq!(written(mesg, cs), std::slice::from_raw_parts(mesg, mesg_size));

            let rptr = make_rptr_data_packet(shm::abs2rel(abs).unwrap(), cs, PACKET_FORMAT_VOIDSTAR).unwrap();
            let out = written(rptr, cs);
            let header = &*(out.as_ptr() as *const PacketHeader);
            assert_eq!(header.command.data.source, PACKET_SOURCE_MESG);
            assert_eq!(&out[PKT_HEADER_SIZE + header.offset as usize..], &flat[..]);

            let mut fds = [0i32; 2];
            assert_eq!(libc::pipe(fds.as_mut_ptr()), 0);
            libc::close(fds[0]);
            let mut err: *mut c_char = ptr::null_mut();
            for p in [mesg, rptr] {
                assert_eq!(write_data_packet_to_fd(p, cs, fds[1], &mut err), morloc_runtime_types::MLC_RESULT_PIPE_CLOSED);
                assert_eq!(CStr::from_ptr(err).to_str().unwrap(), "broken pipe");
                libc::free(err as *mut c_void);
            }
            libc::close(fds[1]);
            assert_eq!(write_data_packet_to_fd(mesg, cs, -1, &mut err), 1);
            assert!(!err.is_null());
            libc::free(err as *mut c_void);
            for p in [mesg, rptr] {
                libc::free(p as *mut c_void);
            }
            CSchema::free(cs);
        }
    }
}

#[cfg(test)]
mod packet_to_fd_tests {
    use super::*;

    #[test]
    fn a_closed_reader_is_reported_without_an_error_message() {
        let mut fds = [0; 2];
        assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0);
        let msg = b"ab";
        let packet = make_status_packet(msg, PACKET_STATUS_PASS);
        let size = PKT_HEADER_SIZE + msg.len();
        let mut err: *mut c_char = ptr::null_mut();
        unsafe {
            assert_eq!(normalize_data_packet_to_fd(packet, size, 0, fds[1], &mut err), size as i64);
            assert!(err.is_null());
            libc::close(fds[0]);
            let n = normalize_data_packet_to_fd(packet, size, 0, fds[1], &mut err);
            assert_eq!(n, morloc_runtime_types::PACKET_TO_FD_PIPE_CLOSED);
            assert!(err.is_null());
            let n = normalize_data_packet_to_fd(packet, size, 0, -1, &mut err);
            assert_eq!(n, -1);
            assert!(!err.is_null());
            libc::free(err as *mut c_void);
            libc::close(fds[1]);
            libc::free(packet as *mut c_void);
        }
    }
}

#[cfg(test)]
mod donation_tests {

    //! The reference a sender takes on behalf of a recipient must keep the
    //! block alive across the sender's own release.
    use super::*;

    #[test]
    fn a_donated_reference_survives_the_sender_release() {
        let _shm = crate::own_test_registry();

        let payload: &[u8] = b"the recipient must still see this";
        let abs = crate::shm::shmalloc(payload.len()).expect("allocate");
        unsafe {
            std::ptr::copy_nonoverlapping(payload.as_ptr(), abs as *mut u8, payload.len());
        }
        assert_eq!(unsafe { crate::shm::reference_count(abs) }, Some(1));

        let rel = crate::shm::abs2rel(abs).expect("relptr");
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let packet = unsafe { make_standard_data_packet(rel, cs) };
        assert!(!packet.is_null(), "expected an RPTR packet");

        // The sender takes the recipient's reference before the packet goes.
        unsafe { donate_packet_reference(packet) }.expect("donate");
        assert_eq!(unsafe { crate::shm::reference_count(abs) }, Some(2));

        // The sender now releases its own, as it does at its next dispatch.
        crate::shm::shfree(abs).expect("sender release");

        // The block must still be alive and unscrubbed for the recipient.
        assert_eq!(
            unsafe { crate::shm::reference_count(abs) }, Some(1),
            "the donated reference did not survive the sender's release",
        );
        let seen = unsafe { std::slice::from_raw_parts(abs as *const u8, payload.len()) };
        assert_eq!(seen, payload, "block was scrubbed while the recipient still held it");

        // The recipient releases exactly once, and the block is then free.
        crate::shm::shfree(abs).expect("recipient release");
        assert_eq!(unsafe { crate::shm::reference_count(abs) }, Some(0));

        unsafe { libc::free(packet as *mut libc::c_void) };
        unsafe { CSchema::free(cs) };
    }

    fn counted(tag: &str, want: i64) -> bool {
        let got = crate::shm::held_references();
        if got != want {
            eprintln!("{tag}: this process counts {got} references, expected {want}");
        }
        got == want
    }

    #[test]
    fn a_donated_reference_leaves_the_senders_count_and_joins_the_receivers() {
        let _shm = crate::own_test_registry();
        assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
            let abs = crate::shm::shmalloc(64).expect("allocate");
            let rel = crate::shm::abs2rel(abs).expect("relptr");
            let cs = CSchema::from_root(&crate::test_support::root("u1"));
            let packet = unsafe { make_standard_data_packet(rel, cs) };
            let mut ok = counted("allocated", 1);
            unsafe { donate_packet_reference(packet) }.expect("donate");
            ok &= counted("donated", 1);
            crate::shm::shfree(abs).expect("sender release");
            ok &= counted("sender released", 0);
            unsafe { inherit_reply(packet) }.expect("inherit");
            ok &= counted("received", 1);
            crate::shm::shfree(abs).expect("receiver release");
            ok &= counted("receiver released", 0);
            unsafe { libc::free(packet as *mut libc::c_void) };
            unsafe { CSchema::free(cs) };
            ok
        }));
    }

    #[test]
    fn a_revoked_donation_returns_to_the_senders_count() {
        let _shm = crate::own_test_registry();
        assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
            let abs = crate::shm::shmalloc(64).expect("allocate");
            let rel = crate::shm::abs2rel(abs).expect("relptr");
            let cs = CSchema::from_root(&crate::test_support::root("u1"));
            let packet = unsafe { make_standard_data_packet(rel, cs) };
            unsafe { donate_packet_reference(packet) }.expect("donate");
            unsafe { revoke_packet_reference(packet) };
            let mut ok = counted("revoked", 1);
            crate::shm::shfree(abs).expect("release");
            ok &= counted("released", 0);
            unsafe { libc::free(packet as *mut libc::c_void) };
            unsafe { CSchema::free(cs) };
            ok
        }));
    }

    #[test]
    fn a_failed_send_gives_the_reference_back() {
        let _shm = crate::own_test_registry();
        let abs = crate::shm::shmalloc(64).expect("allocate");
        let rel = crate::shm::abs2rel(abs).expect("relptr");
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let packet = unsafe { make_standard_data_packet(rel, cs) };

        unsafe { donate_packet_reference(packet) }.expect("donate");
        assert_eq!(unsafe { crate::shm::reference_count(abs) }, Some(2));
        unsafe { revoke_packet_reference(packet) };
        assert_eq!(
            unsafe { crate::shm::reference_count(abs) }, Some(1),
            "a packet that reached nobody left its reference behind",
        );

        crate::shm::shfree(abs).expect("release");
        unsafe { libc::free(packet as *mut libc::c_void) };
        unsafe { CSchema::free(cs) };
    }
}

#[cfg(test)]
mod auto_routing_tests {
    //! `make_data_packet_auto` inlines a value whose flat size is at most the
    //! inline threshold (source MESG) and sends a larger one by reference
    //! (source RPTR).
    use super::*;

    #[test]
    fn a_conversion_failure_packet_is_a_failure_that_says_so() {
        let msg = std::ffi::CString::new("too big").unwrap();
        let p = make_conversion_failure_packet(msg.as_bytes());
        let f = unsafe { make_fail_packet(msg.as_ptr()) };
        let mut err: *mut c_char = ptr::null_mut();
        let text = unsafe { get_morloc_data_packet_error_message(p, &mut err) };
        assert!(!text.is_null());
        assert_eq!(unsafe { CStr::from_ptr(text) }.to_str().unwrap(), "too big");
        assert!(unsafe { morloc_packet_is_conversion_failure(p) });
        assert!(!unsafe { morloc_packet_is_conversion_failure(f) });
        unsafe {
            libc::free(text as *mut c_void);
            libc::free(p as *mut c_void);
            libc::free(f as *mut c_void);
        }
    }

    #[test]
    fn a_pipe_closed_packet_is_a_failure_that_says_so() {
        let msg = std::ffi::CString::new("closed").unwrap();
        let p = unsafe { make_pipe_closed_packet(msg.as_ptr()) };
        let f = unsafe { make_fail_packet(msg.as_ptr()) };
        let mut err: *mut c_char = ptr::null_mut();
        let text = unsafe { get_morloc_data_packet_error_message(p, &mut err) };
        assert!(!text.is_null());
        assert_eq!(unsafe { CStr::from_ptr(text) }.to_str().unwrap(), "closed");
        assert!(unsafe { morloc_packet_is_pipe_closed(p) });
        assert!(!unsafe { morloc_packet_is_pipe_closed(f) });
        unsafe {
            libc::free(text as *mut c_void);
            libc::free(p as *mut c_void);
            libc::free(f as *mut c_void);
        }
    }
    use crate::packet::{
        MORLOC_INLINE_THRESHOLD, PACKET_SOURCE_MESG, PACKET_SOURCE_RPTR,
        TEST_CONFIG_LOCK,
    };
    use crate::shm::{self, Array, RelPtr};

    use morloc_runtime_types::packet::PKT_SOURCE_OFF as SOURCE_OFFSET;

    #[must_use]
    fn ensure_shm() -> crate::ArenaShared {
        crate::init_test_shm()
    }

    /// An `Array<u8>` of `n` bytes in shared memory.
    unsafe fn build_byte_array_voidstar(n: usize) -> (AbsPtr, RelPtr) {
        let total = std::mem::size_of::<Array>() + n;
        let mut blob = vec![0u8; total];
        let arr = Array {
            size: n,
            data: std::mem::size_of::<Array>() as RelPtr,
        };
        std::ptr::copy_nonoverlapping(
            &arr as *const Array as *const u8,
            blob.as_mut_ptr(),
            std::mem::size_of::<Array>(),
        );
        for i in 0..n {
            blob[std::mem::size_of::<Array>() + i] = (i & 0xff) as u8;
        }
        let schema = byte_array_schema();
        let abs = crate::voidstar::read_binary(&blob, &schema).unwrap();
        let rel = shm::abs2rel(abs).unwrap();
        (abs, rel)
    }

    fn byte_array_schema() -> crate::schema::Schema {
        // Array of UInt8 (`au1` in the schema mini-language).
        crate::schema::parse_schema("au1").unwrap()
    }

    /// The `source` byte of the packet `make_data_packet_auto` builds for an
    /// `n`-byte array.
    fn auto_route_source_for(n: usize) -> u8 {
        let _guard = TEST_CONFIG_LOCK.lock().unwrap();
        let _shm = ensure_shm();
        let cs = crate::cschema::CSchema::from_root(&crate::test_support::root("au1"));
        unsafe {
            let (abs, rel) = build_byte_array_voidstar(n);
            let mut errmsg: *mut c_char = ptr::null_mut();
            let packet = make_data_packet_auto(
                abs as *mut c_void,
                rel,
                cs as *const crate::cschema::CSchema,
                &mut errmsg,
            );
            assert!(
                !packet.is_null(),
                "make_data_packet_auto returned null for N={}",
                n
            );
            let source = *packet.add(SOURCE_OFFSET);
            assert_eq!(
                *packet.add(12),
                crate::packet::PACKET_TYPE_DATA,
                "expected DATA packet for N={}",
                n
            );
            libc::free(packet as *mut c_void);
            crate::cschema::CSchema::free(cs);
            let _ = shm::shfree(abs);
            source
        }
    }

    #[test]
    fn empty_payload_inlines() {
        assert_eq!(auto_route_source_for(0), PACKET_SOURCE_MESG);
    }

    #[test]
    fn one_byte_inlines() {
        assert_eq!(auto_route_source_for(1), PACKET_SOURCE_MESG);
    }

    #[test]
    fn small_payload_inlines() {
        assert_eq!(auto_route_source_for(1024), PACKET_SOURCE_MESG);
    }

    #[test]
    fn just_below_threshold_inlines() {
        assert_eq!(auto_route_source_for(65000), PACKET_SOURCE_MESG);
    }

    /// The flat size of an `n`-byte array minus `n`: the wrapper plus
    /// `array_data_alignment - 1` bytes of alignment slack.
    fn byte_array_flat_overhead() -> usize {
        let schema = byte_array_schema();
        let elem_align = schema.parameters[0].array_data_alignment();
        std::mem::size_of::<Array>() + elem_align.saturating_sub(1)
    }

    #[test]
    fn at_threshold_inlines() {
        // The contract is `flat_size <= threshold`: equality inlines.
        let n = MORLOC_INLINE_THRESHOLD - byte_array_flat_overhead();
        assert_eq!(auto_route_source_for(n), PACKET_SOURCE_MESG);
    }

    #[test]
    fn one_byte_over_threshold_uses_rptr() {
        let n = MORLOC_INLINE_THRESHOLD - byte_array_flat_overhead() + 1;
        assert_eq!(auto_route_source_for(n), PACKET_SOURCE_RPTR);
    }

    #[test]
    fn bounded_size_exits_early_above_bound() {
        let _guard = TEST_CONFIG_LOCK.lock().unwrap();
        let _shm = ensure_shm();
        let schema = byte_array_schema();
        let n = 128 * 1024;
        let (abs, _rel) = unsafe { build_byte_array_voidstar(n) };
        let bound = 1024usize;
        let sz = crate::ffi::calc_voidstar_size_bounded(abs as *const u8, &schema, bound)
            .unwrap();
        assert!(
            sz > bound,
            "bounded walk returned {} for {}-byte payload; expected > bound {}",
            sz, n, bound
        );
        let exact = crate::ffi::calc_voidstar_size_inner(abs as *const u8, &schema).unwrap();
        assert!(
            exact >= n,
            "exact size {} smaller than raw data length {}",
            exact, n
        );
        let _ = shm::shfree(abs);
    }

    #[test]
    fn bounded_size_matches_exact_when_bound_clears_payload() {
        let _guard = TEST_CONFIG_LOCK.lock().unwrap();
        let _shm = ensure_shm();
        let schema = byte_array_schema();
        let n = 256usize;
        let (abs, _rel) = unsafe { build_byte_array_voidstar(n) };
        let exact = crate::ffi::calc_voidstar_size_inner(abs as *const u8, &schema).unwrap();
        let bounded = crate::ffi::calc_voidstar_size_bounded(
            abs as *const u8, &schema, exact + 1024,
        ).unwrap();
        assert_eq!(exact, bounded);
        let _ = shm::shfree(abs);
    }

    #[test]
    fn well_over_threshold_uses_rptr() {
        assert_eq!(auto_route_source_for(128 * 1024), PACKET_SOURCE_RPTR);
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn packet_is_ping(packet: *const u8, errmsg: *mut *mut c_char) -> bool {
        super::packet_is_ping(packet, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn packet_is_local_call(packet: *const u8, errmsg: *mut *mut c_char) -> bool {
        super::packet_is_local_call(packet, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn packet_is_remote_call(packet: *const u8, errmsg: *mut *mut c_char) -> bool {
        super::packet_is_remote_call(packet, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_packet_size(packet: *const u8, errmsg: *mut *mut c_char) -> usize {
        super::morloc_packet_size(packet, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_dup_packet(packet: *const u8, block_out: *mut *mut c_void, errmsg: *mut *mut c_char) -> *mut u8 {
        super::morloc_dup_packet(packet, block_out, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn return_ping(packet: *const u8, errmsg: *mut *mut c_char) -> *mut u8 {
        super::return_ping(packet, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn make_standard_data_packet(relptr: RelPtr, schema: *const CSchema) -> *mut u8 {
        super::make_standard_data_packet(relptr, schema)
    }

    #[no_mangle]
    pub unsafe extern "C" fn make_arrow_data_packet(relptr: RelPtr, schema: *const CSchema) -> *mut u8 {
        super::make_arrow_data_packet(relptr, schema)
    }

    #[no_mangle]
    pub unsafe extern "C" fn make_table_file_packet(path: *const c_char, schema: *const CSchema) -> *mut u8 {
        super::make_table_file_packet(path, schema)
    }

    #[no_mangle]
    pub unsafe extern "C" fn make_data_packet_from_flat(flat: *const u8, flat_size: usize, schema: *const CSchema) -> *mut u8 {
        super::make_data_packet_from_flat(flat, flat_size, schema)
    }

    #[no_mangle]
    pub unsafe extern "C" fn make_fail_packet(failure_message: *const c_char) -> *mut u8 {
        super::make_fail_packet(failure_message)
    }

    #[no_mangle]
    pub unsafe extern "C" fn make_pipe_closed_packet(failure_message: *const c_char) -> *mut u8 {
        super::make_pipe_closed_packet(failure_message)
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_packet_is_pipe_closed(packet: *const u8) -> bool {
        super::morloc_packet_is_pipe_closed(packet)
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_packet_is_conversion_failure(packet: *const u8) -> bool {
        super::morloc_packet_is_conversion_failure(packet)
    }

    #[no_mangle]
    pub unsafe extern "C" fn get_morloc_data_packet_error_message(data: *const u8, errmsg: *mut *mut c_char) -> *mut c_char {
        super::get_morloc_data_packet_error_message(data, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn get_morloc_data_packet_value(data: *const u8, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut u8 {
        super::get_morloc_data_packet_value(data, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_inherit_reply(packet: *const u8, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_inherit_reply(packet, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_packet_block(packet: *const u8, errmsg: *mut *mut c_char) -> *mut c_void {
        super::mlc_packet_block(packet, errmsg) as *mut c_void
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_tracked_block(packet: *const u8) -> *mut c_void {
        super::mlc_tracked_block(packet) as *mut c_void
    }

    #[no_mangle]
    pub unsafe extern "C" fn make_morloc_local_call_packet(midx: u32, arg_packets: *const *const u8, nargs: usize, errmsg: *mut *mut c_char) -> *mut u8 {
        super::make_morloc_local_call_packet(midx, arg_packets, nargs, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn read_morloc_call_packet(packet: *const u8, errmsg: *mut *mut c_char) -> *mut MorlocCall {
        super::read_morloc_call_packet(packet, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn free_morloc_call(call: *mut MorlocCall) {
        super::free_morloc_call(call)
    }

    #[no_mangle]
    pub unsafe extern "C" fn make_data_packet_auto(voidstar: *mut c_void, relptr: RelPtr, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut u8 {
        super::make_data_packet_auto(voidstar, relptr, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn make_inline_data_packet(voidstar: *mut c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut u8 {
        super::make_inline_data_packet(voidstar, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn normalize_data_packet_for_output(packet: *const u8, packet_size: usize, compression_level: u8, out_buf: *mut *mut u8, out_size: *mut usize, errmsg: *mut *mut c_char) -> i32 {
        super::normalize_data_packet_for_output(packet, packet_size, compression_level, out_buf, out_size, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn normalize_data_packet_to_fd(packet: *const u8, packet_size: usize, compression_level: u8, fd: libc::c_int, errmsg: *mut *mut c_char) -> i64 {
        super::normalize_data_packet_to_fd(packet, packet_size, compression_level, fd, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn print_morloc_data_packet(packet: *const u8, schema: *const CSchema, errmsg: *mut *mut c_char) -> i32 {
        super::print_morloc_data_packet(packet, schema, errmsg)
    }
}

#[cfg(test)]
mod packet_file_tests {
    #[test]
    fn a_file_packet_never_writes_through_a_planted_name() {
        let dir = crate::test_support::TempDir::new("mlc_pkt");
        let victim = dir.join("victim");
        std::fs::write(&victim, b"untouched").unwrap();
        std::os::unix::fs::symlink(&victim, dir.join("morloc-pkt-7-0.bin")).unwrap();
        let mut seq = 0;
        let path = super::create_packet_file(&dir, 7, || { seq += 1; seq - 1 }, b"packet").unwrap();
        assert_eq!(path, dir.join("morloc-pkt-7-1.bin"));
        assert_eq!(std::fs::read(&victim).unwrap(), b"untouched");
        assert_eq!(std::fs::read(&path).unwrap(), b"packet");
    }

    #[test]
    fn a_file_packet_path_is_read_whole_or_refused() {
        let ok = b"/tmp/x.bin\0\0".to_vec();
        assert_eq!(unsafe { super::file_path(ok.as_ptr(), ok.len()) }.ok(), Some("/tmp/x.bin"));
        let long = vec![b'a'; 4097];
        assert!(unsafe { super::file_path(long.as_ptr(), long.len()) }.is_err());
        let full = vec![b'a'; 4096];
        assert_eq!(unsafe { super::file_path(full.as_ptr(), full.len()) }.map(str::len).ok(), Some(4096));
        let latin1 = b"/tmp/\xe9.bin".to_vec();
        assert!(unsafe { super::file_path(latin1.as_ptr(), latin1.len()) }.is_err());
    }
}

#[cfg(test)]
mod generation_tests {
    use super::*;

    unsafe fn rptr_payload(packet: *const u8) -> RelPtr {
        let header = packet as *const PacketHeader;
        *(packet.add(PKT_HEADER_SIZE + (*header).offset as usize) as *const RelPtr)
    }

    // SHM-13: a reference packet names the allocation it was made for; one
    // whose block was released and reused is refused at every read, and a
    // release through it does not touch the new owner's block.
    #[test]
    fn a_packet_naming_a_reused_block_is_refused_every_time() {
        let _arena = crate::own_test_shm();
        let _fallback = crate::shm::tests::small_volume("gp");
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let abs = crate::shm::shmalloc(64).expect("allocate");
        let packet = unsafe { make_standard_data_packet(crate::shm::abs2rel(abs).unwrap(), cs) };
        let before = unsafe { rptr_payload(packet) };
        crate::shm::shfree(abs).unwrap();
        let (again, held) = crate::shm::tests::reallocate_at(abs, 64);
        let mut err: *mut c_char = ptr::null_mut();
        let got = unsafe { get_morloc_data_packet_value(packet, cs, &mut err) };
        let unchanged = unsafe { rptr_payload(packet) } == before;
        let second = unsafe { packet_rptr_block(packet) }.is_err();
        unsafe { release_received_packet(packet) };
        let count = unsafe { crate::shm::reference_count(again) };
        for p in held.into_iter().chain([again]) {
            crate::shm::shfree(p).unwrap();
        }
        crate::shm::shclose().unwrap();
        unsafe {
            if !err.is_null() {
                libc::free(err as *mut c_void);
            }
            CSchema::free(cs);
        }
        assert!(got.is_null() && !err.is_null(), "a packet for a released block was read");
        assert!(unchanged, "the refused packet was written to");
        assert!(second, "a second read of the refused packet was accepted");
        assert_eq!(count, Some(1), "the new owner's count changed");
    }

    // SHM-13: a block released and not yet claimed again keeps its
    // generation; a packet naming it is still refused, at every read.
    #[test]
    fn a_packet_naming_a_released_block_is_refused_every_time() {
        let _shm = crate::own_test_registry();
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let abs = crate::shm::shmalloc(64).expect("allocate");
        let packet = unsafe { make_standard_data_packet(crate::shm::abs2rel(abs).unwrap(), cs) };
        crate::shm::shfree(abs).unwrap();
        let mut err: *mut c_char = ptr::null_mut();
        let got = unsafe { get_morloc_data_packet_value(packet, cs, &mut err) };
        let second = unsafe { packet_rptr_block(packet) }.is_err();
        unsafe {
            if !err.is_null() {
                libc::free(err as *mut c_void);
            }
            libc::free(packet as *mut c_void);
            CSchema::free(cs);
        }
        assert!(got.is_null() && !err.is_null(), "a packet for a released block was read");
        assert!(second, "a second read of the refused packet was accepted");
    }

    // SHM-13: a reply naming a block it may not read is refused when it is
    // inherited.
    #[test]
    fn a_stale_reply_is_refused_when_inherited() {
        let _shm = crate::own_test_registry();
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let abs = crate::shm::shmalloc(64).expect("allocate");
        let packet = unsafe { make_standard_data_packet(crate::shm::abs2rel(abs).unwrap(), cs) };
        crate::shm::shfree(abs).unwrap();
        let refused = unsafe { inherit_reply(packet) }.is_err();
        unsafe {
            libc::free(packet as *mut c_void);
            CSchema::free(cs);
        }
        assert!(refused, "a stale reply was inherited");
    }

    // SHM-13: a tracker releases the block a live packet names, nothing for
    // a packet whose block was released, and nothing for an unstamped one.
    #[test]
    fn a_tracked_release_finds_only_a_live_block() {
        let _shm = crate::own_test_registry();
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let abs = crate::shm::shmalloc(64).expect("allocate");
        let packet = unsafe { make_standard_data_packet(crate::shm::abs2rel(abs).unwrap(), cs) };
        assert!(!packet.is_null());
        let live = unsafe { mlc_tracked_block(packet) };
        crate::shm::shfree(abs).unwrap();
        let released = unsafe { mlc_tracked_block(packet) };
        let other = crate::shm::shmalloc(64).expect("allocate");
        let fresh = unsafe { make_standard_data_packet(crate::shm::abs2rel(other).unwrap(), cs) };
        assert!(!fresh.is_null());
        unsafe { ptr::write_bytes(fresh.add(PKT_GENERATION_OFF), 0, 2) };
        let unstamped = unsafe { mlc_tracked_block(fresh) };
        crate::shm::shfree(other).unwrap();
        unsafe {
            libc::free(packet as *mut c_void);
            libc::free(fresh as *mut c_void);
            CSchema::free(cs);
        }
        assert_eq!(live, abs, "a live packet's block was not found");
        assert!(released.is_null(), "a released block was handed to the tracker");
        assert!(unstamped.is_null(), "an unstamped packet's block was handed to the tracker");
    }

    // SHM-13: every reference packet records a generation; none is built
    // for an address no held block begins at.
    #[test]
    fn no_reference_packet_is_built_for_an_interior_address() {
        let _shm = crate::own_test_registry();
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let abs = crate::shm::shcalloc(1, 64).expect("allocate");
        let inner = crate::shm::abs2rel(unsafe { abs.add(16) }).unwrap();
        let standard = unsafe { make_standard_data_packet(inner, cs) };
        let arrow = unsafe { make_arrow_data_packet(inner, cs) };
        let head = crate::shm::abs2rel(abs).unwrap();
        crate::shm::shfree(abs).unwrap();
        let released = unsafe { make_standard_data_packet(head, cs) };
        unsafe {
            for p in [standard, arrow, released] {
                if !p.is_null() {
                    libc::free(p as *mut c_void);
                }
            }
            CSchema::free(cs);
        }
        assert!(standard.is_null(), "a standard packet was built for an interior address");
        assert!(arrow.is_null(), "an arrow packet was built for an interior address");
        assert!(released.is_null(), "a packet was built for a released block");
    }

    // SHM-13: a reference packet that records no generation is refused.
    #[test]
    fn an_unstamped_reference_packet_is_refused() {
        let _shm = crate::own_test_registry();
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let abs = crate::shm::shmalloc(64).expect("allocate");
        let packet = unsafe { make_standard_data_packet(crate::shm::abs2rel(abs).unwrap(), cs) };
        assert!(!packet.is_null());
        unsafe { ptr::write_bytes(packet.add(PKT_GENERATION_OFF), 0, 2) };
        let mut err: *mut c_char = ptr::null_mut();
        let got = unsafe { get_morloc_data_packet_value(packet, cs, &mut err) };
        crate::shm::shfree(abs).unwrap();
        unsafe {
            if !err.is_null() {
                libc::free(err as *mut c_void);
            }
            libc::free(packet as *mut c_void);
            CSchema::free(cs);
        }
        assert!(got.is_null() && !err.is_null(), "an unstamped reference packet was read");
    }

    #[test]
    fn a_packet_for_a_live_block_is_read() {
        let _shm = crate::own_test_registry();
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let abs = crate::shm::shmalloc(64).expect("allocate");
        let packet = unsafe { make_standard_data_packet(crate::shm::abs2rel(abs).unwrap(), cs) };
        let mut err: *mut c_char = ptr::null_mut();
        let got = unsafe { get_morloc_data_packet_value(packet, cs, &mut err) };
        crate::shm::shfree(abs).unwrap();
        unsafe {
            libc::free(packet as *mut c_void);
            CSchema::free(cs);
        }
        assert!(err.is_null());
        assert_eq!(got, abs as *mut u8);
    }
}

#[cfg(test)]
mod call_packet_bounds_tests {
    use super::*;

    unsafe fn call_with_one_arg() -> Vec<u8> {
        let arg = make_fail_packet(c"x".as_ptr());
        let args = [arg as *const u8];
        let mut err: *mut c_char = ptr::null_mut();
        let call = make_morloc_local_call_packet(7, args.as_ptr(), 1, &mut err);
        assert!(err.is_null());
        let size = morloc_packet_size(call, &mut err);
        let bytes = std::slice::from_raw_parts(call, size).to_vec();
        libc::free(call as *mut c_void);
        libc::free(arg as *mut c_void);
        bytes
    }

    unsafe fn read_call(bytes: &[u8]) -> Result<usize, String> {
        let mut err: *mut c_char = ptr::null_mut();
        let call = read_morloc_call_packet(bytes.as_ptr(), &mut err);
        if call.is_null() {
            let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            return Err(msg);
        }
        let n = (*call).nargs;
        free_morloc_call(call);
        Ok(n)
    }

    #[test]
    fn a_well_formed_call_packet_reads_its_arguments() {
        unsafe { assert_eq!(read_call(&call_with_one_arg()), Ok(1)) };
    }

    /// An argument whose own header claims more bytes than the call packet
    /// holds is refused before anything past the packet is read.
    #[test]
    fn an_argument_past_the_call_packets_end_is_refused() {
        unsafe {
            let mut bytes = call_with_one_arg();
            let arg_start = PKT_HEADER_SIZE + u32::from_le_bytes(bytes[PKT_OFFSET_OFF..PKT_LENGTH_OFF].try_into().unwrap()) as usize;
            let arg_length_at = arg_start + 24;
            bytes[arg_length_at..arg_length_at + 8].copy_from_slice(&(1u64 << 20).to_le_bytes());
            let msg = read_call(&bytes).unwrap_err();
            assert!(msg.contains("runs past the packet's end"), "{msg}");
        }
    }

    /// The cache key of a call packet is built over the same checked walk.
    #[test]
    fn hashing_refuses_an_argument_past_the_call_packets_end() {
        unsafe {
            let mut bytes = call_with_one_arg();
            let arg_start = PKT_HEADER_SIZE + u32::from_le_bytes(bytes[PKT_OFFSET_OFF..PKT_LENGTH_OFF].try_into().unwrap()) as usize;
            let arg_length_at = arg_start + 24;
            bytes[arg_length_at..arg_length_at + 8].copy_from_slice(&(1u64 << 20).to_le_bytes());
            let mut err: *mut c_char = ptr::null_mut();
            let mut h = 0u64;
            let ok = crate::cache::hash_morloc_packet(bytes.as_ptr(), ptr::null(), 0, &mut Vec::new(), &mut h, &mut err);
            assert!(!ok);
            let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            assert!(msg.contains("runs past the packet's end"), "{msg}");
        }
    }
}
