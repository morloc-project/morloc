//! Intrinsic functions for morloc: save/load/show/read/hash.
//! Replaces intrinsics.c. These are thin wrappers around serialization functions.

use std::ffi::{c_char, c_void, CStr, CString};
use std::ptr;

use crate::cschema::CSchema;
use crate::error::{clear_errmsg, set_errmsg, take_reason, MorlocError};

mod temp;

pub use temp::*;

/// A non-null `*const c_char` FFI argument as a `&str`, or the error
/// "fn: null <arg>" / "fn: <arg> is not valid UTF-8".
#[inline]
unsafe fn utf8_arg<'a>(p: *const c_char, fn_name: &str, arg_name: &str) -> Result<&'a str, MorlocError> {
    if p.is_null() {
        return Err(MorlocError::Other(format!("{}: null {}", fn_name, arg_name)));
    }
    CStr::from_ptr(p)
        .to_str()
        .map_err(|_| MorlocError::Other(format!("{}: {} is not valid UTF-8", fn_name, arg_name)))
}

/// Bracket an FFI body with `clear_errmsg` on entry, `set_errmsg` on
/// error, and a caller-supplied error sentinel as the return value.
/// The body uses `?` to short-circuit any `MorlocError`.
#[inline]
pub(crate) unsafe fn wrap_c_call<T, F>(errmsg: *mut *mut c_char, sentinel: T, f: F) -> T
where
    F: FnOnce() -> Result<T, MorlocError>,
{
    clear_errmsg(errmsg);
    match f() {
        Ok(v) => v,
        Err(e) => {
            set_errmsg(errmsg, &e.humanized());
            sentinel
        }
    }
}

// `level` is range-checked but otherwise unused: a JSON file has no header
// in which to record a compression algorithm.
pub(crate) unsafe fn mlc_save_json(
    data: *const c_void,
    schema: *const CSchema,
    level: i64,
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> i32 {
    use crate::json_ffi::voidstar_to_json_string;
    use crate::utility::write_atomic;

    wrap_c_call(errmsg, 1, || {
        crate::compression::CompressionLevel::from_int(level)?;
        let mut err: *mut c_char = ptr::null_mut();
        let json = voidstar_to_json_string(data, schema, &mut err);
        if json.is_null() {
            return Err(take_reason(err));
        }
        let json_len = libc::strlen(json);
        let wrc = write_atomic(path, json as *const u8, json_len, &mut err);
        libc::free(json as *mut c_void);
        if wrc != 0 {
            return Err(take_reason(err));
        }
        Ok(0)
    })
}

//
// `mlc_save_voidstar` and `mlc_write_voidstar_data_packet_to_fd` both
// build a MORLOC_DATA_PACKET (header + SCHEMA_STRING + optional
// FRAME_INDEX + payload) from a voidstar. `build_voidstar_data_packet_parts`
// does the shared work: size the value, build metadata, optionally
// flatten and zstd-compress it, assemble the 32-byte header. Emit strategies differ:
// `mlc_save_voidstar` writes to a temp file then renames for atomicity;
// the fd variant writes linearly to a caller-supplied fd.

// Emit-ready components of a voidstar DATA packet. An uncompressed payload
// is not materialised: it is flattened straight into the fd when written.
struct VoidstarDataPacketParts {
    hdr_bytes: [u8; morloc_runtime_types::packet::PKT_HEADER_SIZE],
    metadata: Vec<u8>,
    payload_len: usize,
    payload: PacketPayload,
}

enum PacketPayload {
    Flat { data: crate::shm::AbsPtr, schema: crate::schema::Schema },
    Compressed(Vec<u8>),
}

unsafe fn build_voidstar_data_packet_parts(
    data: *const c_void,
    schema: *const CSchema,
    clvl: crate::compression::CompressionLevel,
) -> Result<VoidstarDataPacketParts, MorlocError> {
    let schema_str = crate::packet_ffi::root_text(schema)?;
    let schema_rs = crate::cschema::CSchema::to_rust(schema);
    let abs = data as crate::shm::AbsPtr;

    // Self-describing SCHEMA_STRING lets IFile / `morloc-nexus file`
    // read the payload schema straight from the packet metadata.
    let mut schema_body = schema_str.as_bytes().to_vec();
    schema_body.push(0); // NUL-terminator expected by decode_schema_entry
    let base_meta = crate::packet::append_metadata_entry(
        &[],
        crate::packet::METADATA_TYPE_SCHEMA_STRING,
        &schema_body,
    );

    let (metadata, payload, compression_byte, payload_len) = if clvl.is_none() {
        let total = crate::ffi::calc_voidstar_size_inner(abs, &schema_rs)?;
        let payload = PacketPayload::Flat { data: abs, schema: schema_rs };
        (base_meta, payload, crate::packet::PACKET_COMPRESSION_NONE, total)
    } else {
        let raw = crate::voidstar::flatten_to_buffer(abs, &schema_rs)?;
        let compressed = crate::compression::compress_payload_zstd(&raw, clvl);
        drop(raw);
        let (bytes, frames) = compressed?;
        let body = crate::packet::encode_frame_index_entry(&frames);
        let metadata = crate::packet::append_metadata_entry(
            &base_meta,
            crate::packet::METADATA_TYPE_FRAME_INDEX,
            &body,
        );
        let payload_len = bytes.len();
        (metadata, PacketPayload::Compressed(bytes), crate::packet::PACKET_COMPRESSION_ZSTD, payload_len)
    };

    let mut header = crate::packet::PacketHeader::data_mesg(
        crate::packet::PACKET_FORMAT_VOIDSTAR,
        payload_len as u64,
    );
    header.offset = metadata.len() as u32;
    let mut hdr_bytes = header.to_bytes();
    // Byte 15 is the data-command compression slot: 4 magic + 2 plain +
    // 2 version + 2 flavor + 2 mode + 1 cmd_type + 1 source + 1 format.
    hdr_bytes[15] = compression_byte;

    Ok(VoidstarDataPacketParts { hdr_bytes, metadata, payload_len, payload })
}

// Write parts sequentially to fd. A closed reader is `PipeClosed`.
unsafe fn write_data_packet_parts_to_fd(
    fd: libc::c_int,
    parts: &VoidstarDataPacketParts,
) -> Result<(), MorlocError> {
    use crate::utility::write_all_to_fd;
    write_all_to_fd(fd, &parts.hdr_bytes)?;
    write_all_to_fd(fd, &parts.metadata)?;
    match &parts.payload {
        PacketPayload::Compressed(bytes) => write_all_to_fd(fd, bytes),
        PacketPayload::Flat { data, schema } => {
            crate::packet_ffi::write_flat_voidstar_to_fd(fd, *data, schema, parts.payload_len)
        }
    }
}

pub(crate) unsafe fn mlc_save_voidstar(
    data: *const c_void,
    schema: *const CSchema,
    level: i64,
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> i32 {
    wrap_c_call(errmsg, 1, || {
        if path.is_null() {
            return Err(MorlocError::NullPointer);
        }

        // Resolve the level first so a bad value aborts before we allocate.
        let clvl = crate::compression::CompressionLevel::from_int(level)?;
        let parts = build_voidstar_data_packet_parts(data, schema, clvl)?;

        // Temp file in the target's parent dir for atomic rename on success.
        let path_str = CStr::from_ptr(path).to_string_lossy();
        let parent = std::path::Path::new(path_str.as_ref()).parent();
        let dir = match parent {
            Some(p) if !p.as_os_str().is_empty() => p.to_string_lossy().into_owned(),
            _ => ".".to_string(),
        };
        let tmp_template = format!("{}/morloc-tmp_XXXXXX\0", dir);
        let mut tmp_buf: Vec<u8> = tmp_template.into_bytes();
        let fd = morloc_runtime_types::fd::mkstemp(tmp_buf.as_mut_ptr() as *mut c_char);
        if fd < 0 {
            return Err(MorlocError::Io(std::io::Error::last_os_error()));
        }

        if let Err(e) = write_data_packet_parts_to_fd(fd, &parts) {
            libc::close(fd);
            libc::unlink(tmp_buf.as_ptr() as *const c_char);
            if matches!(e, MorlocError::PipeClosed) {
                crate::ipc_ffi::note_pipe_closed();
            }
            return Err(e);
        }

        if crate::utility::sync_file_data(fd) != 0 {
            let e = std::io::Error::last_os_error();
            libc::close(fd);
            libc::unlink(tmp_buf.as_ptr() as *const c_char);
            return Err(MorlocError::Io(e));
        }
        libc::close(fd);

        let guard = match crate::utility::ReplaceGuard::take(std::path::Path::new(path_str.as_ref())) {
            Ok(g) => g,
            Err(e) => {
                libc::unlink(tmp_buf.as_ptr() as *const c_char);
                return Err(MorlocError::Io(e));
            }
        };
        if libc::rename(tmp_buf.as_ptr() as *const c_char, path) != 0 {
            let e = std::io::Error::last_os_error();
            drop(guard);
            libc::unlink(tmp_buf.as_ptr() as *const c_char);
            return Err(MorlocError::Io(e));
        }
        drop(guard);
        Ok(0)
    })
}

//
// Companion to `mlc_save_voidstar` for cases where the destination is
// stdout or an already-opened fd (e.g. `morloc-nexus view --pattern`
// with data-packet output, which has no source packet to hand
// `normalize_data_packet_to_fd`). Returns total bytes written, or -1
// on error.
pub(crate) unsafe fn mlc_write_voidstar_data_packet_to_fd(
    data: *const c_void,
    schema: *const CSchema,
    level: u8,
    fd: libc::c_int,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        let clvl = crate::compression::CompressionLevel::from_u8(level)?;
        let parts = build_voidstar_data_packet_parts(data, schema, clvl)?;
        match write_data_packet_parts_to_fd(fd, &parts) {
            Err(MorlocError::PipeClosed) => return Ok(morloc_runtime_types::PACKET_TO_FD_PIPE_CLOSED),
            r => r?,
        }
        Ok((parts.hdr_bytes.len() + parts.metadata.len() + parts.payload_len) as i64)
    })
}

pub(crate) unsafe fn mlc_load(
    path: *const c_char,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    wrap_c_call(errmsg, ptr::null_mut(), || {
        if path.is_null() {
            return Err(MorlocError::NullPointer);
        }
        let shown = CStr::from_ptr(path).to_string_lossy();
        if let Err(e) = std::fs::metadata(shown.as_ref()) {
            return Err(MorlocError::Other(format!("cannot load '{shown}': {e}")));
        }
        crate::cli::load_packet_file(path, schema)
    })
}

pub(crate) unsafe fn mlc_hash(
    data: *const c_void,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_char {
    wrap_c_call(errmsg, ptr::null_mut(), || {
        let mut err: *mut c_char = ptr::null_mut();
        let hash = crate::cache::hash_voidstar(data, schema, 0, &mut err);
        if !err.is_null() {
            return Err(take_reason(err));
        }
        let cs = CString::new(format!("{:016x}", hash)).map_err(|_| MorlocError::Other("CString error".into()))?;
        Ok(crate::error::malloc_cstr(&cs))
    })
}

// -- mlc_narrow_check: the check of @narrow --

/// 0 when every byte of `data`, laid out as `src`, that lands in an
/// alphabet of `dst` is one of its symbols (INTR-11); otherwise -1 with the
/// first that is not named in `errmsg`.
pub(crate) unsafe fn mlc_narrow_check(
    data: *const c_void,
    src: *const CSchema,
    dst: *const CSchema,
    errmsg: *mut *mut c_char,
) -> libc::c_int {
    wrap_c_call(errmsg, -1, || {
        let (rs, rd) = (crate::packet_ffi::rust_schema(src), crate::packet_ffi::rust_schema(dst));
        crate::convert::check_narrow(data as *const u8, &rs, &rd).map(|()| 0)
    })
}

// -- mlc_compare: order two voidstar values --

/// -1, 0 or 1 as `a` orders before, with or after `b` (INTR-7).
pub(crate) unsafe fn mlc_compare(
    a: *const c_void,
    b: *const c_void,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> libc::c_int {
    wrap_c_call(errmsg, 0, || {
        let rs = crate::packet_ffi::rust_schema(schema);
        crate::compare::compare_voidstar_values(a as *const u8, b as *const u8, &rs).map(|o| o as libc::c_int)
    })
}

pub(crate) unsafe fn mlc_show(
    data: *const c_void,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_char {
    clear_errmsg(errmsg);

    use crate::json_ffi::voidstar_to_json_string;

    voidstar_to_json_string(data, schema, errmsg)
}

pub(crate) unsafe fn mlc_read(
    json_str: *const c_char,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    use crate::json_ffi::read_json_with_schema;

    wrap_c_call(errmsg, ptr::null_mut(), || {
        if json_str.is_null() {
            return Err(MorlocError::NullPointer);
        }
        let json_copy = libc::strdup(json_str);
        if json_copy.is_null() {
            return Err(MorlocError::Other("strdup failed".into()));
        }
        let mut err: *mut c_char = ptr::null_mut();
        let result = read_json_with_schema(ptr::null_mut(), json_copy, schema, &mut err);
        libc::free(json_copy as *mut c_void);
        if result.is_null() {
            let input = morloc_runtime_types::shown::quoted(CStr::from_ptr(json_str).to_string_lossy().trim());
            let reason = take_reason(err);
            return Err(MorlocError::Other(format!("parse failed on {input}: {reason}")));
        }
        Ok(result as *mut c_void)
    })
}

//
// Thin FFI shims around `crate::stream`. The kind byte selects which
// concrete open routine to invoke. OStream is routed through the typed
// entry point `mlc_open_ostream(schema, path)` because the writer
// needs the list schema at open time.

pub(crate) unsafe fn mlc_open(
    path: *const c_char,
    kind: u8,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        let path_str = utf8_arg(path, "mlc_open", "path")?;
        crate::stream::open_dispatch(path_str, kind)
    })
}

/// `@open path :: <IO> (OStream T)` -- typed open; `schema` is the root of
/// `[T]` from the pool's table. The file is created or silently overwritten (`O_CREAT`,
/// UNIX convention -- use `@append` for append semantics), a
/// non-blocking exclusive flock is acquired to reject live concurrent
/// writers, and the stream header is written with the schema metadata
/// block.
pub(crate) unsafe fn mlc_open_ostream(
    schema: *const CSchema,
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        let root = root_arg(schema, "mlc_open_ostream");
        crate::stream::open_ostream_with_schema(utf8_arg(path, "mlc_open_ostream", "path")?, root)
    })
}

// FMT-12, PANIC-13: an open writes the text of the root it is given; only a
// binding defect passes anything else.
#[track_caller]
pub(crate) unsafe fn root_arg<'a>(schema: *const CSchema, fn_name: &str) -> &'a std::sync::Arc<crate::schema::SchemaRoot> {
    if schema.is_null() {
        morloc_runtime_types::panic::fatal(&format!("{fn_name}: null schema"));
    }
    match CSchema::root(schema) {
        Ok(root) => root,
        Err(e) => morloc_runtime_types::panic::fatal(&format!("{fn_name}: {e}")),
    }
}
/// Open a channel for values of the list schema `schema`: one handle,
/// written by its producer as an OStream and read by any pool as an
/// IStream. Returns the handle, or -1 with `errmsg` set.
pub(crate) unsafe fn mlc_open_channel(
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || crate::stream::shared_open_channel(root_arg(schema, "mlc_open_channel")))
}

/// Settle a channel whose readers are done with it; see
/// `shared_settle_channel`. On a failure a reader was handed, returns false
/// with the producer's message, unchanged, in `errmsg`.
pub(crate) unsafe fn mlc_settle(handle: i64, errmsg: *mut *mut c_char) -> bool {
    clear_errmsg(errmsg);
    match crate::stream::shared_settle_channel(handle) {
        Ok(()) => true,
        Err(MorlocError::Other(msg)) => {
            match std::ffi::CString::new(msg.replace('\0', " ")) {
                Ok(c) => *errmsg = crate::error::malloc_cstr(&c),
                Err(_) => set_errmsg(errmsg, &MorlocError::Other("the stream's producer failed".into())),
            }
            false
        }
        Err(e) => {
            set_errmsg(errmsg, &e);
            false
        }
    }
}

/// `@open path :: <IO> (IStream T)` -- typed open; `schema` is the root of
/// `[T]`. For a real file
/// the schema is read off disk; for the `/dev/stdin` sentinel the schema
/// declares the opener's type to the nexus (which guards the incoming
/// stream) and routes reads through the pool-nexus RPC channel.
pub(crate) unsafe fn mlc_open_istream(
    schema: *const CSchema,
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        let root = root_arg(schema, "mlc_open_istream");
        crate::stream::open_dispatch_istream(utf8_arg(path, "mlc_open_istream", "path")?, root)
    })
}

/// A stream file given as the list `schema` is the root of, for a pool that
/// decodes it batch by batch.
pub(crate) unsafe fn mlc_open_finished_istream(
    schema: *const CSchema,
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        let root = root_arg(schema, "mlc_open_finished_istream");
        crate::stream::open_dispatch_finished_istream(utf8_arg(path, "mlc_open_finished_istream", "path")?, root)
    })
}

/// `@open path :: <IO> (IFile a)`: `schema` is the root of `a`, which
/// the file's stored schema must match.
pub(crate) unsafe fn mlc_open_ifile(
    schema: *const CSchema,
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        let root = root_arg(schema, "mlc_open_ifile");
        crate::stream::open_dispatch_ifile(utf8_arg(path, "mlc_open_ifile", "path")?, root)
    })
}

/// `@stdin :: <IO> IStream a` -- typed intrinsic. Element schema is
/// passed by the codegen from `T`. Nexus owns fd 0; this call
/// registers a slot that routes `mlc_next` through the pool-nexus
/// RPC socket. At most one `@stdin` per nexus (enforced via CAS on
/// the registry's stdin claim slot).
pub(crate) unsafe fn mlc_open_stdin(
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> i64 {
    open_stdio_ffi(
        schema,
        morloc_runtime_types::packet::MLC_KIND_ISTREAM,
        crate::stream::STDIO_KIND_STDIN,
        "mlc_open_stdin",
        errmsg,
    )
}

/// `@stdout :: <IO> OStream a` -- typed intrinsic. SLOT-16: the nexus
/// writes fd 1. At most one `@stdout` per nexus.
pub(crate) unsafe fn mlc_open_stdout(
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> i64 {
    open_stdio_ffi(
        schema,
        morloc_runtime_types::packet::MLC_KIND_OSTREAM,
        crate::stream::STDIO_KIND_STDOUT,
        "mlc_open_stdout",
        errmsg,
    )
}

/// Reclaim any stdio singleton (@stdout/@stderr/@stdin) claim this pool
/// dispatch left open -- e.g. an exception unwound past @close. Every pool
/// language must call this after a dispatch returns so a leaked claim does
/// not wedge the next @stdout open with "already open". The Rust/C++ pool
/// loop (pool_dispatch_packet) calls the underlying reclaim directly;
/// Python and R call this C-ABI wrapper from their per-dispatch handlers.
/// Cheap on the common no-stdio path (thread-local reads).
pub(crate) unsafe fn mlc_reclaim_stdio_after_dispatch() {
    crate::stream::pool_reclaim_stdio_after_dispatch();
}

/// `@stderr :: <IO> OStream a` -- typed intrinsic. SLOT-16: the nexus
/// writes fd 2. At most one `@stderr` per nexus.
pub(crate) unsafe fn mlc_open_stderr(
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> i64 {
    open_stdio_ffi(
        schema,
        morloc_runtime_types::packet::MLC_KIND_OSTREAM,
        crate::stream::STDIO_KIND_STDERR,
        "mlc_open_stderr",
        errmsg,
    )
}

/// Shared FFI shim behind the three `mlc_open_std{in,out,err}` entry
/// points. Takes the root and dispatches to
/// `stream::open_stdio` with the appropriate kind pair.
unsafe fn open_stdio_ffi(
    schema: *const CSchema,
    kind: u8,
    stdio_kind: u8,
    fn_name: &str,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || crate::stream::open_stdio(kind, stdio_kind, root_arg(schema, fn_name)))
}

pub(crate) unsafe fn mlc_close(
    handle: i64,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    match crate::stream::close_handle(handle) {
        Ok(()) => 0,
        // A broken pipe while flushing the final footer is an <IO> condition,
        // not a recoverable error (see mlc_write): reserved code, no errmsg.
        Err(MorlocError::PipeClosed) => crate::ipc_ffi::note_pipe_closed(),
        Err(e) => {
            set_errmsg(errmsg, &e);
            1
        }
    }
}

pub(crate) unsafe fn mlc_fschema(
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> *mut c_char {
    wrap_c_call(errmsg, ptr::null_mut(), || {
        let schema = crate::stream::read_schema_from_file(utf8_arg(path, "mlc_fschema", "path")?)?;
        let cs = CString::new(schema)
            .map_err(|e| MorlocError::Other(format!("mlc_fschema: schema string contains NUL: {}", e)))?;
        Ok(crate::error::malloc_cstr(&cs))
    })
}

pub use morloc_runtime_types::abi::IFileWalkArg;

/// Unified IFile pattern walker. The `path` string encodes a single
/// walk-step chain consumed by `crate::stream::ifile_walk`:
///
///   * `.<int>`  - tuple/record-index field step
///   * `.<name>` - record-field-key step
///   * `.[]`     - bracket-index leaf, consumes 1 arg (the index)
///   * `.[:]`    - bracket-slice leaf, consumes 3 args (start, stop, step)
///
/// Field steps consume no runtime args; bracket steps consume their
/// args from `args` in DFS order. Runtime args are presence-tagged
/// (see `IFileWalkArg`): bracket-index requires `has = 1`; bracket-
/// slice accepts any combination of present/absent bounds.
///
/// Returns an AbsPtr to a freshly-allocated SHM block holding the
/// materialized value (with sub-allocations also in SHM). The caller
/// is responsible for freeing via `shfree` -- the active `eval_arena`
/// does this automatically when its scope ends.
pub(crate) unsafe fn mlc_ifile_walk(
    handle: i64,
    path: *const c_char,
    args_ptr: *const IFileWalkArg,
    n_args: u64,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    wrap_c_call(errmsg, ptr::null_mut(), || {
        let path_str = utf8_arg(path, "mlc_ifile_walk", "path")?;
        let args_slice: &[IFileWalkArg] = if n_args == 0 || args_ptr.is_null() {
            &[]
        } else {
            std::slice::from_raw_parts(args_ptr, n_args as usize)
        };
        crate::stream::ifile_walk(handle, path_str, args_slice).map(|p| p as *mut c_void)
    })
}

/// `@next` on an IStream handle: materialise the current sub-packet,
/// advance the cursor, return an AbsPtr to a freshly-allocated SHM
/// Array<a> ready to be wrapped by the per-language `from_voidstar`.
/// On EOF returns an Array with size 0 and `data == RELNULL`; the
/// pool surfaces this as an empty list.
pub(crate) unsafe fn mlc_next(
    handle: i64,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    wrap_c_call(errmsg, ptr::null_mut(), || crate::stream::next_subpacket(handle).map(|p| p as *mut c_void))
}

/// A pool's decoder for `mlc_next_with`: 0 when it decoded the batch,
/// nonzero when it failed and kept its own error.
pub type NextDecode = unsafe extern "C" fn(ctx: *mut c_void, data: *const c_void, space: crate::voidstar::MorlocSpace) -> i32;

/// `@next` decoding the batch in place (SLOT-25): 0 when `decode` read it,
/// 1 when `decode` failed (whatever the runtime did after), -1 with
/// `errmsg` set when the runtime failed.
pub(crate) unsafe fn mlc_next_with(
    handle: i64,
    decode: Option<NextDecode>,
    ctx: *mut c_void,
    errmsg: *mut *mut c_char,
) -> i32 {
    wrap_c_call(errmsg, -1, || {
        let Some(decode) = decode else {
            return Err(MorlocError::Other("mlc_next_with: no decoder".into()));
        };
        let mut rc = 0;
        let res = crate::stream::shared_next_with(handle, &mut |data, space| {
            rc = decode(ctx, data as *const c_void, space);
        });
        if rc != 0 {
            return Ok(1);
        }
        res.map(|()| 0)
    })
}

/// A pool's callback for `mlc_ifile_slice_with`, given the slice's length
/// before any piece: 0 to go on, nonzero having kept its own error.
pub type SliceBegin = unsafe extern "C" fn(ctx: *mut c_void, n: u64) -> i32;

/// `.[start:stop]` on an IFile decoded piece by piece in place (SLOT-25):
/// `bounds` holds start and stop. 0 when every piece was decoded, 1 when a
/// callback failed (whatever the runtime did after), -1 with `errmsg` set
/// when the runtime failed.
pub(crate) unsafe fn mlc_ifile_slice_with(
    handle: i64,
    bounds: *const IFileWalkArg,
    on_begin: Option<SliceBegin>,
    decode: Option<NextDecode>,
    ctx: *mut c_void,
    errmsg: *mut *mut c_char,
) -> i32 {
    wrap_c_call(errmsg, -1, || {
        let (Some(on_begin), Some(decode)) = (on_begin, decode) else {
            return Err(MorlocError::Other("mlc_ifile_slice_with: no callback".into()));
        };
        if bounds.is_null() {
            return Err(MorlocError::Other("mlc_ifile_slice_with: no bounds".into()));
        }
        let b = std::slice::from_raw_parts(bounds, 2);
        let opt = |a: &IFileWalkArg| if a.has != 0 { Some(a.value) } else { None };
        let done = crate::stream::shared_ifile_slice_with(
            handle,
            opt(&b[0]),
            opt(&b[1]),
            &mut |n| on_begin(ctx, n as u64) == 0,
            &mut |data, space| decode(ctx, data as *const c_void, space) == 0,
        )?;
        Ok(if done { 0 } else { 1 })
    })
}

/// Read the next frame (sub-packet) of a file-backed IStream as a fresh SHM
/// Array<a>. At the end of the stream returns null and sets `*eof` to 1; an
/// empty frame is an empty Array with `*eof` 0. Used by `@replay`.
pub(crate) unsafe fn mlc_next_frame(
    handle: i64,
    eof: *mut i32,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    if !eof.is_null() {
        *eof = 0;
    }
    wrap_c_call(errmsg, ptr::null_mut(), || match crate::stream::shared_next_frame(handle)? {
        Some(p) => Ok(p as *mut c_void),
        None => {
            if !eof.is_null() {
                *eof = 1;
            }
            Ok(ptr::null_mut())
        }
    })
}

/// `@streamLayout` on an IFile handle: return an AbsPtr to a freshly
/// allocated SHM voidstar `Array<Tuple3<U64,U64,U64>>` holding one
/// `(element_offset, element_count, uncompressed_size)` triple per
/// sub-packet, ready for the per-language `from_voidstar`. A DATA packet
/// yields a single triple; an empty stream yields an empty array. The only
/// failure is a malformed packet.
pub(crate) unsafe fn mlc_stream_layout(
    handle: i64,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    wrap_c_call(errmsg, ptr::null_mut(), || {
        let triples = crate::stream::shared_stream_layout(handle)?;
        // Materialise the triples into a voidstar `Array<(U64,U64,U64)>` through
        // the canonical eval-pipeline reader (the same multi-block SHM layout the
        // per-language `from_voidstar` and the eval `deep_copy`/`shfree` expect).
        // N is the sub-packet count (small), so the JSON round-trip is cheap.
        use std::fmt::Write as _;
        let mut json = String::with_capacity(triples.len() * 24 + 2);
        json.push('[');
        for (i, (eo, ec, us)) in triples.iter().enumerate() {
            if i > 0 {
                json.push(',');
            }
            let _ = write!(json, "[{},{},{}]", eo, ec, us);
        }
        json.push(']');
        let schema = morloc_runtime_types::schema::parse_schema("at3u8u8u8")?;
        crate::json::read_json_with_schema(&json, &schema).map(|p| p as *mut c_void)
    })
}

/// `@write level value handle`: append the elements of `value`
/// (a SHM voidstar `Array<T>`) to the OStream's internal SHM buffer.
/// The buffer flushes as one sub-packet when it fills (default 16
/// MiB, overridable via `MORLOC_WRITE_BUFFER_BYTES`), at `@flush`,
/// or at `@close`. The compression level is locked in by the first
/// write and enforced uniform on subsequent writes.
///
/// Element atomicity: a single element wider than the buffer is
/// written as its own oversize sub-packet. Lists that partly fit
/// flush, then resume buffering in the fresh buffer.
pub(crate) unsafe fn mlc_write(
    level: i64,
    handle: i64,
    payload_voidstar: *const c_void,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    let written = crate::compression::CompressionLevel::from_int(level).and_then(|l| {
        crate::stream::write_subpacket(handle, l, payload_voidstar as crate::shm::AbsPtr)
    });
    write_result(written, errmsg)
}

unsafe fn write_result(r: Result<(), MorlocError>, errmsg: *mut *mut c_char) -> i32 {
    match r {
        Ok(()) => 0,
        // Broken pipe is an <IO> condition, not a recoverable error: return
        // the reserved code with NO errmsg so the C++ shim throws a distinct
        // MorlocPipeClosed that @catch does not swallow.
        Err(MorlocError::PipeClosed) => crate::ipc_ffi::note_pipe_closed(),
        Err(e) => {
            set_errmsg(errmsg, &e);
            1
        }
    }
}

/// SLOT-36: begin an in-place `@write` batch on `handle`.
pub(crate) unsafe fn mlc_write_begin(level: i64, handle: i64, flags: i32, errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    let nowait = flags & morloc_runtime_types::MLC_WRITE_NOWAIT != 0;
    let begun = crate::compression::CompressionLevel::from_int(level).and_then(|l| crate::stream::write_begin(handle, l, nowait));
    match begun {
        Ok(crate::stream::Begun::Fallback) => morloc_runtime_types::MLC_WRITE_FALLBACK,
        r => write_result(r.map(|_| ()), errmsg),
    }
}

/// SLOT-36: the room for one element of `size` portable bytes.
pub(crate) unsafe fn mlc_write_place(size: u64, reached: *const u8, room: *mut crate::stream::MlcRoom, errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    match crate::stream::write_place(size as usize, reached) {
        Ok(None) => morloc_runtime_types::MLC_WRITE_WOULD_BLOCK,
        r => write_result(
            r.map(|r| {
                // SAFETY: SLOT-36: the caller passes room for one MlcRoom.
                unsafe { *room = r.expect("matched above") }
            }),
            errmsg,
        ),
    }
}

/// SLOT-36: the code for a leaf whose bytes were refused.
fn refused_code(f: crate::stream::Fault) -> i32 {
    if f.symbol {
        morloc_runtime_types::MLC_WRITE_NOT_SYMBOL
    } else {
        morloc_runtime_types::MLC_WRITE_NOT_TEXT
    }
}

/// SLOT-36: place and write one leaf element (`mlc_write_place_bytes` in
/// morloc.h).
pub(crate) unsafe fn mlc_write_place_bytes(
    src: *const u8,
    n: u64,
    flags: u32,
    reached: *const u8,
    end: *mut *const u8,
    bad: *mut i64,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    let mut first_bad = None;
    let r = usize::try_from(n)
        .map_err(|_| MorlocError::Other("@write: a leaf is too large".into()))
        .and_then(|n| crate::stream::write_place_bytes(src, n, flags, reached, &mut first_bad));
    match r {
        Ok(None) => morloc_runtime_types::MLC_WRITE_WOULD_BLOCK,
        Ok(Some(e)) => {
            // SAFETY: SLOT-36: the caller passes room for the end pointer.
            unsafe { *end = e };
            0
        }
        Err(e) => match first_bad {
            Some(f) => {
                // SAFETY: SLOT-36: the caller passes room for the offset.
                unsafe { *bad = f.at as i64 };
                set_errmsg(errmsg, &e);
                refused_code(f)
            }
            None => write_result(Err(e), errmsg),
        },
    }
}

/// SLOT-36: one leaf of a list of leaves (`mlc_piece_t` in morloc.h).
#[repr(C)]
#[derive(Clone, Copy)]
pub struct MlcPiece {
    pub data: *const u8,
    pub n: u64,
}

/// SLOT-36: place and write one list-of-leaves element (`mlc_write_place_pieces`
/// in morloc.h).
#[allow(clippy::too_many_arguments)]
pub(crate) unsafe fn mlc_write_place_pieces(
    pieces: *const MlcPiece,
    k: u64,
    flags: u32,
    reached: *const u8,
    end: *mut *const u8,
    bad_piece: *mut i64,
    bad: *mut i64,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    let mut first_bad = None;
    let too_large = || MorlocError::Other("@write: a list of leaves is too large".into());
    let r = usize::try_from(k).map_err(|_| too_large()).and_then(|k| {
        let given: &[MlcPiece] = if k == 0 { &[] } else { std::slice::from_raw_parts(pieces, k) };
        let pieces = given
            .iter()
            .map(|p| usize::try_from(p.n).map(|n| (p.data, n)).map_err(|_| too_large()))
            .collect::<Result<Vec<_>, _>>()?;
        crate::stream::write_place_pieces(&pieces, flags, reached, &mut first_bad)
    });
    match r {
        Ok(None) => morloc_runtime_types::MLC_WRITE_WOULD_BLOCK,
        Ok(Some(e)) => {
            // SAFETY: SLOT-36: the caller passes room for the end pointer.
            unsafe { *end = e };
            0
        }
        Err(e) => match first_bad {
            Some((j, f)) => {
                // SAFETY: SLOT-36: the caller passes room for the two offsets.
                unsafe {
                    *bad_piece = j as i64;
                    *bad = f.at as i64;
                }
                set_errmsg(errmsg, &e);
                refused_code(f)
            }
            None => write_result(Err(e), errmsg),
        },
    }
}

/// SLOT-36: the slots of up to `k` fixed-width or inline `Int` elements.
pub(crate) unsafe fn mlc_write_place_run(k: u64, reached: *const u8, slots: *mut *mut u8, placed: *mut u64, errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    match crate::stream::write_place_run(k as usize, reached) {
        Ok(None) => morloc_runtime_types::MLC_WRITE_WOULD_BLOCK,
        r => write_result(
            r.map(|r| {
                let (p, n) = r.expect("matched above");
                // SAFETY: SLOT-36: the caller passes one pointer and one count.
                unsafe {
                    *slots = p;
                    *placed = n as u64;
                }
            }),
            errmsg,
        ),
    }
}

/// SLOT-37: wait for the queue room a would-block placement lacked.
pub(crate) unsafe fn mlc_write_wait(reached: *const u8, errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    write_result(crate::stream::write_wait(reached), errmsg)
}

/// SLOT-36
pub(crate) unsafe fn mlc_write_commit(reached: *const u8, errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    write_result(crate::stream::write_commit(reached), errmsg)
}

/// `@flush handle`: force any buffered elements to be written as a
/// sub-packet now, without closing the stream. No-op when the buffer
/// is empty. Useful for tests that need deterministic sub-packet
/// boundaries and for user code wanting to make progress visible to
/// concurrent readers.
pub(crate) unsafe fn mlc_flush(
    handle: i64,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    write_result(crate::stream::shared_flush_buffer(handle), errmsg)
}

/// Write the list `batch` as one element of a stream of lists, and flush it
/// (FOLD-9).
pub(crate) unsafe fn mlc_put_batch(
    handle: i64,
    batch: *const c_void,
    errmsg: *mut *mut c_char,
) -> i32 {
    use crate::shm::{abs2rel, shfree, shmalloc, AbsPtr, Array};
    clear_errmsg(errmsg);
    let put = || {
        let data = abs2rel(batch as AbsPtr)?;
        let one = shmalloc(std::mem::size_of::<Array>())?;
        *(one as *mut Array) = Array { size: 1, data };
        let written = crate::stream::write_subpacket(handle, crate::compression::CompressionLevel::NONE, one);
        let _ = shfree(one);
        written.and_then(|()| crate::stream::shared_flush_buffer(handle))
    };
    write_result(put(), errmsg)
}

/// @tell: number of elements written to the process's @stdout OStream so far
/// (0 if none open).
pub(crate) unsafe fn mlc_tell(errmsg: *mut *mut c_char) -> u64 {
    wrap_c_call(errmsg, 0, crate::stream::stdout_element_count)
}

/// `@append schema path`: open an existing stream file for append.
/// The schema must match the file's stored schema (mismatches error
/// before any bytes are written). Returns a fresh OSTREAM handle whose
/// cursor sits at the resume offset (end of the last complete sub-packet).
pub(crate) unsafe fn mlc_append(
    schema: *const CSchema,
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        let root = root_arg(schema, "mlc_append");
        crate::stream::append_to_path(utf8_arg(path, "mlc_append", "path")?, root)
    })
}

/// `@concat paths dest`: byte-level concat of stream files into `dest`.
pub(crate) unsafe fn mlc_concat(
    paths: *const *const c_char,
    n_paths: usize,
    dest: *const c_char,
    errmsg: *mut *mut c_char,
) -> i32 {
    wrap_c_call(errmsg, 1, || {
        let dest_str = utf8_arg(dest, "mlc_concat", "dest")?;
        if n_paths == 0 {
            return Err(MorlocError::Other("mlc_concat: empty paths".into()));
        }
        if paths.is_null() {
            return Err(MorlocError::Other("mlc_concat: null paths".into()));
        }
        let mut path_strs: Vec<&str> = Vec::with_capacity(n_paths);
        for i in 0..n_paths {
            let p = *paths.add(i);
            if p.is_null() {
                return Err(MorlocError::Other(format!("mlc_concat: null path at index {}", i)));
            }
            let s = CStr::from_ptr(p)
                .to_str()
                .map_err(|_| MorlocError::Other(format!("mlc_concat: path at index {} not valid UTF-8", i)))?;
            path_strs.push(s);
        }
        crate::stream::concat_files(&path_strs, dest_str).map(|()| 0)
    })
}

/// `@stream :: IFile [a] -> <IO> IStream a`: open a fresh IStream slot
/// bound to the same path as the source IFile.
pub(crate) unsafe fn mlc_stream(
    ifile_handle: i64,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || crate::stream::derive_istream(ifile_handle))
}

/// Total element count of an IFile (`length f`). Cheap: reads the
/// cached value from the StreamDiag block populated at open time.
/// Errors when the file's value type is not a list (the length of a
/// tuple/record IFile is meaningless).
pub(crate) unsafe fn mlc_ifile_length(
    handle: i64,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || crate::stream::handle_length(handle).map(|n| n as i64))
}

//
// The SHM stream registry stores each handle's identity (path, schema,
// cursor, etc.) but the file descriptor + mmap region are per-process
// and not shareable across forks. So to pass a handle across a pool
// boundary the sender's bridge calls `mlc_handle_pack_path` to read out
// the file path (and kind), the path travels on the wire as a UTF-8
// string, and the receiver's bridge calls `mlc_handle_unpack_path` to
// bind a fresh local handle via `open_dispatch`. Each pool's
// `eval_arena` closes the handle it opened on scope exit; the sender's
// `@close` does not affect the receiver, and vice versa.
//
// Return convention: `*mut c_char` is a malloc'd, NUL-terminated UTF-8
// string owned by the caller. The caller frees with libc::free. Errors
// return NULL and set errmsg.

// Suballoc-cost lookup for the per-language `get_shm_size` sizing pass on
// embedded stream-handle fields. Since bridge codecs now uniformly emit
// TAG_HANDLE (the intra-nexus fast path -- bare slot id in the inline
// 16-byte field, no suballoc), every kind returns 0. The cross-nexus
// TAG_PATH rewrite happens at the SLURM boundary via
// `handle_scan::rewrite_data_packet_for_persistence`, not through the bridge
// codec. Returns -1 on error (kept for ABI parity with the earlier
// variant).
pub(crate) unsafe fn mlc_handle_path_len(
    _handle: i64,
    errmsg: *mut *mut c_char,
) -> i64 {
    clear_errmsg(errmsg);
    0
}

//
// A stream-handle field on the wire is the 16-byte tagged form documented
// in `morloc_runtime_types::stream_handle`. The tag byte at offset 0
// picks the encoding (`TAG_PATH = 0`: payload is a relptr to a path
// suballoc; `TAG_HANDLE = 1`: payload is a bare slot id). Per-language
// bridges call the entries below to lay down or read back the field
// without hand-rolling the byte layout.

/// Write a stream-handle field at `dest` using `tag` to pick the
/// encoding. For `TAG_PATH`, the path bytes (with a `u64` length prefix)
/// are written into the suballoc region at `*cursor` and `*cursor` is
/// advanced. For `TAG_HANDLE`, only the inline field is touched.
///
/// `dest` points at a 16-byte stream-handle field slot. `cursor` points
/// at the bridge's voidstar suballoc cursor; only consulted when
/// `tag == TAG_PATH`. Returns 0 on success, 1 on error.
pub(crate) unsafe fn mlc_write_stream_field(
    handle: i64,
    dest: *mut c_void,
    cursor: *mut *mut c_void,
    tag: u8,
    errmsg: *mut *mut c_char,
) -> i32 {
    use crate::shm;
    use morloc_runtime_types::stream_handle as sh;
    wrap_c_call(errmsg, 1, || {
        if dest.is_null() {
            return Err(MorlocError::Other("mlc_write_stream_field: null dest".into()));
        }
        let field_ptr = dest as *mut u8;
        match tag {
            sh::TAG_PATH => {
                if cursor.is_null() {
                    return Err(MorlocError::Other("mlc_write_stream_field: null cursor for TAG_PATH".into()));
                }
                let path = crate::stream::handle_path(handle)?;
                let path_bytes = path.as_bytes();
                if path_bytes.is_empty() {
                    sh::write_field(field_ptr, sh::TAG_PATH, sh::RELNULL_PAYLOAD);
                    return Ok(0);
                }
                let cur = *cursor as *mut u8;
                let rel = shm::abs2rel(cur)?;
                sh::write_path_suballoc(cur, path_bytes);
                sh::write_field(field_ptr, sh::TAG_PATH, sh::path_payload(rel));
                *cursor = cur.add(sh::path_suballoc_size(path_bytes.len())) as *mut c_void;
                Ok(0)
            }
            sh::TAG_HANDLE => {
                sh::write_field(field_ptr, sh::TAG_HANDLE, sh::handle_payload(handle));
                Ok(0)
            }
            _ => Err(MorlocError::Other(format!("mlc_write_stream_field: unsupported tag {}", tag))),
        }
    })
}

/// Legacy entry point: writes a stream-handle field. Always emits
/// `TAG_HANDLE` (the intra-nexus fast path -- bare slot id, no path
/// suballoc). This is correct for every pool-to-pool call within one
/// nexus because both sides attach to the same SHM registry.
///
/// Packets that cross a nexus boundary (SLURM egress in
/// `slurm_ffi::remote_call`) are rewritten to `TAG_PATH` form by
/// `handle_scan::rewrite_data_packet_for_persistence` before they leave the
/// local registry -- the boundary is a much better place to know
/// "does the receiver share my SHM?" than every bridge marshal site.
///
/// Forwarded to `mlc_write_stream_field` until per-language bridges
/// migrate to call that directly with an explicit tag.
pub(crate) unsafe fn mlc_write_handle_voidstar(
    handle: i64,
    dest: *mut c_void,
    cursor: *mut *mut c_void,
    errmsg: *mut *mut c_char,
) -> i32 {
    use morloc_runtime_types::stream_handle as sh;
    mlc_write_stream_field(handle, dest, cursor, sh::TAG_HANDLE, errmsg)
}

//
// Per-element `mlc_handle_path_len` and `mlc_write_handle_voidstar` acquire
// the registry mutex N times for an N-handle vector. These batched entries
// fold the lock into one acquisition for the whole array, and also drop
// the per-element `String::clone()` that the singular path lookups have
// to take (we only ever need `.len()` or `.as_bytes()`).
//
// The bridges use these for the array overloads of get_shm_size and
// to_voidstar; the singular path stays for cases where the handle is
// embedded inside a wider record.

pub(crate) unsafe fn mlc_handles_path_lens(
    handles: *const i64,
    n: usize,
    out_lens: *mut i64,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        if n == 0 {
            return Ok(0);
        }
        if handles.is_null() {
            return Err(MorlocError::Other("mlc_handles_path_lens: null handles".into()));
        }
        let hs = std::slice::from_raw_parts(handles, n);
        let outs = if out_lens.is_null() {
            None
        } else {
            Some(std::slice::from_raw_parts_mut(out_lens, n))
        };
        crate::stream::handles_path_lens(hs, outs).map(|sum| sum as i64)
    })
}

pub(crate) unsafe fn mlc_write_handles_voidstar(
    handles: *const i64,
    n: usize,
    dest: *mut c_void,
    elem_stride: usize,
    cursor: *mut *mut c_void,
    errmsg: *mut *mut c_char,
) -> i32 {
    wrap_c_call(errmsg, 1, || {
        if n == 0 {
            return Ok(0);
        }
        if handles.is_null() || dest.is_null() || cursor.is_null() {
            return Err(MorlocError::Other("mlc_write_handles_voidstar: null handles, dest, or cursor".into()));
        }
        let hs = std::slice::from_raw_parts(handles, n);
        let mut cur = *cursor as *mut u8;
        crate::stream::write_handles_voidstar(hs, dest as *mut u8, elem_stride, &mut cur)?;
        *cursor = cur as *mut c_void;
        Ok(0)
    })
}

/// Read a stream-handle field from voidstar and produce a local handle.
///
/// `field_ptr` points at the 16-byte stream-handle field. `base_ptr` is
/// the relptr base for `TAG_PATH` payloads: NULL means the payload is
/// SHM-relative; non-NULL means payload is a base-relative offset
/// (used when reading from mmap'd file regions). `kind` selects the
/// receiver's open kind (`MLC_KIND_IFILE` / `MLC_KIND_OSTREAM` /
/// `MLC_KIND_ISTREAM`) when a `TAG_PATH` field has to be opened locally.
///
/// On `TAG_HANDLE`, the bare slot id in the payload is returned after
/// generation-checking it against the local SHM registry -- a foreign
/// nexus's handle that accidentally arrives here surfaces as a clean
/// generation-mismatch error.
///
/// Returns -1 and sets errmsg on any failure.
pub(crate) unsafe fn mlc_read_stream_field(
    field_ptr: *const c_void,
    space: crate::voidstar::MorlocSpace,
    kind: u8,
    storage: &std::sync::Arc<crate::schema::SchemaRoot>,
    errmsg: *mut *mut c_char,
) -> i64 {
    use morloc_runtime_types::stream_handle as sh;
    wrap_c_call(errmsg, -1, || {
        if field_ptr.is_null() {
            return Err(MorlocError::Other("mlc_read_stream_field: null field_ptr".into()));
        }
        let field_bytes = field_ptr as *const u8;
        let tag = sh::read_tag(field_bytes);
        let payload = sh::read_payload(field_bytes);
        match tag {
            sh::TAG_PATH => {
                // The suballoc {size: u64, bytes...}, checked against `space`.
                let Some(block) = crate::voidstar::path_suballoc(&space, payload)? else {
                    return Err(MorlocError::Other(
                        "mlc_read_stream_field: path-form field has RELNULL payload".into(),
                    ));
                };
                let path_bytes = &block[8..];
                const PATH_MAX: usize = 4096;
                if path_bytes.is_empty() {
                    return Err(MorlocError::Other("mlc_read_stream_field: empty path".into()));
                }
                if path_bytes.len() >= PATH_MAX {
                    return Err(MorlocError::Other(format!(
                        "mlc_read_stream_field: path too long ({} bytes, max {})",
                        path_bytes.len(), PATH_MAX - 1,
                    )));
                }
                let path_str = std::str::from_utf8(path_bytes)
                    .map_err(|_| MorlocError::Other("mlc_read_stream_field: path is not valid UTF-8".into()))?;
                let handle = crate::stream::open_typed(path_str, kind, storage)?;
                crate::eval_arena::record_slot_if_active(handle);
                Ok(handle)
            }
            sh::TAG_HANDLE => {
                // Intra-nexus shared-slot fast path. Verify the slot is live
                // at the claimed generation; anything else means the handle
                // crossed a nexus boundary it shouldn't have (or the slot
                // was reused), and we surface a generation-mismatch error
                // instead of returning a wild value.
                let handle = sh::payload_handle(payload);
                let (gen_claim, slot_idx) = crate::stream::unpack_handle(handle);
                let Some(slot) = crate::stream::slot_ref(slot_idx) else {
                    return Err(MorlocError::Other(format!(
                        "mlc_read_stream_field: handle-form payload references \
                         slot {} which is out of range in this registry; the \
                         handle likely originated in a different nexus",
                         slot_idx,
                    )));
                };
                let gen_now = crate::stream::current_gen(slot);
                if gen_now != gen_claim {
                    return Err(MorlocError::Other(format!(
                        "mlc_read_stream_field: handle-form generation mismatch \
                         (claim {}, slot {}); handle is stale or from another nexus",
                         gen_claim, gen_now,
                    )));
                }
                crate::stream::check_handle_type(handle, kind, storage)?;
                Ok(handle)
            }
            _ => Err(MorlocError::Other(format!("mlc_read_stream_field: unsupported encoding tag {}", tag))),
        }
    })
}

/// `mlc_read_stream_field` for a pool: `handle_node` is the node of the
/// argument's schema that types the handle, and carries what its file
/// stores (FMT-9).
pub(crate) unsafe fn mlc_read_handle_voidstar(
    arr: *const c_void,
    space: crate::voidstar::MorlocSpace,
    kind: u8,
    handle_node: *const CSchema,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        if handle_node.is_null() {
            return Err(MorlocError::Other("mlc_read_handle_voidstar: null handle schema".into()));
        }
        let storage = crate::stream::handle_storage_root(CSchema::tree(handle_node), handle_kind_label(kind), "<argument>")?;
        Ok(mlc_read_stream_field(arr, space, kind, storage, errmsg))
    })
}

/// `mlc_read_handle_voidstar` for the Rust binder, whose handle node holds
/// what its file stores: `storage` is `Arc::as_ptr` of that `SchemaRoot`,
/// which the caller keeps alive across the call.
pub(crate) unsafe fn mlc_read_handle_root(
    arr: *const c_void,
    space: crate::voidstar::MorlocSpace,
    kind: u8,
    storage: *const c_void,
    errmsg: *mut *mut c_char,
) -> i64 {
    wrap_c_call(errmsg, -1, || {
        if storage.is_null() {
            return Err(MorlocError::Other("mlc_read_handle_root: the handle schema names no storage".into()));
        }
        // SAFETY: `storage` came from `Arc::as_ptr` of a root the caller holds, so it
        // stays valid for the call, and ManuallyDrop leaves the caller's count alone.
        let root = std::mem::ManuallyDrop::new(std::sync::Arc::from_raw(storage as *const crate::schema::SchemaRoot));
        Ok(mlc_read_stream_field(arr, space, kind, &root, errmsg))
    })
}

fn handle_kind_label(kind: u8) -> &'static str {
    match kind {
        morloc_runtime_types::packet::MLC_KIND_IFILE => "IFile",
        morloc_runtime_types::packet::MLC_KIND_ISTREAM => "IStream",
        _ => "OStream",
    }
}

/// Return the `STDIO_KIND_*` byte for a stdio-bound slot. Used by the
/// nexus stdio server to route a write to fd 1 or fd 2.
///
/// Returns 0 on success (kind byte written to `*kind_out`), -1 if the
/// handle is not stdio-bound (no errmsg), or a positive error code
/// with `*errmsg` set for any other failure.
pub(crate) unsafe fn mlc_stdio_slot_kind(
    handle: i64,
    kind_out: *mut u8,
    errmsg: *mut *mut c_char,
) -> i32 {
    wrap_c_call(errmsg, 1, || match crate::stream::shared_handle_stdio_kind(handle)? {
        Some(k) => {
            *kind_out = k;
            Ok(0)
        }
        None => Ok(-1),
    })
}

/// Build a MORLOC_STREAM_PACKET prefix (32-byte header + SCHEMA_STRING
/// metadata block) from a stdio OStream slot's cached element schema.
/// Used by the nexus stdio server on the first write per slot
/// to emit the stream header before any sub-packet bytes flow.
///
/// On success returns 0 and sets `*buf_out` to a libc::malloc-owned
/// buffer of `*len_out` bytes; caller frees via `libc::free`. Returns
/// non-zero and sets `*errmsg` on failure.
pub(crate) unsafe fn mlc_stdio_build_stream_header(
    handle: i64,
    buf_out: *mut *mut u8,
    len_out: *mut usize,
    errmsg: *mut *mut c_char,
) -> i32 {
    *buf_out = ptr::null_mut();
    *len_out = 0;
    wrap_c_call(errmsg, 1, || {
        let text = crate::stream::shared_handle_schema_str(handle)?;
        let root = crate::stream::stream_root("mlc_stdio_build_stream_header", &format!("handle {handle:#x}"), &text)?;
        let bytes = morloc_runtime_types::packet::make_stream_header_block(&root)?;
        let n = bytes.len();
        let dst = libc::malloc(n) as *mut u8;
        if dst.is_null() {
            return Err(MorlocError::Other("mlc_stdio_build_stream_header: malloc failed".into()));
        }
        std::ptr::copy_nonoverlapping(bytes.as_ptr(), dst, n);
        *buf_out = dst;
        *len_out = n;
        Ok(0)
    })
}

/// Return a stdio slot's cached value-schema string as a
/// libc::malloc'd NUL-terminated buffer. Streams are list-shaped so
/// this is the full `[a]` schema. Used by the nexus stdio server to
/// validate that an incoming STREAM_PACKET on stdin commits to the
/// same wire type the opener declared.
///
/// Returns 0 on success; caller frees `*out_buf` via libc::free.
/// Returns non-zero and sets errmsg on failure.
pub(crate) unsafe fn mlc_stdio_slot_schema(
    handle: i64,
    out_buf: *mut *mut c_char,
    errmsg: *mut *mut c_char,
) -> i32 {
    *out_buf = ptr::null_mut();
    wrap_c_call(errmsg, 1, || {
        let schema_str = crate::stream::shared_handle_schema_str(handle)?;
        let bytes = schema_str.as_bytes();
        let n = bytes.len();
        let dst = libc::malloc(n + 1) as *mut c_char;
        if dst.is_null() {
            return Err(MorlocError::Other("mlc_stdio_slot_schema: malloc failed".into()));
        }
        std::ptr::copy_nonoverlapping(bytes.as_ptr() as *const c_char, dst, n);
        *dst.add(n) = 0;
        *out_buf = dst;
        Ok(0)
    })
}

/// Convert a MORLOC_STREAM_PACKET file to another MORLOC_STREAM_PACKET
/// file. Backs `morloc-nexus view -s` on stream input. The output keeps
/// the input's header (FMT-12). `compression_level` in [0, 22] selects the
/// output's per-sub-packet zstd level (0 = uncompressed).
///
/// Writes the sub-packet count to `*out_subpackets` on success.
/// Returns 0 on success, non-zero on failure with `errmsg` set.
pub(crate) unsafe fn mlc_view_stream_to_stream(
    in_path: *const c_char,
    out_path: *const c_char,
    compression_level: u8,
    out_subpackets: *mut u64,
    errmsg: *mut *mut c_char,
) -> i32 {
    const FN: &str = "mlc_view_stream_to_stream";
    wrap_c_call(errmsg, 1, || {
        let in_str = utf8_arg(in_path, FN, "in_path")?;
        let out_str = utf8_arg(out_path, FN, "out_path")?;
        let n = crate::stream::shared_view_stream_to_stream(in_str, out_str, compression_level)?;
        if !out_subpackets.is_null() {
            *out_subpackets = n;
        }
        Ok(0)
    })
}

/// Convert a MORLOC_DATA_PACKET file to a MORLOC_STREAM_PACKET file.
/// Backs `morloc-nexus view -s` on data-packet input. Opens the input
/// as an IFile (refuses compressed DATA -- matches the runtime's own
/// IFile-open invariant), chunks the array via bracket-slice, and
/// writes each chunk to a fresh OStream.
///
/// Writes the sub-packet count to `*out_subpackets` on success.
/// Returns 0 on success, non-zero on failure with `errmsg` set.
pub(crate) unsafe fn mlc_view_data_to_stream(
    in_path: *const c_char,
    out_path: *const c_char,
    compression_level: u8,
    out_subpackets: *mut u64,
    errmsg: *mut *mut c_char,
) -> i32 {
    const FN: &str = "mlc_view_data_to_stream";
    wrap_c_call(errmsg, 1, || {
        let in_str = utf8_arg(in_path, FN, "in_path")?;
        let out_str = utf8_arg(out_path, FN, "out_path")?;
        let n = crate::stream::shared_view_data_to_stream(
            in_str, out_str, compression_level,
        )?;
        if !out_subpackets.is_null() {
            *out_subpackets = n;
        }
        Ok(0)
    })
}

/// Open a footer-less MORLOC_STREAM_PACKET file as an IFile, trusting
/// caller-supplied forward-scan output. Backs `morloc-nexus view
/// --pattern` on a truncated stream: the caller runs a forward scan
/// (either via `morloc_runtime_types::packet::forward_scan_subpackets`
/// or the nexus-side seek+read walker) and hands the offsets +
/// element_count here.
///
/// If the file has a clean final footer, this function delegates to
/// `mlc_open_ifile` and ignores the caller's offsets -- the on-disk
/// footer is authoritative.
pub(crate) unsafe fn mlc_open_ifile_recovered(
    path: *const c_char,
    subpacket_offsets: *const u64,
    subpacket_counts: *const u64,
    n_offsets: u64,
    element_count: u64,
    errmsg: *mut *mut c_char,
) -> i64 {
    const FN: &str = "mlc_open_ifile_recovered";
    wrap_c_call(errmsg, -1, || {
        let path_str = utf8_arg(path, FN, "path")?;
        let offsets_slice: &[u64] = if n_offsets == 0 || subpacket_offsets.is_null() {
            &[]
        } else {
            std::slice::from_raw_parts(subpacket_offsets, n_offsets as usize)
        };
        let counts_slice: &[u64] = if n_offsets == 0 || subpacket_counts.is_null() {
            &[]
        } else {
            std::slice::from_raw_parts(subpacket_counts, n_offsets as usize)
        };
        crate::stream::shared_open_ifile_recovered(
            path_str, offsets_slice, counts_slice, element_count,
        )
    })
}

/// Materialise a stream sub-packet from a caller-supplied byte buffer
/// into a fresh SHM voidstar `Array<T>`. Given the sub-packet's full
/// bytes (32-byte header + metadata + payload) and its element
/// schema, returns the SHM AbsPtr to the newly-allocated array. The
/// caller owns the block and is responsible for freeing via
/// `mlc_shfree` (or the active `eval_arena` will reclaim it on scope
/// drop).
///
/// Used by `morloc-nexus view -` when the input is a
/// MORLOC_STREAM_PACKET on stdin: nexus reads one sub-packet at a
/// time from fd 0, calls this to materialise each into a voidstar,
/// and hands the voidstar to the appropriate emitter
/// (`print_voidstar_jsonl`, `mlc_write`, `mlc_save_voidstar`).
///
/// Handles the same compression byte cases as
/// `materialize_subpacket_at_offset`'s mmap-based path
/// (`PACKET_COMPRESSION_NONE` and `PACKET_COMPRESSION_ZSTD`).
pub(crate) unsafe fn mlc_materialize_subpacket_from_bytes(
    bytes: *const u8,
    n: u64,
    elem_schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    materialize_subpacket_from_bytes(bytes, n, elem_schema, crate::origin::Origin::Outside, errmsg)
}

/// `mlc_materialize_subpacket_from_bytes` of a frame of this run's own
/// output streams, a value the program built (DIM-3).
pub(crate) unsafe fn mlc_materialize_own_subpacket_from_bytes(
    bytes: *const u8,
    n: u64,
    elem_schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    materialize_subpacket_from_bytes(bytes, n, elem_schema, crate::origin::Origin::Program, errmsg)
}

unsafe fn materialize_subpacket_from_bytes(
    bytes: *const u8,
    n: u64,
    elem_schema: *const CSchema,
    origin: crate::origin::Origin,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    const FN: &str = "mlc_materialize_subpacket_from_bytes";
    wrap_c_call(errmsg, ptr::null_mut(), || {
        if bytes.is_null() {
            return Err(MorlocError::Other(format!("{}: null bytes", FN)));
        }
        if elem_schema.is_null() {
            return Err(MorlocError::Other(format!("{}: null schema", FN)));
        }
        let slice = std::slice::from_raw_parts(bytes, n as usize);
        let rs = crate::packet_ffi::rust_schema(elem_schema);
        let p = crate::stream::shared_materialize_subpacket_from_bytes(slice, &rs, origin)?;
        Ok(p as *mut c_void)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    unsafe fn tmpfile() -> String {
        let mut err: *mut c_char = ptr::null_mut();
        let p = mlc_tmpfile(&mut err);
        assert!(!p.is_null());
        let s = CStr::from_ptr(p).to_str().unwrap().to_owned();
        libc::free(p as *mut libc::c_void);
        s
    }

    #[test]
    fn a_forked_child_leaves_its_parents_temp_files() {
        let _shm = crate::init_test_shm();
        let (id, prev) = begin_dispatch();
        let path = unsafe { tmpfile() };
        let ok = crate::test_support::exits_cleanly_in_a_forked_child(|| {
            end_dispatch(id, prev);
            true
        });
        let survived = std::path::Path::new(&path).exists();
        end_dispatch(id, prev);
        assert!(ok);
        assert!(survived, "a forked child removed a temp file its parent's dispatch owns");
        assert!(!std::path::Path::new(&path).exists());
    }

    #[test]
    fn a_child_forked_by_a_dispatch_helper_thread_keeps_its_temps() {
        let _shm = crate::init_test_shm();
        let (id, prev) = begin_dispatch();
        let ok = std::thread::spawn(|| {
            crate::test_support::exits_cleanly_in_a_forked_child(|| {
                let path = unsafe { tmpfile() };
                let (inner, outer) = begin_dispatch();
                end_dispatch(inner, outer);
                let kept = std::path::Path::new(&path).exists();
                let _ = std::fs::remove_file(&path);
                kept
            })
        })
        .join()
        .unwrap();
        end_dispatch(id, prev);
        assert!(ok, "a nested dispatch swept an unowned temp while the outer dispatch ran");
    }

    #[test]
    fn a_helper_temp_goes_once_the_dispatches_running_at_its_making_end() {
        let _shm = crate::init_test_shm();
        assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
            forget_dispatches_for_test();
            let (a, pa) = begin_dispatch();
            let path = std::thread::spawn(|| unsafe { tmpfile() }).join().unwrap();
            let (go, wait) = std::sync::mpsc::channel::<()>();
            let (started, started_rx) = std::sync::mpsc::channel::<()>();
            let b = std::thread::spawn(move || {
                let (b, pb) = begin_dispatch();
                started.send(()).unwrap();
                let _ = wait.recv();
                end_dispatch(b, pb);
            });
            started_rx.recv().unwrap();
            end_dispatch(a, pa);
            let gone = !std::path::Path::new(&path).exists();
            go.send(()).unwrap();
            b.join().unwrap();
            let _ = std::fs::remove_file(&path);
            if !gone {
                eprintln!("an unowned temp outlived the dispatch running when it was made");
            }
            gone
        }));
    }

    #[test]
    fn the_temp_directory_of_a_process_that_is_gone_is_removed() {
        let _shm = crate::init_test_shm();
        let mut out = [0i32; 2];
        let mut go = [0i32; 2];
        assert_eq!(unsafe { libc::pipe(out.as_mut_ptr()) }, 0);
        assert_eq!(unsafe { libc::pipe(go.as_mut_ptr()) }, 0);
        let child = unsafe { libc::fork() };
        if child == 0 {
            unsafe { libc::alarm(10) };
            let path = unsafe { tmpfile() };
            let mut b = [0u8; 1];
            unsafe {
                libc::write(out[1], path.as_ptr() as *const libc::c_void, path.len());
                libc::close(out[1]);
                libc::read(go[0], b.as_mut_ptr() as *mut libc::c_void, 1);
                libc::_exit(0)
            };
        }
        unsafe { libc::close(out[1]) };
        let mut buf = vec![0u8; 4096];
        let n = unsafe { libc::read(out[0], buf.as_mut_ptr() as *mut libc::c_void, buf.len()) };
        let path = std::path::PathBuf::from(String::from_utf8_lossy(&buf[..n.max(0) as usize]).into_owned());
        let dir = path.parent().unwrap().to_path_buf();
        crate::lease::reclaim();
        let kept_while_alive = dir.exists();
        unsafe { libc::write(go[1], b"x".as_ptr() as *const libc::c_void, 1) };
        let mut st = 0;
        unsafe { libc::waitpid(child, &mut st, 0) };
        crate::lease::reclaim();
        assert!(kept_while_alive, "the temp directory of a live process was removed");
        assert!(!dir.exists(), "the temp directory of a process that is gone was kept");
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn a_process_in_another_pid_namespace_leaves_live_temp_directories_alone() {
        let _shm = crate::init_test_shm();
        let path = unsafe { tmpfile() };
        let dir = std::path::Path::new(&path).parent().unwrap().to_path_buf();
        let ran = crate::test_support::as_pid_one(|| {
            crate::lease::reclaim();
            true
        });
        let kept = dir.exists();
        let _ = std::fs::remove_file(&path);
        if ran.is_some() {
            assert!(kept, "a process in another pid namespace removed a live process's temp directory");
        }
    }

    #[test]
    fn a_dispatch_in_a_forked_child_keeps_the_temps_of_the_dispatch_it_forked_inside() {
        let _shm = crate::init_test_shm();
        let (id, prev) = begin_dispatch();
        let ok = crate::test_support::exits_cleanly_in_a_forked_child(|| {
            let path = std::thread::spawn(|| unsafe { tmpfile() }).join().unwrap();
            let (inner, outer) = begin_dispatch();
            end_dispatch(inner, outer);
            let kept = std::path::Path::new(&path).exists();
            let _ = std::fs::remove_file(&path);
            kept
        });
        end_dispatch(id, prev);
        assert!(ok, "a nested dispatch in a forked child swept an unowned temp while its outer dispatch ran");
    }

    unsafe fn reason(err: *mut c_char) -> Option<String> {
        (!err.is_null()).then(|| {
            let s = CStr::from_ptr(err).to_str().unwrap().to_owned();
            libc::free(err as *mut libc::c_void);
            s
        })
    }

    #[test]
    fn loading_a_missing_file_fails_with_a_reason() {
        let _shm = crate::init_test_shm();
        let schema = list_schema();
        let mut err: *mut c_char = ptr::null_mut();
        let v = unsafe { mlc_load(c"/nonexistent/morloc-missing.dat".as_ptr(), schema, &mut err) };
        assert!(v.is_null());
        let why = unsafe { reason(err) }.expect("a missing file must fail with a reason");
        assert!(why.contains("/nonexistent/morloc-missing.dat"), "{why}");
        unsafe { crate::ffi::free_schema(schema) };
    }

    #[test]
    fn loading_a_null_path_fails_with_a_reason() {
        let _shm = crate::init_test_shm();
        let schema = list_schema();
        let mut err: *mut c_char = ptr::null_mut();
        let v = unsafe { mlc_load(ptr::null(), schema, &mut err) };
        assert!(v.is_null());
        assert!(unsafe { reason(err) }.is_some());
        unsafe { crate::ffi::free_schema(schema) };
    }

    #[test]
    fn reading_malformed_json_fails_with_a_reason() {
        let _shm = crate::init_test_shm();
        let schema = list_schema();
        for text in [c"[1, 2", c"{\"a\": 1}", c"[1, 2]"] {
            let mut err: *mut c_char = ptr::null_mut();
            let v = unsafe { mlc_read(text.as_ptr(), schema, &mut err) };
            assert!(v.is_null(), "{text:?} parsed as a list of strings");
            assert!(unsafe { reason(err) }.is_some(), "{text:?} failed without a reason");
        }
        unsafe { crate::ffi::free_schema(schema) };
    }

    #[test]
    fn a_failed_read_names_its_input() {
        let _shm = crate::init_test_shm();
        let schema = list_schema();
        let mut err: *mut c_char = ptr::null_mut();
        let v = unsafe { mlc_read(c"abc".as_ptr(), schema, &mut err) };
        assert!(v.is_null());
        let msg = unsafe { reason(err) }.unwrap();
        assert!(msg.starts_with("parse failed on 'abc': "), "{msg}");

        let long = CString::new("x".repeat(1000)).unwrap();
        let mut err: *mut c_char = ptr::null_mut();
        let v = unsafe { mlc_read(long.as_ptr(), schema, &mut err) };
        assert!(v.is_null());
        let msg = unsafe { reason(err) }.unwrap();
        assert!(msg.len() < 300 && msg.contains("xxx..."), "{msg}");
        unsafe { crate::ffi::free_schema(schema) };
    }

    #[test]
    fn reading_a_null_string_fails_with_a_reason() {
        let _shm = crate::init_test_shm();
        let schema = list_schema();
        let mut err: *mut c_char = ptr::null_mut();
        let v = unsafe { mlc_read(ptr::null(), schema, &mut err) };
        assert!(v.is_null());
        assert!(unsafe { reason(err) }.is_some());
        unsafe { crate::ffi::free_schema(schema) };
    }

    #[test]
    fn saving_to_a_null_path_fails_with_a_reason() {
        let _shm = crate::init_test_shm();
        let schema = list_schema();
        let mut err: *mut c_char = ptr::null_mut();
        let value = unsafe { mlc_read(c"[\"x\"]".as_ptr(), schema, &mut err) };
        assert!(!value.is_null());
        let rc = unsafe { mlc_save_voidstar(value, schema, 0, ptr::null(), &mut err) };
        assert_ne!(rc, 0);
        assert!(unsafe { reason(err) }.is_some());
        unsafe { crate::ffi::free_schema(schema) };
    }

    fn schema_of(code: &std::ffi::CStr) -> *mut CSchema {
        let mut err: *mut c_char = ptr::null_mut();
        let s = unsafe { crate::ffi::parse_schema(code.as_ptr(), &mut err) };
        assert!(!s.is_null());
        s
    }

    fn list_schema() -> *mut CSchema {
        schema_of(c"as")
    }

    // A saved file loads only at the type it was saved with, by
    // every load path: uncompressed or compressed, small or past the
    // fast-path threshold, under a packet name or a `.json` name.
    #[test]
    fn a_saved_file_loads_only_at_its_own_type() {
        let _shm = crate::init_test_shm();
        let ints = schema_of(c"aj");
        let reals = schema_of(c"af8");
        // A pseudo-random sequence, so a large list stays large compressed.
        let mut rng = crate::test_support::Rng(0x9e37_79b9_7f4a_7c15);
        let mut noise = |n: usize| -> String {
            let v: Vec<String> = (0..n).map(|_| (rng.next() >> 1).to_string()).collect();
            format!("[{}]", v.join(","))
        };
        for (n, level, ext) in [(3usize, 0i64, "bin"), (3, 3, "bin"), (300_000, 0, "bin"),
                                (300_000, 3, "bin"), (3, 0, "json"), (3, 3, "pkt")] {
            let cjson = CString::new(noise(n)).unwrap();
            let mut err: *mut c_char = ptr::null_mut();
            let value = unsafe { mlc_read(cjson.as_ptr(), ints, &mut err) };
            assert!(!value.is_null());
            let path = std::env::temp_dir()
                .join(format!("morloc-load-type-{}-{n}-{level}.{ext}", std::process::id()));
            let cpath = CString::new(path.to_str().unwrap()).unwrap();
            let rc = unsafe { mlc_save_voidstar(value, ints, level, cpath.as_ptr(), &mut err) };
            assert_eq!(rc, 0, "{:?}", unsafe { reason(err) });
            if n > 3 && level > 0 {
                let size = std::fs::metadata(&path).unwrap().len();
                assert!(size >= 1 << 20, "a large compressed file is {size} bytes, below the fast path");
            }
            let wrong = unsafe { mlc_load(cpath.as_ptr(), reals, &mut err) };
            let refused = unsafe { reason(err) }.is_some();
            err = ptr::null_mut();
            let right = unsafe { mlc_load(cpath.as_ptr(), ints, &mut err) };
            let _ = std::fs::remove_file(&path);
            assert!(wrong.is_null() && refused, "n={n} level={level} .{ext} loaded at the wrong type");
            assert!(!right.is_null(), "n={n} level={level} .{ext}: {:?}", unsafe { reason(err) });
            let _ = crate::shm::shfree(value as *mut u8);
            let _ = crate::shm::shfree(right as *mut u8);
        }
        unsafe {
            crate::ffi::free_schema(ints);
            crate::ffi::free_schema(reals);
        }
    }

    // FMT-12: a saved alphabet list loads at a byte list and at text by
    // every load path, and its symbols are checked there as stored.
    #[test]
    fn a_saved_alphabet_list_loads_widened_and_checked() {
        let _shm = crate::init_test_shm();
        let dna = schema_of(c"aA4ACGT");
        let text = schema_of(c"s");
        let bytes = schema_of(c"au1");
        let bytes_rs = crate::schema::parse_schema("au1").unwrap();
        let mut rng = crate::test_support::Rng(0x2545_f491_4f6c_dd1d);
        for (n, level) in [(7usize, 0i64), (7, 3), (3_000_000, 0), (6_000_000, 3)] {
            let good: String = (0..n).map(|_| b"ACGT"[(rng.next() % 4) as usize] as char).collect();
            let mut bad = good.clone().into_bytes();
            bad[n / 2] = b'X';
            let bad = String::from_utf8(bad).unwrap();
            for (seq, valid) in [(good, true), (bad, false)] {
                let json = CString::new(format!("\"{seq}\"")).unwrap();
                let mut err: *mut c_char = ptr::null_mut();
                let value = unsafe { mlc_read(json.as_ptr(), text, &mut err) };
                assert!(!value.is_null());
                let path = std::env::temp_dir()
                    .join(format!("morloc-widen-{}-{n}-{level}-{valid}.bin", std::process::id()));
                let cpath = CString::new(path.to_str().unwrap()).unwrap();
                let rc = unsafe { mlc_save_voidstar(value, dna, level, cpath.as_ptr(), &mut err) };
                assert_eq!(rc, 0, "{:?}", unsafe { reason(err) });
                if n > 7 {
                    let size = std::fs::metadata(&path).unwrap().len();
                    assert!(size >= 1 << 20, "n={n} level={level}: {size} bytes, below the fast path");
                }
                let want_bytes = crate::json::voidstar_to_json_string(value as crate::shm::AbsPtr, &bytes_rs).unwrap();
                for (schema, want) in [(text, json.to_str().unwrap().to_owned()), (bytes, want_bytes)] {
                    let mut err: *mut c_char = ptr::null_mut();
                    let got = unsafe { mlc_load(cpath.as_ptr(), schema, &mut err) };
                    let why = unsafe { reason(err) };
                    if valid {
                        assert!(!got.is_null(), "n={n} level={level}: {why:?}");
                        let rs = unsafe { CSchema::to_rust(schema) };
                        let seen = crate::json::voidstar_to_json_string(got as crate::shm::AbsPtr, &rs).unwrap();
                        assert!(seen == want, "n={n} level={level}: the loaded value differs");
                        let _ = crate::shm::shfree(got as *mut u8);
                    } else {
                        assert!(got.is_null() && why.is_some(), "n={n} level={level}: a corrupt Dna list loaded");
                    }
                }
                let _ = std::fs::remove_file(&path);
                let _ = crate::shm::shfree(value as *mut u8);
            }
        }
        unsafe {
            crate::ffi::free_schema(dna);
            crate::ffi::free_schema(text);
            crate::ffi::free_schema(bytes);
        }
    }

    #[test]
    fn loading_malformed_json_keeps_the_json_reason() {
        let _shm = crate::init_test_shm();
        let schema = list_schema();
        let path = std::env::temp_dir().join(format!("morloc-bad-json-{}.json", std::process::id()));
        std::fs::write(&path, "[\"a\", 2").unwrap();
        let cpath = CString::new(path.to_str().unwrap()).unwrap();
        let mut err: *mut c_char = ptr::null_mut();
        let v = unsafe { mlc_load(cpath.as_ptr(), schema, &mut err) };
        let _ = std::fs::remove_file(&path);
        assert!(v.is_null());
        let why = unsafe { reason(err) }.unwrap();
        assert!(why.contains("JSON"), "{why}");
        unsafe { crate::ffi::free_schema(schema) };
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn mlc_save_json(data: *const c_void, schema: *const CSchema, level: i64, path: *const c_char, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_save_json(data, schema, level, path, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_run_temp_root(run_dir: *const c_char, user_tmpdir: *const c_char) -> *mut c_char {
        super::morloc_run_temp_root(run_dir, user_tmpdir)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_tmpfile(errmsg: *mut *mut c_char) -> *mut c_char {
        super::mlc_tmpfile(errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_unlink_tmp(path: *const c_char, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_unlink_tmp(path, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_save_voidstar(data: *const c_void, schema: *const CSchema, level: i64, path: *const c_char, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_save_voidstar(data, schema, level, path, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_voidstar_data_packet_to_fd(data: *const c_void, schema: *const CSchema, level: u8, fd: libc::c_int, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_write_voidstar_data_packet_to_fd(data, schema, level, fd, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_load(path: *const c_char, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void {
        super::mlc_load(path, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_hash(data: *const c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_char {
        super::mlc_hash(data, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_narrow_check(data: *const c_void, src: *const CSchema, dst: *const CSchema, errmsg: *mut *mut c_char) -> libc::c_int {
        super::mlc_narrow_check(data, src, dst, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_show(data: *const c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_char {
        super::mlc_show(data, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_compare(a: *const c_void, b: *const c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> libc::c_int {
        super::mlc_compare(a, b, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_read(json_str: *const c_char, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void {
        super::mlc_read(json_str, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open(path: *const c_char, kind: u8, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open(path, kind, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open_ostream(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open_ostream(schema, path, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open_channel(schema: *const CSchema, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open_channel(schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_settle(handle: i64, errmsg: *mut *mut c_char) -> bool {
        super::mlc_settle(handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open_istream(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open_istream(schema, path, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open_finished_istream(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open_finished_istream(schema, path, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open_ifile(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open_ifile(schema, path, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open_stdin(schema: *const CSchema, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open_stdin(schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open_stdout(schema: *const CSchema, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open_stdout(schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_reclaim_stdio_after_dispatch() {
        super::mlc_reclaim_stdio_after_dispatch()
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open_stderr(schema: *const CSchema, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open_stderr(schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_close(handle: i64, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_close(handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_fschema(path: *const c_char, errmsg: *mut *mut c_char) -> *mut c_char {
        super::mlc_fschema(path, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_ifile_walk(handle: i64, path: *const c_char, args_ptr: *const IFileWalkArg, n_args: u64, errmsg: *mut *mut c_char) -> *mut c_void {
        super::mlc_ifile_walk(handle, path, args_ptr, n_args, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_next(handle: i64, errmsg: *mut *mut c_char) -> *mut c_void {
        super::mlc_next(handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_next_with(handle: i64, decode: super::NextDecode, ctx: *mut c_void, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_next_with(handle, Some(decode), ctx, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_ifile_slice_with(handle: i64, bounds: *const IFileWalkArg, on_begin: super::SliceBegin, decode: super::NextDecode, ctx: *mut c_void, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_ifile_slice_with(handle, bounds, Some(on_begin), Some(decode), ctx, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_next_frame(handle: i64, eof: *mut i32, errmsg: *mut *mut c_char) -> *mut c_void {
        super::mlc_next_frame(handle, eof, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_stream_layout(handle: i64, errmsg: *mut *mut c_char) -> *mut c_void {
        super::mlc_stream_layout(handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write(level: i64, handle: i64, payload_voidstar: *const c_void, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write(level, handle, payload_voidstar, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_begin(level: i64, handle: i64, flags: i32, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_begin(level, handle, flags, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_place_bytes(src: *const u8, n: u64, flags: u32, reached: *const u8, end: *mut *const u8, bad: *mut i64, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_place_bytes(src, n, flags, reached, end, bad, errmsg)
    }

    #[no_mangle]
    #[allow(clippy::too_many_arguments)]
    pub unsafe extern "C" fn mlc_write_place_pieces(pieces: *const super::MlcPiece, k: u64, flags: u32, reached: *const u8, end: *mut *const u8, bad_piece: *mut i64, bad: *mut i64, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_place_pieces(pieces, k, flags, reached, end, bad_piece, bad, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_place(size: u64, reached: *const u8, room: *mut crate::stream::MlcRoom, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_place(size, reached, room, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_place_run(k: u64, reached: *const u8, slots: *mut *mut u8, placed: *mut u64, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_place_run(k, reached, slots, placed, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_wait(reached: *const u8, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_wait(reached, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_commit(reached: *const u8, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_commit(reached, errmsg)
    }

    #[no_mangle]
    pub extern "C" fn mlc_write_abort() {
        crate::stream::write_abort()
    }

    #[no_mangle]
    pub extern "C" fn mlc_write_open() -> bool {
        crate::stream::write_open()
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_flush(handle: i64, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_flush(handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_put_batch(handle: i64, batch: *const c_void, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_put_batch(handle, batch, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_tell(errmsg: *mut *mut c_char) -> u64 {
        super::mlc_tell(errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_append(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_append(schema, path, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_concat(paths: *const *const c_char, n_paths: usize, dest: *const c_char, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_concat(paths, n_paths, dest, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_stream(ifile_handle: i64, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_stream(ifile_handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_ifile_length(handle: i64, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_ifile_length(handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_handle_path_len(_handle: i64, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_handle_path_len(_handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_stream_field(handle: i64, dest: *mut c_void, cursor: *mut *mut c_void, tag: u8, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_stream_field(handle, dest, cursor, tag, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_handle_voidstar(handle: i64, dest: *mut c_void, cursor: *mut *mut c_void, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_handle_voidstar(handle, dest, cursor, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_handles_path_lens(handles: *const i64, n: usize, out_lens: *mut i64, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_handles_path_lens(handles, n, out_lens, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_write_handles_voidstar(handles: *const i64, n: usize, dest: *mut c_void, elem_stride: usize, cursor: *mut *mut c_void, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_write_handles_voidstar(handles, n, dest, elem_stride, cursor, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_read_handle_root(arr: *const c_void, space: crate::voidstar::MorlocSpace, kind: u8, storage: *const c_void, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_read_handle_root(arr, space, kind, storage, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_read_handle_voidstar(arr: *const c_void, space: crate::voidstar::MorlocSpace, kind: u8, handle_node: *const CSchema, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_read_handle_voidstar(arr, space, kind, handle_node, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_stdio_slot_kind(handle: i64, kind_out: *mut u8, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_stdio_slot_kind(handle, kind_out, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_stdio_build_stream_header(handle: i64, buf_out: *mut *mut u8, len_out: *mut usize, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_stdio_build_stream_header(handle, buf_out, len_out, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_stdio_slot_schema(handle: i64, out_buf: *mut *mut c_char, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_stdio_slot_schema(handle, out_buf, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_view_stream_to_stream(in_path: *const c_char, out_path: *const c_char, compression_level: u8, out_subpackets: *mut u64, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_view_stream_to_stream(in_path, out_path, compression_level, out_subpackets, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_view_data_to_stream(in_path: *const c_char, out_path: *const c_char, compression_level: u8, out_subpackets: *mut u64, errmsg: *mut *mut c_char) -> i32 {
        super::mlc_view_data_to_stream(in_path, out_path, compression_level, out_subpackets, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_open_ifile_recovered(path: *const c_char, subpacket_offsets: *const u64, subpacket_counts: *const u64, n_offsets: u64, element_count: u64, errmsg: *mut *mut c_char) -> i64 {
        super::mlc_open_ifile_recovered(path, subpacket_offsets, subpacket_counts, n_offsets, element_count, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_materialize_subpacket_from_bytes(bytes: *const u8, n: u64, elem_schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void {
        super::mlc_materialize_subpacket_from_bytes(bytes, n, elem_schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_materialize_own_subpacket_from_bytes(bytes: *const u8, n: u64, elem_schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void {
        super::mlc_materialize_own_subpacket_from_bytes(bytes, n, elem_schema, errmsg)
    }
}

#[cfg(test)]
mod packet_emit_tests {
    //! The voidstar data packet `@save` and `-f voidstar` write: header,
    //! metadata, then the flat form, compressed or not.
    use super::*;
    use crate::schema::parse_schema;

    // FMT-12: a data packet's header carries its root's text; a writer
    // given no schema refuses rather than naming a type.
    #[test]
    fn a_voidstar_packet_writer_refuses_a_null_schema() {
        let _shm = crate::init_test_shm();
        unsafe {
            let (r, w) = { let mut fds = [0; 2]; assert_eq!(libc::pipe(fds.as_mut_ptr()), 0); (fds[0], fds[1]) };
            let mut err: *mut c_char = ptr::null_mut();
            let n = mlc_write_voidstar_data_packet_to_fd(ptr::null(), ptr::null(), 0, w, &mut err);
            libc::close(r);
            libc::close(w);
            assert_eq!(n, -1);
            assert!(!err.is_null());
            let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            assert!(msg.contains("internal error at") && msg.contains("intrinsics.rs") && msg.contains("null schema"), "{msg}");
            let path = std::ffi::CString::new("/nonexistent-dir-for-test/x.packet").unwrap();
            let mut err: *mut c_char = ptr::null_mut();
            assert_eq!(mlc_save_voidstar(ptr::null(), ptr::null(), 0, path.as_ptr(), &mut err), 1);
            let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            assert!(msg.contains("null schema"), "{msg}");
        }
    }

    // The packet as built from a materialised flat form.
    fn flattened_packet(abs: crate::shm::AbsPtr, rs: &crate::schema::Schema, text: &str, level: u8) -> Vec<u8> {
        let lvl = crate::compression::CompressionLevel::from_u8(level).unwrap();
        let raw = crate::voidstar::flatten_to_buffer(abs, rs).unwrap();
        let mut schema_body = text.as_bytes().to_vec();
        schema_body.push(0);
        let mut meta = crate::packet::append_metadata_entry(
            &[], crate::packet::METADATA_TYPE_SCHEMA_STRING, &schema_body,
        );
        let (payload, comp) = if lvl.is_none() {
            (raw, crate::packet::PACKET_COMPRESSION_NONE)
        } else {
            let (bytes, frames) = crate::compression::compress_payload_zstd(&raw, lvl).unwrap();
            let body = crate::packet::encode_frame_index_entry(&frames);
            meta = crate::packet::append_metadata_entry(
                &meta, crate::packet::METADATA_TYPE_FRAME_INDEX, &body,
            );
            (bytes, crate::packet::PACKET_COMPRESSION_ZSTD)
        };
        let mut header = crate::packet::PacketHeader::data_mesg(
            crate::packet::PACKET_FORMAT_VOIDSTAR, payload.len() as u64,
        );
        header.offset = meta.len() as u32;
        let mut out = header.to_bytes().to_vec();
        out[15] = comp;
        out.extend_from_slice(&meta);
        out.extend_from_slice(&payload);
        out
    }

    fn read_pipe_while<F: FnOnce(libc::c_int)>(write: F) -> Vec<u8> {
        let mut fds = [0i32; 2];
        assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0);
        let rd = fds[0];
        let reader = std::thread::spawn(move || {
            use std::io::Read;
            use std::os::unix::io::FromRawFd;
            let mut f = unsafe { std::fs::File::from_raw_fd(rd) };
            let mut v = Vec::new();
            f.read_to_end(&mut v).unwrap();
            v
        });
        write(fds[1]);
        unsafe { libc::close(fds[1]) };
        reader.join().unwrap()
    }

    fn cases() -> Vec<(String, &'static str)> {
        let big: Vec<String> = (0..70_000).map(|i| format!("{}.5", i)).collect();
        let words: Vec<String> = (0..5_000).map(|i| format!("\"w{}\"", "x".repeat(i % 37))).collect();
        vec![
            ("42".into(), "i4"),
            ("\"hello\"".into(), "s"),
            ("[1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0]".into(), "af8"),
            ("[1, 2, 3, 4, 5]".into(), "au1"),
            ("[[1,2,3],[4,5],[]]".into(), "aai4"),
            ("[1, \"hello\"]".into(), "t2i4s"),
            ("null".into(), "?s"),
            (format!("[{}]", big.join(",")), "af8"),
            (format!("[{}]", words.join(",")), "as"),
        ]
    }

    #[test]
    fn save_writes_the_flattened_packet_bytes() {
        let _shm = crate::init_test_shm();
        let dir = crate::test_support::TempDir::new("mlc_save_bytes");
        for (json, sch) in cases() {
            let rs = parse_schema(sch).unwrap();
            let abs = crate::json::read_json_with_schema(&json, &rs).unwrap();
            let cs = CSchema::from_root(&crate::test_support::root(sch));
            for level in [0u8, 3] {
                let path = dir.join(format!("v-{sch}-{level}.bin"));
                let cpath = CString::new(path.to_str().unwrap()).unwrap();
                let mut err: *mut c_char = ptr::null_mut();
                let rc = unsafe {
                    mlc_save_voidstar(abs as *const c_void, cs, level as i64, cpath.as_ptr(), &mut err)
                };
                assert_eq!(rc, 0, "save {sch} level {level}");
                let got = std::fs::read(&path).unwrap();
                assert!(got == flattened_packet(abs, &rs, sch, level), "save {sch} level {level}: bytes differ");
            }
        }
    }

    #[test]
    fn a_packet_to_a_pipe_has_the_flattened_bytes() {
        let _shm = crate::init_test_shm();
        for (json, sch) in cases() {
            let rs = parse_schema(sch).unwrap();
            let abs = crate::json::read_json_with_schema(&json, &rs).unwrap();
            let cs = CSchema::from_root(&crate::test_support::root(sch));
            for level in [0u8, 3] {
                let mut n = 0;
                let got = read_pipe_while(|fd| {
                    let mut err: *mut c_char = ptr::null_mut();
                    n = unsafe {
                        mlc_write_voidstar_data_packet_to_fd(abs as *const c_void, cs, level, fd, &mut err)
                    };
                });
                assert_eq!(n, got.len() as i64, "{sch} level {level}: returned size");
                assert!(got == flattened_packet(abs, &rs, sch, level), "{sch} level {level}: bytes differ");
            }
        }
    }

    #[test]
    fn the_streamed_flat_form_equals_flatten_to_buffer() {
        let _shm = crate::init_test_shm();
        for (json, sch) in cases() {
            let rs = parse_schema(sch).unwrap();
            let abs = crate::json::read_json_with_schema(&json, &rs).unwrap();
            let want = crate::voidstar::flatten_to_buffer(abs, &rs).unwrap();
            let total = crate::ffi::calc_voidstar_size_inner(abs, &rs).unwrap();
            assert_eq!(total, want.len(), "{sch}");
            let got = read_pipe_while(|fd| {
                unsafe { crate::packet_ffi::write_flat_voidstar_to_fd(fd, abs, &rs, total) }.expect(sch);
            });
            assert!(got == want, "{sch}: streamed flat form differs");
        }
    }

    #[test]
    fn a_closed_pipe_is_reported_as_closed() {
        let _shm = crate::init_test_shm();
        let rs = parse_schema("af8").unwrap();
        let json = format!("[{}]", vec!["1.5"; 100_000].join(","));
        let abs = crate::json::read_json_with_schema(&json, &rs).unwrap();
        let cs = CSchema::from_root(&crate::test_support::root("af8"));
        let mut fds = [0i32; 2];
        assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0);
        unsafe { libc::close(fds[0]) };
        let prev = unsafe { libc::signal(libc::SIGPIPE, libc::SIG_IGN) };
        let mut err: *mut c_char = ptr::null_mut();
        let n = unsafe { mlc_write_voidstar_data_packet_to_fd(abs as *const c_void, cs, 0, fds[1], &mut err) };
        unsafe {
            libc::signal(libc::SIGPIPE, prev);
            libc::close(fds[1]);
        }
        assert_eq!(n, morloc_runtime_types::PACKET_TO_FD_PIPE_CLOSED);
    }
}
