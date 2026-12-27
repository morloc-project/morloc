//! CLI argument handling and voidstar utility functions.

// A value crossing this module is user data: a narrowing or sign change
// goes through a checked conversion or a named helper, never `as`.
#![deny(clippy::cast_possible_wrap, clippy::cast_sign_loss, clippy::cast_possible_truncation)]

use std::ffi::{c_char, c_void, CStr, CString};
use std::ptr;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::cschema::CSchema;
use morloc_manifest::{Check, FormAtom, SourceAtom};
use crate::error::{clear_errmsg, set_errmsg, take_reason, MorlocError};
use crate::packet;
use morloc_runtime_types::width;
use morloc_runtime_types::json_text::{nonfinite_json, parse_nonfinite};
use crate::shm;

/// Extensions that mark an argument as path-shaped for the
/// "looks-like-a-path" early-failure check, in addition to `/`.
pub const DATA_FILE_EXTENSIONS: &[&str] = &[
    ".json", ".csv", ".tsv", ".arrow", ".parquet",
];

/// True if `arg` has a recognized data-file extension or contains a
/// path separator AND is not unambiguously inline JSON content. Used
/// to decide whether a non-existent argument was a path typo (hard
/// error) or a literal value (treat as inline).
///
/// JSON-content prefixes (`"` `{` `[` digit `-digit`) always win: a
/// JSON-quoted string like `"path/to/file"` is a string literal for
/// the JSON parser to handle, not a path the CLI should resolve.
fn arg_looks_like_file_path(arg: &str) -> bool {
    let trimmed = arg.trim_start();
    let mut it = trimmed.chars();
    match it.next() {
        Some('"') | Some('{') | Some('[') => return false,
        Some(c) if c.is_ascii_digit() => return false,
        Some('-') => {
            // `-<digit>` is a negative-number literal; other `-...`
            // (e.g. `--flag`) is not a path and shouldn't trigger
            // the not-found error either.
            return false;
        }
        _ => {}
    }
    if arg.contains('/') || arg.contains('\\') { return true; }
    DATA_FILE_EXTENSIONS.iter().any(|ext| {
        arg.len() >= ext.len()
            && arg.as_bytes()[arg.len() - ext.len()..].eq_ignore_ascii_case(ext.as_bytes())
    })
}

/// Process-wide first-wins guard for stdin: a second claim errors
/// instead of reading zero bytes after the first reader drained it.
static STDIN_CLAIMED: AtomicBool = AtomicBool::new(false);

#[cfg(test)]
pub fn reset_stdin_claim() {
    STDIN_CLAIMED.store(false, Ordering::Relaxed);
}

/// Claim stdin for the current argument; errors if already claimed.
fn claim_stdin() -> Result<(), MorlocError> {
    claim_stdin_when(crate::stream::serving())
}

fn claim_stdin_when(serving: bool) -> Result<(), MorlocError> {
    if serving {
        return Err(MorlocError::Other(
            "a call served by a daemon or an MCP server has no standard input; \
             give the argument its value"
                .into(),
        ));
    }
    if STDIN_CLAIMED.swap(true, Ordering::Relaxed) {
        Err(MorlocError::Other(
            "stdin can only be read by a single argument per command".into()
        ))
    } else {
        Ok(())
    }
}

/// Consume a C errmsg pointer and rebuild a `MorlocError` whose
/// message is `ctx: <inner>`. Frees the original C string. If the
/// inner pointer is null, the wrapped error reads `ctx`.
unsafe fn wrap_errmsg_with(err: *mut c_char, ctx: &str) -> MorlocError {
    if err.is_null() {
        return MorlocError::Other(ctx.into());
    }
    let inner = CStr::from_ptr(err).to_string_lossy().into_owned();
    libc::free(err as *mut c_void);
    match morloc_runtime_types::input_report::InputReport::decode(&inner) {
        Some(r) => MorlocError::Input(Box::new(r.within(ctx))),
        None => MorlocError::Other(format!("{}: {}", ctx, inner)),
    }
}

/// Wrap a C errmsg with `ctx` and write the result to `errmsg`.
unsafe fn wrap_and_set_errmsg(err: *mut c_char, ctx: &str, errmsg: *mut *mut c_char) {
    set_errmsg(errmsg, &wrap_errmsg_with(err, ctx));
}

/// How a CLI argument is sourced; see [`classify_arg_source`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArgSource {
    /// `-` or `/dev/stdin`. The caller still needs to call
    /// [`claim_stdin`] before actually reading -- the classifier
    /// only labels the source.
    Stdin,
    /// The token names a file to be opened. Content type is decided
    /// by `load_morloc_data_file` (extension + magic-byte sniff).
    File,
    /// The bytes are inline content (literal JSON for the target
    /// schema).
    Inline,
}

/// Classified CLI argument: the source kind plus a C-string pointer
/// into (a possibly offset position within) the original token. The
/// pointer is NUL-terminated.
pub struct Classified {
    pub kind: ArgSource,
    pub effective: *const c_char,
}

/// True iff the (trimmed) token has the prefix of a JSON literal, or
/// is one of the bare keywords `null`, `true`, `false`.
fn is_json_literal_shape(s: &str) -> bool {
    let t = s.trim_start();
    let mut it = t.chars();
    match it.next() {
        Some('"') | Some('{') | Some('[') => return true,
        Some(c) if c.is_ascii_digit() => return true,
        Some('-') => return it.next().map_or(false, |c| c.is_ascii_digit()),
        _ => {}
    }
    matches!(t.trim_end(), "null" | "true" | "false")
}

/// Single classifier for "what does this CLI argument represent."
/// The decision order, in priority:
///
///   1. `-` / `/dev/stdin` (Stdin).
///   2. Token has a JSON-literal shape (Inline) -- this preempts the
///      filesystem check, so a file literally named `null` or `42`
///      doesn't shadow the JSON keyword.
///   3. `file_exists(token)` (File).
///   4. Path-shaped but missing -> `Err("file '...' not found")`.
///   5. Anything else -> error pointing the user at `@source file` in
///      the argument's docstring.
pub unsafe fn classify_arg_source(arg: *const c_char) -> Result<Classified, MorlocError> {
    use crate::utility::file_exists;

    let stdin_path = b"/dev/stdin\0";
    let dash_path = b"-\0";
    let is_stdin = libc::strcmp(arg, stdin_path.as_ptr() as *const c_char) == 0
        || libc::strcmp(arg, dash_path.as_ptr() as *const c_char) == 0;
    if is_stdin {
        return Ok(Classified { kind: ArgSource::Stdin, effective: arg });
    }

    let arg_str = CStr::from_ptr(arg).to_string_lossy();

    if is_json_literal_shape(&arg_str) {
        return Ok(Classified { kind: ArgSource::Inline, effective: arg });
    }

    if file_exists(arg) {
        return Ok(Classified { kind: ArgSource::File, effective: arg });
    }

    if arg_looks_like_file_path(arg_str.as_ref()) {
        return Err(MorlocError::Other(format!("file '{}' not found", arg_str)));
    }

    Err(MorlocError::Other(format!(
        "argument '{}' is not inline JSON (would have to start with \", {{, [, a digit, \
         -digit, or be the bare keyword null/true/false) and is not an existing file path. \
         If the argument is always a path, set `@source file` in its docstring; if it is \
         always a literal, set `@source inline`.",
        arg_str
    )))
}

/// [`classify_arg_source`] for an argument read as `schema`: a token that
/// is neither JSON nor an existing file is reported as a value of the
/// wrong shape (CLI-23).
unsafe fn classify_for(arg: *const c_char, schema: &crate::schema::Schema) -> Result<Classified, MorlocError> {
    classify_arg_source(arg).map_err(|e| {
        let token = CStr::from_ptr(arg).to_string_lossy();
        if token.trim().is_empty() || arg_looks_like_file_path(&token) || is_json_literal_shape(&token) {
            return e;
        }
        let found = crate::json_locate::found_at(&token, 0).desc;
        MorlocError::Input(Box::new(morloc_runtime_types::input_report::InputReport {
            message: format!(
                "expected {}, written as JSON or as the path of a file, got {} (no file has that name)",
                crate::json_locate::describe(schema),
                found
            ),
            ..Default::default()
        }))
    })
}

#[repr(C)]
pub struct ArgumentT {
    pub value: *mut c_char,
    pub fields: *mut *mut c_char,
    pub default_fields: *mut *mut c_char,
    pub size: usize,
}

pub(crate) unsafe fn initialize_positional(value: *mut c_char) -> *mut ArgumentT {
    let arg = libc::calloc(1, std::mem::size_of::<ArgumentT>()) as *mut ArgumentT;
    if arg.is_null() {
        return ptr::null_mut();
    }
    (*arg).value = if value.is_null() {
        ptr::null_mut()
    } else {
        libc::strdup(value)
    };
    (*arg).size = 0;
    arg
}

pub(crate) unsafe fn initialize_unrolled(
    size: usize,
    default_value: *mut c_char,
    fields: *mut *mut c_char,
    default_fields: *mut *mut c_char,
) -> *mut ArgumentT {
    let arg = libc::calloc(1, std::mem::size_of::<ArgumentT>()) as *mut ArgumentT;
    if arg.is_null() {
        return ptr::null_mut();
    }
    (*arg).value = if default_value.is_null() {
        ptr::null_mut()
    } else {
        libc::strdup(default_value)
    };
    (*arg).size = size;

    (*arg).fields = libc::calloc(size, std::mem::size_of::<*mut c_char>()) as *mut *mut c_char;
    for i in 0..size {
        let f = *fields.add(i);
        if !f.is_null() {
            *(*arg).fields.add(i) = libc::strdup(f);
        }
    }

    (*arg).default_fields =
        libc::calloc(size, std::mem::size_of::<*mut c_char>()) as *mut *mut c_char;
    for i in 0..size {
        let d = *default_fields.add(i);
        if !d.is_null() {
            *(*arg).default_fields.add(i) = libc::strdup(d);
        }
    }

    arg
}

pub(crate) unsafe fn free_argument_t(arg: *mut ArgumentT) {
    if arg.is_null() {
        return;
    }
    if !(*arg).value.is_null() {
        libc::free((*arg).value as *mut c_void);
    }
    if !(*arg).fields.is_null() {
        for i in 0..(*arg).size {
            let f = *(*arg).fields.add(i);
            if !f.is_null() {
                libc::free(f as *mut c_void);
            }
        }
        libc::free((*arg).fields as *mut c_void);
    }
    if !(*arg).default_fields.is_null() {
        for i in 0..(*arg).size {
            let d = *(*arg).default_fields.add(i);
            if !d.is_null() {
                libc::free(d as *mut c_void);
            }
        }
        libc::free((*arg).default_fields as *mut c_void);
    }
    libc::free(arg as *mut c_void);
}

/// Cheap file-shape sniff: returns the packet header if `path` names a
/// file whose first 32 bytes parse as a morloc packet, or `None` for
/// any failure (missing file, short read, wrong magic, unparseable
/// header). "Not a morloc packet" is not an error.
pub(crate) unsafe fn peek_packet_header_via_pread(
    path: *const c_char,
) -> Option<packet::PacketHeader> {
    if path.is_null() {
        return None;
    }
    let fd = libc::open(path, libc::O_RDONLY | libc::O_CLOEXEC);
    if fd < 0 {
        return None;
    }
    let mut header_bytes = [0u8; packet::PKT_HEADER_SIZE];
    let n = libc::pread(
        fd,
        header_bytes.as_mut_ptr() as *mut libc::c_void,
        packet::PKT_HEADER_SIZE,
        0,
    );
    libc::close(fd);
    if n != packet::PKT_HEADER_SIZE as isize {
        return None;
    }
    let magic = u32::from_le_bytes(header_bytes[..4].try_into().unwrap());
    if magic != packet::PACKET_MAGIC {
        return None;
    }
    packet::PacketHeader::from_bytes(&header_bytes).ok()
}

/// 1 iff `path` is a `PACKET_TYPE_STREAM` file, else 0.
pub(crate) unsafe fn file_is_stream_packet(path: *const c_char) -> i32 {
    match peek_packet_header_via_pread(path) {
        Some(header) if header.is_stream() => 1,
        _ => 0,
    }
}

/// Wire `try_load_stream_packet_file` into an entry point: on stream
/// hit return the packet; on non-stream fall through; on error stamp
/// `errmsg` and return null.
macro_rules! stream_fast_path_or_fallthrough {
    ($path:expr, $schema:expr, $errmsg:expr) => {
        match try_load_stream_packet_file($path, $schema) {
            Ok(Some(pkt)) => return pkt,
            Ok(None) => {}
            Err(e) => {
                set_errmsg($errmsg, &e);
                return ptr::null_mut();
            }
        }
    };
}

const TABLE_NOT_INLINE: &str =
    "a `@form table` argument is a path to a table file or `-` for stdin, not an inline value";

/// What to do with a table argument that names its data rather than
/// spelling it out.
pub(crate) enum TableArg {
    /// Not a table, or inline JSON, which is small by construction and
    /// stays where it is.
    NotHandled,
    /// Pass the file on by name; the pool reads it.
    ByName(*mut u8),
    /// The file is a morloc packet, which the ordinary loader knows how to
    /// read. It is named here because the bytes may have come off a pipe
    /// and been spooled, in which case reading stdin again would find
    /// nothing.
    Reclassified(Classified),
}

/// Nexus-side fast path for a table argument. A table's bytes belong in
/// the pool that will hold the table, so a file -- or a pipe, spooled to
/// one -- is passed on by name and the nexus never reads it.
///
/// # Safety
/// `schema` must be a valid CSchema pointer.
pub(crate) unsafe fn try_table_file_packet(
    classified: &Classified,
    schema: *const CSchema,
    form_table: bool,
) -> Result<TableArg, MorlocError> {
    if schema.is_null() || !crate::arrow_ffi::is_arrow_table_schema(&CSchema::to_rust(schema)) {
        return Ok(TableArg::NotHandled);
    }
    let effective: *const c_char = match classified.kind {
        ArgSource::Inline => return Ok(TableArg::NotHandled),
        // Checking a header reads the file here, before the pool reads it
        // by name; a pipe read twice loses what was read first, so it is
        // spooled like stdin.
        ArgSource::File if form_table && !is_regular_file(classified.effective) => {
            let name = CStr::from_ptr(classified.effective).to_string_lossy().into_owned();
            let mut f = std::fs::File::open(&name)
                .map_err(|e| MorlocError::Other(format!("reading '{}': {}", name, e)))?;
            let path = std::ffi::CString::new(spool_to_temp(&mut f, &name)?)
                .map_err(|_| MorlocError::Other("spooled table path has an embedded NUL".into()))?;
            Box::leak(path.into_boxed_c_str()).as_ptr()
        }
        ArgSource::File => classified.effective,
        // A pipe cannot be handed on by name, and cannot be rewound once
        // read, so it is spooled to a file removed at exit.
        ArgSource::Stdin => {
            claim_stdin()?;
            let path = std::ffi::CString::new(spool_to_temp(&mut std::io::stdin().lock(), "stdin")?)
                .map_err(|_| MorlocError::Other("spooled table path has an embedded NUL".into()))?;
            Box::leak(path.into_boxed_c_str()).as_ptr()
        }
    };
    // A morloc packet carries its own schema and encoding; the ordinary
    // loader reads it, and doing that here would lose the checks it makes.
    if peek_packet_header_via_pread(effective).is_some() {
        return Ok(TableArg::Reclassified(Classified { kind: ArgSource::File, effective }));
    }
    if form_table {
        check_table_head(&CStr::from_ptr(effective).to_string_lossy(), &CSchema::to_rust(schema))?;
    }
    let packet = crate::packet_ffi::make_table_file_packet(effective, schema);
    if packet.is_null() {
        return Err(MorlocError::Other("could not build the table argument packet".into()));
    }
    Ok(TableArg::ByName(packet))
}

/// Check the start of a table file a pool will read under `@form table`:
/// not JSON, and a header naming the declared columns (CLI-13, CLI-14).
/// Arrow IPC and Parquet name their columns themselves and are checked
/// where they are decoded.
fn check_table_head(path: &str, rs: &crate::schema::Schema) -> Result<(), MorlocError> {
    use std::io::Read;
    const LIMIT: u64 = 1 << 20;
    let mut head = Vec::new();
    std::fs::File::open(path)
        .and_then(|f| f.take(LIMIT).read_to_end(&mut head))
        .map_err(|e| MorlocError::Other(format!("reading '{}': {}", path, e)))?;
    if crate::arrow_ipc_reader::is_arrow_file_magic(&head)
        || crate::arrow_ipc_reader::is_arrow_stream_start(&head)
        || head.starts_with(b"PAR1")
    {
        return Ok(());
    }
    if crate::delimited::looks_like_json(&head) {
        return Err(MorlocError::Other(format!(
            "'{}' is JSON; a `@form table` argument is CSV, TSV, Arrow IPC, Parquet or a morloc packet",
            path
        )));
    }
    if head.len() as u64 == LIMIT && !head.contains(&b'\n') {
        return Err(MorlocError::Other(format!("'{}': the header row is longer than 1 MiB", path)));
    }
    let expect = if rs.keys.is_empty() {
        crate::delimited::Expect::Open
    } else {
        crate::delimited::Expect::Contains(&rs.keys)
    };
    crate::delimited::read_header(&head, expect)
        .map(drop)
        .map_err(|e| MorlocError::Other(format!("'{}': {}", path, e)))
}

/// Read a `@form table` argument of a list-of-records type (CLI-13): a
/// headed delimited table, Arrow IPC, Parquet, or a morloc packet of the
/// declared type.
unsafe fn try_table_rows(
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    let bytes: &[u8] = if data.is_null() { &[] } else { std::slice::from_raw_parts(data, data_size) };
    if bytes.len() >= 4 && u32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]) == packet::PACKET_MAGIC {
        return load_morloc_data_file(ptr::null(), data, data_size, schema, errmsg);
    }
    let rs = CSchema::to_rust(schema);
    let json: Result<String, MorlocError> = match rs.parameters.first() {
        Some(row) if rs.serial_type == crate::schema::SerialType::Array
            && row.serial_type == crate::schema::SerialType::Map =>
        {
            if crate::delimited::looks_like_json(bytes) {
                Err(MorlocError::Other(
                    "the input is JSON; a `@form table` argument is CSV, TSV, Arrow IPC, Parquet or a morloc packet".into(),
                ))
            } else {
                match crate::arrow_ipc_reader::columnar_rows_json(bytes, row) {
                    Ok(Some(j)) => Ok(j),
                    Ok(None) => crate::delimited::rows_to_json(bytes, row).map_err(MorlocError::Other),
                    Err(e) => Err(e),
                }
            }
        }
        _ => Err(MorlocError::Other("`@form table` needs a table or a list of records".into())),
    };
    if !data.is_null() {
        libc::free(data as *mut c_void);
    }
    let json = match json.and_then(|j| {
        std::ffi::CString::new(j).map_err(|_| MorlocError::Other("a table cell holds a NUL byte".into()))
    }) {
        Ok(j) => j,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return ptr::null_mut();
        }
    };
    crate::json_ffi::read_json_with_schema(ptr::null_mut(), json.as_ptr() as *mut c_char, schema, errmsg) as *mut c_void
}

unsafe fn is_regular_file(path: *const c_char) -> bool {
    std::fs::metadata(CStr::from_ptr(path).to_string_lossy().as_ref())
        .map(|m| m.is_file())
        .unwrap_or(true)
}

/// Copy `input` to a temporary file and return its path. The file is
/// unlinked when the process exits, so nothing survives the run.
fn spool_to_temp(input: &mut dyn std::io::Read, what: &str) -> Result<String, MorlocError> {
    use std::io::Write;
    let dir = morloc_runtime_types::env::temp_base();
    let mut template: Vec<u8> = dir.join("morloc-table-XXXXXX").into_os_string().into_encoded_bytes();
    template.push(0);
    // SAFETY: `template` is a NUL-terminated buffer mkstemp may rewrite.
    let fd = unsafe { morloc_runtime_types::fd::mkstemp(template.as_mut_ptr() as *mut c_char) };
    if fd < 0 {
        return Err(MorlocError::Other(format!("could not open a temporary file for the table on {}", what)));
    }
    let path = String::from_utf8_lossy(&template[..template.len() - 1]).into_owned();
    // Unlinking now would take the name the pool needs, so the file is
    // removed at exit instead.
    SPOOLED.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock()).push(path.clone());
    let mut out = {
        use std::os::fd::FromRawFd;
        // SAFETY: mkstemp returned a fresh descriptor nothing else owns.
        unsafe { std::fs::File::from_raw_fd(fd) }
    };
    let mut buf = vec![0u8; 1 << 20];
    loop {
        let n = input.read(&mut buf).map_err(MorlocError::Io)?;
        if n == 0 { break; }
        out.write_all(&buf[..n]).map_err(MorlocError::Io)?;
    }
    out.flush().map_err(MorlocError::Io)?;
    Ok(path)
}

/// Temporary files holding input spooled off a pipe, removed at exit.
static SPOOLED: crate::fork_policy::Reset<Vec<String>> = crate::fork_policy::Reset::new(Vec::new);

/// Remove every file spooled off a pipe during this run.
pub fn remove_spooled_inputs() {
    let mut files = SPOOLED.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
    for path in files.drain(..) {
        let _ = std::fs::remove_file(&path);
    }
}

/// Nexus-side fast path for stream-packet CLI file arguments. Dispatches
/// on the receiver schema: `Array` -> FILE+DATA indirection (pool iterates
/// chunk-by-chunk), `IStream` -> pre-opened `TAG_HANDLE` field, other ->
/// targeted error. `Ok(None)` when the file is not a stream.
pub(crate) unsafe fn try_load_stream_packet_file(
    path: *const c_char,
    schema: *const CSchema,
) -> Result<Option<*mut u8>, MorlocError> {
    use crate::schema::SerialType;
    use morloc_runtime_types::stream_handle as sh;

    match peek_packet_header_via_pread(path) {
        Some(h) if h.is_stream() => {}
        _ => return Ok(None),
    };

    if schema.is_null() {
        return Err(MorlocError::Other(
            "stream file passed as CLI argument with null schema".into(),
        ));
    }

    let rs = CSchema::to_rust(schema);
    let path_str = CStr::from_ptr(path).to_string_lossy().into_owned();

    match rs.serial_type {
        // The saved output of a stage is read here, as the program's own
        // (FMT-10), since the pool would read the file it names as data
        // from outside.
        SerialType::Array if crate::origin::names_stage_file(path) => {
            let requested = CSchema::converted(schema);
            let named = || Ok(requested.name());
            let arr = crate::stream::shared_load_stream_file_as(&path_str, Some((requested.schema(), &named)))?;
            let mut inner_err: *mut c_char = ptr::null_mut();
            let pkt = argument_packet(arr as *mut c_void, schema, &mut inner_err);
            if pkt.is_null() {
                let _ = shm::shfree(arr);
                return Err(wrap_errmsg_with(inner_err, &path_str));
            }
            Ok(Some(pkt))
        }
        SerialType::Array => {
            // Small indirection packet: payload = path bytes.
            let pkt = crate::packet_ffi::make_data_indirection_packet(path, schema);
            if pkt.is_null() {
                return Err(MorlocError::Other(format!(
                    "make_data_indirection_packet failed for stream file '{}'",
                    path_str,
                )));
            }
            Ok(Some(pkt))
        }
        SerialType::IStream => {
            let handle = crate::stream::open_istream(&path_str)?;
            let field_ptr = match shm::shcalloc(1, sh::STREAM_HANDLE_FIELD_SIZE) {
                Ok(p) => p as *mut u8,
                Err(e) => {
                    let _ = crate::stream::shared_discard_handle(handle);
                    return Err(e);
                }
            };
            sh::write_field(field_ptr, sh::TAG_HANDLE, sh::handle_payload(handle));
            let mut inner_err: *mut c_char = ptr::null_mut();
            let pkt = argument_packet(
                field_ptr as *mut c_void,
                schema,
                &mut inner_err,
            );
            if pkt.is_null() {
                let _ = shm::shfree(field_ptr as shm::AbsPtr);
                let _ = crate::stream::shared_discard_handle(handle);
                let msg = if inner_err.is_null() {
                    format!("argument_packet failed for stream file '{}'", path_str)
                } else {
                    let s = CStr::from_ptr(inner_err).to_string_lossy().into_owned();
                    libc::free(inner_err as *mut c_void);
                    s
                };
                return Err(MorlocError::Other(msg));
            }
            Ok(Some(pkt))
        }
        // An IFile names its file: the ordinary path loader hands the path
        // on, and the pool opens it for random access.
        SerialType::IFile => Ok(None),
        other @ (SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::OStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet) => {
            let file_schema = crate::stream::read_schema_from_file(&path_str)
                .unwrap_or_else(|_| "<unknown>".to_string());
            Err(MorlocError::Other(format!(
                "'{}' is a stream-packet file (schema \"{}\"). The receiver's \
                 type has serial_type {:?}; only `[a]` (Array), \
                 `IStream a` and `IFile [a]` can accept a stream-packet file.",
                path_str, file_schema, other,
            )))
        }
    }
}

// -- try_load_voidstar_packet_via_mmap --

/// A large uncompressed MESG+VOIDSTAR packet file, read straight into
/// shared memory and relocated there. A producer's volume-index hint
/// (`METADATA_TYPE_VOL_INDEX`) is cancelled by the relocation delta.
///
/// `Ok(None)` when the file is not eligible (small, not such a packet);
/// `Err` when it is and reading it failed.
pub(crate) unsafe fn try_load_voidstar_packet_via_mmap(
    path: *const c_char,
    schema: *const CSchema,
) -> Result<Option<*mut u8>, MorlocError> {
    // Below this size the plain read path is faster than the
    // SHM-direct path's extra syscalls.
    const FAST_PATH_THRESHOLD: usize = 1024 * 1024;

    if path.is_null() {
        return Ok(None);
    }

    let fd = libc::open(path, libc::O_RDONLY | libc::O_CLOEXEC);
    if fd < 0 {
        return Ok(None);
    }

    let mut sb: libc::stat = std::mem::zeroed();
    if libc::fstat(fd, &mut sb) != 0 {
        libc::close(fd);
        return Ok(None);
    }
    if (sb.st_mode & libc::S_IFMT) != libc::S_IFREG {
        libc::close(fd);
        return Ok(None);
    }
    let Ok(file_size) = usize::try_from(sb.st_size) else {
        libc::close(fd);
        return Ok(None);
    };
    if file_size < packet::PKT_HEADER_SIZE || file_size < FAST_PATH_THRESHOLD {
        libc::close(fd);
        return Ok(None);
    }

    let mut header_bytes = [0u8; packet::PKT_HEADER_SIZE];
    let n = libc::pread(fd, header_bytes.as_mut_ptr() as *mut libc::c_void, packet::PKT_HEADER_SIZE, 0);
    if n != packet::PKT_HEADER_SIZE as isize {
        libc::close(fd);
        return Ok(None);
    }

    let magic = u32::from_le_bytes(header_bytes[..4].try_into().unwrap());
    if magic != packet::PACKET_MAGIC {
        libc::close(fd);
        return Ok(None);
    }
    let header = match packet::PacketHeader::from_bytes(&header_bytes) {
        Ok(h) => h,
        Err(_) => {
            libc::close(fd);
            return Ok(None);
        }
    };
    if !header.is_data() {
        libc::close(fd);
        return Ok(None);
    }
    let source = header.command.data.source;
    let format = header.command.data.format;
    let compression = header.command.data.compression;
    if source != packet::PACKET_SOURCE_MESG || format != packet::PACKET_FORMAT_VOIDSTAR {
        libc::close(fd);
        return Ok(None);
    }
    if compression != 0 {
        libc::close(fd);
        return Ok(None);
    }
    let metadata_size = header.offset as usize;
    let payload_offset = packet::PKT_HEADER_SIZE + metadata_size;
    let payload_size = width::usize_from_u64(header.length);
    if payload_offset.saturating_add(payload_size) > file_size {
        libc::close(fd);
        return Ok(None);
    }

    let mut meta = vec![0u8; metadata_size];
    if metadata_size > 0 {
        let nm = libc::pread(fd, meta.as_mut_ptr() as *mut libc::c_void, metadata_size, packet::PKT_HEADER_SIZE as libc::off_t);
        if usize::try_from(nm).ok() != Some(metadata_size) {
            libc::close(fd);
            return Ok(None);
        }
    }
    let path_str = CStr::from_ptr(path).to_string_lossy();
    let decode = match check_packet_schema_matches(&meta, schema, &path_str) {
        Ok(widened) => widened.unwrap_or_else(|| CSchema::to_rust(schema)),
        Err(e) => {
            libc::close(fd);
            return Err(e);
        }
    };
    let mut full = Vec::with_capacity(packet::PKT_HEADER_SIZE + metadata_size);
    full.extend_from_slice(&header_bytes);
    full.extend_from_slice(&meta);
    let vol_idx_hint = packet::read_vol_index_from_meta(&full).ok().flatten().unwrap_or(0);

    let landing = match crate::voidstar::Landing::new(payload_size) {
        Ok(l) => l,
        Err(e) => {
            libc::close(fd);
            return Err(e);
        }
    };
    let read = pread_exact(fd, landing.as_mut_ptr(), payload_size, payload_offset);
    libc::close(fd);
    read?;
    let origin = crate::origin::of_stat(&sb);
    Ok(Some(landing.relocate(&decode, vol_idx_hint, origin)?))
}

/// Read exactly `len` bytes of `fd` at `offset` into `dst`.
///
/// # Safety
///
/// `dst..dst + len` must be initialized and writable, and `fd` open.
unsafe fn pread_exact(fd: libc::c_int, dst: *mut u8, len: usize, offset: usize) -> Result<(), MorlocError> {
    use std::os::unix::fs::FileExt;
    use std::os::unix::io::FromRawFd;
    let file = std::mem::ManuallyDrop::new(std::fs::File::from_raw_fd(fd));
    let buf = std::slice::from_raw_parts_mut(dst, len);
    file.read_exact_at(buf, width::u64_from_usize(offset)).map_err(|e| match e.kind() {
        std::io::ErrorKind::UnexpectedEof => {
            MorlocError::Other(format!("short read on packet payload: expected {} bytes", len))
        }
        _ => MorlocError::Io(e),
    })
}

/// Compressed analogue of [`try_load_voidstar_packet_via_mmap`]: a
/// large zstd MESG+VOIDSTAR packet file decompressed straight into shared
/// memory, frame by frame. `Ok(None)` when the file is not eligible.
pub(crate) unsafe fn try_load_compressed_voidstar_via_shm(
    path: *const c_char,
    schema: *const CSchema,
) -> Result<Option<*mut u8>, MorlocError> {
    const FAST_PATH_THRESHOLD: usize = 1024 * 1024;

    if path.is_null() {
        return Ok(None);
    }

    let fd = libc::open(path, libc::O_RDONLY | libc::O_CLOEXEC);
    if fd < 0 {
        return Ok(None);
    }

    let mut sb: libc::stat = std::mem::zeroed();
    if libc::fstat(fd, &mut sb) != 0 {
        libc::close(fd);
        return Ok(None);
    }
    if (sb.st_mode & libc::S_IFMT) != libc::S_IFREG {
        libc::close(fd);
        return Ok(None);
    }
    let Ok(file_size) = usize::try_from(sb.st_size) else {
        libc::close(fd);
        return Ok(None);
    };
    if file_size < packet::PKT_HEADER_SIZE || file_size < FAST_PATH_THRESHOLD {
        libc::close(fd);
        return Ok(None);
    }

    let mut header_bytes = [0u8; packet::PKT_HEADER_SIZE];
    let n = libc::pread(fd, header_bytes.as_mut_ptr() as *mut libc::c_void, packet::PKT_HEADER_SIZE, 0);
    if n != packet::PKT_HEADER_SIZE as isize {
        libc::close(fd);
        return Ok(None);
    }

    let magic = u32::from_le_bytes(header_bytes[..4].try_into().unwrap());
    if magic != packet::PACKET_MAGIC {
        libc::close(fd);
        return Ok(None);
    }
    let header = match packet::PacketHeader::from_bytes(&header_bytes) {
        Ok(h) => h,
        Err(_) => {
            libc::close(fd);
            return Ok(None);
        }
    };
    if !header.is_data() {
        libc::close(fd);
        return Ok(None);
    }
    let source = header.command.data.source;
    let format = header.command.data.format;
    let compression = header.command.data.compression;
    if source != packet::PACKET_SOURCE_MESG
        || format != packet::PACKET_FORMAT_VOIDSTAR
        || compression != packet::PACKET_COMPRESSION_ZSTD
    {
        libc::close(fd);
        return Ok(None);
    }
    let metadata_size = header.offset as usize;
    let payload_offset = packet::PKT_HEADER_SIZE + metadata_size;
    let payload_size = width::usize_from_u64(header.length); // compressed-frame length on disk
    if payload_offset.saturating_add(payload_size) > file_size {
        libc::close(fd);
        return Ok(None);
    }

    let metadata_bytes: Vec<u8> = if metadata_size > 0 {
        let mut meta = vec![0u8; metadata_size];
        let nm = libc::pread(
            fd,
            meta.as_mut_ptr() as *mut libc::c_void,
            metadata_size,
            packet::PKT_HEADER_SIZE as libc::off_t,
        );
        if usize::try_from(nm).ok() != Some(metadata_size) {
            libc::close(fd);
            return Ok(None);
        }
        meta
    } else {
        Vec::new()
    };
    // `read_*_from_meta` expects header and metadata bytes together.
    let mut full_header_and_meta = Vec::with_capacity(packet::PKT_HEADER_SIZE + metadata_size);
    full_header_and_meta.extend_from_slice(&header_bytes);
    full_header_and_meta.extend_from_slice(&metadata_bytes);

    let path_str = CStr::from_ptr(path).to_string_lossy();
    let decode = match check_packet_schema_matches(&metadata_bytes, schema, &path_str) {
        Ok(widened) => widened.unwrap_or_else(|| CSchema::to_rust(schema)),
        Err(e) => {
            libc::close(fd);
            return Err(e);
        }
    };

    let vol_idx_hint: u16 = packet::read_vol_index_from_meta(&full_header_and_meta)
        .ok()
        .flatten()
        .unwrap_or(0);

    // A compressed packet without a frame index is refused by the
    // general loader.
    let frames = match packet::read_frame_index_from_meta(&full_header_and_meta) {
        Ok(Some(f)) if !f.is_empty() => f,
        _ => {
            libc::close(fd);
            return Ok(None);
        }
    };

    let (total_uncompressed, total_compressed) = match packet::frame_totals(&frames) {
        Ok(t) => t,
        Err(e) => {
            libc::close(fd);
            return Err(e);
        }
    };
    if total_compressed != payload_size {
        libc::close(fd);
        return Err(MorlocError::Packet(format!(
            "frame index sums to {} compressed bytes but header.length = {}",
            total_compressed, payload_size
        )));
    }

    let t0 = std::time::Instant::now();
    crate::morloc_trace!(
        "[fastpath] entering: compressed_payload={} MiB, total_uncompressed={} MiB, frames={}",
        payload_size / (1 << 20),
        total_uncompressed / (1 << 20),
        frames.len()
    );

    let t_decomp = std::time::Instant::now();
    let mut compressed_buf = vec![0u8; payload_size];
    let read = pread_exact(fd, compressed_buf.as_mut_ptr(), payload_size, payload_offset);
    libc::close(fd);
    read?;

    let landing = crate::voidstar::Landing::new(total_uncompressed)?;
    crate::morloc_trace!(
        "[fastpath] read compressed + shmalloc {} MiB took {:.2?}",
        total_uncompressed / (1 << 20),
        t0.elapsed()
    );

    let dst_slice = std::slice::from_raw_parts_mut(landing.as_mut_ptr(), total_uncompressed);
    crate::compression::parallel_decompress_frames(&frames, &compressed_buf, dst_slice)?;
    drop(compressed_buf);
    crate::morloc_trace!(
        "[fastpath] zstd decompress ({} frames, {} workers): wrote {} MiB in {:.2?} ({:.0} MB/s)",
        frames.len(),
        crate::compression::frame_workers().min(frames.len()),
        total_uncompressed / (1 << 20),
        t_decomp.elapsed(),
        (total_uncompressed as f64 / (1 << 20) as f64) / t_decomp.elapsed().as_secs_f64()
    );

    let t_relptr = std::time::Instant::now();
    let origin = crate::origin::of_stat(&sb);
    let dest = landing.relocate(&decode, vol_idx_hint, origin)?;
    crate::morloc_trace!("[fastpath] relocation took {:.2?}", t_relptr.elapsed());
    crate::morloc_trace!("[fastpath] total ingest: {:.2?}", t0.elapsed());

    Ok(Some(dest))
}

/// In-memory analogue of [`try_load_compressed_voidstar_via_shm`], for
/// bytes already read. `data` stays the caller's. `Ok(None)` when the
/// bytes are not a MESG+VOIDSTAR+ZSTD packet with a frame index.
unsafe fn try_decompress_voidstar_bytes_to_shm(
    data: *const u8,
    data_size: usize,
    schema: *const CSchema,
    path_hint: &str,
    origin: crate::origin::Origin,
) -> Result<Option<*mut c_void>, MorlocError> {
    if data.is_null() || data_size < packet::PKT_HEADER_SIZE {
        return Ok(None);
    }

    let header_bytes_ref = std::slice::from_raw_parts(data, packet::PKT_HEADER_SIZE);
    let mut header_bytes = [0u8; packet::PKT_HEADER_SIZE];
    header_bytes.copy_from_slice(header_bytes_ref);
    let magic = u32::from_le_bytes(header_bytes[..4].try_into().unwrap());
    if magic != packet::PACKET_MAGIC {
        return Ok(None);
    }
    let header = match packet::PacketHeader::from_bytes(&header_bytes) {
        Ok(h) => h,
        Err(_) => return Ok(None),
    };
    if !header.is_data() {
        return Ok(None);
    }
    let source = header.command.data.source;
    let format = header.command.data.format;
    let compression = header.command.data.compression;
    if source != packet::PACKET_SOURCE_MESG
        || format != packet::PACKET_FORMAT_VOIDSTAR
        || compression != packet::PACKET_COMPRESSION_ZSTD
    {
        return Ok(None);
    }

    let metadata_size = header.offset as usize;
    let payload_offset = packet::PKT_HEADER_SIZE + metadata_size;
    let payload_size = width::usize_from_u64(header.length);
    if payload_offset.saturating_add(payload_size) > data_size {
        return Ok(None);
    }

    let compressed = std::slice::from_raw_parts(data.add(payload_offset), payload_size);
    let full_meta = std::slice::from_raw_parts(data, payload_offset);
    let decode = check_packet_schema_matches(&full_meta[packet::PKT_HEADER_SIZE..], schema, path_hint)?
        .unwrap_or_else(|| CSchema::to_rust(schema));
    let hint = packet::read_vol_index_from_meta(full_meta)
        .ok()
        .flatten()
        .unwrap_or(0);

    let frames = match packet::read_frame_index_from_meta(full_meta) {
        Ok(Some(f)) if !f.is_empty() => f,
        _ => return Ok(None),
    };
    let landed = crate::voidstar::land_compressed_frames(&frames, compressed, &decode, hint, origin)?;
    Ok(Some(landed as *mut c_void))
}

/// [`read_voidstar_binary_with_hint`] with no volume-index hint.
pub(crate) unsafe fn read_voidstar_binary(
    blob: *const u8,
    blob_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    read_voidstar_binary_with_hint(blob, blob_size, schema, 0, errmsg)
}

/// A VOIDSTAR payload copied into shared memory and relocated; the
/// producer's volume-index hint is cancelled by the relocation delta.
pub(crate) unsafe fn read_voidstar_binary_with_hint(
    blob: *const u8,
    blob_size: usize,
    schema: *const CSchema,
    vol_idx_hint: u16,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    read_voidstar_binary_under(
        blob, blob_size, &CSchema::to_rust(schema), vol_idx_hint, crate::origin::Origin::Outside, errmsg,
    )
}

/// [`read_voidstar_binary_with_hint`] for a payload of `origin`, decoded
/// under `schema`.
unsafe fn read_voidstar_binary_under(
    blob: *const u8,
    blob_size: usize,
    schema: &crate::schema::Schema,
    vol_idx_hint: u16,
    origin: crate::origin::Origin,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    clear_errmsg(errmsg);
    let blob = std::slice::from_raw_parts(blob, blob_size);
    match crate::voidstar::read_binary_with_hint(blob, schema, vol_idx_hint, origin) {
        Ok(base) => base as *mut c_void,
        Err(e) => {
            set_errmsg(errmsg, &e);
            ptr::null_mut()
        }
    }
}

/// Strict morloc-packet decode. If `data` does not begin with the packet
/// magic, return null with an explanatory error.
pub(crate) unsafe fn try_packet_strict(
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    clear_errmsg(errmsg);
    if data.is_null() || data_size < 4 {
        set_errmsg(
            errmsg,
            &MorlocError::Other(
                "form: packet requires at least 4 bytes of input".into(),
            ),
        );
        if !data.is_null() {
            libc::free(data as *mut c_void);
        }
        return ptr::null_mut();
    }
    let magic = *(data as *const u32);
    if magic != packet::PACKET_MAGIC {
        set_errmsg(
            errmsg,
            &MorlocError::Other(
                "form: packet requires the input to begin with the morloc packet magic".into(),
            ),
        );
        libc::free(data as *mut c_void);
        return ptr::null_mut();
    }
    load_morloc_data_file(ptr::null(), data, data_size, schema, errmsg)
}

/// Format a single field as a JSON value per the field's serial type.
/// `String` fields are JSON-escaped; numeric and other fields are
/// passed through verbatim (JSON's grammar parses bare numerics,
/// booleans, and `null`).
fn format_field_as_json(field: &str, st: crate::schema::SerialType) -> String {
    use crate::schema::SerialType;
    match st {
        SerialType::String | SerialType::IFile
        | SerialType::OStream | SerialType::IStream => {
            // IFile's CLI string view is a file path; escape like a String.
            serde_json::to_string(field).unwrap_or_else(|_| "\"\"".to_string())
        }
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => field.to_string(),
    }
}

/// Apply a per-element check against a raw line, read as a path.
fn apply_list_check(line: &str, check: &Check) -> Result<(), String> {
    match check {
        Check::Path(perm) => morloc_runtime_types::path_check::check_path(line, perm),
    }
}

/// Assemble a row's per-column JSON into either a JSON array (for a
/// tuple element schema) or a JSON object using the schema's `keys`
/// (for a record / Map element schema). The wire representation of
/// records is positional, but JSON's representation is key-valued, so
/// the schema's `keys` drive the rebuild on the tabular path.
fn assemble_row_json(
    field_jsons: &[String],
    row_schema: &crate::schema::Schema,
) -> Result<String, MorlocError> {
    use crate::schema::SerialType;
    match row_schema.serial_type {
        SerialType::Tuple => Ok(format!("[{}]", field_jsons.join(","))),
        SerialType::Map => {
            if row_schema.keys.len() != field_jsons.len() {
                return Err(MorlocError::Other(format!(
                    "form: list: a record has {} fields but its row gave {} values",
                    row_schema.keys.len(),
                    field_jsons.len(),
                )));
            }
            let parts: Vec<String> = row_schema
                .keys
                .iter()
                .zip(field_jsons.iter())
                .map(|(k, v)| {
                    let key_json =
                        serde_json::to_string(k).unwrap_or_else(|_| "\"\"".to_string());
                    format!("{}:{}", key_json, v)
                })
                .collect();
            Ok(format!("{{{}}}", parts.join(",")))
        }
        other @ (SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet) => Err(MorlocError::Other(format!(
            "form: list: a row is a tuple or a record; got {:?}",
            other
        ))),
    }
}

/// Whether `text` is exactly one JSON value, with nothing after it.
fn single_json_value(text: &str) -> Result<(), String> {
    use serde::Deserialize;
    let mut de = serde_json::Deserializer::from_str(text);
    serde::de::IgnoredAny::deserialize(&mut de).map_err(|e| e.to_string())?;
    de.end().map_err(|e| e.to_string())
}

/// A floating-point element, or an optional one.
fn is_float_schema(s: &crate::schema::Schema) -> bool {
    use crate::schema::SerialType;
    match s.serial_type {
        SerialType::Float32 | SerialType::Float64 => true,
        SerialType::Optional => s.parameters.first().is_some_and(is_float_schema),
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => false,
    }
}

/// The JSON for one element or cell of `@form list` input, read by its
/// schema: text for a string-like value, the loader's spelling of `nan`,
/// `inf` and `-inf` for a floating-point one, and otherwise exactly one
/// JSON value, so that text never crosses into the next element or field.
fn cell_json(text: &str, s: &crate::schema::Schema) -> Result<String, String> {
    use crate::schema::SerialType;
    if let Some(js) = morloc_manifest::cli_value::text_token_json(text, s) {
        return Ok(js);
    }
    if let Some(alphabet) = morloc_manifest::cli_value::symbol_alphabet(s) {
        if text.starts_with('"') && !alphabet.alphabet_has(b'"') {
            single_json_value(text)?;
            return Ok(text.to_string());
        }
        if let Some(js) = morloc_manifest::cli_value::symbol_token_json(text, s) {
            return Ok(js);
        }
    }
    match s.serial_type {
        SerialType::String | SerialType::IFile | SerialType::OStream | SerialType::IStream => {
            Ok(format_field_as_json(text, s.serial_type))
        }
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => {
            let t = text.trim();
            if is_float_schema(s) {
                if let Some(json) = parse_nonfinite(t).and_then(nonfinite_json) {
                    return Ok(json.to_string());
                }
            }
            single_json_value(text)?;
            Ok(text.to_string())
        }
    }
}

/// Why a cell or line was refused: the type it should be, where a cell can
/// spell one, or that it is not one value.
fn not_one_value(text: &str, s: &crate::schema::Schema) -> String {
    match crate::delimited::ColType::from_schema(s) {
        Some(ct) => format!("`{}` is not of type {}", text, ct.name()),
        None => format!("`{}` is not one value", text),
    }
}

/// A `@form list` line that is not one value of the element type.
fn list_line_error(line_no: usize, line: &str, elem: &crate::schema::Schema) -> MorlocError {
    let t = line.trim();
    let found = crate::json_locate::found_at(t, 0).desc;
    MorlocError::Input(Box::new(morloc_runtime_types::input_report::InputReport {
        source: format!("line {} of the list", line_no),
        path: String::new(),
        location: String::new(),
        message: format!("expected {}, got {}", crate::json_locate::describe(elem), found),
        excerpt: String::new(),
    }))
}

/// The delimiter of every row of a tuple or record `@form list`, chosen once
/// from the first row: TAB, then comma, the first that splits it into one
/// cell per field. A later row is read with the same delimiter whatever it
/// holds.
fn choose_row_delimiter(
    first: &str,
    line: usize,
    row: &crate::schema::Schema,
) -> Result<u8, MorlocError> {
    let arity = row.parameters.len();
    let count = |d: u8| -> usize {
        crate::delimited::Tokenizer::new(first.as_bytes(), 0, 1, d)
            .next_record()
            .ok()
            .flatten()
            .map_or(0, |r| r.cells.len())
    };
    let (tabs, commas) = (count(b'\t'), count(b','));
    if tabs == arity {
        Ok(b'\t')
    } else if commas == arity {
        Ok(b',')
    } else {
        Err(MorlocError::Other(format!(
            "form: list: line {}: {} by TAB, {} by comma, but a row has {} {}",
            line,
            crate::delimited::count_cells(tabs),
            crate::delimited::count_cells(commas),
            arity,
            field_list(row),
        )))
    }
}

/// The fields of a row, for a message: `fields (a, b)` or `elements`.
fn field_list(row: &crate::schema::Schema) -> String {
    if row.keys.is_empty() {
        if row.parameters.len() == 1 { "element".into() } else { "elements".into() }
    } else {
        let names: Vec<&str> = row.keys.iter().map(|k| k.as_str()).collect();
        format!("{} ({})", if names.len() == 1 { "field" } else { "fields" }, names.join(", "))
    }
}

/// A field of a row, for a message.
fn field_name(row: &crate::schema::Schema, i: usize) -> String {
    match row.keys.get(i) {
        Some(k) => format!("field `{}`", k),
        None => format!("element {}", i + 1),
    }
}

/// The JSON of one row from its cells, each read by its field's schema.
fn row_json(cells: &[&str], line: usize, row: &crate::schema::Schema) -> Result<String, MorlocError> {
    let arity = row.parameters.len();
    if cells.len() != arity {
        return Err(MorlocError::Other(format!(
            "form: list: line {}: {}, but a row has {} {}",
            line,
            crate::delimited::count_cells(cells.len()),
            arity,
            field_list(row),
        )));
    }
    let mut fields = Vec::with_capacity(arity);
    for (i, (cell, s)) in cells.iter().zip(row.parameters.iter()).enumerate() {
        let j = cell_json(cell, s).map_err(|_| {
            MorlocError::Other(format!(
                "form: list: line {}, {}: {}",
                line,
                field_name(row, i),
                not_one_value(cell, s)
            ))
        })?;
        fields.push(j);
    }
    assemble_row_json(&fields, row)
}

/// Whether a row's cells are the names of a record's fields, each once, in
/// any order, ignoring case and surrounding space.
fn names_the_fields<S: AsRef<str>>(cells: &[S], row: &crate::schema::Schema) -> bool {
    if row.serial_type != crate::schema::SerialType::Map || row.keys.len() != cells.len() {
        return false;
    }
    let sorted = |names: Vec<String>| {
        let mut names = names;
        names.sort();
        names
    };
    sorted(cells.iter().map(|c| c.as_ref().trim().to_lowercase()).collect())
        == sorted(row.keys.iter().map(|k| k.to_lowercase()).collect())
}

fn header_row_error(line: usize, cells: &[&str]) -> MorlocError {
    MorlocError::Other(format!(
        "form: list: line {}: the first row (`{}`) is a column-name header, and `@form list` \
         rows have none: their cells are the record's fields in the order declared. Read the \
         file with `@form table`, which binds columns by name, or remove the header. A record \
         that holds these values is given as JSON, one object per line.",
        line,
        cells.join(", "),
    ))
}

/// The elements of inline `@form list` input, each with the line it
/// starts on. Each line is one element. For a tuple or record element, a
/// first line that is not a JSON value makes the input delimited rows,
/// split by the delimiter its first row decides.
fn inline_list_parts(
    lines: &[&str],
    text: &str,
    elem: &crate::schema::Schema,
    rows: bool,
) -> Result<Vec<(usize, String)>, (usize, MorlocError)> {
    let first = lines.iter().position(|l| !l.trim().is_empty());
    let json_lines = !rows
        || first.map_or(true, |i| {
            let t = lines[i].trim_start();
            (t.starts_with('{') || t.starts_with('[')) && single_json_value(t).is_ok()
        });
    let mut out = Vec::with_capacity(lines.len());
    if json_lines {
        for (i, line) in lines.iter().enumerate() {
            let v = cell_json(line, elem).map_err(|_| (i + 1, list_line_error(i + 1, line, elem)))?;
            out.push((i + 1, v));
        }
        return Ok(out);
    }
    let first = match first {
        Some(i) => i,
        None => return Ok(out),
    };
    let d = choose_row_delimiter(lines[first], first + 1, elem).map_err(|e| (first + 1, e))?;
    let mut tok = crate::delimited::Tokenizer::new(text.as_bytes(), 0, 1, d);
    loop {
        let at = tok.line();
        let rec = match tok.next_record().map_err(|e| (at, MorlocError::Other(format!("form: list: {}", e))))? {
            Some(r) => r,
            None => break,
        };
        // a blank line holds no row, under every delimiter
        if rec.cells.len() == 1
            && !rec.cells[0].quoted
            && String::from_utf8_lossy(&rec.cells[0].text).trim().is_empty()
        {
            continue;
        }
        let texts: Vec<std::borrow::Cow<str>> =
            rec.cells.iter().map(|c| String::from_utf8_lossy(&c.text)).collect();
        let cells: Vec<&str> = texts.iter().map(|c| c.as_ref()).collect();
        // CLI-24
        if out.is_empty() && names_the_fields(&cells, elem) {
            return Err((rec.line, header_row_error(rec.line, &cells)));
        }
        out.push((rec.line, row_json(&cells, rec.line, elem).map_err(|e| (rec.line, e))?));
    }
    Ok(out)
}

/// List form (default per-element config): UTF-8 validate the input,
/// split on `\r?\n`, format each line as an element-level JSON value,
/// and feed the resulting JSON array through `read_json_with_schema`.
pub(crate) unsafe fn try_list(
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    try_list_with_config(data, data_size, schema, &ListConfig::default(), errmsg)
}

/// Implementation of `@form list` with the per-element configuration
/// (`@list.source` / `@list.form` / `@list.check.*`) plumbed in. For
/// `Str` elements the line content is JSON-escaped; for everything
/// else the line is treated as JSON for that element type (bare
/// numbers, booleans, or JSON-shaped composite values).
///
/// `list_cfg.source` decides how each line is resolved to bytes:
/// `Inline` uses the line content directly, `File` opens the line as a
/// path and reads the file, `Auto` runs the runtime classifier.
/// `list_cfg.form` then decides how the resolved bytes are interpreted
/// (auto-classified, packet only, bytes hybrid, or bytes-only).
///
/// Inline input is one element per line, each exactly one value. A tuple
/// or record element may instead be given as delimited rows: TAB or comma,
/// decided once from the first row and never by which reading
/// typechecks. An error names the line, and the field where a cell is at
/// fault.
unsafe fn try_list_with_config(
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    list_cfg: &ListConfig,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    use crate::schema::SerialType;

    use crate::json_ffi::read_json_with_schema;

    struct LibcBuf(*mut u8);
    impl Drop for LibcBuf {
        fn drop(&mut self) {
            if !self.0.is_null() {
                unsafe { libc::free(self.0 as *mut c_void); }
            }
        }
    }
    let _data_guard = LibcBuf(data);

    clear_errmsg(errmsg);

    let rs = CSchema::to_rust(schema);
    if rs.serial_type != SerialType::Array {
        set_errmsg(
            errmsg,
            &MorlocError::Other(
                "form: list requires a list-typed wire schema".into(),
            ),
        );
        return ptr::null_mut();
    }
    if rs.parameters.is_empty() {
        set_errmsg(
            errmsg,
            &MorlocError::Other(
                "form: list: array schema is missing its element type".into(),
            ),
        );
        return ptr::null_mut();
    }
    let elem_serial = rs.parameters[0].serial_type;
    // Delimited rows are read only when each line is the value itself
    // (the inline source); a line that names a file or a value resolved
    // elsewhere is one element.
    let tabular_row_eligible =
        matches!(elem_serial, SerialType::Tuple | SerialType::Map);
    let rows_allowed =
        tabular_row_eligible && list_cfg.source == SourceAtom::Inline;

    let slice = if data.is_null() {
        &[][..]
    } else {
        std::slice::from_raw_parts(data, data_size)
    };
    let text: &str = match std::str::from_utf8(slice) {
        Ok(t) => t,
        Err(e) => {
            set_errmsg(
                errmsg,
                &MorlocError::Other(format!(
                    "form: list: input is not valid UTF-8 ({})",
                    e
                )),
            );
            return ptr::null_mut();
        }
    };

    // A line at a symbol position is its symbols (CLI-22), never a path.
    let symbols = morloc_manifest::cli_value::symbol_alphabet(&rs.parameters[0]);
    let text = match text.strip_prefix('\u{feff}') {
        Some(rest) if !symbols.is_some_and(|a| a.alphabet_has(0xef)) => rest,
        _ => text,
    };
    if symbols.is_some() && list_cfg.source != SourceAtom::Inline {
        set_errmsg(errmsg, &MorlocError::Other("form: list: a line of symbols is read only inline".into()));
        return ptr::null_mut();
    }
    let keep_cr = symbols.is_some_and(|a| a.alphabet_has(b'\r'));

    // Split on '\n'. Tolerate trailing '\r' on each line, unless it is a
    // symbol, and drop a single trailing empty line (the common case of a
    // file ending with '\n'). Blank lines mid-file are preserved.
    let mut split_lines: Vec<&str> = text.split('\n').collect();
    if split_lines.last().map(|s| s.is_empty()).unwrap_or(false) {
        split_lines.pop();
    }
    let lines: Vec<&str> = split_lines
        .iter()
        .map(|s| if keep_cr { s } else { s.strip_suffix('\r').unwrap_or(s) })
        .collect();

    if !list_cfg.checks.is_empty() {
        for (line_no, line) in lines.iter().enumerate() {
            for check in &list_cfg.checks {
                if let Err(e) = apply_list_check(line, check) {
                    set_errmsg(
                        errmsg,
                        &MorlocError::Other(format!(
                            "form: list: element {}: {}",
                            line_no + 1,
                            e
                        )),
                    );
                    return ptr::null_mut();
                }
            }
        }
    }

    let parts: Vec<(usize, String)> = if list_cfg.source == SourceAtom::Inline {
        match inline_list_parts(&lines, text, &rs.parameters[0], rows_allowed) {
            Ok(p) => p,
            Err((line, e)) => {
                let first = lines.iter().position(|l| !l.trim().is_empty()).map(|i| i + 1);
                let e = if rows_allowed && first == Some(line) {
                    augment_with_header_hint(e, &lines, &rs.parameters[0])
                } else {
                    e
                };
                set_errmsg(errmsg, &e);
                return ptr::null_mut();
            }
        }
    } else {
        let elem_c_schema: *const CSchema = *(*schema).parameters;
        let mut p: Vec<(usize, String)> = Vec::with_capacity(lines.len());
        let mut elem_err: Option<MorlocError> = None;
        for (line_no, line) in lines.iter().enumerate() {
            let line_c = match std::ffi::CString::new(line.as_bytes()) {
                Ok(c) => c,
                Err(_) => {
                    elem_err = Some(MorlocError::Other(format!(
                        "form: list: element {}: argv contains a NUL byte",
                        line_no + 1
                    )));
                    break;
                }
            };
            let mut line_err: *mut c_char = ptr::null_mut();
            let voidstar = match list_cfg.form {
                ListElemForm::Auto => match list_cfg.source {
                    SourceAtom::File => parse_cli_data_argument_classified(
                        ptr::null_mut(),
                        Classified { kind: ArgSource::File, effective: line_c.as_ptr() },
                        elem_c_schema,
                        &mut line_err,
                    ),
                    SourceAtom::Auto => parse_cli_data_argument_singular(
                        ptr::null_mut(),
                        line_c.as_ptr() as *mut c_char,
                        elem_c_schema,
                        &mut line_err,
                    ),
                    SourceAtom::Inline => unreachable!(),
                },
                ListElemForm::Bytes | ListElemForm::BytesOnly | ListElemForm::Packet => {
                    let (buf, sz) = match read_path_into_libc(line_c.as_ptr()) {
                        Ok(pair) => pair,
                        Err(reason) => {
                            elem_err = Some(MorlocError::Other(format!(
                                "form: list: element {}: {}",
                                line_no + 1, reason
                            )));
                            drop(line_c);
                            break;
                        }
                    };
                    let voidstar_c = match list_cfg.form {
                        ListElemForm::Bytes =>
                            try_bytes_hybrid(buf, sz, elem_c_schema, &mut line_err),
                        ListElemForm::BytesOnly =>
                            try_bytes_only(buf, sz, elem_c_schema, &mut line_err),
                        ListElemForm::Packet =>
                            try_packet_strict(buf, sz, elem_c_schema, &mut line_err),
                        ListElemForm::Auto => unreachable!(),
                    };
                    voidstar_c as *mut u8
                }
            };
            drop(line_c);
            if voidstar.is_null() {
                let m = if line_err.is_null() {
                    "unknown error".to_string()
                } else {
                    let s = CStr::from_ptr(line_err).to_string_lossy().into_owned();
                    libc::free(line_err as *mut c_void);
                    s
                };
                elem_err = Some(match morloc_runtime_types::input_report::InputReport::decode(&m) {
                    Some(r) => MorlocError::Input(Box::new(r.within(&format!("line {} of the list", line_no + 1)))),
                    None => MorlocError::Other(format!("form: list: element {}: {}", line_no + 1, m)),
                });
                break;
            }
            match crate::json::voidstar_to_json_string(
                voidstar as crate::shm::AbsPtr,
                &rs.parameters[0],
            ) {
                Ok(js) => p.push((line_no + 1, js)),
                Err(e) => {
                    elem_err = Some(MorlocError::Other(format!(
                        "form: list: element {}: voidstar->json failed: {}",
                        line_no + 1,
                        e
                    )));
                    break;
                }
            }
        }
        if let Some(e) = elem_err {
            set_errmsg(errmsg, &e);
            return ptr::null_mut();
        }
        p
    };

    let joined: Vec<&str> = parts.iter().map(|(_, j)| j.as_str()).collect();
    let json_array = format!("[{}]", joined.join(","));

    let json_c = match std::ffi::CString::new(json_array) {
        Ok(c) => c,
        Err(_) => {
            set_errmsg(
                errmsg,
                &MorlocError::Other(
                    "form: list: built JSON contains an interior NUL byte".into(),
                ),
            );
            return ptr::null_mut();
        }
    };

    let mut err: *mut c_char = ptr::null_mut();
    let result = read_json_with_schema(
        ptr::null_mut(),
        json_c.as_ptr() as *mut c_char,
        schema,
        &mut err,
    );
    drop(json_c);
    if err.is_null() {
        return result as *mut c_void;
    }
    if list_cfg.source != SourceAtom::Inline {
        *errmsg = err;
        return ptr::null_mut();
    }
    // Name the first element the loader refuses.
    let whole = CStr::from_ptr(err).to_string_lossy().into_owned();
    libc::free(err as *mut c_void);
    let located = first_refused_element(&parts, *(*schema).parameters);
    let e = match located {
        Some((line, msg)) => {
            let e = MorlocError::Other(format!("form: list: line {}: {}", line, msg));
            let first = lines.iter().position(|l| !l.trim().is_empty()).map(|i| i + 1);
            if rows_allowed && first == Some(line) {
                augment_with_header_hint(e, &lines, &rs.parameters[0])
            } else {
                e
            }
        }
        None => MorlocError::Other(whole),
    };
    set_errmsg(errmsg, &e);
    ptr::null_mut()
}

/// The first element the loader refuses on its own, and its message.
unsafe fn first_refused_element(
    parts: &[(usize, String)],
    elem_c: *const CSchema,
) -> Option<(usize, String)> {
    use crate::json_ffi::read_json_with_schema;
    let mut found = None;
    for (line, json) in parts {
        let c = match std::ffi::CString::new(json.as_str()) {
            Ok(c) => c,
            Err(_) => continue,
        };
        let mut err: *mut c_char = ptr::null_mut();
        let v = read_json_with_schema(ptr::null_mut(), c.as_ptr() as *mut c_char, elem_c, &mut err);
        if err.is_null() {
            if !v.is_null() {
                let _ = crate::shm::shfree(v as crate::shm::AbsPtr);
            }
            continue;
        }
        let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
        libc::free(err as *mut c_void);
        found = Some((*line, msg));
        break;
    }
    found
}

/// If the first line's cells look like column names (non-numeric
/// text where the row schema expects a numeric type in that
/// position), return the original error with a header-row hint
/// appended. Otherwise return the error unchanged. The probe is
/// deliberately conservative: only fires when at least one cell is
/// clearly a name (letters, no digit prefix) opposite an expected
/// numeric slot, so a genuine text row is not mistaken for a header.
fn augment_with_header_hint(
    err: MorlocError,
    lines: &[&str],
    row_schema: &crate::schema::Schema,
) -> MorlocError {
    let first = match lines.iter().find(|l| !l.trim().is_empty()) {
        Some(l) => l.trim(),
        None => return err,
    };
    let arity = row_schema.parameters.len();
    if arity < 2 {
        return err;
    }
    // the cells the reader takes the first row to hold
    let owned: Vec<String> = match choose_row_delimiter(first, 1, row_schema) {
        Ok(d) => match crate::delimited::Tokenizer::new(first.as_bytes(), 0, 1, d).next_record() {
            Ok(Some(r)) => r.cells.iter().map(|c| String::from_utf8_lossy(&c.text).into_owned()).collect(),
            _ => return err,
        },
        Err(_) => return err,
    };
    if names_the_fields(&owned, row_schema) {
        return err;
    }
    let looks_like_header = owned
        .iter()
        .zip(row_schema.parameters.iter())
        .any(|(cell, col)| {
            let cell_trim = cell.trim();
            let is_name = !cell_trim.is_empty()
                && cell_trim.chars().next().map_or(false, |c| c.is_ascii_alphabetic())
                && cell_trim.chars().all(|c| !c.is_ascii_digit())
                && !(is_float_schema(col) && parse_nonfinite(cell_trim).is_some());
            is_numeric_serial(&col.serial_type) && is_name
        });
    if !looks_like_header {
        return err;
    }
    MorlocError::Other(format!(
        "{}\n  hint: the first row (`{}`) looks like a column-name \
         header. `@form list` is headerless -- remove the header row, \
         or read the file with `@form table`, which binds columns by name.",
        err, first,
    ))
}

/// True iff the serial type is a numeric scalar (signed / unsigned
/// integer, floating-point, or arbitrary-precision `Int`). Distinct
/// from 'is_fixed_width_scalar', which admits `Bool` and excludes
/// `Int`.
fn is_numeric_serial(t: &crate::schema::SerialType) -> bool {
    use crate::schema::SerialType::*;
    matches!(
        t,
        Sint8 | Sint16 | Sint32 | Sint64
        | Uint8 | Uint16 | Uint32 | Uint64
        | Float32 | Float64
        | Int
    )
}

/// True iff the element type is a fixed-width scalar (Bool or a sized
/// number) eligible for `@form bytes` / `@form bytes-only`.
fn is_fixed_width_scalar(elem: &crate::schema::SerialType) -> bool {
    use crate::schema::SerialType::*;
    match elem {
        Bool
        | Sint8 | Sint16 | Sint32 | Sint64
        | Uint8 | Uint16 | Uint32 | Uint64
        | Float32 | Float64
        | Alphabet => true,
        Nil | String | Array | Tuple | Map | Optional | Int | Table | Recur
        | IFile | OStream | IStream | Enum | Variant => false,
    }
}

fn fixed_width_scalar_name(elem: &crate::schema::SerialType) -> &'static str {
    use crate::schema::SerialType::*;
    match elem {
        Bool => "Bool",
        Sint8 => "I8",   Sint16 => "I16", Sint32 => "I32", Sint64 => "I64",
        Uint8 => "U8",  Uint16 => "U16",Uint32 => "U32",Uint64 => "U64",
        Float32 => "F32", Float64 => "F64",
        Alphabet => "alphabet symbol",
        _ => "non-scalar",
    }
}

/// Raw-bytes form (`@form bytes-only`): copy `data` into a freshly-
/// allocated array voidstar. The schema must be `a<scalar>` where
/// `<scalar>` is a fixed-width scalar (Bool, sized Int/UInt, sized
/// Float). The total byte count must be a multiple of the element
/// width. For `[Bool]`, every byte must be 0 or 1.
unsafe fn try_bytes_only(
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    use crate::schema::SerialType;
    use crate::shm::Array;
    clear_errmsg(errmsg);

    let rs = CSchema::to_rust(schema);
    let is_array_of_scalar = rs.serial_type == SerialType::Array
        && rs.parameters.len() == 1;
    if !is_array_of_scalar {
        set_errmsg(errmsg, &MorlocError::Other(
            "form: bytes requires the wire schema to be a<scalar>".into(),
        ));
        if !data.is_null() { libc::free(data as *mut c_void); }
        return ptr::null_mut();
    }
    let elem_type = rs.parameters[0].serial_type;
    if !is_fixed_width_scalar(&elem_type) {
        set_errmsg(errmsg, &MorlocError::Other(format!(
            "form: bytes requires a fixed-width scalar element; got `{}`",
            fixed_width_scalar_name(&elem_type),
        )));
        if !data.is_null() { libc::free(data as *mut c_void); }
        return ptr::null_mut();
    }
    let elem_width = rs.parameters[0].width;
    let mut data_size = data_size;

    if elem_type == SerialType::Alphabet {
        let e = &rs.parameters[0];
        if data_size > 0 && *data.add(data_size - 1) == b'\n' && !e.alphabet_has(b'\n') {
            data_size -= 1;
        }
        let set = e.alphabet_set();
        if let Some(i) = (0..data_size).find(|&i| !set.has(*data.add(i))) {
            set_errmsg(errmsg, &morloc_runtime_types::width::alphabet_symbol_error(*data.add(i)));
            libc::free(data as *mut c_void);
            return ptr::null_mut();
        }
    }

    if data_size % elem_width != 0 {
        set_errmsg(errmsg, &MorlocError::Other(format!(
            "form: bytes: input has {} bytes, expected a multiple of {} \
             (the element width for `[{}]`)",
            data_size, elem_width, fixed_width_scalar_name(&elem_type),
        )));
        if !data.is_null() { libc::free(data as *mut c_void); }
        return ptr::null_mut();
    }

    if elem_type == SerialType::Bool {
        for i in 0..data_size {
            let b = *data.add(i);
            if b > 1 {
                set_errmsg(errmsg, &MorlocError::Other(format!(
                    "form: bytes: byte at offset {} is 0x{:02x}; [Bool] requires 0 or 1",
                    i, b,
                )));
                libc::free(data as *mut c_void);
                return ptr::null_mut();
            }
        }
    }

    let elem_count = data_size / elem_width;
    if let Err(e) = rs.check_len(elem_count) {
        set_errmsg(errmsg, &e);
        if !data.is_null() { libc::free(data as *mut c_void); }
        return ptr::null_mut();
    }
    let header_size = std::mem::size_of::<Array>();
    let total = header_size.saturating_add(data_size);
    let base = match shm::shmalloc(total) {
        Ok(p) => p,
        Err(e) => {
            set_errmsg(errmsg, &e);
            if !data.is_null() { libc::free(data as *mut c_void); }
            return ptr::null_mut();
        }
    };
    let payload_ptr = base.add(header_size);
    let payload_rel = match shm::abs2rel(payload_ptr) {
        Ok(r) => r,
        Err(e) => {
            let _ = shm::shfree(base);
            set_errmsg(errmsg, &e);
            if !data.is_null() { libc::free(data as *mut c_void); }
            return ptr::null_mut();
        }
    };
    let arr = base as *mut Array;
    (*arr).size = elem_count;
    (*arr).data = payload_rel;
    if data_size > 0 && !data.is_null() {
        std::ptr::copy_nonoverlapping(data, payload_ptr, data_size);
    }
    if !data.is_null() { libc::free(data as *mut c_void); }
    base as *mut c_void
}

/// The value a file of raw symbols stands for at a symbol position
/// (CLI-22): a sequence is its bytes, with one trailing newline dropped
/// unless a newline is a symbol; a single symbol is one byte; at an
/// optional, `null` is null unless every one of `n`, `u` and `l` is a
/// symbol. Takes ownership of `data`.
unsafe fn load_symbol_file(
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    use crate::schema::SerialType;
    let rs = CSchema::tree(schema);
    if rs.serial_type == SerialType::Array {
        return try_bytes_only(data, data_size, schema, errmsg);
    }
    let bytes: &[u8] = if data_size == 0 { &[] } else { std::slice::from_raw_parts(data, data_size) };
    let alphabet = morloc_manifest::cli_value::symbol_alphabet(rs).expect("a symbol position");
    let body = match bytes.split_last() {
        Some((b'\n', rest)) if !alphabet.alphabet_has(b'\n') => rest,
        _ => bytes,
    };
    let text: String = body.iter().map(|&b| char::from(b)).collect();
    let json = morloc_manifest::cli_value::symbol_token_json(&text, rs).expect("a symbol position");
    if !data.is_null() {
        libc::free(data as *mut c_void);
    }
    let json_c = match std::ffi::CString::new(json) {
        Ok(c) => c,
        Err(_) => {
            set_errmsg(errmsg, &MorlocError::Other("a symbol file holds a NUL that its JSON cannot escape".into()));
            return ptr::null_mut();
        }
    };
    crate::json_ffi::read_json_with_schema(ptr::null_mut(), json_c.as_ptr() as *mut c_char, schema, errmsg) as *mut c_void
}

/// The value a text file stands for at `Str` or `?Str` (CLI-1): its text,
/// less one trailing newline. Takes ownership of `data`.
unsafe fn load_text_file(
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    let bytes: &[u8] = if data_size == 0 { &[] } else { std::slice::from_raw_parts(data, data_size) };
    let json = std::str::from_utf8(bytes)
        .map_err(|e| MorlocError::Other(format!("the file is not text: it is not valid UTF-8 ({e})")))
        .map(|s| {
            let s = s.strip_suffix("\r\n").or_else(|| s.strip_suffix('\n')).unwrap_or(s);
            morloc_manifest::cli_value::text_token_json(s, CSchema::tree(schema)).expect("a text position")
        });
    if !data.is_null() {
        libc::free(data as *mut c_void);
    }
    let json_c = match json.map(std::ffi::CString::new) {
        Ok(Ok(c)) => c,
        Ok(Err(_)) => unreachable!("a JSON string escapes NUL"),
        Err(e) => {
            set_errmsg(errmsg, &e);
            return ptr::null_mut();
        }
    };
    crate::json_ffi::read_json_with_schema(ptr::null_mut(), json_c.as_ptr() as *mut c_char, schema, errmsg) as *mut c_void
}

/// Load a stream packet given as a list argument, taking `data`, its bytes,
/// which came from `path`. The stream must have ended with a final footer
/// (SLOT-29).
unsafe fn load_stream_argument(
    path: &str,
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
) -> Result<*mut c_void, MorlocError> {
    let piped = path == "-"
        || crate::stream::is_stdin_device(path)
        || !std::fs::metadata(path).is_ok_and(|m| m.is_file());
    let bytes = std::slice::from_raw_parts(data, data_size);
    let source = (|| {
        let parsed = crate::stream_format::parse_stream_file(path, data, data_size as u64)?;
        let requested = CSchema::converted(schema);
        morloc_runtime_types::schema::reads_as(parsed.root.tree(), requested.schema()).map_err(|m| MorlocError::Other(format!(
            "the stream has schema `{}`, requested {}: {m}", parsed.root.text(), requested.name(),
        )))?;
        if !piped {
            return Ok(path.to_string());
        }
        parsed.refuse_failed(path)?;
        if !parsed.final_footer {
            return Err(MorlocError::Other(
                "the stream ended without a final footer, so its writer did not finish it".into(),
            ));
        }
        spool_to_temp(&mut &bytes[..], "stdin")
    })();
    libc::free(data as *mut c_void);
    let requested = CSchema::converted(schema);
    let named = || Ok(requested.name());
    crate::stream::shared_load_stream_file_as(&source?, Some((requested.schema(), &named))).map(|p| p as *mut c_void)
}

/// Hybrid bytes form (`@form bytes`): sniff packet magic; if present,
/// decode as a packet. Otherwise fall back to `try_bytes_only`. This is
/// the friendly default for binary file input; the user's
/// `bytes-only` opts out of the sniff.
unsafe fn try_bytes_hybrid(
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    clear_errmsg(errmsg);
    if data_size >= 4 {
        let magic = *(data as *const u32);
        if magic == packet::PACKET_MAGIC {
            return load_morloc_data_file(ptr::null(), data, data_size, schema, errmsg);
        }
    }
    try_bytes_only(data, data_size, schema, errmsg)
}

/// The packet's stored schema, checked against the one it is read as. A
/// packet with no stored schema is refused. `Some` is the landing schema to
/// decode under when a stored leaf widens.
unsafe fn check_packet_schema_matches(
    meta_bytes: &[u8],
    requested_schema: *const CSchema,
    path_hint: &str,
) -> Result<Option<crate::schema::Schema>, MorlocError> {
    use morloc_runtime_types::packet::{
        decode_schema_entry, iter_metadata, METADATA_TYPE_SCHEMA_STRING,
    };
    use morloc_runtime_types::schema::{reads_as, SchemaRoot};

    let stored = iter_metadata(meta_bytes)
        .find_map(|(kind, data)| {
            if kind == METADATA_TYPE_SCHEMA_STRING {
                Some(decode_schema_entry(data))
            } else {
                None
            }
        });

    if requested_schema.is_null() {
        return Ok(None);
    }
    let Some(stored) = stored else {
        return Err(MorlocError::Packet(format!(
            "the packet{} carries no schema, so it cannot be checked against the type it is read as",
            if path_hint.is_empty() { String::new() } else { format!(" in '{}'", path_hint) },
        )));
    };

    let requested = CSchema::converted(requested_schema);
    let stored_root = SchemaRoot::read_header(&stored, &if path_hint.is_empty() { "the packet".to_string() } else { format!("file '{path_hint}'") })?;

    // FMT-12, NOM-7, WIRE-16
    reads_as(stored_root.tree(), requested.schema()).map_err(|m| {
        let path_prefix = if path_hint.is_empty() {
            String::new()
        } else {
            format!(" reading '{}'", path_hint)
        };
        MorlocError::UserThrow(format!(
            "@load: schema mismatch{}: file has schema `{}`, requested {}: {m}",
            path_prefix, stored, requested.name(),
        ))
    })
}

/// Resolve the (already SHM-allocated) Arrow JSON read into a raw abs pointer
/// usable as the result of `load_morloc_data_file`. On error returns null and
/// sets `errmsg`. The caller is responsible for `data` (and frees on error).
unsafe fn arrow_load_json(
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    let buf = libc::realloc(data as *mut c_void, data_size + 1) as *mut u8;
    if buf.is_null() {
        libc::free(data as *mut c_void);
        set_errmsg(errmsg, &MorlocError::Other("realloc failed".into()));
        return ptr::null_mut();
    }
    *buf.add(data_size) = 0;
    let mut err: *mut c_char = ptr::null_mut();
    let relptr = crate::arrow_ffi::read_json_to_arrow_shm(buf as *const c_char, schema, &mut err);
    libc::free(buf as *mut c_void);
    if !err.is_null() {
        *errmsg = err;
        return ptr::null_mut();
    }
    match shm::rel2abs(relptr) {
        Ok(p) => p as *mut c_void,
        Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
    }
}

/// Load a data packet file as a value of `schema`, choosing the path by the
/// file's shape: a stream file is gathered into a list, a large voidstar
/// packet is landed in shared memory directly, anything else is read whole.
/// Every path compares the file's stored schema with `schema`.
pub(crate) unsafe fn load_packet_file(
    path: *const c_char,
    schema: *const CSchema,
) -> Result<*mut c_void, MorlocError> {
    if let Some(h) = peek_packet_header_via_pread(path) {
        if h.is_stream() {
            let path_str = CStr::from_ptr(path).to_string_lossy().into_owned();
            if schema.is_null() {
                return crate::stream::shared_load_stream_file_as(&path_str, None).map(|p| p as *mut c_void);
            }
            let requested = CSchema::converted(schema);
            let named = || Ok(requested.name());
            return crate::stream::shared_load_stream_file_as(&path_str, Some((requested.schema(), &named)))
                .map(|p| p as *mut c_void);
        }
    }
    if let Some(p) = try_load_voidstar_packet_via_mmap(path, schema)? {
        return Ok(p as *mut c_void);
    }
    if let Some(p) = try_load_compressed_voidstar_via_shm(path, schema)? {
        return Ok(p as *mut c_void);
    }
    let mut err: *mut c_char = ptr::null_mut();
    let mut file_size: usize = 0;
    let data = crate::utility::read_binary_file(path, &mut file_size, &mut err);
    if data.is_null() {
        return Err(reason_or_unreadable(err, path));
    }
    let result = load_morloc_data_file(path, data, file_size, schema, &mut err);
    if result.is_null() {
        return Err(reason_or_unreadable(err, path));
    }
    Ok(result)
}

unsafe fn reason_or_unreadable(err: *mut c_char, path: *const c_char) -> MorlocError {
    if err.is_null() {
        MorlocError::Other(format!("cannot load '{}'", CStr::from_ptr(path).to_string_lossy()))
    } else {
        take_reason(err)
    }
}

/// Load a morloc data file's bytes as a value of `schema`: a compressed
/// packet is decompressed, then the format is chosen by extension or
/// content magic. The bytes are data from outside.
pub(crate) unsafe fn load_morloc_data_file(
    path: *const c_char,
    data: *mut u8,
    data_size: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    load_morloc_data_file_from(path, data, data_size, schema, crate::origin::Origin::Outside, false, errmsg)
}

/// [`load_morloc_data_file`] for bytes of `origin`, which the caller knows
/// from the descriptor it read them from (FMT-10); `path` only names them.
/// `argument` says the bytes are a command-line argument's file, which at a
/// symbol position holds the symbols themselves (CLI-22).
unsafe fn load_morloc_data_file_from(
    path: *const c_char,
    mut data: *mut u8,
    mut data_size: usize,
    schema: *const CSchema,
    origin: crate::origin::Origin,
    argument: bool,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    clear_errmsg(errmsg);

    use crate::json_ffi::read_json_with_schema;

    let symbols = argument
        && !schema.is_null()
        && morloc_manifest::cli_value::symbol_alphabet(CSchema::tree(schema)).is_some();

    let text = argument
        && !schema.is_null()
        && morloc_manifest::cli_value::text_token_json("", CSchema::tree(schema)).is_some();

    if data_size == 0 && !symbols && !text {
        set_errmsg(errmsg, &MorlocError::Other("Cannot parse 0-length data".into()));
        return ptr::null_mut();
    }

    // A compressed MESG+VOIDSTAR packet decompresses straight into shared
    // memory; other compressed formats go through the general
    // decompression below.
    // Callers that resolved bytes without a path (e.g. `try_packet_strict`
    // on a per-line list element) pass a null `path` pointer; they get no
    // extension-based dispatch below.
    let path_str: std::borrow::Cow<str> = if path.is_null() {
        std::borrow::Cow::Borrowed("")
    } else {
        CStr::from_ptr(path).to_string_lossy()
    };

    if !data.is_null() && data_size >= packet::PKT_HEADER_SIZE {
        match try_decompress_voidstar_bytes_to_shm(data, data_size, schema, &path_str, origin) {
            Ok(Some(voidstar)) => {
                libc::free(data as *mut c_void);
                return voidstar;
            }
            Ok(None) => { /* fall through to generic decompression */ }
            Err(e) => {
                libc::free(data as *mut c_void);
                set_errmsg(errmsg, &e);
                return ptr::null_mut();
            }
        }
    }

    if !data.is_null() && data_size > 0 {
        let raw_slice = std::slice::from_raw_parts(data, data_size);
        match crate::compression::decompress_packet_if_needed(raw_slice) {
            Ok(std::borrow::Cow::Borrowed(_)) => { /* no-op */ }
            Ok(std::borrow::Cow::Owned(bytes)) => {
                let new_size = bytes.len();
                let new_buf = libc::malloc(new_size) as *mut u8;
                if new_buf.is_null() {
                    libc::free(data as *mut c_void);
                    set_errmsg(errmsg, &MorlocError::Other(
                        "malloc failed during packet decompression".into()));
                    return ptr::null_mut();
                }
                ptr::copy_nonoverlapping(bytes.as_ptr(), new_buf, new_size);
                libc::free(data as *mut c_void);
                data = new_buf;
                data_size = new_size;
            }
            Err(e) => {
                libc::free(data as *mut c_void);
                set_errmsg(errmsg, &e);
                return ptr::null_mut();
            }
        }
    }

    let packet_bytes = data_size >= 32 && *(data as *const u32) == packet::PACKET_MAGIC;
    if symbols && !packet_bytes {
        return load_symbol_file(data, data_size, schema, errmsg);
    }
    if text && !packet_bytes {
        return load_text_file(data, data_size, schema, errmsg);
    }

    // Primitive parsing rule for `Str` (and `?Str`). When the schema
    // reduces to the bare string primitive and the bytes don't start
    // with a JSON-string opening quote, treat the bytes as the literal
    // Str value. Without this, `@source file` on a Str arg would fail
    // because file contents like `hello world` aren't JSON-shaped.
    if !schema.is_null() && data_size > 0 {
        use crate::schema::SerialType;
        let rs = CSchema::to_rust(schema);
        // An enum joins this rule for the same reason Str is here: its
        // CLI surface is a bare identifier, so `cmd G` must mean the
        // constructor G rather than fail as malformed JSON. The name is
        // still validated against the constructor list downstream, so
        // quoting here widens what parses, not what is accepted.
        let bare_str = match rs.serial_type {
            SerialType::String | SerialType::IFile
        | SerialType::OStream | SerialType::IStream | SerialType::Enum => true,
            SerialType::Optional => rs
                .parameters
                .first()
                .map(|p| matches!(p.serial_type, SerialType::String | SerialType::IFile
                    | SerialType::OStream | SerialType::IStream | SerialType::Enum))
                .unwrap_or(false),
            SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::Variant | SerialType::Alphabet => false,
        };
        if bare_str {
            let bytes = std::slice::from_raw_parts(data, data_size);
            let first_non_ws = bytes
                .iter()
                .find(|b| !b.is_ascii_whitespace())
                .copied();
            let looks_json_string = first_non_ws == Some(b'"');
            let null_token = rs.serial_type == SerialType::Optional
                && std::str::from_utf8(bytes).map_or(false, |s| s.trim() == "null");
            if !looks_json_string && !null_token {
                match std::str::from_utf8(bytes) {
                    Ok(s) => {
                        // Strip a single trailing newline (the common
                        // case of a text file ending with `\n`).
                        let s = s.strip_suffix('\n').unwrap_or(s);
                        let s = s.strip_suffix('\r').unwrap_or(s);
                        let json_quoted = serde_json::to_string(s).unwrap_or_default();
                        let json_c = match std::ffi::CString::new(json_quoted) {
                            Ok(c) => c,
                            Err(_) => {
                                libc::free(data as *mut c_void);
                                set_errmsg(
                                    errmsg,
                                    &MorlocError::Other(
                                        "Str contents contain an interior NUL byte"
                                            .into(),
                                    ),
                                );
                                return ptr::null_mut();
                            }
                        };
                        let mut err: *mut c_char = ptr::null_mut();
                        let result = read_json_with_schema(
                            ptr::null_mut(),
                            json_c.as_ptr() as *mut c_char,
                            schema,
                            &mut err,
                        );
                        drop(json_c);
                        libc::free(data as *mut c_void);
                        if !err.is_null() {
                            *errmsg = err;
                            return ptr::null_mut();
                        }
                        return result as *mut c_void;
                    }
                    Err(_) => {
                        // Not valid UTF-8: fall through to the existing
                        // handlers, which will surface the format error.
                    }
                }
            }
        }
    }

    // Primitive parsing rule for `Real` / `Float32` (and their optional
    // forms). The JSON wire layer encodes IEEE 754 specials as
    // lowercase quoted strings (`"inf"` / `"-inf"` / `"nan"`); this
    // hook recognizes the bare literals at the file / stdin boundary
    // and produces the JSON-string form before handing off to the
    // standard parser. The `\-inf` form is also accepted -- the leading
    // backslash is the shell-safe escape for the `-i`/`-n`/`-f` flag
    // cluster.
    if !schema.is_null() && data_size > 0 {
        let rs = CSchema::to_rust(schema);
        if morloc_manifest::cli_value::is_float_scalar(&rs) {
            let bytes = std::slice::from_raw_parts(data, data_size);
            if let Ok(s) = std::str::from_utf8(bytes) {
                let json = morloc_manifest::cli_value::maybe_float_special_to_json(s);
                if let Some(json_quoted) = json {
                    let json_c = match std::ffi::CString::new(json_quoted) {
                        Ok(c) => c,
                        Err(_) => {
                            libc::free(data as *mut c_void);
                            set_errmsg(
                                errmsg,
                                &MorlocError::Other(
                                    "float-special JSON contains an interior NUL byte"
                                        .into(),
                                ),
                            );
                            return ptr::null_mut();
                        }
                    };
                    let mut err: *mut c_char = ptr::null_mut();
                    let result = read_json_with_schema(
                        ptr::null_mut(),
                        json_c.as_ptr() as *mut c_char,
                        schema,
                        &mut err,
                    );
                    drop(json_c);
                    libc::free(data as *mut c_void);
                    if !err.is_null() {
                        *errmsg = err;
                        return ptr::null_mut();
                    }
                    return result as *mut c_void;
                }
            }
        }
    }

    let arrow_target = !schema.is_null() && {
        let rs = CSchema::to_rust(schema);
        crate::arrow_ffi::is_arrow_table_schema(&rs)
    };

    // Arrow IPC files are detected by magic bytes, not extension.
    if arrow_target && data_size >= 8 {
        let head = std::slice::from_raw_parts(data, 8);
        let full = std::slice::from_raw_parts(data, data_size);
        if crate::arrow_ipc_reader::is_arrow_file_magic(head) {
            let mut err: *mut c_char = ptr::null_mut();
            let relptr = crate::arrow_ipc_reader::read_arrow_ipc_to_shm(
                data, data_size, schema, &mut err,
            );
            libc::free(data as *mut c_void);
            if !err.is_null() { *errmsg = err; return ptr::null_mut(); }
            return match shm::rel2abs(relptr) {
                Ok(p) => p as *mut c_void,
                Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
            };
        }
        if crate::arrow_ipc_reader::is_parquet_magic(full) {
            let mut err: *mut c_char = ptr::null_mut();
            let relptr = crate::arrow_ipc_reader::read_parquet_to_shm(
                data, data_size, schema, &mut err,
            );
            libc::free(data as *mut c_void);
            if !err.is_null() { *errmsg = err; return ptr::null_mut(); }
            return match shm::rel2abs(relptr) {
                Ok(p) => p as *mut c_void,
                Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
            };
        }
    }

    let mut err: *mut c_char = ptr::null_mut();

    // 1. Extension-based dispatch, for a file that is not a packet: a
    // packet is recognized by its bytes whatever its name.
    let is_packet = data_size >= 32 && *(data as *const u32) == packet::PACKET_MAGIC;
    if !is_packet && path_str.ends_with(".json") {
        if arrow_target {
            return arrow_load_json(data, data_size, schema, errmsg);
        }
        let json_buf = libc::realloc(data as *mut c_void, data_size + 1) as *mut u8;
        if json_buf.is_null() {
            libc::free(data as *mut c_void);
            set_errmsg(errmsg, &MorlocError::Other("realloc failed".into()));
            return ptr::null_mut();
        }
        *json_buf.add(data_size) = 0;
        let result = crate::json_ffi::read_json_user_text(ptr::null_mut(), json_buf as *mut c_char, schema, &mut err);
        if !err.is_null() {
            libc::free(json_buf as *mut c_void);
            *errmsg = err;
            return ptr::null_mut();
        }
        libc::free(json_buf as *mut c_void);
        return result as *mut c_void;
    }

    // 2. Check for morloc packet header
    if data_size >= packet::PKT_HEADER_SIZE {
        let magic = *(data as *const u32);
        if magic == packet::PACKET_MAGIC {
            let header_bytes: &[u8; packet::PKT_HEADER_SIZE] = &*(data as *const [u8; packet::PKT_HEADER_SIZE]);
            let header = packet::PacketHeader::from_bytes(header_bytes);
            if let Err(e) = &header {
                libc::free(data as *mut c_void);
                set_errmsg(errmsg, &MorlocError::Other(format!("'{}': {}", path_str, e)));
                return ptr::null_mut();
            }
            if let Ok(header) = header {
                if argument
                    && header.is_stream()
                    && !schema.is_null()
                    && CSchema::tree(schema).serial_type == crate::schema::SerialType::Array
                {
                    return load_stream_argument(&path_str, data, data_size, schema).unwrap_or_else(|e| {
                        set_errmsg(errmsg, &e);
                        ptr::null_mut()
                    });
                }
                if !header.is_data() {
                    libc::free(data as *mut c_void);
                    set_errmsg(errmsg, &MorlocError::Other(format!("Expected data packet in '{}'", path_str)));
                    return ptr::null_mut();
                }
                // Only a self-contained payload can come from a file. A
                // shared-memory reference (RPTR) or a file reference names
                // memory of the process that wrote the packet.
                let source = { header.command.data.source };
                if source != packet::PACKET_SOURCE_MESG {
                    libc::free(data as *mut c_void);
                    set_errmsg(errmsg, &MorlocError::Other(format!(
                        "Packet in '{}' carries a shared-memory reference (source 0x{:02x}) \
                         instead of its data; only self-contained packets can be loaded from a file",
                        path_str, source
                    )));
                    return ptr::null_mut();
                }
                let offset = { header.offset } as usize;
                let length = { header.length };
                let end = usize::try_from(length).ok().and_then(|n| n.checked_add(packet::PKT_HEADER_SIZE + offset));
                if end.map_or(true, |end| end > data_size) {
                    libc::free(data as *mut c_void);
                    set_errmsg(errmsg, &MorlocError::Packet(format!(
                        "the packet in '{}' claims {} bytes of metadata and {} of payload, but the file holds {}",
                        path_str, offset, length, data_size
                    )));
                    return ptr::null_mut();
                }
                let length = length as usize;
                let meta_slice = std::slice::from_raw_parts(data.add(packet::PKT_HEADER_SIZE), offset);
                let decode = match check_packet_schema_matches(meta_slice, schema, &path_str) {
                    Ok(widened) => widened.unwrap_or_else(|| CSchema::to_rust(schema)),
                    Err(e) => {
                        libc::free(data as *mut c_void);
                        set_errmsg(errmsg, &e);
                        return ptr::null_mut();
                    }
                };
                let payload = data.add(packet::PKT_HEADER_SIZE + offset);
                let format = { header.command.data.format };

                if format == packet::PACKET_FORMAT_VOIDSTAR {
                    let packet_slice = std::slice::from_raw_parts(data, data_size);
                    let hint = packet::read_vol_index_from_meta(packet_slice)
                        .ok().flatten().unwrap_or(0);
                    let result = read_voidstar_binary_under(
                        payload, length, &decode, hint, origin, &mut err,
                    );
                    libc::free(data as *mut c_void);
                    if !err.is_null() { *errmsg = err; return ptr::null_mut(); }
                    return result;
                } else if format == packet::PACKET_FORMAT_ARROW && arrow_target {
                    // A table written out as a self-contained packet
                    // carries Arrow IPC bytes.
                    let block = crate::arrow_ipc_reader::ipc_payload_to_block(payload, length, schema, errmsg);
                    libc::free(data as *mut c_void);
                    return block;
                } else {
                    libc::free(data as *mut c_void);
                    set_errmsg(errmsg, &MorlocError::Other(format!("Unsupported format 0x{:02x} in '{}'", format, path_str)));
                    return ptr::null_mut();
                }
            }
        }
    }

    // A table that is not a packet is told apart by its bytes, as the pool
    // tells it (`sniff_table_format`, CLI-15).
    if arrow_target {
        use crate::arrow_ipc_reader::TableFormat;
        let full = std::slice::from_raw_parts(data, data_size);
        let tail4 = if data_size >= 4 { &full[data_size - 4..] } else { &[][..] };
        let format = crate::arrow_ipc_reader::sniff_table_format(&full[..data_size.min(1024)], tail4);
        if !matches!(format, TableFormat::Json) {
            let mut err: *mut c_char = ptr::null_mut();
            let relptr = match format {
                TableFormat::ArrowIpc => crate::arrow_ipc_reader::read_arrow_ipc_to_shm(data, data_size, schema, &mut err),
                TableFormat::Parquet => crate::arrow_ipc_reader::read_parquet_to_shm(data, data_size, schema, &mut err),
                TableFormat::Delimited | TableFormat::Json => {
                    crate::arrow_ipc_reader::read_csv_to_shm(data, data_size, schema, &mut err)
                }
            };
            libc::free(data as *mut c_void);
            if !err.is_null() { *errmsg = err; return ptr::null_mut(); }
            return match shm::rel2abs(relptr) {
                Ok(p) => p as *mut c_void,
                Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
            };
        }
    }

    // 3. Try JSON
    let named = if path_str.is_empty() { "the data".to_string() } else { format!("'{}'", path_str) };
    let first_byte = *data;
    let may_be_json = matches!(first_byte,
        b'\'' | b'"' | b'[' | b'{' | b't' | b'f' | b'n' |
        b'\t' | b'\n' | b'\r' | b' ' |
        b'0'..=b'9' | b'-'
    );

    if (data_size > 1 && may_be_json) || (data_size == 1 && first_byte >= b'0' && first_byte <= b'9') {
        if arrow_target {
            return arrow_load_json(data, data_size, schema, errmsg);
        }
        let json_buf = libc::realloc(data as *mut c_void, data_size + 1) as *mut u8;
        if json_buf.is_null() {
            libc::free(data as *mut c_void);
            set_errmsg(errmsg, &MorlocError::Other("realloc failed".into()));
            return ptr::null_mut();
        }
        *json_buf.add(data_size) = 0;
        let result = crate::json_ffi::read_json_user_text(ptr::null_mut(), json_buf as *mut c_char, schema, &mut err);
        libc::free(json_buf as *mut c_void);
        if err.is_null() && !result.is_null() {
            return result as *mut c_void;
        }
        let json_reason = if err.is_null() {
            "not a value of the requested type".to_string()
        } else {
            match take_reason(err) {
                // Text that reads as JSON up to a located fault is JSON
                // with a mistake, not some other format.
                r @ MorlocError::Input(_) => {
                    set_errmsg(errmsg, &r);
                    return ptr::null_mut();
                }
                r => r.to_string(),
            }
        };
        set_errmsg(errmsg, &MorlocError::Other(format!(
            "{named} is neither a morloc packet nor JSON ({json_reason})"
        )));
        return ptr::null_mut();
    }

    libc::free(data as *mut c_void);
    set_errmsg(errmsg, &MorlocError::Other(format!("{named} is neither a morloc packet nor JSON")));
    ptr::null_mut()
}

unsafe fn parse_cli_data_argument_singular(
    dest: *mut u8,
    arg: *mut c_char,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);
    // A bare word that names a constructor of the argument's type is the
    // value itself; the classifier would otherwise read it as a file that
    // does not exist.
    let token = CStr::from_ptr(arg).to_string_lossy();
    let rs = CSchema::tree(schema);
    let classified = if crate::json::is_bare_ctor_token(rs, &token) {
        Classified { kind: ArgSource::Inline, effective: arg }
    } else {
        match classify_for(arg, rs) {
            Ok(c) => c,
            Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
        }
    };
    parse_cli_data_argument_classified(dest, classified, schema, errmsg)
}

/// A stream over this process's stdin that may be closed when done: it reads
/// a duplicate of fd 0, so closing it leaves fd 0 open. Null on failure.
unsafe fn open_stdin_stream() -> *mut libc::FILE {
    let fd = morloc_runtime_types::fd::dup(libc::STDIN_FILENO);
    if fd < 0 {
        return ptr::null_mut();
    }
    let stream = libc::fdopen(fd, b"rb\0".as_ptr() as *const c_char);
    if stream.is_null() {
        libc::close(fd);
    }
    stream
}

/// The argument an `IStream` token stands for: the path of a stream or
/// packet file, or of stdin, which the pool opens. Any other argument is
/// `classified` unchanged.
unsafe fn istream_source(classified: Classified, rs: &crate::schema::Schema) -> Result<Classified, MorlocError> {
    use crate::schema::SerialType;
    let s = if rs.serial_type == SerialType::Optional { rs.parameters.first().unwrap_or(rs) } else { rs };
    if s.serial_type != SerialType::IStream || classified.kind == ArgSource::Inline {
        return Ok(classified);
    }
    let path = if classified.kind == ArgSource::Stdin {
        claim_stdin()?;
        std::borrow::Cow::Borrowed("/dev/stdin")
    } else {
        let path = CStr::from_ptr(classified.effective).to_string_lossy();
        if peek_packet_header_via_pread(classified.effective).is_none() {
            return Err(MorlocError::Other(format!(
                "'{path}' is not a morloc stream or packet file, which is all an IStream reads"
            )));
        }
        path
    };
    let json = std::ffi::CString::new(morloc_runtime_types::json_text::json_string(&path))
        .expect("a JSON string escapes NUL");
    Ok(Classified { kind: ArgSource::Inline, effective: Box::leak(json.into_boxed_c_str()).as_ptr() })
}

/// Body of [`parse_cli_data_argument_singular`] for callers that already
/// know the source classification (e.g. the `@form list` per-line
/// dispatcher, which forces `File` mode without going through the auto
/// classifier).
unsafe fn parse_cli_data_argument_classified(
    mut dest: *mut u8,
    classified: Classified,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);

    use crate::utility::read_binary_fd;

    let rs = CSchema::to_rust(schema);
    let classified = match istream_source(classified, &rs) {
        Ok(c) => c,
        Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
    };
    let mut err: *mut c_char = ptr::null_mut();
    let mut fd: *mut libc::FILE = ptr::null_mut();

    let effective = classified.effective;
    match classified.kind {
        ArgSource::Stdin => {
            if let Err(e) = claim_stdin() {
                set_errmsg(errmsg, &e);
                return ptr::null_mut();
            }
            fd = open_stdin_stream();
            if fd.is_null() {
                set_errmsg(errmsg, &MorlocError::Io(std::io::Error::last_os_error()));
                return ptr::null_mut();
            }
        }
        ArgSource::File => {
            match try_load_voidstar_packet_via_mmap(effective, schema) {
                Ok(Some(payload_ptr)) => return payload_ptr,
                Ok(None) => { /* fall through */ }
                Err(e) => {
                    set_errmsg(errmsg, &e);
                    return ptr::null_mut();
                }
            }
            match try_load_compressed_voidstar_via_shm(effective, schema) {
                Ok(Some(payload_ptr)) => return payload_ptr,
                Ok(None) => { /* fall through to read path */ }
                Err(e) => {
                    set_errmsg(errmsg, &e);
                    return ptr::null_mut();
                }
            }
            fd = morloc_runtime_types::fd::fopen(effective, b"rb\0".as_ptr() as *const c_char);
            if fd.is_null() {
                set_errmsg(errmsg, &MorlocError::Other(
                    format!("The argument '{}' is a filename, but it can't be read",
                        CStr::from_ptr(effective).to_string_lossy())
                ));
                return ptr::null_mut();
            }
        }
        ArgSource::Inline => {}
    }

    if fd.is_null() {
        // Literal JSON data
        if crate::arrow_ffi::is_arrow_table_schema(&rs) {
            let relptr = crate::arrow_ffi::read_json_to_arrow_shm(effective as *const c_char, schema, &mut err);
            if !err.is_null() {
                *errmsg = err;
                return ptr::null_mut();
            }
            return match shm::rel2abs(relptr) {
                Ok(p) => p,
                Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
            };
        }
        dest = crate::json_ffi::read_json_user_text(dest, effective as *mut c_char, schema, &mut err);
        if !err.is_null() {
            *errmsg = err;
            return ptr::null_mut();
        }
        return dest;
    }

    // File or stdin
    let source_label: String = match classified.kind {
        ArgSource::Stdin => "stdin".to_string(),
        ArgSource::File => format!("file '{}'", CStr::from_ptr(effective).to_string_lossy()),
        ArgSource::Inline => unreachable!("fd is non-null"),
    };
    let origin = match classified.kind {
        ArgSource::File => crate::origin::of_descriptor(libc::fileno(fd)),
        ArgSource::Stdin | ArgSource::Inline => crate::origin::Origin::Outside,
    };
    let mut data_size: usize = 0;
    let data = read_binary_fd(fd, &mut data_size, &mut err);
    libc::fclose(fd);
    if !err.is_null() {
        if !data.is_null() { libc::free(data as *mut c_void); }
        wrap_and_set_errmsg(err, &source_label, errmsg);
        return ptr::null_mut();
    }

    // Every packet format, decompression included, goes through the one
    // file loader; it takes ownership of `data`.
    dest = load_morloc_data_file_from(effective, data, data_size, schema, origin, true, &mut err) as *mut u8;
    if !err.is_null() {
        wrap_and_set_errmsg(err, &source_label, errmsg);
        return ptr::null_mut();
    }
    dest
}

/// Load a record bundle (`--group=...` value) and report which fields it
/// supplied.
///
/// The returned vector aligns with `schema.parameters`. `Some(p)` means
/// the bundle provided that field; `None` means it was absent and the
/// caller should fall back to the next source (user override, manifest
/// default, Optional-RELNULL, or error).
///
/// Format detection:
///   - Inline / file content whose first non-whitespace byte is `{`
///     uses the partial JSON path. Missing keys yield `None`.
///   - Anything else (JSON arrays, voidstar binary packets,
///     morloc binary, arrow, etc.) is treated as a complete record:
///     it is loaded in full and every slot is reported `Some`.
unsafe fn load_bundle_partial(
    arg: *mut c_char,
    schema: *const CSchema,
    rs: &crate::schema::Schema,
) -> Result<Vec<Option<shm::AbsPtr>>, MorlocError> {
    let classified = classify_arg_source(arg)?;
    let effective = classified.effective;

    let inline_bytes = if classified.kind == ArgSource::Inline {
        Some(CStr::from_ptr(effective).to_bytes())
    } else {
        None
    };

    // Read file/stdin content up front: the partial-JSON dispatcher
    // needs to peek at the leading non-whitespace byte, and stdin
    // can only be read once anyway. For inline values the bytes are
    // already addressable via the C string.
    let file_bytes: Option<Vec<u8>> = match classified.kind {
        ArgSource::File => {
            let p = CStr::from_ptr(effective).to_string_lossy().into_owned();
            Some(std::fs::read(&p).map_err(|e| MorlocError::Other(
                format!("read bundle file '{}': {}", p, e)
            ))?)
        }
        ArgSource::Stdin => {
            claim_stdin()?;
            let mut buf = Vec::new();
            use std::io::Read;
            std::io::stdin().read_to_end(&mut buf).map_err(|e| MorlocError::Other(
                format!("read bundle stdin: {}", e)
            ))?;
            Some(buf)
        }
        ArgSource::Inline => None,
    };

    let first: Option<u8> = {
        let slice: &[u8] = match (inline_bytes, file_bytes.as_deref()) {
            (Some(b), _) => b,
            (None, Some(b)) => b,
            (None, None) => &[],
        };
        slice.iter().find(|&&b| !b.is_ascii_whitespace()).copied()
    };

    if first == Some(b'{') {
        let slice: &[u8] = match (inline_bytes, file_bytes.as_deref()) {
            (Some(b), _) => b,
            (None, Some(b)) => b,
            (None, None) => &[],
        };
        let s = std::str::from_utf8(slice).map_err(|e| MorlocError::Other(
            format!("bundle JSON is not valid UTF-8: {}", e)
        ))?;
        return crate::json::load_record_fields_from_json(s, rs);
    }

    // Complete-form bundle. For inline arguments we hand off to
    // singular unchanged (its inline-JSON branch handles JSON arrays
    // and primitives without needing the bytes we already peeked at).
    let mut err: *mut c_char = ptr::null_mut();
    let full: *mut u8 = if let Some(bytes) = file_bytes {
        let n = bytes.len();
        let buf = libc::malloc(n.max(1)) as *mut u8;
        if buf.is_null() {
            return Err(MorlocError::Other("malloc failed for bundle bytes".into()));
        }
        ptr::copy_nonoverlapping(bytes.as_ptr(), buf, n);
        let result = load_morloc_data_file(arg, buf, n, schema, &mut err);
        result as *mut u8
    } else {
        parse_cli_data_argument_singular(ptr::null_mut(), arg, schema, &mut err)
    };
    if !err.is_null() {
        let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
        libc::free(err as *mut c_void);
        return Err(MorlocError::Other(msg));
    }
    if full.is_null() {
        return Err(MorlocError::Other("bundle load returned null".into()));
    }

    let mut out = Vec::with_capacity(rs.parameters.len());
    for i in 0..rs.parameters.len() {
        out.push(Some(full.add(rs.offsets[i])));
    }
    Ok(out)
}

/// Shared memory allocated while it lives is released when it drops: by
/// its own arena, or by rolling back the thread's arena (SHM-14).
enum ScratchScope {
    Own(crate::eval_arena::ArenaGuard),
    Inside(crate::eval_arena::ArenaCheckpoint),
}

impl ScratchScope {
    fn open() -> Result<ScratchScope, MorlocError> {
        Ok(if crate::eval_arena::is_active() {
            ScratchScope::Inside(crate::eval_arena::checkpoint())
        } else {
            ScratchScope::Own(crate::eval_arena::enter()?)
        })
    }
}

impl Drop for ScratchScope {
    fn drop(&mut self) {
        if let ScratchScope::Inside(cp) = self {
            crate::eval_arena::rollback_to(*cp);
        }
    }
}

/// Read one command-line token as a value of `schema` and render it as
/// JSON. The token is read the way a single argument of that type is --
/// through the source classifier, so a file, a bare constructor, a quoted
/// string and a literal all resolve -- and the value is written back out as
/// JSON text for a caller that is assembling a larger value. The returned
/// string and any error message are malloc'd; the caller frees them.
pub(crate) unsafe fn cli_token_to_json(
    token: *const c_char,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut c_char {
    clear_errmsg(errmsg);
    if token.is_null() || schema.is_null() {
        set_errmsg(errmsg, &MorlocError::NullPointer);
        return ptr::null_mut();
    }
    let _scope = match ScratchScope::open() {
        Ok(s) => s,
        Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
    };
    let rs = CSchema::tree(schema);
    let scratch = match shm::shcalloc(1, rs.width) {
        Ok(p) => p,
        Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
    };
    let mut err: *mut c_char = ptr::null_mut();
    let loaded = parse_cli_data_argument_singular(scratch, token as *mut c_char, schema, &mut err);
    if !err.is_null() {
        *errmsg = err;
        return ptr::null_mut();
    }
    if loaded.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("could not read the value".into()));
        return ptr::null_mut();
    }
    match crate::json::voidstar_to_json_string(loaded as shm::AbsPtr, &rs) {
        Ok(js) => match std::ffi::CString::new(js) {
            Ok(c) => crate::error::malloc_cstr(&c),
            Err(_) => { set_errmsg(errmsg, &MorlocError::Other("value is not valid text".into())); ptr::null_mut() }
        },
        Err(e) => { set_errmsg(errmsg, &e); ptr::null_mut() }
    }
}

/// Per-field schemas of a record being read field by field. A field that
/// back-references the record is given a self-contained copy.
struct FieldSchemas {
    ptrs: Vec<*const CSchema>,
    owned: Vec<*mut CSchema>,
}

impl FieldSchemas {
    unsafe fn new(schema: *const CSchema, rs: &crate::schema::Schema) -> FieldSchemas {
        let mut ptrs = Vec::with_capacity(rs.parameters.len());
        let mut owned = Vec::new();
        for (i, fs) in rs.parameters.iter().enumerate() {
            let needs_root = rs.name.as_deref().map_or(false, |n| crate::recur::refers_to(fs, n));
            if needs_root {
                let rooted = CSchema::from_rust(&crate::recur::reroot_under(rs, fs));
                owned.push(rooted);
                ptrs.push(rooted as *const CSchema);
            } else {
                ptrs.push(*(*schema).parameters.add(i));
            }
        }
        FieldSchemas { ptrs, owned }
    }

    fn get(&self, i: usize) -> *const CSchema {
        self.ptrs[i]
    }
}

impl Drop for FieldSchemas {
    fn drop(&mut self) {
        for p in self.owned.drain(..) {
            // SAFETY: every pointer here came from CSchema::from_rust above
            // and is freed exactly once.
            unsafe { CSchema::free(p) };
        }
    }
}

unsafe fn parse_cli_data_argument_unrolled(
    mut dest: *mut u8,
    default_value: *mut c_char,
    fields: *mut *mut c_char,
    default_fields: *mut *mut c_char,
    schema: *const CSchema,
    per_field_shapes: Option<&[FieldShape]>,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);
    let rs = CSchema::to_rust(schema);
    let mut err: *mut c_char = ptr::null_mut();

    use crate::schema::SerialType;
    match rs.serial_type {
        SerialType::Tuple | SerialType::Map => {}
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => {
            set_errmsg(errmsg, &MorlocError::Other(
                "Only record and tuple types may be unrolled".into()));
            return ptr::null_mut();
        }
    }

    if dest.is_null() {
        match shm::shcalloc(1, rs.width) {
            Ok(p) => dest = p,
            Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
        }
    }

    let n = rs.parameters.len();

    // A field of a recursive record refers back to the record. Read on its
    // own, that reference has nothing to resolve against, so such a field
    // is read through a copy of its schema with the record spliced in.
    // Fields that make no such reference use the record's own sub-schema.
    let field_schemas = FieldSchemas::new(schema, &rs);

    // Source 1: bundle (per-field voidstar, may be absent or partial).
    let bundle_fields: Vec<Option<shm::AbsPtr>> = if default_value.is_null() {
        vec![None; n]
    } else {
        match load_bundle_partial(default_value, schema, &rs) {
            Ok(v) => v,
            Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
        }
    };

    // Tuple bundles must be complete -- positional encoding has no
    // notion of missing slots. JSON object form is record-only;
    // load_bundle_partial enforces that at parse time.
    if matches!(rs.serial_type, SerialType::Tuple) {
        if let Some((i, _)) = bundle_fields.iter().enumerate().find(|(_, f)| f.is_none()) {
            set_errmsg(errmsg, &MorlocError::Other(
                format!("Tuple bundle is missing slot {}", i)
            ));
            return ptr::null_mut();
        }
    }

    let field_label = |i: usize| -> String {
        match rs.keys.get(i) {
            Some(k) => format!("field '{}'", k),
            None => format!("slot {}", i),
        }
    };

    // Source 2: per-field user CLI values. Shape-carrying entries route
    // through the shape-driven decoder; the rest use the classifier.
    let mut user_fields: Vec<Option<shm::AbsPtr>> = vec![None; n];
    for i in 0..n {
        let field_val = *fields.add(i);
        if !field_val.is_null() {
            let elem_cs = field_schemas.get(i);
            let fs = &rs.parameters[i];
            let field_shape = per_field_shapes.and_then(|s| s.get(i)).copied();
            let loaded = if let Some(fshape) = field_shape.filter(|s| s.is_non_default()) {
                let list_cfg = match parse_list_config(fshape.list_config_json) {
                    Ok(c) => c,
                    Err(e) => {
                        set_errmsg(errmsg, &e);
                        return ptr::null_mut();
                    }
                };
                let voidstar = dispatch_shape_core(
                    field_val, elem_cs,
                    fshape.source, fshape.form, &list_cfg,
                    &mut err,
                );
                if voidstar.is_null() {
                    if !err.is_null() {
                        wrap_and_set_errmsg(err, &field_label(i), errmsg);
                    } else {
                        set_errmsg(errmsg, &MorlocError::Other(
                            format!("{}: shape dispatch returned null", field_label(i))));
                    }
                    return ptr::null_mut();
                }
                voidstar as *mut u8
            } else {
                let p = match shm::shcalloc(1, fs.width) {
                    Ok(p) => p,
                    Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
                };
                let out = parse_cli_data_argument_singular(p, field_val, elem_cs, &mut err);
                if !err.is_null() {
                    wrap_and_set_errmsg(err, &field_label(i), errmsg);
                    return ptr::null_mut();
                }
                out
            };
            user_fields[i] = Some(loaded);
        }
    }

    // Source 3: manifest per-field defaults (JSON literals).
    let mut default_field_ptrs: Vec<Option<shm::AbsPtr>> = vec![None; n];
    for i in 0..n {
        let default_field = *default_fields.add(i);
        if !default_field.is_null() {
            let elem_cs = field_schemas.get(i);
            let fs = &rs.parameters[i];
            let p = match shm::shcalloc(1, fs.width) {
                Ok(p) => p,
                Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
            };
            let loaded = parse_cli_data_argument_singular(p, default_field, elem_cs, &mut err);
            if !err.is_null() {
                wrap_and_set_errmsg(
                    err,
                    &format!("default for {}", field_label(i)),
                    errmsg,
                );
                return ptr::null_mut();
            }
            default_field_ptrs[i] = Some(loaded);
        }
    }

    // Merge into dest with precedence user > bundle > default >
    // Optional-RELNULL > error.
    let mut missing: Vec<String> = Vec::new();
    for i in 0..n {
        let elem_dest = dest.add(rs.offsets[i]);
        let fs = &rs.parameters[i];
        let src = user_fields[i]
            .or(bundle_fields[i])
            .or(default_field_ptrs[i]);
        match src {
            Some(p) => ptr::copy_nonoverlapping(p, elem_dest, fs.width),
            None if matches!(fs.serial_type, SerialType::Optional) => {
                *(elem_dest as *mut shm::RelPtr) = shm::RELNULL;
            }
            None => missing.push(rs.keys.get(i).map_or_else(|| "?".to_string(), |k| format!("'{}'", k))),
        }
    }
    if !missing.is_empty() {
        set_errmsg(errmsg, &MorlocError::Other(match missing.as_slice() {
            [one] => format!("Required field {} is missing and has no default", one),
            many => format!("Required fields {} are missing and have no default", many.join(", ")),
        }));
        return ptr::null_mut();
    }

    dest
}

/// Assemble a single list-typed packet from N CLI arguments. Used by
/// the nexus when a manifest arg is marked `@many`.
///
/// The resulting packet wraps a morloc list whose element schema is
/// `list_schema->parameters[0]`.
pub(crate) unsafe fn parse_cli_data_argument_list(
    mut dest: *mut u8,
    args: *const *const ArgumentT,
    n: usize,
    list_schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);

    if list_schema.is_null() {
        set_errmsg(errmsg, &MorlocError::NullPointer);
        return ptr::null_mut();
    }

    let rs = CSchema::to_rust(list_schema);

    use crate::schema::SerialType;
    if !matches!(rs.serial_type, SerialType::Array) {
        set_errmsg(errmsg, &MorlocError::Other(
            "parse_cli_data_argument_list requires a list (Array) schema".into()));
        return ptr::null_mut();
    }
    if rs.parameters.is_empty() || (*list_schema).parameters.is_null() {
        set_errmsg(errmsg, &MorlocError::Other(
            "list schema has no element schema".into()));
        return ptr::null_mut();
    }

    let elem_rs = &rs.parameters[0];
    let elem_cs: *const CSchema = *(*list_schema).parameters.add(0);
    let ew = elem_rs.width;
    let hdr = std::mem::size_of::<shm::Array>();

    if dest.is_null() {
        match shm::shmalloc(hdr) {
            Ok(p) => dest = p,
            Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
        }
    }
    // Zero the header slot before writing -- a partial write leaves
    // garbage in the second field if we error out mid-loop.
    ptr::write_bytes(dest, 0, hdr);

    let data_ptr: *mut u8 = if n > 0 {
        match shm::shmalloc(n * ew) {
            Ok(p) => {
                ptr::write_bytes(p, 0, n * ew);
                p
            }
            Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
        }
    } else {
        ptr::null_mut()
    };
    let data_rel = if data_ptr.is_null() {
        shm::RELNULL
    } else {
        match shm::abs2rel(data_ptr) {
            Ok(r) => r,
            Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
        }
    };

    for i in 0..n {
        let arg_t = *args.add(i);
        if arg_t.is_null() {
            set_errmsg(errmsg, &MorlocError::Other(
                format!("element {} in many-arg list is NULL", i)));
            return ptr::null_mut();
        }
        let val = (*arg_t).value;
        if val.is_null() {
            set_errmsg(errmsg, &MorlocError::Other(
                format!("element {} in many-arg list has no value", i)));
            return ptr::null_mut();
        }

        let scratch = match shm::shcalloc(1, ew) {
            Ok(p) => p,
            Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
        };
        let mut err: *mut c_char = ptr::null_mut();
        let loaded = parse_cli_data_argument_singular(scratch, val, elem_cs, &mut err);
        if !err.is_null() {
            wrap_and_set_errmsg(err, &format!("value {}", i + 1), errmsg);
            return ptr::null_mut();
        }
        if loaded.is_null() {
            set_errmsg(errmsg, &MorlocError::Other(
                format!("failed to parse element {}", i)));
            return ptr::null_mut();
        }

        let slot = data_ptr.add(i * ew);
        ptr::copy_nonoverlapping(loaded, slot, ew);
    }

    let arr = shm::Array { size: n, data: data_rel };
    ptr::copy_nonoverlapping(
        &arr as *const shm::Array as *const u8,
        dest,
        hdr,
    );

    argument_packet(dest as *mut c_void, list_schema, errmsg)
}

/// Open a NUL-terminated path, read the whole file into a libc-malloc
/// buffer, and return it. On failure returns a short reason (already
/// formatted but without any caller-specific prefix). The buffer must
/// be `libc::free`'d by the caller on success.
unsafe fn read_path_into_libc(path: *const c_char) -> Result<(*mut u8, usize), String> {
    use crate::utility::read_binary_fd;
    if path.is_null() {
        return Err("null path".into());
    }
    let fd = morloc_runtime_types::fd::fopen(path, b"rb\0".as_ptr() as *const c_char);
    if fd.is_null() {
        return Err(format!(
            "cannot open '{}'",
            CStr::from_ptr(path).to_string_lossy()
        ));
    }
    let mut sz: usize = 0;
    let mut err: *mut c_char = ptr::null_mut();
    let buf = read_binary_fd(fd, &mut sz, &mut err);
    libc::fclose(fd);
    if buf.is_null() {
        let msg = if err.is_null() {
            "read failed".into()
        } else {
            let s = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            s
        };
        return Err(msg);
    }
    Ok((buf, sz))
}

unsafe fn read_argv_bytes(
    arg: *mut c_char,
    schema: Option<&crate::schema::Schema>,
    errmsg: *mut *mut c_char,
) -> Option<(*mut u8, usize, ArgSource)> {
    use crate::utility::read_binary_fd;

    let classified = match schema.map_or_else(|| classify_arg_source(arg), |s| classify_for(arg, s)) {
        Ok(c) => c,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return None;
        }
    };
    let effective = classified.effective;

    let fd: *mut libc::FILE = match classified.kind {
        ArgSource::Stdin => {
            if let Err(e) = claim_stdin() {
                set_errmsg(errmsg, &e);
                return None;
            }
            let fd = open_stdin_stream();
            if fd.is_null() {
                set_errmsg(errmsg, &MorlocError::Io(std::io::Error::last_os_error()));
                return None;
            }
            fd
        }
        ArgSource::File => {
            let fd = morloc_runtime_types::fd::fopen(effective, b"rb\0".as_ptr() as *const c_char);
            if fd.is_null() {
                set_errmsg(
                    errmsg,
                    &MorlocError::Other(format!(
                        "The argument '{}' is a filename, but it can't be read",
                        CStr::from_ptr(effective).to_string_lossy()
                    )),
                );
                return None;
            }
            fd
        }
        ArgSource::Inline => {
            let arg_bytes = CStr::from_ptr(effective).to_bytes();
            let buf = libc::malloc(arg_bytes.len().max(1)) as *mut u8;
            if buf.is_null() {
                set_errmsg(errmsg, &MorlocError::Other("malloc failed".into()));
                return None;
            }
            if !arg_bytes.is_empty() {
                std::ptr::copy_nonoverlapping(arg_bytes.as_ptr(), buf, arg_bytes.len());
            }
            return Some((buf, arg_bytes.len(), ArgSource::Inline));
        }
    };

    let mut data_size: usize = 0;
    let mut err: *mut c_char = ptr::null_mut();
    let data = read_binary_fd(fd, &mut data_size, &mut err);
    libc::fclose(fd);
    if !err.is_null() {
        if !data.is_null() {
            libc::free(data as *mut c_void);
        }
        *errmsg = err;
        return None;
    }
    Some((data, data_size, classified.kind))
}

/// Wrap a freshly-decoded voidstar in a morloc data packet.
pub(crate) unsafe fn wrap_voidstar_as_packet(
    voidstar: *mut c_void,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    packet_of(voidstar, schema, false, errmsg)
}

/// The packet of a call argument: [`wrap_voidstar_as_packet`], except that a
/// value sent by reference is first copied into one block if it spans
/// several (SHM-15), since its receiver may keep it by that block.
pub(crate) unsafe fn argument_packet(
    voidstar: *mut c_void,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    packet_of(voidstar, schema, true, errmsg)
}

unsafe fn packet_of(
    voidstar: *mut c_void,
    schema: *const CSchema,
    whole: bool,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    if voidstar.is_null() {
        return ptr::null_mut();
    }
    crate::intrinsics::wrap_c_call(errmsg, ptr::null_mut(), || {
        let relptr = shm::abs2rel(voidstar as *mut u8)?;
        let rs = crate::packet_ffi::rust_schema(schema);
        let meta = crate::packet_ffi::schema_text(schema)?;
        if !schema.is_null() && crate::arrow_ffi::is_arrow_table_schema(&rs) {
            crate::packet_ffi::make_rptr_data_packet_rs(relptr, meta, morloc_runtime_types::packet::PACKET_FORMAT_ARROW)
        } else {
            crate::packet_ffi::make_data_packet_with_rs(voidstar, relptr, schema, &rs, meta, whole)
        }
    })
}

/// Per-element form. Mirrors the outer FormAtom; `Auto` is the
/// runtime sentinel for the classifier.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum ListElemForm {
    Auto,
    Packet,
    Bytes,
    BytesOnly,
}

/// Per-element configuration carried into `try_list` from the nexus
/// dispatch layer.
#[derive(Debug, Clone)]
pub struct ListConfig {
    pub source: SourceAtom,
    pub form: ListElemForm,
    pub checks: Vec<Check>,
}

impl Default for ListConfig {
    fn default() -> Self {
        ListConfig {
            source: SourceAtom::Inline,
            form: ListElemForm::Auto,
            checks: Vec::new(),
        }
    }
}

/// Parse the list-config JSON the nexus passes through the shaped FFI.
/// Null pointer or empty string returns defaults. The expected shape is
/// `{"source":"auto|inline|file","form":"auto|packet|bytes|bytes-only","checks":[{"kind":"path","value":"r"}]}`.
unsafe fn parse_list_config(json_ptr: *const c_char) -> Result<ListConfig, MorlocError> {
    if json_ptr.is_null() {
        return Ok(ListConfig::default());
    }
    let s = CStr::from_ptr(json_ptr)
        .to_str()
        .map_err(|_| MorlocError::Other("list config: invalid UTF-8".into()))?;
    if s.is_empty() {
        return Ok(ListConfig::default());
    }
    #[derive(serde::Deserialize)]
    struct Raw {
        #[serde(default = "default_source")]
        source: SourceAtom,
        #[serde(default = "default_form")]
        form: ListElemForm,
        #[serde(default)]
        checks: Vec<Check>,
    }
    fn default_source() -> SourceAtom { SourceAtom::Inline }
    fn default_form() -> ListElemForm { ListElemForm::Auto }
    let raw: Raw = serde_json::from_str(s)
        .map_err(|e| MorlocError::Other(format!("list config: invalid JSON ({})", e)))?;
    Ok(ListConfig { source: raw.source, form: raw.form, checks: raw.checks })
}

/// Shape-driven decode: argv -> voidstar. Caller supplies a non-group
/// `arg_value` and wraps the returned voidstar into a packet if needed.
/// Stream fast paths are applied by the top-level shaped entry point,
/// not here.
unsafe fn dispatch_shape_core(
    arg_value: *mut c_char,
    schema: *const CSchema,
    source: SourceAtom,
    form: FormAtom,
    list_cfg: &ListConfig,
    errmsg: *mut *mut c_char,
) -> *mut c_void {
    if form == FormAtom::Auto {
        let classified = match source {
            SourceAtom::Inline => Classified { kind: ArgSource::Inline, effective: arg_value },
            SourceAtom::File => Classified { kind: ArgSource::File, effective: arg_value },
            SourceAtom::Auto => match classify_for(arg_value, CSchema::tree(schema)) {
                Ok(c) => c,
                Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
            },
        };
        let result = parse_cli_data_argument_classified(
            ptr::null_mut(), classified, schema, errmsg,
        );
        return result as *mut c_void;
    }

    // Non-Auto forms: resolve bytes per the source code, then
    // dispatch through the appropriate decoder.
    let (data, data_size, source_kind) = if source == SourceAtom::Inline {
        if arg_value.is_null() {
            set_errmsg(errmsg, &MorlocError::Other("inline source: null argv".into()));
            return ptr::null_mut();
        }
        let n = libc::strlen(arg_value);
        let buf = libc::malloc(n.max(1)) as *mut u8;
        if buf.is_null() {
            set_errmsg(errmsg, &MorlocError::Other("malloc failed".into()));
            return ptr::null_mut();
        }
        if n > 0 {
            std::ptr::copy_nonoverlapping(arg_value as *const u8, buf, n);
        }
        (buf, n, ArgSource::Inline)
    } else if source == SourceAtom::File {
        match read_path_into_libc(arg_value) {
            Ok((buf, sz)) => (buf, sz, ArgSource::File),
            Err(reason) => {
                set_errmsg(errmsg,
                    &MorlocError::Other(format!("source: file: {}", reason)));
                return ptr::null_mut();
            }
        }
    } else {
        match read_argv_bytes(arg_value, (!schema.is_null()).then(|| CSchema::tree(schema)), errmsg) {
            Some(b) => b,
            None => return ptr::null_mut(),
        }
    };

    if form == FormAtom::Table && source_kind == ArgSource::Inline {
        if !data.is_null() {
            libc::free(data as *mut c_void);
        }
        set_errmsg(errmsg, &MorlocError::Other(TABLE_NOT_INLINE.into()));
        return ptr::null_mut();
    }

    // `@form list` with an inline argv reads it as a JSON array; any other
    // inline token cannot be a list.
    if form == FormAtom::List && source_kind == ArgSource::Inline {
        let first_byte = if data.is_null() || data_size == 0 {
            0
        } else {
            *data
        };
        if first_byte == b'[' {
            // Ensure NUL-termination for the C parser. `read_argv_bytes`
            // returned an exact-length libc allocation without a
            // sentinel; grow by one and write `\0` at the end.
            let terminated = libc::realloc(
                data as *mut c_void,
                data_size + 1,
            ) as *mut u8;
            if terminated.is_null() {
                if !data.is_null() {
                    libc::free(data as *mut c_void);
                }
                set_errmsg(
                    errmsg,
                    &MorlocError::Other(
                        "form: list inline: realloc for NUL terminator failed".into(),
                    ),
                );
                return ptr::null_mut();
            }
            *terminated.add(data_size) = 0;
            let mut json_err: *mut c_char = ptr::null_mut();
            let voidstar = crate::json_ffi::read_json_user_text(
                ptr::null_mut(),
                terminated as *mut c_char,
                schema,
                &mut json_err,
            );
            libc::free(terminated as *mut c_void);
            if voidstar.is_null() {
                if !json_err.is_null() {
                    *errmsg = json_err;
                } else {
                    set_errmsg(
                        errmsg,
                        &MorlocError::Other(
                            "form: list inline: JSON parse returned null".into(),
                        ),
                    );
                }
                return ptr::null_mut();
            }
            return voidstar as *mut c_void;
        }
        let found = if data.is_null() {
            "nothing".to_string()
        } else {
            let t = String::from_utf8_lossy(std::slice::from_raw_parts(data, data_size)).into_owned();
            crate::json_locate::found_at(t.trim(), 0).desc
        };
        if !data.is_null() {
            libc::free(data as *mut c_void);
        }
        set_errmsg(errmsg, &MorlocError::Input(Box::new(morloc_runtime_types::input_report::InputReport {
            source: String::new(),
            path: String::new(),
            location: String::new(),
            message: format!(
                "expected a list, written as JSON, as the path of a file with one item per line, or - for stdin; got {}",
                found
            ),
            excerpt: String::new(),
        })));
        return ptr::null_mut();
    }

    let mut atom_err: *mut c_char = ptr::null_mut();
    let voidstar = match form {
        FormAtom::Packet => try_packet_strict(data, data_size, schema, &mut atom_err),
        FormAtom::Bytes => try_bytes_hybrid(data, data_size, schema, &mut atom_err),
        FormAtom::List => try_list_with_config(data, data_size, schema, list_cfg, &mut atom_err),
        FormAtom::BytesOnly => try_bytes_only(data, data_size, schema, &mut atom_err),
        FormAtom::Table => try_table_rows(data, data_size, schema, &mut atom_err),
        FormAtom::Auto => unreachable!("an Auto form returned above"),
    };

    if voidstar.is_null() {
        if atom_err.is_null() {
            set_errmsg(errmsg, &MorlocError::Other("shape dispatch returned null".into()));
            return ptr::null_mut();
        }
        let whole = match source_kind {
            ArgSource::File => Some(format!("file '{}'", CStr::from_ptr(arg_value).to_string_lossy())),
            ArgSource::Stdin => Some("stdin".to_string()),
            ArgSource::Inline => None,
        };
        let msg = CStr::from_ptr(atom_err).to_string_lossy().into_owned();
        match (whole, morloc_runtime_types::input_report::InputReport::decode(&msg)) {
            (Some(whole), Some(mut r)) if form == FormAtom::List && r.source.ends_with(" of the list") => {
                libc::free(atom_err as *mut c_void);
                r.source = format!("{} of {}", r.source.trim_end_matches(" of the list"), whole);
                set_errmsg(errmsg, &MorlocError::Input(Box::new(r)));
            }
            _ => *errmsg = atom_err,
        }
        return ptr::null_mut();
    }
    voidstar as *mut c_void
}

/// Per-field shape config for the unrolled record path. The
/// `list_config_json` pointer is either null (defaults apply) or a
/// C-string with the same JSON shape [`parse_list_config`] accepts.
#[derive(Debug, Clone, Copy)]
struct FieldShape {
    source: SourceAtom,
    form: FormAtom,
    list_config_json: *const c_char,
}

impl FieldShape {
    fn is_non_default(&self) -> bool {
        self.source != SourceAtom::Auto
            || self.form != FormAtom::Auto
            || !self.list_config_json.is_null()
    }
}

/// The atoms of the shape codes that cross the C ABI.
fn shape_atoms(source_code: u8, form_code: u8) -> Result<(SourceAtom, FormAtom), MorlocError> {
    match (SourceAtom::from_code(source_code), FormAtom::from_code(form_code)) {
        (Some(s), Some(f)) => Ok((s, f)),
        (None, _) => Err(MorlocError::Other(format!("unknown source code: {}", source_code))),
        (_, None) => Err(MorlocError::Other(format!("unknown form code: {}", form_code))),
    }
}

/// Shape-aware CLI argument dispatch. `source_code` and `form_code` are a
/// `SourceAtom` and a `FormAtom` as `u8`; `list_config_json` carries the
/// per-element overrides of `FormAtom::List`, null or empty for defaults.
pub(crate) unsafe fn parse_cli_data_argument_shaped(
    _dest: *mut u8,
    arg: *const ArgumentT,
    schema: *const CSchema,
    source_code: u8,
    form_code: u8,
    list_config_json: *const c_char,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);

    if arg.is_null() {
        set_errmsg(
            errmsg,
            &MorlocError::Other("parse_cli_data_argument_shaped: null arg".into()),
        );
        return ptr::null_mut();
    }

    let list_cfg = match parse_list_config(list_config_json) {
        Ok(c) => c,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return ptr::null_mut();
        }
    };
    let (source, form) = match shape_atoms(source_code, form_code) {
        Ok(atoms) => atoms,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return ptr::null_mut();
        }
    };

    // Group / record args do not flow through the shape pipeline.
    if !(*arg).fields.is_null() {
        return parse_cli_data_argument(ptr::null_mut(), arg, schema, errmsg);
    }

    // Stream-packet fast path (top-level only; the shape core skips it).
    if form == FormAtom::Auto {
        let classified_for_fast_path = match source {
            SourceAtom::File => Some(Classified { kind: ArgSource::File, effective: (*arg).value }),
            SourceAtom::Inline => None,
            SourceAtom::Auto => classify_arg_source((*arg).value).ok(),
        };
        if let Some(c) = classified_for_fast_path {
            if c.kind == ArgSource::File {
                stream_fast_path_or_fallthrough!(c.effective, schema, errmsg);
            }
            match try_table_file_packet(&c, schema, false) {
                Ok(TableArg::ByName(pkt)) => return pkt,
                // A packet read through the shape pipeline keeps its
                // ordinary route; only the name may have changed.
                Ok(TableArg::Reclassified(_)) => {}
                Ok(TableArg::NotHandled) => {}
                Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
            }
        }
    } else if form == FormAtom::Packet && source == SourceAtom::File {
        stream_fast_path_or_fallthrough!((*arg).value, schema, errmsg);
    } else if form == FormAtom::Table
        && !schema.is_null()
        && crate::arrow_ffi::is_arrow_table_schema(&CSchema::to_rust(schema))
    {
        let c = match source {
            SourceAtom::File => Classified { kind: ArgSource::File, effective: (*arg).value },
            _ => match classify_arg_source((*arg).value) {
                Ok(c) => c,
                Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
            },
        };
        if c.kind == ArgSource::Inline {
            set_errmsg(errmsg, &MorlocError::Other(TABLE_NOT_INLINE.into()));
            return ptr::null_mut();
        }
        match try_table_file_packet(&c, schema, true) {
            Ok(TableArg::ByName(pkt)) => return pkt,
            Ok(TableArg::Reclassified(c)) => {
                let voidstar = dispatch_shape_core(c.effective as *mut c_char, schema, SourceAtom::File, FormAtom::Auto, &list_cfg, errmsg);
                if voidstar.is_null() {
                    return ptr::null_mut();
                }
                return argument_packet(voidstar, schema, errmsg);
            }
            Ok(TableArg::NotHandled) => {}
            Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
        }
    }

    let voidstar = dispatch_shape_core(
        (*arg).value, schema, source, form, &list_cfg, errmsg,
    );
    if voidstar.is_null() {
        return ptr::null_mut();
    }
    argument_packet(voidstar, schema, errmsg)
}

pub(crate) unsafe fn parse_cli_data_argument(
    dest: *mut u8,
    arg: *const ArgumentT,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);
    let mut err: *mut c_char = ptr::null_mut();

    let mut table_spool: Option<Classified> = None;
    if (*arg).fields.is_null() && !(*arg).value.is_null() {
        if let Ok(classified) = classify_arg_source((*arg).value) {
            if classified.kind == ArgSource::File {
                stream_fast_path_or_fallthrough!(classified.effective, schema, errmsg);
            }
            match try_table_file_packet(&classified, schema, false) {
                Ok(TableArg::ByName(pkt)) => return pkt,
                Ok(TableArg::Reclassified(c)) => table_spool = Some(c),
                Ok(TableArg::NotHandled) => {}
                Err(e) => { set_errmsg(errmsg, &e); return ptr::null_mut(); }
            }
        }
    }

    let result = if let Some(c) = table_spool {
        parse_cli_data_argument_classified(dest, c, schema, &mut err)
    } else if (*arg).fields.is_null() {
        parse_cli_data_argument_singular(dest, (*arg).value, schema, &mut err)
    } else {
        parse_cli_data_argument_unrolled(
            dest, (*arg).value, (*arg).fields, (*arg).default_fields, schema,
            None, &mut err,
        )
    };

    if !err.is_null() {
        *errmsg = err;
        return ptr::null_mut();
    }
    if result.is_null() {
        return ptr::null_mut();
    }

    argument_packet(result as *mut c_void, schema, errmsg)
}

/// Shape-aware `Arg::Group` dispatch. The three parallel arrays are
/// indexed by entry position (matching `arg->fields[i]`); a field's
/// shape is "default" when both codes are 0 and the JSON pointer is
/// NULL, in which case that field falls back to the classifier.
pub(crate) unsafe fn parse_cli_data_argument_group_shaped(
    dest: *mut u8,
    arg: *const ArgumentT,
    schema: *const CSchema,
    source_codes: *const u8,
    form_codes: *const u8,
    list_config_jsons: *const *const c_char,
    n_fields: usize,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);
    let mut err: *mut c_char = ptr::null_mut();

    if arg.is_null() || (*arg).fields.is_null() {
        set_errmsg(errmsg, &MorlocError::Other(
            "parse_cli_data_argument_group_shaped: arg is null or not a group".into()));
        return ptr::null_mut();
    }
    if (*arg).size != n_fields {
        set_errmsg(errmsg, &MorlocError::Other(format!(
            "parse_cli_data_argument_group_shaped: n_fields ({}) does not match arg->size ({})",
            n_fields, (*arg).size,
        )));
        return ptr::null_mut();
    }

    let mut shapes: Vec<FieldShape> = Vec::with_capacity(n_fields);
    for i in 0..n_fields {
        let codes = (
            if source_codes.is_null() { 0 } else { *source_codes.add(i) },
            if form_codes.is_null() { 0 } else { *form_codes.add(i) },
        );
        let (source, form) = match shape_atoms(codes.0, codes.1) {
            Ok(atoms) => atoms,
            Err(e) => {
                set_errmsg(errmsg, &e);
                return ptr::null_mut();
            }
        };
        shapes.push(FieldShape {
            source,
            form,
            list_config_json: if list_config_jsons.is_null() {
                ptr::null()
            } else {
                *list_config_jsons.add(i)
            },
        });
    }

    let result = parse_cli_data_argument_unrolled(
        dest, (*arg).value, (*arg).fields, (*arg).default_fields, schema,
        Some(&shapes), &mut err,
    );
    if !err.is_null() {
        *errmsg = err;
        return ptr::null_mut();
    }
    argument_packet(result as *mut c_void, schema, errmsg)
}

// -- make_call_packet --

/// The packet of one argument of a call made off the command line: its text
/// read by the classifier, or by the shape its default carries; a record
/// assembled from its whole value, its given fields and its defaults.
pub(crate) unsafe fn call_arg_packet(
    arg: &morloc_manifest::call_args::CallArg,
    schema: *const CSchema,
) -> Result<*mut u8, String> {
    use morloc_manifest::call_args::CallArg;
    let c = |s: &str| CString::new(s).map_err(|_| "an argument holds a NUL byte".to_string());
    let opt = |s: &Option<String>| s.as_deref().map(c).transpose();
    let mut err: *mut c_char = ptr::null_mut();
    let packet = match arg {
        CallArg::Value { text, shape, .. } => {
            let text = c(text)?;
            let a = initialize_positional(text.as_ptr() as *mut c_char);
            let packet = match shape {
                Some(sh) => {
                    let list_config = opt(&sh.list_config)?;
                    parse_cli_data_argument_shaped(
                        ptr::null_mut(), a, schema, sh.source, sh.form,
                        list_config.as_ref().map_or(ptr::null(), |l| l.as_ptr()), &mut err,
                    )
                }
                None => parse_cli_data_argument(ptr::null_mut(), a, schema, &mut err),
            };
            free_argument_t(a);
            packet
        }
        CallArg::Group { bundle, fields, defaults } => {
            let bundle = opt(bundle)?;
            let fields = fields.iter().map(opt).collect::<Result<Vec<_>, _>>()?;
            let defaults = defaults.iter().map(opt).collect::<Result<Vec<_>, _>>()?;
            let ptrs = |v: &[Option<CString>]| -> Vec<*mut c_char> {
                v.iter().map(|s| s.as_ref().map_or(ptr::null_mut(), |s| s.as_ptr() as *mut c_char)).collect()
            };
            let (mut f, mut d) = (ptrs(&fields), ptrs(&defaults));
            let a = initialize_unrolled(
                f.len(),
                bundle.as_ref().map_or(ptr::null_mut(), |b| b.as_ptr() as *mut c_char),
                f.as_mut_ptr(),
                d.as_mut_ptr(),
            );
            let packet = parse_cli_data_argument(ptr::null_mut(), a, schema, &mut err);
            free_argument_t(a);
            packet
        }
    };
    if !err.is_null() {
        let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
        libc::free(err as *mut c_void);
        if !packet.is_null() {
            libc::free(packet as *mut c_void);
        }
        return Err(msg);
    }
    if packet.is_null() {
        return Err("the argument could not be read".into());
    }
    Ok(packet)
}

/// The one-line error for call argument `i` (from 0) that could not be
/// read: a located report (CLI-23) as its summary, without the excerpt.
pub(crate) fn call_arg_error(i: usize, msg: &str) -> String {
    match morloc_runtime_types::input_report::InputReport::decode(msg) {
        Some(r) => format!("argument {} is not valid: {}", i + 1, r.summary()),
        None => format!("argument {}: {}", i + 1, msg),
    }
}

/// The call packet for command `mid` with the given arguments, one schema
/// root per argument.
pub(crate) unsafe fn make_call_packet(
    mid: u32,
    args: &[morloc_manifest::call_args::CallArg],
    arg_schemas: &[*mut CSchema],
    dims: Option<&morloc_runtime_types::dims::Dims>,
) -> Result<*mut u8, morloc_runtime_types::dims::DimsError> {
    use morloc_runtime_types::dims::DimsError;
    let mut err: *mut c_char = ptr::null_mut();
    let take = |err: &mut *mut c_char| {
        let msg = CStr::from_ptr(*err).to_string_lossy().into_owned();
        libc::free(*err as *mut c_void);
        *err = ptr::null_mut();
        msg
    };
    let schemas = arg_schemas;
    let mut packets: Vec<*const u8> = Vec::with_capacity(args.len());
    let result = (|| -> Result<*mut u8, DimsError> {
        if schemas.len() != args.len() {
            return Err(DimsError::Internal(format!(
                "{} arguments and {} schemas", args.len(), schemas.len()
            )));
        }
        for (i, (arg, &schema)) in args.iter().zip(schemas).enumerate() {
            let packet = call_arg_packet(arg, schema).map_err(|e| DimsError::Input(call_arg_error(i, &e)))?;
            packets.push(packet as *const u8);
        }
        if let Some(d) = dims {
            let mut values: Vec<*const u8> = vec![ptr::null(); packets.len()];
            for i in d.args() {
                if i < packets.len() && values[i].is_null() {
                    let v = crate::packet_ffi::get_morloc_data_packet_value(packets[i], schemas[i], &mut err);
                    if !err.is_null() {
                        return Err(DimsError::Input(call_arg_error(i, &take(&mut err))));
                    }
                    values[i] = v;
                }
            }
            let cs: Vec<*const CSchema> = schemas.iter().map(|s| *s as *const CSchema).collect();
            check_dims(d, &values, &cs)?;
        }
        let call = crate::packet_ffi::make_morloc_local_call_packet(mid, packets.as_ptr(), packets.len(), &mut err);
        if !err.is_null() {
            return Err(DimsError::Input(take(&mut err)));
        }
        Ok(call)
    })();
    for p in &packets { libc::free(*p as *mut c_void); }
    result
}

/// Check a command's dimension relations (DIM-3) on its decoded
/// arguments; `values[i]` is null for an argument they do not read.
pub(crate) unsafe fn check_dims(
    d: &morloc_runtime_types::dims::Dims,
    values: &[*const u8],
    schemas: &[*const CSchema],
) -> Result<(), morloc_runtime_types::dims::DimsError> {
    let mut rs: Vec<Option<crate::schema::Schema>> = (0..values.len()).map(|_| None).collect();
    for i in d.args() {
        match (values.get(i), schemas.get(i)) {
            (Some(v), Some(s)) if !v.is_null() && !s.is_null() => {
                if rs[i].is_none() {
                    rs[i] = Some(CSchema::to_rust(*s));
                }
            }
            _ => {
                return Err(morloc_runtime_types::dims::DimsError::Internal(format!(
                    "internal error: argument {} was not decoded",
                    i + 1
                )))
            }
        }
    }
    let vals: Vec<Option<(*const u8, &crate::schema::Schema)>> =
        rs.iter().zip(values.iter()).map(|(s, v)| s.as_ref().map(|s| (*v, s))).collect();
    let label = |i: usize, _: Option<&str>| (format!("argument {}", i + 1), String::new());
    let resolve = |rel: crate::shm::RelPtr| crate::shm::rel2abs(rel).map(|p| p as *const u8).map_err(|e| e.to_string());
    d.check(&vals, &label, &resolve)
}

/// The command's `dims` constraint, if it has one.
pub(crate) unsafe fn dims_of(
    cmd: &crate::manifest_ffi::ManifestCommand,
) -> Result<Option<morloc_runtime_types::dims::Dims>, String> {
    let name = if cmd.name.is_null() { String::new() } else { CStr::from_ptr(cmd.name).to_string_lossy().into_owned() };
    for i in 0..cmd.n_constraints {
        let c = &*cmd.constraints.add(i);
        if c.ctype.is_null() || CStr::from_ptr(c.ctype).to_bytes() != b"dims" {
            continue;
        }
        let bad = || format!("malformed dims constraint in command '{}'", name);
        if c.value_json.is_null() {
            return Err(bad());
        }
        let v: serde_json::Value =
            serde_json::from_slice(CStr::from_ptr(c.value_json).to_bytes()).map_err(|_| bad())?;
        return morloc_runtime_types::dims::Dims::parse(&v, &name).map(Some);
    }
    Ok(None)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Check that a call argument's packet names a block and that the value
    /// lies wholly inside it.
    unsafe fn sent_in_one_block(arg: &morloc_manifest::call_args::CallArg, schema: &str) {
        let rs = crate::schema::parse_schema(schema).unwrap();
        let cs = CSchema::from_root(&crate::test_support::root(schema));
        let packet = call_arg_packet(arg, cs).unwrap();
        let block = crate::packet_ffi::packet_rptr_block(packet).unwrap().expect("a reference packet");
        assert!(crate::voidstar::within_its_block(block, &rs), "{schema}: the value spans several blocks");
        libc::free(packet as *mut c_void);
        CSchema::free(cs);
    }

    /// SHM-7: reading a command-line token as JSON holds no shared memory
    /// afterwards, whether it is read or refused, inside an arena or not.
    #[test]
    fn a_token_read_as_json_holds_no_shared_memory() {
        let _shm = crate::own_test_registry();
        let root = crate::test_support::root("t2asas");
        let cs = CSchema::from_root(&root);
        let held = || crate::shm::live_block_stats(&mut [0usize; 40]);
        let read = |token: &str| unsafe {
            let token = std::ffi::CString::new(token).unwrap();
            let mut err: *mut c_char = ptr::null_mut();
            let out = cli_token_to_json(token.as_ptr(), cs, &mut err);
            let ok = !out.is_null();
            libc::free(out as *mut c_void);
            libc::free(err as *mut c_void);
            ok
        };
        let before = held();
        assert!(read("[[\"a\",\"bc\"],[\"long enough to be its own block\"]]"));
        assert!(!read("[[\"a\"],3]"));
        assert_eq!(held(), before, "outside an arena");
        let arena = crate::eval_arena::enter().unwrap();
        let inside = held();
        assert!(read("[[\"a\",\"bc\"],[\"d\"]]"));
        assert_eq!(held(), inside, "inside an arena");
        drop(arena);
        unsafe { CSchema::free(cs) };
    }

    /// SHM-15: an argument already in one block is sent by that block; one
    /// spread over several is sent by a copy in one block.
    #[test]
    fn an_argument_is_copied_only_when_it_spans_several_blocks() {
        let _shm = crate::own_test_registry();
        let _arena = crate::eval_arena::enter().unwrap();
        let rs = crate::schema::parse_schema("af8").unwrap();
        let cs = CSchema::from_root(&crate::test_support::root("af8"));
        let n = 2 * crate::packet::inline_threshold() / 8 + 1;
        let json = format!("[{}]", vec!["1.5"; n].join(","));
        unsafe {
            let sent = |value: shm::AbsPtr| {
                let mut err: *mut c_char = ptr::null_mut();
                let packet = argument_packet(value as *mut c_void, cs, &mut err);
                assert!(err.is_null() && !packet.is_null());
                let block = crate::packet_ffi::packet_rptr_block(packet).unwrap().expect("a reference packet");
                libc::free(packet as *mut c_void);
                block
            };
            let whole = crate::json::read_json_with_schema(&json, &rs).unwrap();
            assert_eq!(sent(whole), whole);
            let root = shm::shcalloc(1, rs.width).unwrap();
            crate::json::read_json_with_schema_dest(Some(root), &json, &rs).unwrap();
            let copy = sent(root);
            assert_ne!(copy, root);
            assert!(crate::voidstar::within_its_block(copy, &rs));
            assert_eq!(
                crate::json::voidstar_to_json_string(copy, &rs).unwrap(),
                crate::json::voidstar_to_json_string(whole, &rs).unwrap(),
            );
            CSchema::free(cs);
        }
    }

    #[test]
    fn an_argument_sent_by_reference_is_one_block() {
        use morloc_manifest::call_args::CallArg;
        let _shm = crate::own_test_registry();
        let _arena = crate::eval_arena::enter().unwrap();
        let n = 2 * crate::packet::inline_threshold() / 8 + 1;
        let reals = format!("[{}]", vec!["1.5"; n].join(","));
        let strs = format!("[{}]", vec!["\"abcdefgh\""; n].join(","));
        let value = |text: &str| CallArg::Value { text: text.to_string(), shape: None, supplied: true };
        unsafe {
            sent_in_one_block(&value(&reals), "af8");
            sent_in_one_block(&value(&strs), "as");
            sent_in_one_block(&value(&format!("{{\"xs\":{reals},\"name\":\"r\"}}")), "m22xsaf84names");
            sent_in_one_block(
                &CallArg::Group {
                    bundle: None,
                    fields: vec![Some(reals.clone()), Some("\"r\"".into())],
                    defaults: vec![None, None],
                },
                "m22xsaf84names",
            );
        }
    }

    #[test]
    fn a_served_call_cannot_claim_stdin() {
        assert!(claim_stdin_when(true).is_err());
    }

    #[test]
    fn a_forked_child_leaves_its_parents_spooled_inputs() {
        let path = std::env::temp_dir().join(format!("morloc-spool-fork-test-{}", std::process::id()));
        std::fs::write(&path, b"x").unwrap();
        let p = path.to_string_lossy().into_owned();
        SPOOLED.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock()).push(p.clone());
        let ok = crate::test_support::exits_cleanly_in_a_forked_child(|| {
            remove_spooled_inputs();
            true
        });
        let survived = path.exists();
        SPOOLED.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock()).retain(|q| *q != p);
        let _ = std::fs::remove_file(&path);
        assert!(ok);
        assert!(survived, "a forked child removed a file its parent spooled");
    }

    /// A data file whose header says its payload is a shared-memory
    /// reference cannot be loaded: the reference meant something only in
    /// the producing process. The loader must say so instead of reading
    /// the 8-byte relptr as a voidstar body.
    #[test]
    fn rptr_data_file_is_rejected() {
        let _shm = crate::init_test_shm();
        let header = packet::PacketHeader::data_rptr(packet::PACKET_FORMAT_VOIDSTAR, 8);
        let mut bytes = header.to_bytes().to_vec();
        bytes.extend_from_slice(&0u64.to_le_bytes());
        let cschema = crate::cschema::CSchema::from_root(&crate::test_support::root("au1"));
        let mut err: *mut c_char = ptr::null_mut();
        unsafe {
            let data = libc::malloc(bytes.len()) as *mut u8;
            ptr::copy_nonoverlapping(bytes.as_ptr(), data, bytes.len());
            let path = std::ffi::CString::new("x.pkt").unwrap();
            let got = load_morloc_data_file(path.as_ptr(), data, bytes.len(), cschema, &mut err);
            assert!(got.is_null());
            assert!(!err.is_null());
            let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            assert!(msg.contains("shared-memory reference"), "{msg}");
            crate::cschema::CSchema::free(cschema);
        }
    }

    unsafe fn load_bytes(bytes: &[u8], schema: &str) -> Result<*mut c_void, String> {
        load_bytes_as(bytes, schema, "x.pkt", false)
    }

    unsafe fn load_bytes_as(bytes: &[u8], schema: &str, name: &str, argument: bool) -> Result<*mut c_void, String> {
        let cs = crate::cschema::CSchema::from_root(&crate::test_support::root(schema));
        let data = libc::malloc(bytes.len().max(1)) as *mut u8;
        ptr::copy_nonoverlapping(bytes.as_ptr(), data, bytes.len());
        let path = std::ffi::CString::new(name).unwrap();
        let mut err: *mut c_char = ptr::null_mut();
        let got = load_morloc_data_file_from(path.as_ptr(), data, bytes.len(), cs, crate::origin::Origin::Outside, argument, &mut err);
        crate::cschema::CSchema::free(cs);
        if got.is_null() {
            assert!(!err.is_null());
            let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            Err(msg)
        } else {
            Ok(got)
        }
    }

    /// CLI-22: a file at a symbol position holds the symbols themselves,
    /// one trailing newline dropped unless a newline is a symbol; every
    /// byte must be a symbol, and `null` is null at an optional unless
    /// `n`, `u` and `l` are all symbols.
    #[test]
    fn a_symbol_file_is_its_raw_symbols() {
        let _shm = crate::init_test_shm();
        let read_as = |bytes: &[u8], schema: &str, argument: bool| -> Result<String, String> {
            let p = unsafe { load_bytes_as(bytes, schema, "x.json", argument) }?;
            let s = crate::test_support::root(schema);
            let json = crate::json::voidstar_to_json_string(p as crate::shm::AbsPtr, s.tree()).unwrap();
            crate::shm::shfree(p as crate::shm::AbsPtr).unwrap();
            Ok(json)
        };
        let read = |bytes: &[u8], schema: &str| read_as(bytes, schema, true);
        assert_eq!(read_as(b"\"AC\"", "aA5%22ACGT", false).unwrap(), r#""AC""#);
        let ok = |bytes: &[u8], schema: &str, want: &str| {
            assert_eq!(read(bytes, schema).unwrap_or_else(|e| panic!("{schema} {bytes:?}: {e}")), want, "{schema} {bytes:?}");
        };
        ok(b"GATTACA\n", "aA4ACGT", r#""GATTACA""#);
        ok(b"GATTACA", "aA4ACGT", r#""GATTACA""#);
        ok(b"", "aA4ACGT", r#""""#);
        ok(b"\n", "aA4ACGT", r#""""#);
        ok(b"A\n", "aA2%0AA", "\"A\\n\"");
        ok(b"\"AC\"", "aA5%22ACGT", "\"\\\"AC\\\"\"");
        ok(b"\x00\xff", "aA2%00%FF", "\"\\u0000\u{ff}\"");
        ok(b"ACG", "a:3A4ACGT", r#""ACG""#);
        ok(b"G\n", "A4ACGT", r#""G""#);
        ok(b"null", "?aA4ACGT", "null");
        ok(b"null\n", "?aA3lnu", r#""null""#);
        ok(b"CAT", "?aA4ACGT", r#""CAT""#);
        let packet = unsafe {
            let schema = crate::schema::parse_schema("aA4ACGT").unwrap();
            let value = crate::json::read_json_with_schema(r#""GATTACA""#, &schema).unwrap();
            let mut flat = Vec::new();
            crate::voidstar::write_flat_to_writer(&mut flat, value, &schema).unwrap();
            crate::shm::shfree(value).unwrap();
            let cs = crate::cschema::CSchema::from_root(&crate::test_support::root("aA4ACGT"));
            let p = crate::packet_ffi::make_data_packet_from_flat(flat.as_ptr(), flat.len(), cs);
            let mut err: *mut c_char = ptr::null_mut();
            let n = crate::packet_ffi::morloc_packet_size(p, &mut err);
            assert!(err.is_null());
            let bytes = std::slice::from_raw_parts(p, n).to_vec();
            libc::free(p as *mut c_void);
            crate::cschema::CSchema::free(cs);
            bytes
        };
        ok(&packet, "aA4ACGT", r#""GATTACA""#);
        for (bytes, schema) in [
            (&b"GATN"[..], "aA4ACGT"),
            (b"A\n\n", "aA4ACGT"),
            (b"\"AC\"", "aA4ACGT"),
            (b"AC", "a:3A4ACGT"),
            (b"GA", "A4ACGT"),
            (b"", "A4ACGT"),
        ] {
            assert!(read(bytes, schema).is_err(), "{schema} {bytes:?} was accepted");
        }
    }

    /// CLI-22: a `@form list` line at a symbol position is the symbols,
    /// or the JSON string `-f jsonl` writes when `"` is no symbol; a
    /// trailing carriage return is dropped unless it is a symbol.
    #[test]
    fn a_symbol_line_is_its_symbols_or_its_json() {
        let _shm = crate::init_test_shm();
        let s = |t: &str| crate::schema::parse_schema(t).unwrap();
        assert_eq!(cell_json("ACGT", &s("aA4ACGT")).unwrap(), r#""ACGT""#);
        assert_eq!(cell_json(r#""ACGT""#, &s("aA4ACGT")).unwrap(), r#""ACGT""#);
        let list = |bytes: &[u8], schema: &str, source: SourceAtom| -> Result<String, String> {
            unsafe {
                let root = crate::test_support::root(schema);
                let cs = crate::cschema::CSchema::from_root(&root);
                let data = libc::malloc(bytes.len().max(1)) as *mut u8;
                ptr::copy_nonoverlapping(bytes.as_ptr(), data, bytes.len());
                let cfg = ListConfig { source, ..ListConfig::default() };
                let mut err: *mut c_char = ptr::null_mut();
                let got = try_list_with_config(data, bytes.len(), cs, &cfg, &mut err);
                crate::cschema::CSchema::free(cs);
                if got.is_null() {
                    let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
                    libc::free(err as *mut c_void);
                    return Err(msg);
                }
                let json = crate::json::voidstar_to_json_string(got as crate::shm::AbsPtr, root.tree()).unwrap();
                crate::shm::shfree(got as crate::shm::AbsPtr).unwrap();
                Ok(json)
            }
        };
        assert_eq!(list(b"AC\r\nG\n", "aaA4ACGT", SourceAtom::Inline).unwrap(), r#"["AC","G"]"#);
        assert_eq!(list(b"AC\r\nC\n", "aaA3%0DAC", SourceAtom::Inline).unwrap(), r#"["AC\r","C"]"#);
        assert!(list(b"AC\n", "aaA4ACGT", SourceAtom::Auto).is_err());
        assert_eq!(cell_json(r#""A""#, &s("aA3%22AC")).unwrap(), r#""\"A\"""#);
        assert_eq!(cell_json("null", &s("?aA4ACGT")).unwrap(), "null");
        assert!(cell_json(r#""AC" x"#, &s("aA4ACGT")).is_err());
    }

    /// DIM-3: raw bytes read as a fixed-length list have its length.
    #[test]
    fn raw_bytes_have_their_lists_length() {
        let _shm = crate::init_test_shm();
        let raw = |bytes: &[u8], schema: &str| unsafe {
            let cs = crate::cschema::CSchema::from_root(&crate::test_support::root(schema));
            let data = libc::malloc(bytes.len().max(1)) as *mut u8;
            ptr::copy_nonoverlapping(bytes.as_ptr(), data, bytes.len());
            let mut err: *mut c_char = ptr::null_mut();
            let got = try_bytes_only(data, bytes.len(), cs, &mut err);
            crate::cschema::CSchema::free(cs);
            if !err.is_null() {
                libc::free(err as *mut c_void);
            }
            if !got.is_null() {
                crate::shm::shfree(got as crate::shm::AbsPtr).unwrap();
            }
            !got.is_null()
        };
        assert!(raw(&[1, 2, 3], "a:3u1"));
        assert!(!raw(&[1, 2], "a:3u1"));
        assert!(!raw(&[1, 2, 3, 4], "a:3u1"));
        assert!(raw(&[1, 2], "au1"));
    }

    /// A packet file is checked against the type it is read as, so one
    /// without a schema cannot be read.
    #[test]
    fn a_packet_file_without_a_schema_is_refused() {
        let _shm = crate::init_test_shm();
        let header = packet::PacketHeader::data_mesg(packet::PACKET_FORMAT_VOIDSTAR, 8);
        let mut bytes = header.to_bytes().to_vec();
        bytes.extend_from_slice(&5i64.to_le_bytes());
        let msg = unsafe { load_bytes(&bytes, "i8") }.unwrap_err();
        assert!(msg.contains("carries no schema"), "{msg}");
    }

    /// A header that claims more bytes than the file holds is refused
    /// before anything past the file is read.
    #[test]
    fn a_packet_file_shorter_than_its_header_claims_is_refused() {
        let _shm = crate::init_test_shm();
        for (offset, length) in [(0u32, 1u64 << 40), (1u32 << 30, 8), (8, u64::MAX - 16)] {
            let mut header = packet::PacketHeader::data_mesg(packet::PACKET_FORMAT_VOIDSTAR, length);
            header.offset = offset;
            let mut bytes = header.to_bytes().to_vec();
            bytes.extend_from_slice(&[0u8; 16]);
            let msg = unsafe { load_bytes(&bytes, "i8") }.unwrap_err();
            assert!(msg.contains("the file holds"), "{offset} {length}: {msg}");
        }
    }

    /// At an optional of a bare-text type, the token `null` is Null and
    /// any other text is the value; the text "null" is written quoted.
    #[test]
    fn null_at_an_optional_text_type_is_null() {
        let _shm = crate::init_test_shm();
        let cases: [(&str, &[u8], &str); 5] = [
            ("?s", b"null", "null"),
            ("?s", b"  null\n", "null"),
            ("?s", b"\"null\"", "\"null\""),
            ("?s", b"nullable\n", "\"nullable\""),
            ("s", b"null", "\"null\""),
        ];
        for (schema_str, bytes, expected) in cases {
            let cschema = crate::cschema::CSchema::from_root(&crate::test_support::root(schema_str));
            let mut err: *mut c_char = ptr::null_mut();
            unsafe {
                let data = libc::malloc(bytes.len()) as *mut u8;
                ptr::copy_nonoverlapping(bytes.as_ptr(), data, bytes.len());
                let path = std::ffi::CString::new("x.txt").unwrap();
                let got = load_morloc_data_file(path.as_ptr(), data, bytes.len(), cschema, &mut err);
                if got.is_null() {
                    panic!("{schema_str} {:?}: {}", String::from_utf8_lossy(bytes), take_reason(err));
                }
                let json = crate::json_ffi::voidstar_to_json_string(got, cschema, &mut err);
                assert!(!json.is_null());
                let shown = CStr::from_ptr(json).to_string_lossy().into_owned();
                libc::free(json as *mut c_void);
                let _ = shm::shfree(got as shm::AbsPtr);
                assert_eq!(shown, expected, "{schema_str} {:?}", String::from_utf8_lossy(bytes));
                crate::cschema::CSchema::free(cschema);
            }
        }
    }

    /// CLI-1: the file of a `Str` argument is its text less one trailing
    /// newline, whatever it opens with; at `?Str` it is read as a token is.
    #[test]
    fn a_text_argument_file_is_its_text() {
        let _shm = crate::init_test_shm();
        let cases: [(&str, &[u8], &str); 12] = [
            ("s", b"", r#""""#),
            ("s", b"\n", r#""""#),
            ("s", b"\"quoted\"\n", r#""\"quoted\"""#),
            ("s", b"\"a,b\",c\n", r#""\"a,b\",c""#),
            ("s", b"null\n", r#""null""#),
            ("s", b"a\r", r#""a\r""#),
            ("s", b"a\r\n", r#""a""#),
            ("s", b"a\n\n", r#""a\n""#),
            ("?s", b"", r#""""#),
            ("?s", b"null\n", "null"),
            ("?s", b"\"null\"\n", r#""null""#),
            ("?s", b"\"a\" b\n", r#""\"a\" b""#),
        ];
        for (schema, bytes, want) in cases {
            let got = unsafe { load_bytes_as(bytes, schema, "x.json", true) }.unwrap();
            let cs = crate::cschema::CSchema::from_root(&crate::test_support::root(schema));
            let mut err: *mut c_char = ptr::null_mut();
            unsafe {
                let json = crate::json_ffi::voidstar_to_json_string(got, cs, &mut err);
                assert_eq!(CStr::from_ptr(json).to_string_lossy(), want, "{schema} {:?}", String::from_utf8_lossy(bytes));
                libc::free(json as *mut c_void);
                let _ = shm::shfree(got as shm::AbsPtr);
                crate::cschema::CSchema::free(cs);
            }
        }
        assert!(unsafe { load_bytes_as(b"\xff\xfe", "s", "x.txt", true) }.unwrap_err().contains("UTF-8"));
        assert!(unsafe { load_bytes_as(b"", "s", "x.txt", false) }.is_err());
    }

    /// Reading an argument from stdin consumes it but leaves fd 0 open:
    /// closing it would hand fd 0 to the next file opened.
    #[test]
    fn reading_stdin_leaves_fd_0_open() {
        unsafe {
            let child = libc::fork();
            assert!(child >= 0);
            if child == 0 {
                let mut p = [0 as libc::c_int; 2];
                morloc_runtime_types::fd::pipe(p.as_mut_ptr());
                libc::write(p[1], b"[1]".as_ptr() as *const c_void, 3);
                libc::close(p[1]);
                libc::dup2(p[0], 0);
                libc::close(p[0]);
                reset_stdin_claim();
                let mut err: *mut c_char = ptr::null_mut();
                let arg = std::ffi::CString::new("-").unwrap();
                let got = read_argv_bytes(arg.as_ptr() as *mut c_char, None, &mut err);
                let read_ok = matches!(got, Some((_, 3, ArgSource::Stdin)));
                let fd0_open = libc::fcntl(0, libc::F_GETFD) != -1;
                libc::_exit(if !read_ok { 2 } else if !fd0_open { 1 } else { 0 });
            }
            let mut status = 0;
            libc::waitpid(child, &mut status, 0);
            assert!(libc::WIFEXITED(status), "child died: {status}");
            match libc::WEXITSTATUS(status) {
                0 => {}
                1 => panic!("reading stdin closed fd 0"),
                c => panic!("stdin was not read (exit {c})"),
            }
        }
    }

    #[test]
    fn path_predicate_extensions() {
        assert!(arg_looks_like_file_path("a.json"));
        assert!(arg_looks_like_file_path("a.JSON"));
        assert!(arg_looks_like_file_path("table.parquet"));
        assert!(arg_looks_like_file_path("table.arrow"));
    }

    #[test]
    fn path_predicate_separators() {
        assert!(arg_looks_like_file_path("./algconf"));
        assert!(arg_looks_like_file_path("dir/sub/file"));
        assert!(arg_looks_like_file_path("/abs/path"));
    }

    #[test]
    fn path_predicate_inline_values() {
        // Bare inline JSON-ish values should NOT be treated as paths.
        assert!(!arg_looks_like_file_path("42"));
        assert!(!arg_looks_like_file_path("\"hello\""));
        assert!(!arg_looks_like_file_path("[1,2,3]"));
        assert!(!arg_looks_like_file_path("{\"m\":1}"));
        assert!(!arg_looks_like_file_path("true"));
        assert!(!arg_looks_like_file_path("-"));
        assert!(!arg_looks_like_file_path(""));
    }

    #[test]
    fn path_predicate_quoted_path_is_json_string() {
        // A JSON-quoted string is a Str literal for the JSON parser,
        // even if its contents look like a path.
        assert!(!arg_looks_like_file_path("\"logs/run/inputs/0001.pkt\""));
        assert!(!arg_looks_like_file_path("\"a/b/c.json\""));
    }

    #[test]
    fn stdin_claim_first_wins() {
        reset_stdin_claim();
        assert!(claim_stdin().is_ok());
        let second = claim_stdin();
        assert!(second.is_err(), "second claim should fail");
        assert!(second.unwrap_err().to_string().contains("stdin"));
        reset_stdin_claim();
        assert!(claim_stdin().is_ok(), "reset releases the claim");
        reset_stdin_claim();
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn initialize_positional(value: *mut c_char) -> *mut ArgumentT {
        super::initialize_positional(value)
    }

    #[no_mangle]
    pub unsafe extern "C" fn initialize_unrolled(size: usize, default_value: *mut c_char, fields: *mut *mut c_char, default_fields: *mut *mut c_char) -> *mut ArgumentT {
        super::initialize_unrolled(size, default_value, fields, default_fields)
    }

    #[no_mangle]
    pub unsafe extern "C" fn free_argument_t(arg: *mut ArgumentT) {
        super::free_argument_t(arg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn file_is_stream_packet(path: *const c_char) -> i32 {
        super::file_is_stream_packet(path)
    }

    #[no_mangle]
    pub unsafe extern "C" fn read_voidstar_binary(blob: *const u8, blob_size: usize, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void {
        super::read_voidstar_binary(blob, blob_size, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn read_voidstar_binary_with_hint(blob: *const u8, blob_size: usize, schema: *const CSchema, vol_idx_hint: u16, errmsg: *mut *mut c_char) -> *mut c_void {
        super::read_voidstar_binary_with_hint(blob, blob_size, schema, vol_idx_hint, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn try_packet_strict(data: *mut u8, data_size: usize, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void {
        super::try_packet_strict(data, data_size, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn try_list(data: *mut u8, data_size: usize, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void {
        super::try_list(data, data_size, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn load_morloc_data_file(path: *const c_char, data: *mut u8, data_size: usize, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void {
        super::load_morloc_data_file(path, data, data_size, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn cli_token_to_json(token: *const c_char, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_char {
        super::cli_token_to_json(token, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn parse_cli_data_argument_list(dest: *mut u8, args: *const *const ArgumentT, n: usize, list_schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut u8 {
        super::parse_cli_data_argument_list(dest, args, n, list_schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn parse_cli_data_argument_shaped(_dest: *mut u8, arg: *const ArgumentT, schema: *const CSchema, source_code: u8, form_code: u8, list_config_json: *const c_char, errmsg: *mut *mut c_char) -> *mut u8 {
        super::parse_cli_data_argument_shaped(_dest, arg, schema, source_code, form_code, list_config_json, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn parse_cli_data_argument(dest: *mut u8, arg: *const ArgumentT, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut u8 {
        super::parse_cli_data_argument(dest, arg, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn parse_cli_data_argument_group_shaped(dest: *mut u8, arg: *const ArgumentT, schema: *const CSchema, source_codes: *const u8, form_codes: *const u8, list_config_jsons: *const *const c_char, n_fields: usize, errmsg: *mut *mut c_char) -> *mut u8 {
        super::parse_cli_data_argument_group_shaped(dest, arg, schema, source_codes, form_codes, list_config_jsons, n_fields, errmsg)
    }

}

#[cfg(test)]
mod list_form_tests {
    use super::*;

    /// `@form list` of inline text under a schema, as JSON or the error.
    unsafe fn read_list(schema: &str, input: &str) -> Result<String, String> {
        let rs = crate::schema::parse_schema(schema).unwrap();
        let cs = CSchema::from_root(&crate::test_support::root(schema));
        let buf = libc::malloc(input.len().max(1)) as *mut u8;
        std::ptr::copy_nonoverlapping(input.as_ptr(), buf, input.len());
        let mut err: *mut c_char = ptr::null_mut();
        let v = try_list(buf, input.len(), cs, &mut err);
        let out = if v.is_null() {
            let m = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            Err(m)
        } else {
            Ok(crate::json::voidstar_to_json_string(v as shm::AbsPtr, &rs).unwrap())
        };
        CSchema::free(cs);
        out
    }

    fn refused_at(r: Result<String, String>, parts: &[&str]) {
        match r {
            Ok(v) => panic!("expected an error, got {v}"),
            Err(e) => {
                for p in parts {
                    assert!(e.contains(p), "error lacks {p:?}: {e}");
                }
            }
        }
    }

    #[test]
    fn a_list_line_is_one_element() {
        let _shm = crate::own_test_registry();
        let _arena = crate::eval_arena::enter().unwrap();
        unsafe {
            assert_eq!(read_list("ai8", "1\n2\n").unwrap(), "[1,2]");
            refused_at(read_list("ai8", "1,2\n3\n"), &["line 1"]);
            refused_at(read_list("at2i8i8", "[1,2],[3,4]\n"), &["line 1"]);
            refused_at(read_list("am21ni81ss", "{\"n\":1,\"s\":\"a\"},{\"n\":2,\"s\":\"b\"}\n"), &["line 1"]);
        }
    }

    #[test]
    fn a_list_row_is_split_by_the_delimiter_of_the_first_row() {
        let _shm = crate::own_test_registry();
        let _arena = crate::eval_arena::enter().unwrap();
        unsafe {
            // TAB gives the first row its two fields, so `5,6` is the cell for `n`
            refused_at(read_list("am21ni81ss", "5,6\thello\n7,8\tworld\n"), &["line 1", "field `n`", "5,6"]);
            // comma gives two cells, so whitespace is never tried
            refused_at(read_list("am25labels1vf8", "p,q 5\n"), &["line 1", "field `v`"]);
            assert_eq!(
                read_list("am21ni81ss", "1,a\n\n2,b\n").unwrap(),
                "[{\"n\":1,\"s\":\"a\"},{\"n\":2,\"s\":\"b\"}]"
            );
            refused_at(read_list("am21ni81ss", "1\ta\n2\n"), &["line 2"]);
        }
    }

    #[test]
    fn a_list_reads_non_finite_floats() {
        let _shm = crate::own_test_registry();
        let _arena = crate::eval_arena::enter().unwrap();
        unsafe {
            assert!(read_list("af8", "nan\ninf\n-inf\n").is_ok());
            assert!(read_list("am21xi81y?f8", "1\tnan\n2\t3.5\n").is_ok());
        }
    }

    #[test]
    fn a_list_header_hint_is_for_a_first_row_of_names() {
        let _shm = crate::own_test_registry();
        let _arena = crate::eval_arena::enter().unwrap();
        unsafe {
            refused_at(read_list("am21ni81ss", "n\ts\n1\ta\n"), &["line 1", "column-name header"]);
            match read_list("am21ni81ss", "1\ta\nx\tb\n") {
                Err(e) => assert!(e.contains("line 2") && !e.contains("column-name header"), "{e}"),
                Ok(v) => panic!("expected an error, got {v}"),
            }
        }
    }

    // CLI-24
    #[test]
    fn a_list_refuses_a_first_row_of_the_field_names() {
        let _shm = crate::own_test_registry();
        let _arena = crate::eval_arena::enter().unwrap();
        // record {name :: Str, chrom :: Str}
        let gene = "am24names5chroms";
        unsafe {
            for header in ["name,chrom", "chrom,name", "Chrom, NAME", "chrom\tname", "\"chrom\",\"name\"", "\u{feff}chrom,name"] {
                refused_at(read_list(gene, &format!("{header}\nchr17,tp53\n")), &["line 1", "column-name header", "@form table"]);
            }
            refused_at(read_list(gene, "\nchrom,name\nchr17,tp53\n"), &["line 2", "column-name header"]);
            assert_eq!(read_list(gene, "name,tp53\n").unwrap(), "[{\"name\":\"name\",\"chrom\":\"tp53\"}]");
            assert_eq!(read_list(gene, "name,name\n").unwrap(), "[{\"name\":\"name\",\"chrom\":\"name\"}]");
            assert_eq!(read_list(gene, "tp53,chr17\nname,chrom\n").unwrap(),
                "[{\"name\":\"tp53\",\"chrom\":\"chr17\"},{\"name\":\"name\",\"chrom\":\"chrom\"}]");
            assert_eq!(read_list(gene, "{\"name\":\"name\",\"chrom\":\"chrom\"}\n").unwrap(), "[{\"name\":\"name\",\"chrom\":\"chrom\"}]");
        }
    }

    #[test]
    fn a_list_row_may_open_with_a_bracket() {
        let _shm = crate::own_test_registry();
        let _arena = crate::eval_arena::enter().unwrap();
        unsafe {
            assert_eq!(read_list("at2si8", "[draft] intro\t5\n").unwrap(), "[[\"[draft] intro\",5]]");
            assert_eq!(read_list("am21ni81ss", " \n1,a\n2,b\n").unwrap(), "[{\"n\":1,\"s\":\"a\"},{\"n\":2,\"s\":\"b\"}]");
        }
    }

    #[test]
    fn a_list_header_hint_is_not_given_for_values() {
        let _shm = crate::own_test_registry();
        let _arena = crate::eval_arena::enter().unwrap();
        unsafe {
            match read_list("am24names1wf8", "a,inf\nb,zz\n") {
                Err(e) => assert!(e.contains("line 2") && e.contains("of type Real") && !e.contains("column-name header"), "{e}"),
                Ok(v) => panic!("expected an error, got {v}"),
            }
            match read_list("am31ss1wf82okb", "a,nan,maybe\n") {
                Err(e) => assert!(e.contains("field `ok`") && !e.contains("column-name header"), "{e}"),
                Ok(v) => panic!("expected an error, got {v}"),
            }
        }
    }
}
