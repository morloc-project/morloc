//! FFI shims between the nexus stdio server and libmorloc.so.
//!
//! The stdio server runs inside the nexus binary but needs to touch
//! runtime state (the SHM slot registry, the SHM allocator). These
//! thin wrappers translate between the server's Rust types and the
//! libmorloc.so C ABI.

use std::os::raw::{c_char, c_void};

use morloc_runtime_types::cschema::CSchema;
use morloc_runtime_types::schema::{SchemaRoot, SerialType};
use std::sync::Arc;
use morloc_runtime_types::packet::PKT_HEADER_SIZE;

use crate::sys::{
    abs2rel, mlc_materialize_own_subpacket_from_bytes, mlc_materialize_subpacket_from_bytes,
    mlc_stdio_build_stream_header,
    mlc_stdio_slot_kind, mlc_stdio_slot_schema, mlc_write_raw_subpacket, print_voidstar_jsonl,
    print_voidstar_raw_batches, shfree, shmalloc, voidstar_to_written_json,
};

fn take_err(errmsg: *mut c_char) -> String {
    if errmsg.is_null() {
        return "unknown error (no errmsg from libmorloc.so)".into();
    }
    unsafe {
        let msg = std::ffi::CStr::from_ptr(errmsg).to_string_lossy().into_owned();
        libc::free(errmsg as *mut c_void);
        msg
    }
}

/// Return the stdio_kind (`STDIO_KIND_STDIN` / STDOUT / STDERR) for a
/// stdio-bound handle, or `Ok(None)` if the handle isn't stdio-bound.
pub unsafe fn stdio_kind_of(handle: i64) -> Result<Option<u8>, String> {
    let mut kind: u8 = 0;
    let mut err: *mut c_char = std::ptr::null_mut();
    let rc = mlc_stdio_slot_kind(handle, &mut kind, &mut err);
    if rc == 0 {
        Ok(Some(kind))
    } else if rc == -1 {
        // Convention: -1 means "not a stdio slot" (no error emitted).
        if !err.is_null() { libc::free(err as *mut c_void); }
        Ok(None)
    } else {
        Err(take_err(err))
    }
}

/// Fetch the slot's cached element schema string. Used at stdin
/// read time to compare against the SCHEMA_STRING metadata block
/// carried in the incoming stream-file header, so a program that
/// opens `@stdin :: IStream Int` fails loudly when the upstream
/// wrote an `IStream Str`.
pub unsafe fn stdio_slot_schema(handle: i64) -> Result<String, String> {
    let mut buf: *mut c_char = std::ptr::null_mut();
    let mut err: *mut c_char = std::ptr::null_mut();
    let rc = mlc_stdio_slot_schema(handle, &mut buf, &mut err);
    if rc != 0 || buf.is_null() {
        return Err(take_err(err));
    }
    let s = std::ffi::CStr::from_ptr(buf).to_string_lossy().into_owned();
    libc::free(buf as *mut c_void);
    Ok(s)
}

/// Emit the `MORLOC_STREAM_PACKET` prefix for the given stdio slot to
/// `fd`. Used lazily on the first write per slot.
pub unsafe fn write_stream_header_for_slot(fd: i32, handle: i64) -> Result<u64, WriteError> {
    let mut buf: *mut u8 = std::ptr::null_mut();
    let mut len: usize = 0;
    let mut err: *mut c_char = std::ptr::null_mut();
    let rc = mlc_stdio_build_stream_header(handle, &mut buf, &mut len, &mut err);
    if rc != 0 || buf.is_null() {
        return Err(WriteError::Other(take_err(err)));
    }
    let slice = std::slice::from_raw_parts(buf, len);
    let r = write_all_fd(fd, slice);
    libc::free(buf as *mut c_void);
    r.map(|()| len as u64)
}

/// Read a packet into a fresh SHM block: `prefix`, then `rest` more bytes
/// that `fill` reads in place (`Ok(false)`: input ended first). Returns
/// `(relptr, size)` for hand-off to the pool via the socket response; on
/// any error the block is freed.
pub unsafe fn read_into_shm(
    prefix: &[u8],
    rest: usize,
    fill: impl FnOnce(&mut [u8]) -> Result<bool, String>,
    short: &str,
) -> Result<(i64, u64), String> {
    let total = prefix
        .len()
        .checked_add(rest)
        .ok_or_else(|| "stdin packet size overflow".to_string())?;
    let mut err: *mut c_char = std::ptr::null_mut();
    let abs = shmalloc(total, &mut err);
    if abs.is_null() {
        return Err(take_err(err));
    }
    let block = std::slice::from_raw_parts_mut(abs as *mut u8, total);
    block[..prefix.len()].copy_from_slice(prefix);
    let r = match fill(&mut block[prefix.len()..]) {
        Ok(true) => {
            let rel = abs2rel(abs, &mut err);
            if rel < 0 { Err(take_err(err)) } else { Ok((rel as i64, total as u64)) }
        }
        Ok(false) => Err(short.to_string()),
        Err(e) => Err(e),
    };
    if r.is_err() {
        let mut ferr: *mut c_char = std::ptr::null_mut();
        if !shfree(abs, &mut ferr) {
            drop(take_err(ferr));
        }
    }
    r
}

/// Error from a stdout/stderr write. `BrokenPipe` is the `<IO>` condition
/// the downstream consumer closing the pipe (`EPIPE`); the nexus must not
/// let `@catch` swallow it. `Other` carries every non-pipe failure. A
/// `String` converts to `Other` so the transcoding helpers (whose schema
/// / render steps produce `String` errors) compose with `?` into a
/// `Result<_, WriteError>` without per-call mapping.
#[derive(Debug)]
pub(crate) enum WriteError {
    BrokenPipe,
    Other(String),
}

impl From<String> for WriteError {
    fn from(s: String) -> Self { WriteError::Other(s) }
}

/// One frame from the custodian (a sub-packet or a footer), as the parts
/// whose concatenation it is (SLOT-16).
#[derive(Clone, Copy)]
pub struct Frame<'a>(pub &'a [&'a [u8]]);

impl<'a> Frame<'a> {
    pub fn len(&self) -> usize {
        self.0.iter().map(|p| p.len()).sum()
    }

    /// The first 32 bytes, the packet header.
    pub fn header(&self) -> Option<[u8; PKT_HEADER_SIZE]> {
        let mut h = [0u8; PKT_HEADER_SIZE];
        let mut at = 0;
        for p in self.0 {
            let n = p.len().min(PKT_HEADER_SIZE - at);
            h[at..at + n].copy_from_slice(&p[..n]);
            at += n;
            if at == PKT_HEADER_SIZE {
                return Some(h);
            }
        }
        None
    }

    /// The frame as one slice, copied only when it has several parts.
    pub fn joined(&self) -> std::borrow::Cow<'a, [u8]> {
        match self.0 {
            [] => std::borrow::Cow::Borrowed(&[]),
            [one] => std::borrow::Cow::Borrowed(one),
            parts => std::borrow::Cow::Owned(parts.concat()),
        }
    }
}

fn write_all_fd(fd: i32, bytes: &[u8]) -> Result<(), WriteError> {
    write_parts_fd(fd, &[bytes])
}

fn write_parts_fd(fd: i32, parts: &[&[u8]]) -> Result<(), WriteError> {
    writev_all_with(fd, parts, |iov| unsafe { libc::writev(fd, iov.as_ptr(), iov.len() as i32) })
}

/// Write every part in order through `write`, which returns as `writev`
/// does, resuming after a short write.
fn writev_all_with(
    fd: i32,
    parts: &[&[u8]],
    mut write: impl FnMut(&[libc::iovec]) -> isize,
) -> Result<(), WriteError> {
    const MAX_IOV: usize = 64;
    // Darwin refuses a writev of more than INT_MAX bytes.
    const MAX_BYTES: usize = 1 << 30;
    let mut i = 0;
    let mut skip = 0usize;
    let mut iov: Vec<libc::iovec> = Vec::with_capacity(parts.len().min(MAX_IOV));
    loop {
        while i < parts.len() && parts[i].len() == skip {
            i += 1;
            skip = 0;
        }
        if i == parts.len() {
            return Ok(());
        }
        iov.clear();
        let mut total = 0usize;
        for (k, p) in parts[i..].iter().take(MAX_IOV).enumerate() {
            let p = if k == 0 { &p[skip..] } else { p };
            let take = p.len().min(MAX_BYTES - total);
            iov.push(libc::iovec { iov_base: p.as_ptr() as *mut c_void, iov_len: take });
            total += take;
            if total == MAX_BYTES {
                break;
            }
        }
        let n = write(&iov);
        if n < 0 {
            let e = std::io::Error::last_os_error();
            if e.raw_os_error() == Some(libc::EINTR) { continue; }
            if e.raw_os_error() == Some(libc::EPIPE) {
                return Err(WriteError::BrokenPipe);
            }
            return Err(WriteError::Other(format!("write(fd {}): {}", fd, e)));
        }
        if n == 0 {
            return Err(WriteError::Other(format!("write(fd {}) returned 0", fd)));
        }
        let mut n = n as usize;
        while n > 0 {
            let left = parts[i].len() - skip;
            if n < left {
                skip += n;
                break;
            }
            n -= left;
            i += 1;
            skip = 0;
        }
    }
}

/// Write raw bytes to `fd`. Public wrapper over the internal writer for
/// the transcoding paths (JSON brackets, footer pass-through).
pub unsafe fn write_bytes_to_fd(fd: i32, bytes: &[u8]) -> Result<(), WriteError> {
    write_all_fd(fd, bytes)
}

/// Write a frame's parts to `fd`, in order, without joining them.
pub unsafe fn write_frame_to_fd(fd: i32, frame: Frame<'_>) -> Result<(), WriteError> {
    write_parts_fd(fd, frame.0)
}

//
// When a command streams through `@stdout`, each sub-packet arrives here
// as a self-contained voidstar `MORLOC_DATA_PACKET` in SHM. Instead of
// appending the raw stream bytes to fd 1, we re-encode per the nexus's
// `-f` output format so streamed output honours `-f`/`-z` exactly like a
// returned value.

/// RAII guard for an SHM voidstar we own; `Drop` calls `shfree`. Mirrors
/// `view.rs::ShmVoidstarGuard`. Each transcoded sub-packet frees its
/// materialised voidstar before the next arrives, so a long stream holds
/// at most one sub-packet's value in SHM at a time.
struct ShmVoidstar(*mut c_void);

impl Drop for ShmVoidstar {
    fn drop(&mut self) {
        if !self.0.is_null() {
            let mut err: *mut c_char = std::ptr::null_mut();
            unsafe { shfree(self.0, &mut err); }
            if !err.is_null() {
                unsafe { libc::free(err as *mut c_void); }
            }
            self.0 = std::ptr::null_mut();
        }
    }
}

/// The value + element `CSchema` pair of the stream's `[T]` root needed
/// by the renderers; the element is a child of the value. Streams are
/// list-shaped, so the root must be an `Array` with one parameter.
fn build_value_and_elem_cschema(root: &Arc<SchemaRoot>) -> Result<(*mut CSchema, *mut CSchema), String> {
    let value_schema = root.tree();
    if value_schema.serial_type != SerialType::Array || value_schema.parameters.is_empty() {
        return Err(format!(
            "streamed stdout output requires list-shaped data, but the \
             stream schema '{}' is not a list",
            root.text(),
        ));
    }
    let value_c = CSchema::from_root(root);
    // SAFETY: an Array mirror has its one parameter.
    let elem_c = unsafe { *(*value_c).parameters };
    Ok((value_c, elem_c))
}

/// Materialise a sub-packet into an SHM voidstar guarded for cleanup,
/// alongside the value/element `CSchema` pair. The voidstar is freed when
/// the guard drops and the pair by `free_cschemas` of the value.
/// Who wrote a sub-packet: this program's pools, or something outside it,
/// whose data is checked as input (DIM-3).
#[derive(Clone, Copy)]
pub enum Origin {
    Program,
    Outside,
}

unsafe fn materialize(
    bytes: &[u8],
    root: &Arc<SchemaRoot>,
    origin: Origin,
) -> Result<(ShmVoidstar, *mut CSchema, *mut CSchema), String> {
    let (value_c, elem_c) = build_value_and_elem_cschema(root)?;
    let mut err: *mut c_char = std::ptr::null_mut();
    let load = match origin {
        Origin::Program => mlc_materialize_own_subpacket_from_bytes,
        Origin::Outside => mlc_materialize_subpacket_from_bytes,
    };
    let vs = load(bytes.as_ptr(), bytes.len() as u64, elem_c, &mut err);
    if vs.is_null() {
        CSchema::free(value_c);
        return Err(format!("materialise sub-packet: {}", take_err(err)));
    }
    Ok((ShmVoidstar(vs), value_c, elem_c))
}

unsafe fn free_cschemas(value_c: *mut CSchema) {
    CSchema::free(value_c);
}

/// Materialise a sub-packet and emit it via `render` (a `print_voidstar_*`
/// FFI), labelling any error with `what`. Shared by the jsonl and raw stream
/// emitters, which differ only in the renderer and the label.
unsafe fn emit_subpacket_with(
    bytes: &[u8],
    root: &Arc<SchemaRoot>,
    what: &str,
    render: impl FnOnce(*const c_void, *const CSchema, *mut *mut c_char) -> i32,
) -> Result<(), WriteError> {
    let (vs, value_c, _) = materialize(bytes, root, Origin::Program)?;
    let mut err: *mut c_char = std::ptr::null_mut();
    let rc = render(vs.0, value_c, &mut err);
    free_cschemas(value_c);
    drop(vs);
    // The print_voidstar_* renderers return PRINT_RESULT_PIPE_CLOSED on a
    // broken pipe (json_ffi), which must surface as BrokenPipe rather than
    // a generic error so @catch cannot swallow it.
    if rc == morloc_runtime_types::PRINT_RESULT_PIPE_CLOSED {
        return Err(WriteError::BrokenPipe);
    }
    if rc != 0 {
        return Err(WriteError::Other(format!("{}: {}", what, take_err(err))));
    }
    Ok(())
}

/// Emit one sub-packet as JSON lines to fd 1 (constant memory), with the
/// writer schema `writer` (WIRE-13) when there is one.
pub unsafe fn emit_subpacket_jsonl(bytes: &[u8], root: &Arc<SchemaRoot>, writer: Option<&std::ffi::CStr>) -> Result<(), WriteError> {
    let writer = writer.map_or(std::ptr::null(), |w| w.as_ptr());
    emit_subpacket_with(bytes, root, "jsonl emit", |v, s, e| print_voidstar_jsonl(v, s, writer, e))
}

/// Emit one sub-packet of render results verbatim to fd 1 (the `-f raw`
/// format for `render` handlers). `head_len` is the length of its header
/// and metadata.
pub unsafe fn emit_subpacket_raw(frame: Frame<'_>, head_len: usize, root: &Arc<SchemaRoot>) -> Result<(), WriteError> {
    use std::io::Write;
    let mut out = std::io::stdout().lock();
    if let Err(e) = out.flush() {
        return Err(if e.kind() == std::io::ErrorKind::BrokenPipe { WriteError::BrokenPipe } else { WriteError::Other(format!("raw emit: {e}")) });
    }
    let joined;
    let (head, payload) = match frame.0 {
        [head, payload, ..] if head.len() == head_len => (*head, *payload),
        _ => {
            joined = frame.joined();
            if joined.len() < head_len {
                return Err(WriteError::Other("raw emit: a sub-packet is shorter than its header".into()));
            }
            joined.split_at(head_len)
        }
    };
    let mut err: *mut c_char = std::ptr::null_mut();
    match mlc_write_raw_subpacket(
        head.as_ptr(), head.len() as u64, payload.as_ptr(), payload.len() as u64, libc::STDOUT_FILENO, &mut err,
    ) {
        morloc_runtime_types::RAW_WRITTEN => Ok(()),
        morloc_runtime_types::RAW_PIPE_CLOSED => Err(WriteError::BrokenPipe),
        morloc_runtime_types::RAW_NOT_HANDLED => {
            drop(out);
            emit_subpacket_with(&frame.joined(), root, "raw emit", |v, s, e| print_voidstar_raw_batches(v, s, e))
        }
        _ => Err(WriteError::Other(format!("raw emit: {}", take_err(err)))),
    }
}

/// A sub-packet's `[T]` rendered as JSON, held in the runtime's malloc'd
/// string; `inner` is the comma-joined element body with the outer `[` /
/// `]` stripped, so the caller can splice it into a single streamed JSON
/// array across sub-packets.
pub struct JsonInner {
    ptr: *mut c_char,
    body: std::ops::Range<usize>,
}

impl JsonInner {
    pub fn inner(&self) -> &[u8] {
        // SAFETY: `body` lies within the string `ptr` holds.
        unsafe {
            std::slice::from_raw_parts((self.ptr as *const u8).add(self.body.start), self.body.len())
        }
    }
}

impl Drop for JsonInner {
    fn drop(&mut self) {
        unsafe { libc::free(self.ptr as *mut c_void) };
    }
}

/// How the JSON of a stream's frames joins into the JSON of its value: a
/// list's elements inside one array, an alphabet sequence's symbols inside
/// one string (WIRE-14).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Framing {
    pub open: &'static [u8],
    pub sep: &'static [u8],
    pub close: &'static [u8],
}

impl Framing {
    /// The framing of a stream whose value has the schema `value`.
    pub fn of(value: &morloc_runtime_types::schema::Schema) -> Framing {
        use morloc_runtime_types::schema::SerialType;
        let symbols = value.serial_type == SerialType::Array
            && value.parameters.first().is_some_and(|e| e.serial_type == SerialType::Alphabet);
        if symbols {
            Framing { open: b"\"", sep: b"", close: b"\"" }
        } else {
            Framing { open: b"[", sep: b",", close: b"]" }
        }
    }
}

/// The byte range of a rendered frame's body: the text between the outer
/// brackets of an array, whitespace-trimmed, or between the quotes of a
/// string when `framing` joins strings.
fn json_frame_body(s: &str, framing: Framing) -> Result<std::ops::Range<usize>, String> {
    let trimmed = s.trim();
    if framing.open == b"\"" {
        if !(trimmed.len() >= 2 && trimmed.starts_with('"') && trimmed.ends_with('"')) {
            return Err(format!("streamed JSON sub-packet did not render as a string (got `{}`)", trimmed));
        }
        let start = trimmed.as_ptr() as usize - s.as_ptr() as usize + 1;
        return Ok(start..start + trimmed.len() - 2);
    }
    json_array_body(s)
}

/// The byte range of a rendered JSON array's element body: the text
/// between its outer brackets, whitespace-trimmed.
fn json_array_body(s: &str) -> Result<std::ops::Range<usize>, String> {
    let trimmed = s.trim();
    if !trimmed.starts_with('[') || !trimmed.ends_with(']') {
        return Err(format!(
            "streamed JSON sub-packet did not render as an array (got `{}`)",
            trimmed,
        ));
    }
    let body = trimmed[1..trimmed.len() - 1].trim();
    let start = body.as_ptr() as usize - s.as_ptr() as usize;
    Ok(start..start + body.len())
}

/// Render one sub-packet's `[T]` as JSON, with the writer schema `writer`
/// (WIRE-13) when there is one; empty `inner` for an empty sub-packet.
pub unsafe fn subpacket_json_inner(bytes: &[u8], root: &Arc<SchemaRoot>, origin: Origin, writer: Option<&std::ffi::CStr>) -> Result<JsonInner, String> {
    let framing = Framing::of(root.tree());
    let (vs, value_c, _) = materialize(bytes, root, origin)?;
    let mut err: *mut c_char = std::ptr::null_mut();
    let s_ptr = voidstar_to_written_json(vs.0, value_c, writer.map_or(std::ptr::null(), |w| w.as_ptr()), &mut err);
    free_cschemas(value_c);
    drop(vs);
    if s_ptr.is_null() {
        return Err(format!("json render: {}", take_err(err)));
    }
    let mut out = JsonInner { ptr: s_ptr, body: 0..0 };
    let s = std::ffi::CStr::from_ptr(s_ptr)
        .to_str()
        .map_err(|e| format!("json render: output is not valid UTF-8 (byte {})", e.valid_up_to()))?;
    out.body = json_frame_body(s, framing)?;
    Ok(out)
}

#[cfg(test)]
mod framing_tests {
    use super::{json_frame_body, Framing};
    use morloc_runtime_types::schema::parse_schema;

    #[test]
    fn a_symbol_stream_joins_its_frames_in_one_string() {
        let text = Framing::of(&parse_schema("aA4ACGT").unwrap());
        let list = Framing::of(&parse_schema("ai4").unwrap());
        assert_eq!(Framing::of(&parse_schema("aaA4ACGT").unwrap()), list);
        let s = r#"  "AC\u0000"  "#;
        assert_eq!(&s[json_frame_body(s, text).unwrap()], r#"AC\u0000"#);
        let empty = "\"\"";
        assert_eq!(&empty[json_frame_body(empty, text).unwrap()], "");
        assert!(json_frame_body("[1]", text).is_err());
        assert!(json_frame_body(r#""AQ==""#, list).is_err());
    }
}

#[cfg(test)]
mod json_array_body_tests {
    use super::json_array_body;

    fn copied(s: &str) -> String {
        let trimmed = s.trim();
        trimmed[1..trimmed.len() - 1].trim().to_string()
    }

    #[test]
    fn the_body_slice_matches_the_trimmed_copy() {
        for s in ["[]", "[1,2,3]", " [ 1 , 2 ]\n", "[\"a\",\"b\"]", "\t[[1],[2]] ", "[ ]", "[\"\u{e9}\"]"] {
            let r = json_array_body(s).unwrap();
            assert_eq!(&s[r], copied(s), "input {s:?}");
        }
    }

    #[test]
    fn a_non_array_is_refused() {
        for s in ["", "1", "\"x\"", "[1", "1]", "{}"] {
            assert!(json_array_body(s).is_err(), "input {s:?}");
        }
    }
}

#[cfg(test)]
mod frame_write_tests {
    use super::{write_frame_to_fd, writev_all_with, Frame, WriteError, PKT_HEADER_SIZE};

    fn set_errno(e: i32) {
        #[cfg(target_os = "linux")]
        unsafe { *libc::__errno_location() = e };
        #[cfg(target_os = "macos")]
        unsafe { *libc::__error() = e };
    }

    fn sample() -> (Vec<u8>, Vec<u8>, Vec<u8>) {
        let head: Vec<u8> = (0..72u8).collect();
        let payload: Vec<u8> = (0..200_003u32).map(|i| (i * 7 % 251) as u8).collect();
        (head, payload, vec![0u8; 5])
    }

    fn read_all(fd: i32) -> Vec<u8> {
        let mut got = Vec::new();
        let mut buf = [0u8; 65536];
        loop {
            let n = unsafe { libc::read(fd, buf.as_mut_ptr() as *mut libc::c_void, buf.len()) };
            if n <= 0 {
                break;
            }
            got.extend_from_slice(&buf[..n as usize]);
        }
        got
    }

    #[test]
    fn a_frame_written_in_parts_is_the_joined_frame() {
        let (head, payload, pad) = sample();
        let joined = [&head[..], &payload, &pad].concat();
        for parts in [
            vec![&head[..], &payload[..], &pad[..]],
            vec![&head[..], &payload[..], &[][..]],
            vec![&joined[..]],
            vec![&[][..], &joined[..10], &[][..], &joined[10..]],
        ] {
            let want: Vec<u8> = parts.concat();
            let frame = Frame(&parts);
            assert_eq!(frame.len(), want.len());
            assert_eq!(&frame.header().unwrap()[..], &want[..PKT_HEADER_SIZE]);
            assert!(frame.joined() == want);
            let mut fds = [0i32; 2];
            assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0);
            let reader = fds[0];
            let t = std::thread::spawn(move || read_all(reader));
            unsafe { write_frame_to_fd(fds[1], frame) }.unwrap();
            unsafe { libc::close(fds[1]) };
            let got = t.join().unwrap();
            unsafe { libc::close(fds[0]) };
            assert!(got == want, "the bytes written differ from the joined frame");
        }
        assert!(Frame(&[&head[..20], &head[20..31]]).header().is_none());
        assert!(matches!(Frame(&[&joined[..]]).joined(), std::borrow::Cow::Borrowed(_)));
    }

    #[test]
    fn short_writes_and_interrupts_resume_where_they_stopped() {
        let (head, payload, pad) = sample();
        let parts: Vec<&[u8]> = vec![&head, &[], &payload, &pad];
        let want = parts.concat();
        for cap in [1usize, 3, 71, 72, 73, 4096, 1 << 20] {
            let mut got = Vec::new();
            let mut calls = 0;
            writev_all_with(-1, &parts, |iov| {
                calls += 1;
                if calls % 3 == 0 {
                    set_errno(libc::EINTR);
                    return -1;
                }
                let mut left = cap;
                for v in iov {
                    let n = v.iov_len.min(left);
                    got.extend_from_slice(unsafe { std::slice::from_raw_parts(v.iov_base as *const u8, n) });
                    left -= n;
                    if left == 0 {
                        break;
                    }
                }
                (cap - left) as isize
            })
            .unwrap();
            assert!(got == want, "cap {cap}: the bytes written differ from the parts");
        }
    }

    #[test]
    fn a_closed_reader_is_a_broken_pipe_and_a_stuck_writer_an_error() {
        let (head, payload, pad) = sample();
        let mut fds = [0i32; 2];
        assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0);
        unsafe { libc::close(fds[0]) };
        let r = unsafe { write_frame_to_fd(fds[1], Frame(&[&head, &payload, &pad])) };
        unsafe { libc::close(fds[1]) };
        assert!(matches!(r, Err(WriteError::BrokenPipe)), "{r:?}");
        let r = writev_all_with(-1, &[&head[..]], |_| 0);
        assert!(matches!(r, Err(WriteError::Other(_))), "{r:?}");
        let r = writev_all_with(-1, &[&head[..]], |_| {
            set_errno(libc::EIO);
            -1
        });
        assert!(matches!(r, Err(WriteError::Other(_))), "{r:?}");
    }
}
