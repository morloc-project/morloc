//! Nexus-side stdio RPC server.
//!
//! The nexus is the sole owner of fd 0/1/2. Pools reach it over a Unix
//! socket exported via `_MORLOC_NEXUS_STDIO_SOCK`; the opcodes and status
//! bytes are in `morloc_runtime_types::stdio_proto`. Bytes never travel over
//! the socket in bulk: sub-packets ride in shared memory and only a `RelPtr`
//! moves.
//!
//! Written stdout and stderr streams do not use the socket: the custodian
//! hands each sub-packet to `stdio_sink` (SLOT-16).

use std::io::Read;
use std::os::unix::net::{UnixListener, UnixStream};
use std::sync::{Arc, Mutex};

use morloc_runtime_types::schema::{schemas_equivalent, SchemaRoot};

use morloc_runtime_types::packet::{PacketHeader, StreamDiag, SubpacketEntry, PKT_HEADER_SIZE};
use morloc_runtime_types::stdio_proto::{
    read_handle, Reply, Spawn, OP_NEXT_STDIO, OP_SPAWN, OP_OPEN_STREAM, OP_ADOPT_STREAM,
    STDIO_KIND_STDOUT, STDIO_KIND_STDERR,
};

use crate::dispatch::OutputFormat;

/// State for one stdio kind. Serialises access to the underlying fd,
/// tracks whether the stream-packet header has been consumed (stdin) /
/// emitted (stdout / stderr), and (stdout `-f json` only) whether the
/// opening `[` and any array element have been written.
struct StdioSlot {
    fd: i32,
    header_done: bool,
    json_open: bool,
    json_any: bool,
    // stdin lone-DATA support: when stdin carries a single morloc DATA
    // packet (not a stream), its already-read [header][metadata] bytes are
    // buffered here (a pipe can't be rewound) and emitted as one batch;
    // `single_data` marks that the stream ends after that one packet.
    pending_prefix: Option<Vec<u8>>,
    single_data: bool,
    // stdin: the stream reached its footer, so every later read is its end.
    ended: bool,
    // stdout in one-shot CLI mode: every `@stdout` open in the run writes to
    // one logical stream. The packet formats write the header once, drop
    // each pool footer, and write one final footer at `finish_stdout`; these
    // fields carry what that footer needs. `bytes_out` is the offset of the
    // next byte written; `pending` holds the offsets of the sub-packets
    // written since the last pool footer, whose element counts arrive in
    // that footer's index.
    bytes_out: u64,
    pending: Vec<u64>,
    entries: Vec<SubpacketEntry>,
    diag: Option<StreamDiag>,
    // The root of the stream's first open, which every later open must mean.
    schema: Option<Arc<SchemaRoot>>,
    // The handle last written or read through this slot and its root.
    opened: Option<(i64, Arc<SchemaRoot>)>,
    // The handle and schema entry of the last sub-packet found to mean
    // that handle's type.
    checked: Option<(i64, Vec<u8>)>,
}

impl StdioSlot {
    const fn new(fd: i32) -> Self {
        StdioSlot {
            fd, header_done: false, json_open: false, json_any: false,
            pending_prefix: None, single_data: false, ended: false,
            bytes_out: 0, pending: Vec::new(), entries: Vec::new(),
            diag: None, schema: None, opened: None, checked: None,
        }
    }
}

static STDIN_SLOT:  Mutex<StdioSlot> = Mutex::new(StdioSlot::new(0));
static STDOUT_SLOT: Mutex<StdioSlot> = Mutex::new(StdioSlot::new(1));
static STDERR_SLOT: Mutex<StdioSlot> = Mutex::new(StdioSlot::new(2));
/// The stage of a multi-output run saves the stdout stream here, as a
/// packet stream, whether or not stdout also gets it (see `stage`).
static STAGE_SLOT: Mutex<StdioSlot> = Mutex::new(StdioSlot::new(-1));
/// The batch schema of the staged stream, for the header of a stream the
/// command never opened.
static STAGE_SCHEMA: Mutex<Option<Arc<SchemaRoot>>> = Mutex::new(None);
/// Stdout closed downstream while the stage went on saving the stream; the
/// run then ends with the broken-pipe status once staging completes.
static STAGE_STDOUT_BROKEN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Where the run's stdout stream goes. A stage saves the stream of a
/// streaming command -- its output -- and writes it to stdout only when
/// stdout wants the command's own output (`stage::stdout_on`). Every other
/// stream, such as what a command that returns a value writes along the
/// way, goes to stdout directly, as in any run.
#[derive(Clone, Copy, PartialEq)]
enum StdoutRoute {
    Direct,
    Save,
}

static STDOUT_ROUTE: Mutex<StdoutRoute> = Mutex::new(StdoutRoute::Direct);

fn stdout_route() -> StdoutRoute {
    STDOUT_ROUTE.lock().map(|g| *g).unwrap_or(StdoutRoute::Direct)
}

/// Save the stdout stream to `fd` (see `stage`). `schema` is the batch
/// schema, used when the command streams nothing.
pub fn save_stdout_stream(fd: i32, schema: Option<Arc<SchemaRoot>>) {
    if let Ok(mut g) = STAGE_SLOT.lock() {
        g.fd = fd;
    }
    if let Ok(mut g) = STAGE_SCHEMA.lock() {
        *g = schema;
    }
    if let Ok(mut g) = STDOUT_ROUTE.lock() {
        *g = StdoutRoute::Save;
    }
}

/// Whether stdout broke while the stage kept saving.
pub fn stage_stdout_broken() -> bool {
    STAGE_STDOUT_BROKEN.load(std::sync::atomic::Ordering::Acquire)
}

static NEXUS_PID: std::sync::atomic::AtomicI32 =
    std::sync::atomic::AtomicI32::new(0);

/// True when the nexus is a persistent daemon serving many client calls.
/// A downstream pipe close then fails only the current call (the daemon
/// must keep serving); in one-shot CLI mode it instead exits 141 like any
/// Unix producer in a `... | head` pipeline. Set once at server start.
static DAEMON_MODE: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Render configuration for streamed stdout, captured from the nexus
/// `NexusConfig` at server start. Streamed `@stdout` output is
/// re-encoded per `format` so it honours `-f` exactly like a returned
/// value. Compression is not applied here: the pool compresses each
/// sub-packet at the level the nexus records for the format (SLOT-33), and
/// the packet formats pass the bytes through so the footer's sub-packet
/// index stays true. stderr is unaffected (it stays raw stream-packet
/// framing).
#[derive(Clone)]
struct RenderCfg {
    format: OutputFormat,
    /// The writer schema (WIRE-13) of the stream's batches.
    writer: Option<Arc<std::ffi::CString>>,
}

// Mutable (not OnceLock) because a `render` terminal flag is resolved AFTER
// `start` runs, and must retarget streamed stdout to the raw format before the
// pool begins streaming (which happens later still, during dispatch).
static RENDER_CFG: Mutex<RenderCfg> =
    Mutex::new(RenderCfg { format: OutputFormat::Json, writer: None });

fn render_cfg() -> RenderCfg {
    RENDER_CFG
        .lock()
        .map(|g| g.clone())
        .unwrap_or(RenderCfg { format: OutputFormat::Json, writer: None })
}

/// Retarget the streamed-stdout output format. Used by the dispatcher to
/// force `raw` when a `render` terminal flag is chosen (see phase2/main).
pub fn set_output_format(format: OutputFormat) {
    if let Ok(mut g) = RENDER_CFG.lock() {
        g.format = format;
    }
}

/// Write the stream's batches with the writer schema `writer` (WIRE-13).
pub fn set_stream_writer(writer: Option<&str>) -> Result<(), String> {
    let writer = match writer {
        Some(w) => Some(Arc::new(std::ffi::CString::new(w).map_err(|_| "the stream's writer schema holds a NUL byte".to_string())?)),
        None => None,
    };
    if let Ok(mut g) = RENDER_CFG.lock() {
        g.writer = writer;
    }
    Ok(())
}

/// The format streamed stdout is written in now.
pub(crate) fn output_format() -> OutputFormat {
    render_cfg().format
}

pub(crate) fn format_name(f: OutputFormat) -> &'static str {
    match f {
        OutputFormat::Json => "json",
        OutputFormat::Jsonl => "jsonl",
        OutputFormat::VoidStar => "voidstar",
        OutputFormat::Packet => "packet",
        OutputFormat::Arrow => "arrow",
        OutputFormat::Parquet => "parquet",
        OutputFormat::Csv => "csv",
        OutputFormat::Tsv => "tsv",
        OutputFormat::Raw | OutputFormat::RawValue => "raw",
    }
}

/// `dir`, or a shorter name for it when a socket in it could not be bound:
/// a socket's path has a limit of about 100 bytes, and an embedded program's
/// run directory goes where the user says. The short name is this process's,
/// and its forked children's.
fn reachable_dir(dir: &str, longest_name: usize) -> String {
    // SAFETY: an all-zero socket address is a valid one.
    let limit = unsafe { std::mem::zeroed::<libc::sockaddr_un>() }.sun_path.len();
    if !crate::program::is_embedded() || dir.len() + 1 + longest_name < limit {
        return dir.to_string();
    }
    use std::os::unix::fs::OpenOptionsExt;
    use std::os::unix::io::IntoRawFd;
    match std::fs::OpenOptions::new().read(true).custom_flags(libc::O_DIRECTORY).open(dir) {
        Ok(d) if std::path::Path::new("/proc/self/fd").exists() => format!("/proc/self/fd/{}", d.into_raw_fd()),
        _ => dir.to_string(),
    }
}

/// Start the stdio server. Binds a Unix socket in `$TMPDIR`, exports
/// its path via `_MORLOC_NEXUS_STDIO_SOCK`, spawns an accept-loop
/// thread. Idempotent: subsequent calls no-op. SIGPIPE is set to
/// `SIG_IGN` here so a downstream consumer closing the pipe surfaces
/// as `EPIPE` on `write(2)` instead of a nexus signal death.
pub fn start(tmpdir: &str, output_format: OutputFormat, daemon: bool) {
    use std::sync::Once;
    static INIT: Once = Once::new();
    INIT.call_once(|| {
        if let Ok(mut g) = RENDER_CFG.lock() {
            g.format = output_format;
        }
        NEXUS_PID.store(std::process::id() as i32, std::sync::atomic::Ordering::Release);
        set_daemon_mode(daemon);
        crate::custody_host_start();
        unsafe { morloc_custody_set_stdio_sink(stdio_sink as *const std::ffi::c_void) };

        // SIGPIPE ignore. One-liner but easy to miss; without it a
        // `write(1)` to a closed downstream pipe kills the nexus.
        unsafe { libc::signal(libc::SIGPIPE, libc::SIG_IGN); }

        let pid = std::process::id();
        let name = format!("morloc-nexus-stdio-{pid}.sock");
        let path = format!("{}/{name}", reachable_dir(tmpdir, name.len()));
        // Best-effort cleanup of a stale socket from a prior run at
        // the same PID (unlikely but cheap).
        let _ = std::fs::remove_file(&path);
        let listener = match UnixListener::bind(&path) {
            Ok(l) => l,
            Err(e) => {
                eprintln!("stdio_server: failed to bind {}: {}", path, e);
                return;
            }
        };
        // Export to child pools via env.
        crate::process::set_startup_env(morloc_runtime_types::env::NEXUS_STDIO_SOCK.name, &path);
        let socket_path = path.clone();
        std::thread::Builder::new()
            .name("morloc-stdio-server".into())
            .spawn(move || accept_loop(listener, socket_path))
            .expect("failed to spawn stdio server thread");
    });
}

/// Accept loop. Each connection gets its own worker thread; the loop
/// itself does no I/O per-request. Errors on accept are logged and
/// looped over (a transient EMFILE shouldn't kill the server).
fn accept_loop(listener: UnixListener, _socket_path: String) {
    for incoming in listener.incoming() {
        match incoming {
            Ok(stream) => {
                std::thread::Builder::new()
                    .name("morloc-stdio-worker".into())
                    .spawn(move || {
                        // Per-connection: drain requests until the client
                        // closes or errors. A single pool may send many
                        // requests over the same connection to amortise the connect cost.
                        let _ = handle_connection(stream);
                    })
                    .ok();
            }
            Err(e) => crate::mcp::accept_failed("stdio_server", &e),
        }
    }
}

fn handle_connection(mut stream: UnixStream) -> std::io::Result<()> {
    loop {
        assert_nexus_pid();
        let mut op_buf = [0u8; 1];
        if stream.read_exact(&mut op_buf).is_err() {
            return Ok(()); // client closed
        }
        match op_buf[0] {
            OP_NEXT_STDIO => {
                let slot_id = read_handle(&mut stream)?;
                serve_op(&mut stream, |_| Ok(do_next(slot_id)))?;
            }
            OP_OPEN_STREAM => {
                serve_op(&mut stream, do_open_stream)?;
            }
            OP_ADOPT_STREAM => {
                let handle = read_handle(&mut stream)?;
                serve_op(&mut stream, |_| Ok(do_adopt_stream(handle)))?;
            }
            OP_SPAWN => {
                serve_op(&mut stream, do_spawn)?;
            }
            other => {
                Reply::Err(format!("unknown stdio opcode {}", other)).write(&mut stream)?;
                return Ok(());
            }
        }
    }
}

pub(crate) fn set_daemon_mode(daemon: bool) {
    DAEMON_MODE.store(daemon, std::sync::atomic::Ordering::Release);
    unsafe { crate::sys::morloc_custody_one_stderr_stream(!daemon) };
}

use crate::sys::{morloc_shm_user_enter, morloc_shm_user_leave};

struct ShmUser(*mut std::ffi::c_void);

impl Drop for ShmUser {
    fn drop(&mut self) {
        unsafe { morloc_shm_user_leave(self.0) };
    }
}

pub(crate) fn serve_op(
    stream: &mut UnixStream,
    compute: impl FnOnce(&mut UnixStream) -> std::io::Result<Reply>,
) -> std::io::Result<()> {
    // DAEMON-1
    let user = unsafe { morloc_shm_user_enter() };
    if user.is_null() {
        let why = "the daemon is recovering from a pool crash";
        Reply::Err(why.into()).write(stream)?;
        return Err(std::io::Error::other(why));
    }
    let _user = ShmUser(user);
    match morloc_runtime_types::panic::catch(|| compute(stream)) {
        Ok(resp) => resp?.write(stream),
        Err(_) => {
            // PANIC-3
            let _ = Reply::Err("internal error".into()).write(stream);
            let _ = stream.shutdown(std::net::Shutdown::Both);
            if DAEMON_MODE.load(std::sync::atomic::Ordering::Acquire) {
                crate::process::fail_daemon();
            }
            crate::process::end_after_panic();
        }
    }
}

/// Map a stdio-write result to a response, distinguishing a broken pipe
/// (an `<IO>` condition the pool must not swallow with @catch) from a
/// generic write error.
fn write_resp(r: Result<(), crate::stdio_bridge::WriteError>) -> Reply {
    use crate::stdio_bridge::WriteError;
    match r {
        Ok(()) => Reply::Ack,
        Err(WriteError::BrokenPipe) => pipe_closed_resp(),
        Err(WriteError::Other(e)) => Reply::Err(format!("stdio write: {}", e)),
    }
}

/// Response to a downstream pipe close. In one-shot CLI mode the consumer
/// (e.g. `| head`) is gone and there is nothing left to do, so exit fast
/// with the conventional SIGPIPE status (141) after a full teardown --
/// this never returns. In daemon mode the nexus serves other clients, so
/// it returns `PipeClosed` to fail just the current call instead.
fn pipe_closed_resp() -> Reply {
    if !DAEMON_MODE.load(std::sync::atomic::Ordering::Acquire) {
        crate::process::mark_broken_pipe();
        // The stream writer calling this must not run the teardown that
        // stops it.
        static EXITING: std::sync::Once = std::sync::Once::new();
        EXITING.call_once(|| {
            let _ = std::thread::Builder::new()
                .name("morloc-broken-pipe".into())
                .spawn(|| crate::process::exit_broken_pipe());
        });
    }
    Reply::PipeClosed
}

use crate::sys::{morloc_custody_adopt, morloc_custody_open, morloc_custody_set_stdio_sink};

fn take_errmsg(err: *mut std::ffi::c_char) -> String {
    if err.is_null() {
        return "unknown error".into();
    }
    let s = unsafe { std::ffi::CStr::from_ptr(err) }.to_string_lossy().into_owned();
    unsafe { libc::free(err as *mut libc::c_void) };
    s
}

/// `OP_OPEN_STREAM`: open a file `OStream` for a pool (SLOT-10).
fn do_open_stream(stream: &mut UnixStream) -> std::io::Result<Reply> {
    let morloc_runtime_types::stdio_proto::OpenStream { mode, pid, start, call_id, path, schema } =
        morloc_runtime_types::stdio_proto::OpenStream::decode(stream)?;
    let mut err: *mut std::ffi::c_char = std::ptr::null_mut();
    let handle = unsafe {
        morloc_custody_open(mode, path.as_ptr(), path.len(), schema.as_ptr(), schema.len(), pid, start, call_id, &mut err)
    };
    Ok(if handle < 0 { Reply::Err(take_errmsg(err)) } else { Reply::Value(handle, 0) })
}

/// `OP_ADOPT_STREAM`: start writing a pool's stdout or stderr stream (SLOT-16).
fn do_adopt_stream(handle: i64) -> Reply {
    let mut err: *mut std::ffi::c_char = std::ptr::null_mut();
    if unsafe { morloc_custody_adopt(handle, &mut err) } != 0 {
        Reply::Err(take_errmsg(err))
    } else {
        Reply::Value(0, 0)
    }
}

/// The custodian's sink for stdout and stderr streams (SLOT-16).
pub(crate) unsafe extern "C" fn stdio_sink(
    handle: i64,
    iov: *const libc::iovec,
    iovcnt: usize,
    errmsg: *mut *mut std::ffi::c_char,
) -> i32 {
    // SAFETY: SLOT-16: the custodian passes `iovcnt` readable parts.
    let iov = if iovcnt == 0 { &[][..] } else { std::slice::from_raw_parts(iov, iovcnt) };
    let parts: Vec<&[u8]> = iov
        .iter()
        .map(|v| if v.iov_len == 0 { &[][..] } else { std::slice::from_raw_parts(v.iov_base as *const u8, v.iov_len) })
        .collect();
    match do_write(handle, crate::stdio_bridge::Frame(&parts)) {
        Reply::Ack | Reply::Value(..) | Reply::Eof => 0,
        Reply::PipeClosed => 2,
        Reply::Err(m) => {
            if !errmsg.is_null() {
                let c = std::ffi::CString::new(m.replace('\0', " ")).unwrap_or_default();
                *errmsg = libc::strdup(c.as_ptr());
            }
            1
        }
    }
}

/// Handle a `SPAWN` request: start a channel's producer and watch it here,
/// in the process that outlives every pool worker.
fn do_spawn(stream: &mut UnixStream) -> std::io::Result<Reply> {
    use crate::sys::mlc_spawn_watched;
    let Spawn { handle, mid, socket_path: path, packets } = Spawn::decode(stream)?;
    let path = match std::ffi::CString::new(path) {
        Ok(p) => p,
        Err(_) => return Ok(Reply::Err("SPAWN: socket path contains NUL".into())),
    };
    let ptrs: Vec<*const u8> = packets.iter().map(|p| p.as_ptr()).collect();
    let mut err: *mut std::ffi::c_char = std::ptr::null_mut();
    unsafe {
        mlc_spawn_watched(path.as_ptr(), mid, ptrs.as_ptr(), ptrs.len(), handle, &mut err);
        if !err.is_null() {
            let msg = std::ffi::CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut std::ffi::c_void);
            return Ok(Reply::Err(msg));
        }
    }
    Ok(Reply::Ack)
}

fn assert_nexus_pid() {
    let expected = NEXUS_PID.load(std::sync::atomic::Ordering::Acquire);
    let actual = std::process::id() as i32;
    debug_assert_eq!(
        expected, actual,
        "stdio_server handler running in a forked child (expected pid {}, got {})",
        expected, actual,
    );
}

/// Handle a `NEXT_STDIO` request. First call consumes the stream-packet
/// header from stdin (which validates the schema and marks the position
/// of the first sub-packet). Every subsequent call consumes one
/// sub-packet.
///
/// Returns an SHM `RelPtr` pointing at a fresh block that holds the
/// sub-packet bytes (header + metadata + payload as a self-contained
/// `MORLOC_DATA_PACKET`). Caller owns the block and is responsible for
/// `shfree`.
fn do_next(slot_id: i64) -> Reply {
    use morloc_runtime_types::packet::PacketHeader;
    let mut slot = match STDIN_SLOT.lock() {
        Ok(s) => s,
        Err(e) => return Reply::Err(format!("stdin mutex poisoned: {}", e)),
    };
    // First call: sniff the leading 32-byte header and classify the input
    // as a morloc STREAM packet, a lone morloc DATA packet, or foreign
    // (rejected). The declared schema (from the opener's `@open :: IStream
    // T` ascription) is compared against the incoming stream/packet schema
    // so a wrong-typed pipe fails at the boundary instead of mis-decoding.
    if !slot.header_done {
        let expected = match slot_root(&mut slot, slot_id) {
            Ok(r) => r,
            Err(e) => return Reply::Err(format!("NEXT_STDIO schema lookup: {}", e)),
        };
        let mut hdr = [0u8; PKT_HEADER_SIZE];
        match read_fill_fd(slot.fd, &mut hdr) {
            Ok(0)  => return Reply::Eof, // empty stdin: no data is legitimate
            Ok(PKT_HEADER_SIZE) => {}              // full header -> classify below
            Ok(n)  => return Reply::Err(format!(
                "stdin ended after {} byte(s); a morloc packet header is 32. \
                 Whatever writes this pipe is not emitting morloc framing. A \
                 morloc program emits it only when asked, so add `-f packet` \
                 to the command on the writing end. Foreign or truncated \
                 input is not supported on stdin.",
                n,
            )),
            Err(e) => return Reply::Err(e),
        }
        let header = match PacketHeader::from_bytes(&hdr) {
            Ok(h) => h,
            Err(e) if hdr[..4] == morloc_runtime_types::packet::PACKET_MAGIC.to_le_bytes() => {
                return Reply::Err(format!("stdin: {e}"))
            }
            Err(_) => return Reply::Err(
                "stdin is not a morloc packet; expected a morloc data or \
                 stream packet. Foreign formats (JSON, CSV, ...) \
                 are not supported on stdin. A morloc program writes packets \
                 only when asked: add `-f packet` to the command on the \
                 writing end of this pipe.".into(),
            ),
        };
        if header.is_stream() {
            let mut meta = Vec::new();
            if !morloc_runtime_types::net_limits::read_declared(&mut meta, header.offset as u64, |b| read_exact_fd(slot.fd, b)).unwrap_or(false) {
                return Reply::Err("stdin: EOF inside stream metadata block".into());
            }
            if let Err(e) = check_incoming_schema(&meta, &expected, "stdin stream") {
                return Reply::Err(e);
            }
            slot.header_done = true;
            // fall through: read_one_subpacket reads the first sub-packet.
        } else if header.is_data() {
            // Lone DATA packet: the sniffed bytes ARE the (only) sub-packet's
            // header. Read its metadata, validate the schema (the opener's
            // schema is the list `[a]`, so a bare-`a` packet fails the
            // equality check -- this doubles as the list-shape guard), then
            // buffer [header][metadata] and present the whole packet as one
            // batch. A pipe can't be rewound, hence the buffering.
            let meta_len = header.offset as usize;
            let mut prefix = hdr.to_vec();
            if !morloc_runtime_types::net_limits::read_declared(&mut prefix, meta_len as u64, |b| read_exact_fd(slot.fd, b)).unwrap_or(false) {
                return Reply::Err("stdin: EOF inside data-packet metadata".into());
            }
            if let Err(e) = check_incoming_schema(&prefix[PKT_HEADER_SIZE..], &expected, "stdin data packet") {
                return Reply::Err(e);
            }
            slot.pending_prefix = Some(prefix);
            slot.single_data = true;
            slot.header_done = true;
        } else {
            return Reply::Err(
                "stdin morloc packet is neither a data packet nor a stream \
                 packet (a call/ping/footer packet cannot be read as an \
                 input stream)".into(),
            );
        }
    }
    match read_one_subpacket_into_shm(&mut *slot) {
        Ok(Some((relptr, size))) => Reply::Value(relptr, size),
        Ok(None) => Reply::Eof,
        Err(e) => Reply::Err(e),
    }
}

/// The root of the stdio stream `slot_id`, its text read from the slot
/// and parsed once per open (FMT-12).
fn slot_root(slot: &mut StdioSlot, slot_id: i64) -> Result<Arc<SchemaRoot>, String> {
    if let Some((id, root)) = &slot.opened {
        if *id == slot_id {
            return Ok(root.clone());
        }
    }
    let text = unsafe { crate::stdio_bridge::stdio_slot_schema(slot_id) }?;
    let root = SchemaRoot::parse(&text).map_err(|e| format!("the schema of stdio stream {slot_id}: {e}"))?;
    slot.opened = Some((slot_id, root.clone()));
    Ok(root)
}

/// Check that a data sub-packet written to stream `slot_id` means exactly
/// the stream's type (FMT-12). A schema entry already found to is not
/// parsed again.
fn check_subpacket(slot: &mut StdioSlot, slot_id: i64, frame: crate::stdio_bridge::Frame<'_>) -> Result<(), String> {
    let hdr = frame.header().ok_or("a stdout sub-packet is smaller than a packet header")?;
    let header = PacketHeader::from_bytes(&hdr).map_err(|e| e.to_string())?;
    let end = PKT_HEADER_SIZE + header.offset as usize;
    let joined;
    let meta = match frame.0.first() {
        Some(first) if first.len() >= end => &first[PKT_HEADER_SIZE..end],
        _ => {
            joined = frame.joined();
            joined.get(PKT_HEADER_SIZE..end).ok_or("a stdout sub-packet is shorter than its metadata")?
        }
    };
    let entry = morloc_runtime_types::packet::iter_metadata(meta)
        .find(|(kind, _)| *kind == morloc_runtime_types::packet::METADATA_TYPE_SCHEMA_STRING)
        .map(|(_, data)| data)
        .ok_or("a sub-packet written to stdout carries no schema")?;
    if matches!(&slot.checked, Some((id, e)) if *id == slot_id && e.as_slice() == entry) {
        return Ok(());
    }
    let root = slot_root(slot, slot_id)?;
    let text = morloc_runtime_types::packet::decode_schema_entry(entry);
    let incoming = SchemaRoot::read_header(&text, "a sub-packet written to stdout").map_err(|e| e.to_string())?;
    if !schemas_equivalent(root.tree(), incoming.tree()) {
        return Err(format!(
            "a sub-packet of schema `{}` was written to a stdout stream of schema `{}`",
            incoming.text(), root.text(),
        ));
    }
    slot.checked = Some((slot_id, entry.to_vec()));
    Ok(())
}

/// Read the `SCHEMA_STRING` of a packet's metadata block as a header and
/// check that it means the opener's type (FMT-12); a mismatch is a
/// boundary-level error.
fn check_incoming_schema(meta: &[u8], expected: &Arc<SchemaRoot>, what: &str) -> Result<(), String> {
    use morloc_runtime_types::packet::{
        iter_metadata, decode_schema_entry, METADATA_TYPE_SCHEMA_STRING,
    };
    let mut incoming: Option<String> = None;
    for (kind, data) in iter_metadata(meta) {
        if kind == METADATA_TYPE_SCHEMA_STRING {
            incoming = Some(decode_schema_entry(data));
            break;
        }
    }
    let incoming = incoming.ok_or_else(|| {
        format!("{}: header carries no SCHEMA_STRING metadata", what)
    })?;
    let incoming = SchemaRoot::read_header(&incoming, &format!("the {what}")).map_err(|e| e.to_string())?;
    // WIRE-16
    morloc_runtime_types::schema::reads_as(incoming.tree(), expected.tree()).map(|_| ()).map_err(|m| format!(
        "{}-schema mismatch: opener declared `{}`, incoming carries `{}`: {m}",
        what, expected.text(), incoming.text(),
    ))
}

/// Write one sub-packet of a stdout or stderr stream.
///
/// **stderr** stays the raw diagnostic channel: the first call emits the
/// stream-packet header, subsequent calls append sub-packet/footer bytes
/// verbatim.
///
/// **stdout** is transcoded per the nexus `-f`/`-z`. Each incoming blob
/// is a self-contained voidstar `MORLOC_DATA_PACKET` sub-packet (or the
/// stream footer). Depending on the output format it is emitted
/// immediately (jsonl / json array / packet / voidstar -- constant
/// memory) or, for the table formats which cannot be produced
/// chunk-by-chunk, rejected with an actionable error.
fn do_write(slot_id: i64, frame: crate::stdio_bridge::Frame<'_>) -> Reply {
    use crate::stdio_bridge as br;

    // Which stdio kind? Read from the SHM registry via the runtime.
    let stdio_kind = match unsafe { br::stdio_kind_of(slot_id) } {
        Ok(Some(k)) => k,
        Ok(None) => return Reply::Err(format!(
            "stdio write: slot {:#x} is not stdio-bound", slot_id,
        )),
        Err(e) => return Reply::Err(format!("stdio write: {}", e)),
    };
    // A write to a stdin-bound slot is a caller bug.
    let slot_mtx = match stdio_kind {
        STDIO_KIND_STDOUT => &STDOUT_SLOT,
        STDIO_KIND_STDERR => &STDERR_SLOT,
        _ => return Reply::Err(format!(
            "stdio write: unsupported stdio_kind {} for write path", stdio_kind,
        )),
    };
    let route = if stdio_kind == STDIO_KIND_STDOUT { stdout_route() } else { StdoutRoute::Direct };
    if route == StdoutRoute::Save {
        if let Err(e) = stage_write(slot_id, frame) {
            return Reply::Err(format!("saving the stdout stream: {}", e));
        }
        if !crate::stage::stdout_on()
            || STAGE_STDOUT_BROKEN.load(std::sync::atomic::Ordering::Acquire)
        {
            return Reply::Ack;
        }
    }

    let mut slot = match slot_mtx.lock() {
        Ok(s) => s,
        Err(e) => return Reply::Err(format!("stdio write mutex poisoned: {}", e)),
    };

    // stderr: unchanged verbatim pass-through (raw stream-packet framing).
    if stdio_kind == STDIO_KIND_STDERR {
        if !slot.header_done {
            match unsafe { br::write_stream_header_for_slot(slot.fd, slot_id) } {
                Ok(_) => { slot.header_done = true; }
                Err(br::WriteError::BrokenPipe) => return pipe_closed_resp(),
                Err(br::WriteError::Other(e)) => return Reply::Err(format!("stdio write header: {}", e)),
            }
        }
        let written = unsafe { br::write_frame_to_fd(slot.fd, frame) };
        // SLOT-41: after a footer the next stream starts with its own header.
        if written.is_ok() && frame.header().is_some_and(|h| PacketHeader::from_bytes(&h).is_ok_and(|h| h.is_footer())) {
            slot.header_done = false;
        }
        return write_resp(written);
    }

    // SLOT-40: nothing follows the run's final footer.
    if slot.ended {
        return Reply::Err("stdout: the run's output has already ended".into());
    }

    // stdout: transcode per -f. Classify from the 32-byte header only;
    // the transcoding branches read the full sub-packet lazily so the
    // packet pass-through path stays zero-copy for large streams.
    let cfg = render_cfg();
    let Some(hdr) = frame.header() else {
        return Reply::Err(format!(
            "stdio write: blob is {} bytes, smaller than a packet header", frame.len(),
        ));
    };
    let header = match PacketHeader::from_bytes(&hdr) {
        Ok(h) => h,
        Err(e) => return Reply::Err(format!("stdio write header parse: {}", e)),
    };
    let is_footer = header.is_footer();
    let is_data = header.is_data();
    let daemon = DAEMON_MODE.load(std::sync::atomic::Ordering::Acquire);
    if is_data {
        if let Err(e) = check_subpacket(&mut slot, slot_id, frame) {
            return Reply::Err(format!("stdio write: {e}"));
        }
    }

    let result: Result<(), br::WriteError> = (|| -> Result<(), br::WriteError> {
        // A stream's value is the list of its elements, so a stream of bytes
        // is one byte list, one JSON-lines item (CLI-21).
        let one_item = matches!(cfg.format, OutputFormat::Jsonl)
            && slot_root(&mut slot, slot_id).map_err(br::WriteError::Other)?.tree().is_one_item_sequence();
        match cfg.format {
            // A daemon call's stream is self-contained: every frame passes
            // through byte-for-byte, including the pool's own footer, and
            // the next call starts a fresh stream.
            OutputFormat::Packet | OutputFormat::VoidStar if daemon => {
                if !slot.header_done {
                    unsafe { br::write_stream_header_for_slot(slot.fd, slot_id) }?;
                    slot.header_done = true;
                }
                unsafe { br::write_frame_to_fd(slot.fd, frame) }?;
                if is_footer {
                    slot.header_done = false;
                }
                Ok(())
            }
            // One logical stream per run: the header is written once, data
            // frames pass through unchanged (the pool compressed them at
            // the recorded level), and each pool footer is folded into the single final
            // footer written by `finish_stdout`.
            OutputFormat::Packet | OutputFormat::VoidStar => {
                write_logical_packet(&mut slot, slot_id, frame, is_footer, is_data)
            }
            OutputFormat::Jsonl if !one_item => {
                if is_data {
                    let root = slot_root(&mut slot, slot_id).map_err(br::WriteError::Other)?;
                    unsafe { br::emit_subpacket_jsonl(&frame.joined(), &root, cfg.writer.as_deref().map(|w| w.as_c_str())) }
                } else {
                    Ok(()) // footer: jsonl has no closing frame
                }
            }
            OutputFormat::Raw => {
                if is_data {
                    let root = slot_root(&mut slot, slot_id).map_err(br::WriteError::Other)?;
                    unsafe { br::emit_subpacket_raw(frame, PKT_HEADER_SIZE + header.offset as usize, &root) }
                } else {
                    Ok(()) // footer: raw has no closing frame
                }
            }
            OutputFormat::RawValue => Err(br::WriteError::Other("-f raw writes one value, not a stream".into())),
            OutputFormat::Json | OutputFormat::Jsonl => {
                if is_data {
                    let root = slot_root(&mut slot, slot_id).map_err(br::WriteError::Other)?;
                    let inner = unsafe { br::subpacket_json_inner(&frame.joined(), &root, br::Origin::Program, cfg.writer.as_deref().map(|w| w.as_c_str())) }?;
                    let framing = br::Framing::of(root.tree());
                    if !slot.json_open {
                        unsafe { br::write_bytes_to_fd(slot.fd, framing.open) }?;
                        slot.json_open = true;
                    }
                    let inner = inner.inner();
                    if !inner.is_empty() {
                        if slot.json_any {
                            unsafe { br::write_bytes_to_fd(slot.fd, framing.sep) }?;
                        }
                        unsafe { br::write_bytes_to_fd(slot.fd, inner) }?;
                        slot.json_any = true;
                    }
                    Ok(())
                } else if is_footer {
                    // Each `@stdout` stream is one JSON array, closed when the
                    // stream closes: anything the command prints afterwards
                    // then follows the array instead of landing inside it.
                    let framing = br::Framing::of(slot_root(&mut slot, slot_id).map_err(br::WriteError::Other)?.tree());
                    if !slot.json_open {
                        unsafe { br::write_bytes_to_fd(slot.fd, framing.open) }?;
                    }
                    slot.json_open = false;
                    slot.json_any = false;
                    unsafe { br::write_bytes_to_fd(slot.fd, framing.close) }?;
                    unsafe { br::write_bytes_to_fd(slot.fd, b"\n") }
                } else {
                    Ok(())
                }
            }
            OutputFormat::Arrow
            | OutputFormat::Parquet
            | OutputFormat::Csv
            | OutputFormat::Tsv => Err(br::WriteError::Other(format!(
                "streamed stdout output does not support -f {}; \
                 use -f json, -f jsonl, or -f packet",
                format_name(cfg.format),
            ))),
        }
    })();

    // Stdout that closes while a stage is saving must not end the stage:
    // the actions still need the whole stream.
    if route == StdoutRoute::Save {
        if let Err(br::WriteError::BrokenPipe) = result {
            STAGE_STDOUT_BROKEN.store(true, std::sync::atomic::Ordering::Release);
            return Reply::Ack;
        }
    }
    write_resp(result)
}

/// Append one frame of the run's stdout stream to a packet-stream slot:
/// the header once, data frames as they come (the pool already compressed
/// them), and each pool footer folded into the single final footer written
/// by `finish_stdout`.
fn write_logical_packet(
    slot: &mut StdioSlot,
    slot_id: i64,
    frame: crate::stdio_bridge::Frame<'_>,
    is_footer: bool,
    is_data: bool,
) -> Result<(), crate::stdio_bridge::WriteError> {
    use crate::stdio_bridge as br;
    let schema = slot_root(slot, slot_id).map_err(br::WriteError::Other)?;
    match &slot.schema {
        None => slot.schema = Some(schema),
        // FMT-12: a file's contents all mean its header's type.
        Some(first) => {
            if !Arc::ptr_eq(first, &schema) && !schemas_equivalent(first.tree(), schema.tree()) {
                return Err(br::WriteError::Other(format!(
                    "stdout is one stream per run, but it was opened as `{}` \
                     and again as `{}`; a packet stream carries one element type",
                    first.text(), schema.text(),
                )));
            }
        }
    }
    if !slot.header_done {
        let n = unsafe { br::write_stream_header_for_slot(slot.fd, slot_id) }?;
        slot.bytes_out += n;
        slot.header_done = true;
    }
    if is_footer {
        fold_pool_footer(slot, &frame.joined()).map_err(br::WriteError::Other)
    } else {
        let offset = slot.bytes_out;
        unsafe { br::write_frame_to_fd(slot.fd, frame) }?;
        slot.bytes_out += frame.len() as u64;
        if is_data {
            slot.pending.push(offset);
        }
        Ok(())
    }
}

/// Save one frame of the stdout stream to the stage file.
fn stage_write(slot_id: i64, frame: crate::stdio_bridge::Frame<'_>) -> Result<(), String> {
    use crate::stdio_bridge as br;
    let hdr = frame.header().ok_or("frame smaller than a packet header")?;
    let header = PacketHeader::from_bytes(&hdr).map_err(|e| e.to_string())?;
    let mut slot = STAGE_SLOT.lock().map_err(|e| e.to_string())?;
    if header.is_data() {
        check_subpacket(&mut slot, slot_id, frame)?;
    }
    write_logical_packet(&mut slot, slot_id, frame, header.is_footer(), header.is_data())
        .map_err(|e| match e {
            br::WriteError::BrokenPipe => "the stage file closed".to_string(),
            br::WriteError::Other(m) => m,
        })
}

/// Fold a pool's stream footer into the run's single stdout stream. The
/// footer's sub-packet index lists, in write order, the element count of
/// every data frame that pool stream emitted; pair those counts with the
/// offsets at which this server wrote the same frames, and merge the
/// footer's diagnostics into the run's totals.
fn fold_pool_footer(slot: &mut StdioSlot, footer: &[u8]) -> Result<(), String> {
    use morloc_runtime_types::packet::{
        decode_subpacket_index, iter_packet_metadata,
        METADATA_TYPE_STREAM_DIAG, METADATA_TYPE_SUBPACKET_INDEX,
    };
    let mut counts: Vec<SubpacketEntry> = Vec::new();
    let mut diag: Option<StreamDiag> = None;
    for (kind, body) in iter_packet_metadata(footer).map_err(|e| e.to_string())? {
        match kind {
            METADATA_TYPE_SUBPACKET_INDEX => {
                counts = decode_subpacket_index(body).map_err(|e| e.to_string())?;
            }
            METADATA_TYPE_STREAM_DIAG => {
                diag = Some(StreamDiag::from_bytes(body).map_err(|e| e.to_string())?);
            }
            _ => {}
        }
    }
    if counts.len() != slot.pending.len() {
        return Err(format!(
            "stdout stream footer indexes {} sub-packet(s) but {} were written",
            counts.len(), slot.pending.len(),
        ));
    }
    let pending = std::mem::take(&mut slot.pending);
    for (offset, entry) in pending.into_iter().zip(counts) {
        slot.entries.push(SubpacketEntry { offset, elem_count: entry.elem_count });
    }
    if let Some(d) = diag {
        slot.diag = Some(match slot.diag {
            None => d,
            Some(acc) => merge_diag(acc, d),
        });
    }
    Ok(())
}

/// Combine the diagnostics of two consecutive pool streams.
fn merge_diag(a: StreamDiag, b: StreamDiag) -> StreamDiag {
    let mut m = a;
    m.n_oversize_subpackets = a.n_oversize_subpackets + b.n_oversize_subpackets;
    m.subpacket_count = a.subpacket_count + b.subpacket_count;
    m.element_count = a.element_count + b.element_count;
    m.bytes_uncompressed_total = a.bytes_uncompressed_total + b.bytes_uncompressed_total;
    m.bytes_compressed_total = a.bytes_compressed_total + b.bytes_compressed_total;
    if b.largest_packet_uncompressed > a.largest_packet_uncompressed {
        m.largest_packet_uncompressed = b.largest_packet_uncompressed;
        m.largest_packet_idx = a.subpacket_count + b.largest_packet_idx;
    }
    if a.first_flush_time == 0 {
        m.first_flush_time = b.first_flush_time;
    }
    m.last_flush_time = a.last_flush_time.max(b.last_flush_time);
    m
}

/// Complete streamed stdout at the end of a one-shot run: write the single
/// final footer of a packet stream. Must run before anything else the nexus
/// prints to stdout. A packet stream with frames whose pool footer never
/// arrived is left without a final footer, which readers refuse (SLOT-29).
pub fn finish_stdout() -> bool {
    end_stdout(morloc_runtime_types::packet::FOOTER_STATUS_CLOSED)
}

/// SLOT-40: end the packet stdout of a run that failed with a final footer
/// that says so, over the sub-packets whose counts are known.
pub fn fail_stdout() {
    end_stdout(morloc_runtime_types::packet::FOOTER_STATUS_FAILED);
}

/// End the run's stdout stream; false when its footer could not be written.
/// Frames that arrive later are refused, so none lands after the footer.
fn end_stdout(status: u8) -> bool {
    use crate::stdio_bridge as br;
    if DAEMON_MODE.load(std::sync::atomic::Ordering::Acquire) {
        return true;
    }
    let mut slot = match STDOUT_SLOT.lock() {
        Ok(s) => s,
        Err(_) => return false,
    };
    let result = match render_cfg().format {
        OutputFormat::Packet | OutputFormat::VoidStar => finish_logical_packet(&mut slot, status),
        OutputFormat::Json | OutputFormat::Jsonl => finish_json(&slot),
        OutputFormat::Raw
        | OutputFormat::RawValue
        | OutputFormat::Arrow
        | OutputFormat::Parquet
        | OutputFormat::Csv
        | OutputFormat::Tsv => Ok(()),
    };
    slot.ended = true;
    match result {
        Ok(()) => true,
        Err(br::WriteError::Other(e)) => {
            eprintln!("Error: finishing streamed stdout: {}", e);
            false
        }
        // The broken pipe sets the run's own status (141).
        Err(br::WriteError::BrokenPipe) => true,
    }
}

/// SLOT-40: a JSON array on stdout still open at the end of a run, its
/// stream never closed, fails the run rather than passing as a value.
fn finish_json(slot: &StdioSlot) -> Result<(), crate::stdio_bridge::WriteError> {
    if slot.json_open {
        return Err(crate::stdio_bridge::WriteError::Other(
            "the stdout stream was never closed, so its JSON array is unfinished".into(),
        ));
    }
    Ok(())
}

/// Complete the saved stdout stream of a stage. A command that streamed
/// nothing still leaves a valid, empty stream.
pub fn finish_stage() -> Result<(), String> {
    use crate::stdio_bridge as br;
    let mut slot = STAGE_SLOT.lock().map_err(|e| e.to_string())?;
    if slot.fd < 0 {
        return Ok(());
    }
    if !slot.header_done {
        let root = STAGE_SCHEMA.lock().map_err(|e| e.to_string())?.clone();
        let Some(root) = root else { return Ok(()) };
        let header = morloc_runtime_types::packet::make_stream_header_block(&root)
            .map_err(|e| e.to_string())?;
        unsafe { br::write_bytes_to_fd(slot.fd, &header) }.map_err(|_| "writing the stage file")?;
        slot.bytes_out = header.len() as u64;
        slot.header_done = true;
    }
    if !slot.pending.is_empty() {
        return Err("the stdout stream was never closed".into());
    }
    finish_logical_packet(&mut slot, morloc_runtime_types::packet::FOOTER_STATUS_CLOSED).map_err(|e| match e {
        br::WriteError::BrokenPipe => "the stage file closed".to_string(),
        br::WriteError::Other(m) => m,
    })
}

/// Write the single final footer of a packet stream whose pool footers
/// have all been folded in, over the sub-packets whose counts are known.
fn finish_logical_packet(slot: &mut StdioSlot, status: u8) -> Result<(), crate::stdio_bridge::WriteError> {
    use crate::stdio_bridge as br;
    if !slot.header_done {
        return Ok(());
    }
    // SLOT-40: a stream still open at the end of the run did not finish, so
    // the output says FAILED and the run fails.
    let unfinished = !slot.pending.is_empty() && status != morloc_runtime_types::packet::FOOTER_STATUS_FAILED;
    let status = if unfinished { morloc_runtime_types::packet::FOOTER_STATUS_FAILED } else { status };
    let mut diag = slot.diag.unwrap_or_else(StreamDiag::new);
    let tail: Vec<u64> = slot.entries.iter().rev()
        .take(morloc_runtime_types::packet::STREAM_DIAG_TAIL_MAX)
        .map(|e| e.offset).collect();
    diag.tail_len = tail.len() as u32;
    for (i, off) in tail.iter().rev().enumerate() {
        diag.tail[i] = *off;
    }
    let footer = morloc_runtime_types::packet::make_final_footer_packet(&diag, &slot.entries, status);
    slot.header_done = false;
    slot.pending.clear();
    slot.entries.clear();
    slot.diag = None;
    slot.schema = None;
    slot.bytes_out = 0;
    let footer = footer.map_err(|e| br::WriteError::Other(e.to_string()))?;
    unsafe { br::write_bytes_to_fd(slot.fd, &footer) }?;
    if unfinished {
        return Err(br::WriteError::Other("a stream written to stdout was still open when the run ended".into()));
    }
    Ok(())
}

/// Read one full `MORLOC_DATA_PACKET` sub-packet into a fresh SHM block.
/// Returns the block's SHM `RelPtr` + total size, or `None` on EOF /
/// footer.
///
/// A lone DATA packet (`slot.pending_prefix` set) is completed by reading
/// its payload after the buffered [header][metadata]; that is the single
/// batch of a one-packet stream, so the next call returns `None`. Stream
/// sub-packets are read fresh off `slot.fd`.
fn read_one_subpacket_into_shm(slot: &mut StdioSlot) -> Result<Option<(i64, u64)>, String> {
    use morloc_runtime_types::packet::PacketHeader;

    // Lone DATA packet: [header][metadata] already buffered; read payload.
    if let Some(prefix) = slot.pending_prefix.take() {
        let header = PacketHeader::from_bytes(prefix[..PKT_HEADER_SIZE].try_into().unwrap())
            .map_err(|e| format!("stdin data-packet header parse: {}", e))?;
        reject_unreadable_subpacket(&header)?;
        let fd = slot.fd;
        return unsafe {
            crate::stdio_bridge::read_into_shm(
                &prefix, header.length as usize, |b| read_exact_fd(fd, b),
                "stdin: EOF inside data-packet payload",
            )
        }
        .map(Some);
    }
    // A lone data packet's single batch was already emitted -> end of stream.
    if slot.single_data || slot.ended {
        return Ok(None);
    }

    // Stream sub-packet: read a fresh header + body.
    let fd = slot.fd;
    let mut hdr = [0u8; PKT_HEADER_SIZE];
    // SLOT-29: the input ends only at a final footer that does not say FAILED.
    match read_fill_fd(fd, &mut hdr)? {
        0 => return Err("stdin: the stream ended without a final footer, so its writer did not finish it".into()),
        n if n < hdr.len() => return Err("stdin: the stream was cut inside a sub-packet header".into()),
        _ => {}
    }
    let header = PacketHeader::from_bytes(&hdr)
        .map_err(|e| format!("subpacket header parse: {}", e))?;
    if header.is_footer() {
        stdin_footer_ends(fd, &hdr, &header)?;
        slot.ended = true;
        return Ok(None);
    }
    // SLOT-29: a stream holds data sub-packets and ends at its footer.
    if !header.is_data() {
        slot.ended = true;
        return Err(format!(
            "stdin: the stream holds a packet that is neither data nor a footer (command type {})",
            unsafe { header.command.cmd_type.cmd_type }
        ));
    }
    reject_unreadable_subpacket(&header)?;
    let rest = (header.offset as u64)
        .checked_add(header.length)
        .and_then(|n| usize::try_from(n).ok())
        .ok_or_else(|| "subpacket size overflow".to_string())?;
    unsafe {
        crate::stdio_bridge::read_into_shm(
            &hdr, rest, |b| read_exact_fd(fd, b), "stdin: EOF inside sub-packet body",
        )
    }
    .map(Some)
}

/// SLOT-29: read the footer a stdin stream ended at. A pipe's end is final,
/// so only a final footer that does not say FAILED ends it cleanly.
fn stdin_footer_ends(
    fd: i32,
    hdr: &[u8; PKT_HEADER_SIZE],
    header: &morloc_runtime_types::packet::PacketHeader,
) -> Result<(), String> {
    // A footer's metadata is its payload: `length` covers it all (NET-10).
    let mut footer = hdr.to_vec();
    if !morloc_runtime_types::net_limits::read_declared(&mut footer, header.length, |b| read_exact_fd(fd, b))? {
        return Err("stdin: the stream was cut inside its footer".into());
    }
    piped_footer_ends(&footer).map_err(|e| format!("stdin: {e}"))
}

/// SLOT-29: whether the footer a piped stream ended at closes it cleanly:
/// a final footer that does not say FAILED.
pub(crate) fn piped_footer_ends(footer: &[u8]) -> Result<(), String> {
    use morloc_runtime_types::packet as pk;
    let mut is_final = false;
    let mut status = pk::FOOTER_STATUS_CLOSED;
    for (kind, data) in pk::iter_packet_metadata(footer).map_err(|e| format!("footer: {e}"))? {
        match kind {
            pk::METADATA_TYPE_FOOTER_FINAL => is_final = true,
            pk::METADATA_TYPE_FOOTER_STATUS => status = pk::decode_footer_status(data),
            _ => {}
        }
    }
    if !is_final {
        return Err("the stream ended at a temporary footer, so its writer did not finish it".into());
    }
    if status == pk::FOOTER_STATUS_FAILED {
        return Err("the stream's writer failed (its final footer says FAILED)".into());
    }
    Ok(())
}

/// Reject a stdin sub-packet the pool decoder can't consume: a non-MESG
/// source or a non-voidstar format. Compression is allowed -- a `-z`
/// (zstd) sub-packet is forwarded verbatim and the pool decompresses it
/// on demand at @next.
fn reject_unreadable_subpacket(
    header: &morloc_runtime_types::packet::PacketHeader,
) -> Result<(), String> {
    use morloc_runtime_types::packet::{PACKET_SOURCE_MESG, PACKET_FORMAT_VOIDSTAR};
    // SAFETY: callers gate on is_data(), so the data variant is valid.
    let data = unsafe { header.command.data };
    if data.source != PACKET_SOURCE_MESG {
        return Err(format!(
            "stdin sub-packet has source byte 0x{:02x}; expected MESG",
            data.source,
        ));
    }
    if data.format != PACKET_FORMAT_VOIDSTAR {
        return Err(format!(
            "stdin sub-packet has format byte 0x{:02x}; expected voidstar",
            data.format,
        ));
    }
    // Compression is fine: the nexus forwards the sub-packet's bytes verbatim
    // (compressed payload and all) and the pool decompresses each one on
    // demand when @next materializes it (stdio_decode_packet ->
    // get_morloc_data_packet_value).
    Ok(())
}

/// Read up to `buf.len()` bytes, returning the number actually read (may
/// be less than `buf.len()` if EOF is hit first). Retries on `EINTR`.
/// Used to classify the leading stdin header: 0 = empty (legitimate),
/// a partial fill = truncated/foreign (an error), a full fill = a packet
/// header to classify.
fn read_fill_fd(fd: i32, buf: &mut [u8]) -> Result<usize, String> {
    let mut off = 0usize;
    while off < buf.len() {
        let n = unsafe {
            libc::read(
                fd,
                buf.as_mut_ptr().add(off) as *mut libc::c_void,
                buf.len() - off,
            )
        };
        if n < 0 {
            let e = std::io::Error::last_os_error();
            if e.raw_os_error() == Some(libc::EINTR) { continue; }
            return Err(format!("read(fd {}): {}", fd, e));
        }
        if n == 0 { break; }
        off += n as usize;
    }
    Ok(off)
}

/// Fill `buf` exactly, retrying on `EINTR`. Returns `Ok(true)` when the
/// whole buffer was filled, `Ok(false)` if EOF was hit first (short read).
fn read_exact_fd(fd: i32, buf: &mut [u8]) -> Result<bool, String> {
    Ok(read_fill_fd(fd, buf)? == buf.len())
}

#[cfg(test)]
mod end_tests {
    use super::*;
    use morloc_runtime_types::packet as pk;

    fn pipe() -> (i32, i32) {
        let mut p = [0i32; 2];
        assert_eq!(unsafe { libc::pipe(p.as_mut_ptr()) }, 0);
        (p[0], p[1])
    }

    fn drain(fd: i32) -> Vec<u8> {
        let mut out = Vec::new();
        let mut buf = [0u8; 4096];
        loop {
            let n = unsafe { libc::read(fd, buf.as_mut_ptr() as *mut libc::c_void, buf.len()) };
            if n <= 0 {
                return out;
            }
            out.extend_from_slice(&buf[..n as usize]);
        }
    }

    // SLOT-40: a stream still open when a run ends is written FAILED and
    // fails the run, never left without a footer while the run succeeds.
    #[test]
    fn a_stdout_stream_still_open_at_the_end_is_failed() {
        let (r, w) = pipe();
        let mut slot = StdioSlot::new(w);
        slot.header_done = true;
        slot.pending.push(32);
        let got = finish_logical_packet(&mut slot, pk::FOOTER_STATUS_CLOSED);
        unsafe { libc::close(w) };
        assert!(matches!(got, Err(crate::stdio_bridge::WriteError::Other(_))), "the run was not failed");
        let footer = drain(r);
        unsafe { libc::close(r) };
        let status = pk::iter_packet_metadata(&footer)
            .unwrap()
            .find(|(k, _)| *k == pk::METADATA_TYPE_FOOTER_STATUS)
            .map(|(_, d)| pk::decode_footer_status(d));
        assert_eq!(status, Some(pk::FOOTER_STATUS_FAILED));
    }

    // SLOT-40: a JSON stdout stream still open at the end fails the run.
    #[test]
    fn a_json_stdout_stream_still_open_at_the_end_is_failed() {
        let (r, w) = pipe();
        let mut slot = StdioSlot::new(w);
        assert!(finish_json(&slot).is_ok());
        slot.json_open = true;
        assert!(finish_json(&slot).is_err(), "the run was not failed");
        unsafe { libc::close(w) };
        unsafe { libc::close(r) };
    }

    // SLOT-29: a piped stream holds data sub-packets and ends at its footer;
    // any other packet is an error, not its end.
    #[test]
    fn a_piped_stream_holding_another_packet_is_refused() {
        let (r, w) = pipe();
        let ping = pk::PacketHeader::ping().to_bytes();
        assert_eq!(unsafe { libc::write(w, ping.as_ptr() as *const libc::c_void, ping.len()) }, PKT_HEADER_SIZE as isize);
        unsafe { libc::close(w) };
        let mut slot = StdioSlot::new(r);
        slot.header_done = true;
        let got = read_one_subpacket_into_shm(&mut slot);
        unsafe { libc::close(r) };
        assert!(matches!(&got, Err(m) if m.contains("neither data nor a footer")), "{got:?}");
    }

    fn root(text: &str) -> Arc<SchemaRoot> {
        SchemaRoot::parse(text).unwrap()
    }

    // FMT-12: a stdin header is read as a header, so one with language
    // hints is refused, and one spelling the opener's type another way is
    // accepted.
    #[test]
    fn a_stdin_header_is_read_by_meaning_and_refuses_hints() {
        let meta = |text: &str| pk::append_metadata_entry(&[], pk::METADATA_TYPE_SCHEMA_STRING, format!("{text}\0").as_bytes());
        let expected = root("a&1Xm11xi4");
        let hinted = check_incoming_schema(&meta("a<x>m11xi4"), &expected, "stdin stream");
        assert!(matches!(&hinted, Err(m) if m.contains("language hints")), "{hinted:?}");
        assert_eq!(check_incoming_schema(&meta("am11xi4"), &expected, "stdin stream"), Ok(()));
        let other = check_incoming_schema(&meta("as"), &expected, "stdin stream");
        assert!(matches!(&other, Err(m) if m.contains("mismatch")), "{other:?}");
    }

    fn subpacket(text: &str) -> Vec<u8> {
        let meta = pk::append_metadata_entry(&[], pk::METADATA_TYPE_SCHEMA_STRING, format!("{text}\0").as_bytes());
        let mut h = pk::PacketHeader::stream();
        h.offset = meta.len() as u32;
        [h.to_bytes().as_slice(), &meta].concat()
    }

    // FMT-12: every sub-packet written to stdout means exactly the type of
    // the stream it is written to.
    #[test]
    fn a_stdout_sub_packet_of_another_type_is_refused() {
        let mut slot = StdioSlot::new(-1);
        slot.opened = Some((7, root("aai4")));
        let check = |slot: &mut StdioSlot, text: &str| {
            let bytes = subpacket(text);
            check_subpacket(slot, 7, crate::stdio_bridge::Frame(&[&bytes]))
        };
        assert_eq!(check(&mut slot, "aai4"), Ok(()));
        assert_eq!(check(&mut slot, "aai4"), Ok(()));
        let longer = check(&mut slot, "aa:3i4");
        assert!(matches!(&longer, Err(m) if m.contains("aa:3i4") && m.contains("aai4")), "{longer:?}");
        let hinted = check(&mut slot, "aa<x>i4");
        assert!(matches!(&hinted, Err(m) if m.contains("language hints")), "{hinted:?}");
        assert_eq!(check(&mut slot, "a&1Xai4"), Ok(()));
        let split = subpacket("aa:3i4");
        let (a, b) = split.split_at(40);
        let got = check_subpacket(&mut slot, 7, crate::stdio_bridge::Frame(&[a, b]));
        assert!(got.is_err(), "a sub-packet split across parts was not checked");
    }

    // FMT-12: every open of the run's stdout stream must mean the type of
    // the first, array lengths included.
    #[test]
    fn a_second_stdout_open_of_another_length_is_refused() {
        let mut slot = StdioSlot::new(-1);
        slot.schema = Some(root("aa:3i4"));
        slot.opened = Some((7, root("aai4")));
        let hdr = pk::PacketHeader::stream().to_bytes();
        let got = write_logical_packet(&mut slot, 7, crate::stdio_bridge::Frame(&[&hdr]), false, true);
        assert!(matches!(&got, Err(crate::stdio_bridge::WriteError::Other(m)) if m.contains("again as `aai4`")), "{got:?}");
    }
}
