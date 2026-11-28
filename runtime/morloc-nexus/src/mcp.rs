//! Native MCP (Model Context Protocol) server over stdio.
//!
//! A compiled morloc program's exported functions become MCP tools. This is a
//! single-stream, newline-delimited JSON-RPC 2.0 loop that reads requests on
//! the protocol *input* fd (fd 0) and writes responses on a private duplicate
//! of the real stdout (`protocol_fd`). It is deliberately NOT built on
//! libmorloc's `daemon_run` (a listener-socket / worker-pool model whose
//! 4-byte length-prefix framing and `accept()` loop do not fit stdio). Only the
//! *execution backend* is reused: each `tools/call` is marshaled into a
//! `daemon_dispatch` FFI call, exactly as the REST/socket daemon does.
//!
//! ## fd discipline (load-bearing)
//!
//! Pools inherit the nexus's fd 0/1/2 unchanged (`process::start_language_server`
//! does no fd hygiene), and a pure command evaluated in-process via `morloc_eval`
//! can write to the nexus's own fd 1. Either would corrupt the JSON-RPC stream.
//! [`rehome_stdout_for_protocol`] therefore runs BEFORE any pool is spawned or
//! any command is evaluated: it saves the real stdout to a private high fd and
//! aliases fd 1 onto fd 2, so every stray `print` / `std::cout` / `cat` lands on
//! stderr. JSON-RPC is written only via raw `write(protocol_fd, ...)`, never
//! `println!`. A command returning a file handle is left out of the tool
//! surface ([`crate::json_help::build_tool_shapes`]).

use std::collections::HashMap;
use std::ffi::{c_char, c_void, CStr, CString};
use std::io::{BufRead, BufReader, Read, Write};
use std::net::{TcpListener, TcpStream};
use std::os::unix::io::RawFd;
use std::ptr;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Condvar, Mutex};
use std::time::{Duration, Instant};

use serde_json::value::RawValue;
use serde_json::{json, Map, Value};

/// A JSON value kept as the text it arrived in. A tool call's arguments and
/// a call's result are user data of any depth and width; a tree-shaped
/// parse would cap the depth and round a wide integer to a double.
type Raw = Box<RawValue>;

/// A tool call's named arguments, in the order the client wrote them.
type Args = indexmap::IndexMap<String, Raw>;

/// A JSON-RPC message. The envelope is protocol-shaped and small; `params`
/// stays text until the method that reads it decides how.
struct RpcMessage {
    /// A request carries an `id` (echoed verbatim, null included); a
    /// notification does not.
    id: Option<Value>,
    method: Option<String>,
    params: Option<Raw>,
}

impl RpcMessage {
    fn parse(text: &[u8]) -> Option<RpcMessage> {
        let members: HashMap<String, Raw> = serde_json::from_slice(text).ok()?;
        Some(RpcMessage {
            id: members
                .get("id")
                .map(|r| serde_json::from_str::<Value>(r.get()).unwrap_or(Value::Null)),
            method: members
                .get("method")
                .and_then(|r| serde_json::from_str::<String>(r.get()).ok()),
            params: members.get("params").cloned(),
        })
    }

    /// The string member `key` of the params object, when params is an
    /// object holding one.
    fn param_str(&self, key: &str) -> Option<String> {
        let members: HashMap<String, Raw> = serde_json::from_str(self.params.as_ref()?.get()).ok()?;
        serde_json::from_str::<String>(members.get(key)?.get()).ok()
    }
}

/// The `params` of a `tools/call`.
#[derive(serde::Deserialize)]
struct ToolCallParams {
    name: Option<String>,
    #[serde(default)]
    arguments: Option<Raw>,
}

/// The tool name and named arguments of a `tools/call`, or the reason the
/// params are unusable.
fn tool_call_params(msg: &RpcMessage) -> Result<(String, Args), &'static str> {
    let Some(params) = msg.params.as_ref() else { return Err("missing params") };
    let Ok(p) = serde_json::from_str::<ToolCallParams>(params.get()) else { return Err("invalid params") };
    let Some(name) = p.name else { return Err("missing tool 'name'") };
    // `arguments` is optional; absence means an empty object.
    let arguments = match p.arguments {
        None => Args::new(),
        Some(r) if r.get().trim_start().starts_with('{') => {
            let members = morloc_runtime_types::call_body::members(r.get()).map_err(|_| "invalid params")?;
            let mut args = Args::with_capacity(members.len());
            for (k, v) in members {
                if args.insert(k, v.to_owned()).is_some() {
                    return Err("an argument is given twice");
                }
            }
            args
        }
        Some(_) => return Err("'arguments' must be an object"),
    };
    Ok((name, arguments))
}

/// The string argument `key`: `Ok(None)` when absent, an error naming the
/// argument when present but not a string (`null` included).
fn arg_str(args: &Args, key: &str) -> Result<Option<String>, String> {
    match args.get(key) {
        None => Ok(None),
        Some(r) => serde_json::from_str::<String>(r.get())
            .map(Some)
            .map_err(|_| format!("argument '{}' must be a string", key)),
    }
}

/// The output selection a request carries, so its reply can be checked.
enum Selection {
    None,
    Default,
    Named(String),
}

impl Selection {
    /// The request fields that carry it.
    fn request_fields(&self) -> String {
        match self {
            Selection::None => String::new(),
            Selection::Default => ",\"render_default\":true".into(),
            Selection::Named(r) => format!(",\"render\":{}", Value::String(r.clone())),
        }
    }

    /// Whether a reply that names `action` applied this selection: a daemon
    /// that ignored the selection names no action.
    fn applied_by(&self, action: Option<&str>) -> bool {
        match (self, action) {
            (Selection::None, _) => true,
            (Selection::Default, Some(_)) => true,
            (Selection::Named(r), Some(a)) => r == a,
            _ => false,
        }
    }
}

/// The output selection of a `tools/call` on `shape`: `_render`
/// when given, which must be `raw` or one of the tool's actions; otherwise
/// the `@default` action of a tool that has actions.
fn tool_selection(shape: &McpToolShape, args: &Args) -> Result<Selection, String> {
    match arg_str(args, "_render")? {
        Some(r) if r == "raw" || shape.actions.contains(&r) => Ok(Selection::Named(r)),
        Some(r) => Err(format!("unknown output action '{}'", r)),
        None if shape.actions.is_empty() => Ok(Selection::None),
        None => Ok(Selection::Default),
    }
}

/// A tool call's arguments as the call's named-argument object: every
/// argument but the `_render` selector.
fn named_args(arguments: &Args) -> String {
    let mut out = String::from("{");
    for (k, v) in arguments.iter().filter(|(k, _)| k.as_str() != "_render") {
        if out.len() > 1 {
            out.push(',');
        }
        out.push_str(&Value::String(k.clone()).to_string());
        out.push(':');
        out.push_str(v.get());
    }
    out.push('}');
    out
}

/// A daemon call request, with its args (absent, or the text they arrived
/// in).
fn call_request(command: &str, args: Option<&str>, selection: &Selection) -> String {
    format!(
        "{{\"method\":\"call\",\"command\":{}{}{}}}",
        Value::String(command.to_string()),
        args.map(|a| format!(",\"args\":{}", a)).unwrap_or_default(),
        selection.request_fields()
    )
}

use morloc_manifest::Manifest;
use morloc_runtime_types::daemon_socket::MorlocSocket;

use crate::json_help::{build_tool_shapes, McpToolShape};
use crate::process::{self, PoolSocket};

/// The MCP protocol revision this server implements. Pinned so we never have to
/// handle request batching (removed in this revision).
const SERVER_PROTOCOL_VERSION: &str = "2025-06-18";

/// Reject any single JSON-RPC line larger than this. Newline framing carries no
/// length prefix, so this is the backstop the length-prefixed pool protocol's
/// 64 MiB cap would otherwise provide.
const MAX_LINE_BYTES: usize = 64 * 1024 * 1024;

use morloc_runtime_types::daemon_error::{
    BAD_REQUEST as DAEMON_ERROR_BAD_REQUEST, INTERNAL as DAEMON_ERROR_INTERNAL,
    NOT_FOUND as DAEMON_ERROR_NOT_FOUND,
};

/// Heap ceiling for a forked `morloc eval`, written as a GHC RTS argument.
///
/// The child is a GHC-compiled binary, and `RLIMIT_AS` is the wrong instrument
/// for one. Its runtime reserves roughly a terabyte of address space at
/// startup -- untouched, so it costs no memory -- and under an `RLIMIT_AS` it
/// shrinks that reservation until it fits, which lands it just under the cap.
/// There is then no address space left for the per-capability OS thread stacks
/// it creates next, so the process dies before running any code with "failed to
/// create OS thread" on any host with enough cores. `-M` bounds the live heap
/// instead, which is the quantity actually worth bounding, and overflows
/// cleanly and diagnosably. Mirrored in morloc-runtime's `daemon_ffi.rs`; this
/// crate deliberately does not depend on that one.
const EVAL_HEAP_LIMIT: &str = "-M2G";


// JSON-RPC 2.0 error codes.
const JSONRPC_PARSE_ERROR: i32 = -32700;
const JSONRPC_INVALID_REQUEST: i32 = -32600;
const JSONRPC_METHOD_NOT_FOUND: i32 = -32601;
const JSONRPC_INVALID_PARAMS: i32 = -32602;
const JSONRPC_INTERNAL_ERROR: i32 = -32603;

/// Layout-compatible view of `daemon_ffi::DaemonResponse`. We only read it.
/// The trailing `result_bytes`/`result_len`/`mime` fields carry a raw-media
/// (`@mime`) return when we requested one via `daemon_set_output_media_bytes`.
#[repr(C)]
struct CDaemonResponse {
    id: *mut c_char,
    success: bool,
    error_kind: i32,
    result_json: *mut c_char,
    error: *mut c_char,
    result_bytes: *mut u8,
    result_len: usize,
    mime: *mut c_char,
    action: *mut c_char,
    result_text: bool,
}

extern "C" {
    fn parse_manifest(text: *const c_char, errmsg: *mut *mut c_char) -> *mut c_void;
    /// Request the raw-media response form for this thread's next
    /// `daemon_dispatch` (media-typed returns come back as raw bytes + mime).
    /// Returns the previous value. See `daemon_ffi::daemon_set_output_media_bytes`.
    fn daemon_set_output_media_bytes(on: bool) -> bool;
    fn daemon_parse_request(
        json: *const c_char,
        len: usize,
        errmsg: *mut *mut c_char,
    ) -> *mut c_void;
    fn daemon_dispatch(
        manifest: *mut c_void,
        request: *mut c_void,
        sockets: *mut c_void,
        shm_basename: *const c_char,
    ) -> *mut CDaemonResponse;
    fn daemon_free_request(req: *mut c_void);
    fn daemon_free_response(resp: *mut c_void);
}

/// Re-home stdout so the JSON-RPC stream is inviolable, and return the private
/// duplicate of the real stdout to write protocol messages to. MUST be called
/// before any pool fork or in-process eval. Also silences morloc's own
/// prologue/epilogue log lines (they would otherwise clutter stderr).
pub fn rehome_stdout_for_protocol() -> RawFd {
    // Duplicate the real stdout to a fresh high fd (>= 3). F_DUPFD_CLOEXEC so
    // spawned pools do not inherit the protocol fd.
    let protocol_fd = unsafe { libc::fcntl(libc::STDOUT_FILENO, libc::F_DUPFD_CLOEXEC, 3) };
    if protocol_fd < 0 {
        // Extremely unlikely (fd exhaustion at startup). Fall back to the raw
        // stdout fd; the alias below then can't run, so bail loudly.
        eprintln!("morloc mcp: failed to duplicate stdout for the protocol stream");
        std::process::exit(1);
    }
    // Alias fd 1 onto fd 2 so any stray write to "stdout" (pool print, eval
    // std::cout, a library banner) lands on stderr, invisible to JSON-RPC.
    unsafe {
        libc::dup2(libc::STDERR_FILENO, libc::STDOUT_FILENO);
    }
    crate::process::set_startup_env(morloc_runtime_types::env::QUIET.name, "1");
    protocol_fd
}

/// Run the MCP server loop until the client disconnects (fd 0 EOF) or a fatal
/// error. Never returns; exits the process.
pub fn serve(
    sockets: &mut [PoolSocket],
    shm_basename: &str,
    manifest_payload: &str,
    manifest: &Manifest,
    protocol_fd: RawFd,
    protocol_in: RawFd,
) -> ! {
    // Parse the manifest into the C-layout struct daemon_dispatch expects.
    let manifest_c = parse_c_manifest(manifest_payload);

    // Build the C socket array (kept alive for the whole session) and the
    // session-constant dispatch context the request handlers share.
    let (mut c_sockets, _keepalive) = build_c_sockets(sockets);
    let ctx = DispatchCtx {
        manifest_c,
        sockets_ptr: c_sockets.as_mut_ptr() as *mut c_void,
        n_pools: c_sockets.len(),
        shm: CString::new(shm_basename).unwrap(),
        calls: CallSlots::new(1),
    };

    // Every servable tool's shape; excluded commands are dropped with a
    // stderr note.
    let shapes: Vec<McpToolShape> = build_tool_shapes(manifest);
    let tools_list: Vec<Value> = shapes.iter().map(|s| s.tool.clone()).collect();
    let by_name: HashMap<&str, &McpToolShape> =
        shapes.iter().map(|s| (s.name.as_str(), s)).collect();

    let server_name = manifest.name.clone();
    let server_version = manifest.build.morloc_version.clone();

    let mut session = Session::new();
    // The requests arrive on the client's stdin, held at a private
    // descriptor; fd 0 itself is /dev/null (DAEMON-15).
    let reader = BufReader::new(unsafe {
        <std::fs::File as std::os::unix::io::FromRawFd>::from_raw_fd(protocol_in)
    });

    for line in read_lines_capped(reader) {
        let line = match line {
            Ok(l) => l,
            Err(LineError::Eof) => break, // client disconnected -> end session
            Err(LineError::TooLong) => {
                write_message(
                    protocol_fd,
                    &error_response(
                        Value::Null,
                        JSONRPC_INVALID_REQUEST,
                        "request line exceeds the maximum size",
                    ),
                );
                continue;
            }
            Err(LineError::NotText) => {
                write_message(
                    protocol_fd,
                    &error_response(Value::Null, JSONRPC_PARSE_ERROR, "request line is not valid UTF-8"),
                );
                continue;
            }
            Err(LineError::Io(e)) => {
                eprintln!("morloc mcp: input read error: {}", e);
                break;
            }
        };
        let trimmed = line.trim();
        if trimmed.is_empty() {
            continue;
        }

        let msg = match RpcMessage::parse(trimmed.as_bytes()) {
            Some(m) => m,
            None => {
                write_message(
                    protocol_fd,
                    &error_response(Value::Null, JSONRPC_PARSE_ERROR, "invalid JSON"),
                );
                continue;
            }
        };

        answer_message(protocol_fd, msg.id.as_ref(), || {
            handle_message(
                &msg,
                &mut session,
                &tools_list,
                &by_name,
                &ctx,
                &server_name,
                &server_version,
            )
        });
    }

    process::clean_exit(0);
}

pub(crate) fn answer_message(
    protocol_fd: RawFd,
    id: Option<&Value>,
    handle: impl FnOnce() -> Option<Value>,
) {
    match morloc_runtime_types::panic::catch(handle) {
        Ok(Some(response)) => write_message(protocol_fd, &response),
        Ok(None) => {}
        Err(_) => {
            // PANIC-3
            if let Some(id) = id {
                write_message(protocol_fd, &error_response(id.clone(), JSONRPC_INTERNAL_ERROR, "internal error"));
            }
            process::end_after_panic();
        }
    }
}

/// Per-connection handshake state.
struct Session {
    initialized: bool,
}

impl Session {
    fn new() -> Self {
        Session { initialized: false }
    }
}

/// Dispatch one parsed JSON-RPC message. Returns `Some(response)` for requests
/// (messages carrying an `id`) and `None` for notifications (which never get a
/// reply).
fn handle_message(
    msg: &RpcMessage,
    session: &mut Session,
    tools_list: &[Value],
    by_name: &HashMap<&str, &McpToolShape>,
    ctx: &DispatchCtx,
    server_name: &str,
    server_version: &str,
) -> Option<Value> {
    let id = msg.id.clone();
    let is_request = id.is_some();

    let method = match msg.method.as_deref() {
        Some(m) => m,
        None => {
            // A message with no method and an id is a malformed request.
            return id.map(|id| {
                error_response(id, JSONRPC_INVALID_REQUEST, "missing 'method'")
            });
        }
    };

    match method {
        "initialize" => {
            // Request-only method: a message with no `id` is a notification and
            // must neither be answered nor acted on. Ignore it.
            let Some(id) = id else { return None };
            // Version negotiation: echo the client's requested version when we
            // support it, else advertise ours.
            let version = match msg.param_str("protocolVersion") {
                Some(v) if v == SERVER_PROTOCOL_VERSION => v,
                _ => SERVER_PROTOCOL_VERSION.to_string(),
            };
            Some(result_response(
                id,
                json!({
                    "protocolVersion": version,
                    "capabilities": { "tools": { "listChanged": false } },
                    "serverInfo": { "name": server_name, "version": server_version },
                }),
            ))
        }
        "notifications/initialized" => {
            session.initialized = true;
            None
        }
        "ping" => {
            // Answerable at any point in the lifecycle.
            id.map(|id| result_response(id, json!({})))
        }
        "tools/list" => {
            // Request-only (see `initialize`): ignore an id-less notification.
            let Some(id) = id else { return None };
            if !session.initialized {
                return Some(error_response(
                    id,
                    JSONRPC_INVALID_REQUEST,
                    "received tools/list before initialization completed",
                ));
            }
            Some(result_response(id, json!({ "tools": tools_list })))
        }
        "tools/call" => {
            // Request-only (see `initialize`): ignore an id-less notification so
            // a tool is never executed for a message that gets no reply.
            let Some(id) = id else { return None };
            if !session.initialized {
                return Some(error_response(
                    id,
                    JSONRPC_INVALID_REQUEST,
                    "received tools/call before initialization completed",
                ));
            }
            Some(handle_tools_call(id, msg, by_name, ctx))
        }
        other => {
            if is_request {
                Some(error_response(
                    id.unwrap_or(Value::Null),
                    JSONRPC_METHOD_NOT_FOUND,
                    &format!("unknown method '{}'", other),
                ))
            } else {
                // Unknown notification (e.g. notifications/cancelled): ignore.
                None
            }
        }
    }
}

/// Service one `tools/call`: forward the named `arguments` to
/// `daemon_dispatch`, which reads them as every interface does, and shape the
/// result. Argument problems become JSON-RPC
/// errors; execution problems become a normal result with `isError: true`.
fn handle_tools_call(
    id: Value,
    msg: &RpcMessage,
    by_name: &HashMap<&str, &McpToolShape>,
    ctx: &DispatchCtx,
) -> Value {
    let (name, arguments) = match tool_call_params(msg) {
        Ok(p) => p,
        Err(e) => return error_response(id, JSONRPC_INVALID_PARAMS, e),
    };
    let shape = match by_name.get(name.as_str()) {
        Some(s) => *s,
        None => {
            return error_response(
                id,
                JSONRPC_INVALID_PARAMS,
                &format!("unknown tool '{}'", name),
            )
        }
    };

    let selection = match tool_selection(shape, &arguments) {
        Ok(sel) => sel,
        Err(e) => return error_response(id, JSONRPC_INVALID_PARAMS, &e),
    };
    let args = named_args(&arguments);
    match ctx.dispatch(&call_request(&shape.name, Some(&args), &selection), &shape.name) {
        Ok(result) => result_response(id, result),
        Err(DispatchError::Request(e)) => error_response(id, JSONRPC_INVALID_PARAMS, &e),
        // Execution failure (pool error, @throw, recovering, internal):
        // report as a tool result with isError, not a protocol error, so
        // the model can read and react to the failure.
        Err(DispatchError::Call(message)) => result_response(id, tool_error(&message)),
    }
}

fn tool_error(message: &str) -> Value {
    json!({ "content": [ { "type": "text", "text": message } ], "isError": true })
}

/// Session-constant execution backend: the C manifest, socket array, pool count,
/// and SHM basename that every `tools/call` dispatches against. Built once in
/// `serve` and shared by reference so the request handlers don't thread four raw
/// FFI pointers apiece.
struct DispatchCtx {
    manifest_c: *mut c_void,
    sockets_ptr: *mut c_void,
    n_pools: usize,
    shm: CString,
    calls: CallSlots,
}

// DAEMON-16
unsafe impl Send for DispatchCtx {}
unsafe impl Sync for DispatchCtx {}

/// The calls a server runs at once (DAEMON-16); a call past them waits.
struct CallSlots {
    free: Mutex<usize>,
    freed: Condvar,
}

struct CallSlot<'a>(&'a CallSlots);

impl Drop for CallSlot<'_> {
    fn drop(&mut self) {
        // PANIC-4
        let mut free = self.0.free.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
        *free += 1;
        self.0.freed.notify_one();
    }
}

impl CallSlots {
    fn new(n: usize) -> Self {
        CallSlots { free: Mutex::new(n), freed: Condvar::new() }
    }

    fn take(&self) -> CallSlot<'_> {
        // PANIC-4
        let free = self.free.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
        let mut free = self.freed.wait_while(free, |n| *n == 0).unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
        *free -= 1;
        CallSlot(self)
    }
}

/// Why a dispatch failed: the request itself (an unknown command or action,
/// a bad argument), answered as invalid params; or the call.
enum DispatchError {
    Request(String),
    Call(String),
}

impl DispatchCtx {
    /// Marshal a call-request JSON through `daemon_parse_request` +
    /// `daemon_dispatch` and build the MCP tool result from the response.
    /// Raw output (a `@mime` value, a `@render` action) comes back as bytes
    /// and becomes a content block without an owning copy. On an INTERNAL
    /// failure a pool may have died, so probe liveness and run crash recovery
    /// (a fast no-op when all pools are alive) before returning, so a
    /// subsequent call can succeed.
    fn dispatch(&self, request_str: &str, command: &str) -> Result<Value, DispatchError> {
        let _slot = self.calls.take();
        // SHM-8: a pool that ended since the last call is recovered first.
        process::mcp_recover_pools(self.n_pools);
        let req_c = CString::new(request_str).unwrap();

        let mut errmsg: *mut c_char = ptr::null_mut();
        let req = unsafe {
            daemon_parse_request(req_c.as_ptr(), request_str.len(), &mut errmsg)
        };
        if req.is_null() {
            let msg = process::take_c_errmsg(errmsg).unwrap_or_else(|| "unknown error".into());
            return Err(DispatchError::Request(format!("failed to build call request: {}", msg)));
        }

        // Request the raw-media response form for this one dispatch (same thread,
        // so the backend's thread-local sees it), then restore.
        let prev = unsafe { daemon_set_output_media_bytes(true) };
        let resp =
            unsafe { daemon_dispatch(self.manifest_c, req, self.sockets_ptr, self.shm.as_ptr()) };
        unsafe { daemon_set_output_media_bytes(prev) };
        unsafe { daemon_free_request(req) };

        if resp.is_null() {
            return Err(DispatchError::Call("dispatch returned no response".into()));
        }

        let outcome = unsafe {
            if (*resp).success {
                if !(*resp).result_bytes.is_null() {
                    let bytes =
                        std::slice::from_raw_parts((*resp).result_bytes, (*resp).result_len);
                    let mime = cstr_to_string((*resp).mime).unwrap_or_default();
                    let action = cstr_to_string((*resp).action).unwrap_or_else(|| "raw".into());
                    media_result(bytes, &mime, (*resp).result_text, command, &action)
                        .map_err(DispatchError::Call)
                } else {
                    result_text((*resp).result_json)
                        .and_then(tool_result_object)
                        .map_err(DispatchError::Call)
                }
            } else {
                let kind = (*resp).error_kind;
                let msg = cstr_to_string((*resp).error)
                    .unwrap_or_else(|| "dispatch failed".to_string());
                if kind == DAEMON_ERROR_INTERNAL {
                    process::mcp_recover_pools_after_failure(self.n_pools);
                }
                if kind == DAEMON_ERROR_BAD_REQUEST || kind == DAEMON_ERROR_NOT_FOUND {
                    Err(DispatchError::Request(msg))
                } else {
                    Err(DispatchError::Call(msg))
                }
            }
        };
        unsafe { daemon_free_response(resp as *mut c_void) };
        outcome
    }
}

/// Bytes one JSON-RPC line may hold, outbound as inbound.
const MAX_RESULT_LINE: usize = MAX_LINE_BYTES;

/// The bytes `s` takes as the body of a JSON string.
fn json_escaped_len(s: &[u8]) -> usize {
    s.iter()
        .map(|&b| match b {
            b'"' | b'\\' | b'\n' | b'\r' | b'\t' | 0x08 | 0x0c => 2,
            0..=0x1f => 6,
            _ => 1,
        })
        .sum()
}

fn too_large(size: usize) -> String {
    format!(
        "the result needs {} bytes on the MCP line, past its cap of {}; \
         run the command over HTTP or from the command line",
        size, MAX_RESULT_LINE
    )
}

/// Overhead the JSON-RPC envelope adds to a result's content.
const ENVELOPE: usize = 4096;

/// The MCP `result` object for a JSON value: compact text, mirrored into
/// `structuredContent` when it is an object. Only an object is parsed.
fn tool_result_object(result_json: &str) -> Result<Value, String> {
    let object = result_json.trim_start().starts_with('{');
    let size = json_escaped_len(result_json.as_bytes())
        + if object { result_json.len() } else { 0 }
        + ENVELOPE;
    if size > MAX_RESULT_LINE {
        return Err(too_large(size));
    }
    let parsed: Option<Value> = if object { serde_json::from_str(result_json).ok() } else { None };
    let text = match &parsed {
        Some(v) => v.to_string(),
        None => compact_json(result_json)
            .or_else(|| serde_json::from_str::<Value>(result_json).ok().map(|v| v.to_string()))
            .unwrap_or_else(|| result_json.to_string()),
    };
    let mut result = Map::new();
    result.insert("content".into(), json!([ { "type": "text", "text": text } ]));
    if let Some(v @ Value::Object(_)) = parsed {
        result.insert("structuredContent".into(), v);
    }
    result.insert("isError".into(), Value::Bool(false));
    Ok(Value::Object(result))
}

/// `json` as serde_json writes it after reading it: no whitespace outside
/// strings, each string in serde_json's escapes, each exponent as `e`
/// and a sign, and `-0` as `0`. None when a string holds an escape
/// serde_json would refuse, or an object repeats a key (serde_json keeps
/// only the last), so the caller takes serde_json's own reading.
fn compact_json(json: &str) -> Option<String> {
    let b = json.as_bytes();
    let mut out: Vec<u8> = Vec::with_capacity(b.len());
    let mut keys: Vec<Option<std::collections::HashSet<Vec<u8>>>> = Vec::new();
    let mut i = 0;
    while i < b.len() {
        match b[i] {
            b' ' | b'\t' | b'\n' | b'\r' => i += 1,
            b'"' => {
                let start = out.len();
                i = compact_string(b, i + 1, &mut out)?;
                let mut j = i;
                while j < b.len() && matches!(b[j], b' ' | b'\t' | b'\n' | b'\r') {
                    j += 1;
                }
                if b.get(j) == Some(&b':') {
                    if let Some(Some(seen)) = keys.last_mut() {
                        if !seen.insert(out[start..].to_vec()) {
                            return None;
                        }
                    }
                }
            }
            b'-' | b'0'..=b'9' => i = compact_number(b, i, &mut out),
            c => {
                match c {
                    b'{' => keys.push(Some(std::collections::HashSet::new())),
                    b'[' => keys.push(None),
                    b'}' | b']' => {
                        keys.pop();
                    }
                    _ => {}
                }
                out.push(c);
                i += 1;
            }
        }
    }
    String::from_utf8(out).ok()
}

fn compact_number(b: &[u8], start: usize, out: &mut Vec<u8>) -> usize {
    let mut i = start;
    while i < b.len() && matches!(b[i], b'-' | b'+' | b'.' | b'e' | b'E' | b'0'..=b'9') {
        i += 1;
    }
    let num = &b[start..i];
    if num == b"-0" {
        out.push(b'0');
        return i;
    }
    match num.iter().position(|&c| c == b'e' || c == b'E') {
        Some(e) => {
            out.extend_from_slice(&num[..e]);
            out.push(b'e');
            if !matches!(num.get(e + 1), Some(b'+') | Some(b'-')) {
                out.push(b'+');
            }
            out.extend_from_slice(&num[e + 1..]);
        }
        None => out.extend_from_slice(num),
    }
    i
}

fn compact_string(b: &[u8], mut i: usize, out: &mut Vec<u8>) -> Option<usize> {
    out.push(b'"');
    loop {
        let run = i;
        while i < b.len() && b[i] != b'"' && b[i] != b'\\' {
            i += 1;
        }
        out.extend_from_slice(&b[run..i]);
        match b.get(i)? {
            b'"' => {
                out.push(b'"');
                return Some(i + 1);
            }
            _ => {
                let (c, next) = unescape(b, i + 1)?;
                push_escaped(c, out);
                i = next;
            }
        }
    }
}

fn unescape(b: &[u8], i: usize) -> Option<(char, usize)> {
    let c = match b.get(i)? {
        b'"' => '"',
        b'\\' => '\\',
        b'/' => '/',
        b'b' => '\u{8}',
        b'f' => '\u{c}',
        b'n' => '\n',
        b'r' => '\r',
        b't' => '\t',
        b'u' => {
            let hi = hex4(b, i + 1)?;
            return match hi {
                0xD800..=0xDBFF => {
                    if b.get(i + 5) != Some(&b'\\') || b.get(i + 6) != Some(&b'u') {
                        return None;
                    }
                    let lo = hex4(b, i + 7)?;
                    if !(0xDC00..=0xDFFF).contains(&lo) {
                        return None;
                    }
                    Some((char::from_u32(0x10000 + ((hi - 0xD800) << 10) + (lo - 0xDC00))?, i + 11))
                }
                0xDC00..=0xDFFF => None,
                _ => Some((char::from_u32(hi)?, i + 5)),
            };
        }
        _ => return None,
    };
    Some((c, i + 1))
}

fn hex4(b: &[u8], i: usize) -> Option<u32> {
    let s = std::str::from_utf8(b.get(i..i + 4)?).ok()?;
    if !s.bytes().all(|c| c.is_ascii_hexdigit()) {
        return None;
    }
    u32::from_str_radix(s, 16).ok()
}

fn push_escaped(c: char, out: &mut Vec<u8>) {
    match c {
        '"' => out.extend_from_slice(b"\\\""),
        '\\' => out.extend_from_slice(b"\\\\"),
        '\n' => out.extend_from_slice(b"\\n"),
        '\r' => out.extend_from_slice(b"\\r"),
        '\t' => out.extend_from_slice(b"\\t"),
        '\u{8}' => out.extend_from_slice(b"\\b"),
        '\u{c}' => out.extend_from_slice(b"\\f"),
        c if (c as u32) < 0x20 => {
            const HEX: &[u8; 16] = b"0123456789abcdef";
            out.extend_from_slice(b"\\u00");
            out.push(HEX[(c as usize) >> 4]);
            out.push(HEX[(c as usize) & 0xf]);
        }
        c => {
            let mut buf = [0u8; 4];
            out.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
        }
    }
}

/// The MCP `result` object for raw output: raster images and
/// audio as their content blocks; anything else as an embedded resource with
/// its media type, its text when it is text, else its bytes in base64. The
/// server declares no `resources` capability: a result's resource is never
/// listed or read back.
fn media_result(bytes: &[u8], mime: &str, text: bool, command: &str, action: &str) -> Result<Value, String> {
    let essence = mime.split(';').next().unwrap_or("").trim().to_ascii_lowercase();
    let as_text = if text { std::str::from_utf8(bytes).ok() } else { None };
    let size = match as_text {
        Some(t) => json_escaped_len(t.as_bytes()),
        None => bytes.len().div_ceil(3) * 4,
    } + ENVELOPE;
    if size > MAX_RESULT_LINE {
        return Err(too_large(size));
    }
    let block = match essence.as_str() {
        "image/png" | "image/jpeg" | "image/gif" | "image/webp" => json!({
            "type": "image",
            "data": base64_encode(bytes),
            "mimeType": essence,
        }),
        e if e.starts_with("audio/") => json!({
            "type": "audio",
            "data": base64_encode(bytes),
            "mimeType": essence,
        }),
        _ => {
            let uri = format!("morloc://result/{}/{}/{}", command, action, new_session_id());
            match as_text {
                Some(t) => json!({
                    "type": "resource",
                    "resource": { "uri": uri, "mimeType": mime, "text": t },
                }),
                None => json!({
                    "type": "resource",
                    "resource": { "uri": uri, "mimeType": mime, "blob": base64_encode(bytes) },
                }),
            }
        }
    };
    Ok(json!({ "content": [block], "isError": false }))
}

fn base64_encode(bytes: &[u8]) -> String {
    use base64::Engine;
    base64::engine::general_purpose::STANDARD.encode(bytes)
}

// -- JSON-RPC envelope helpers ------------------------------------------------

fn result_response(id: Value, result: Value) -> Value {
    json!({ "jsonrpc": "2.0", "id": id, "result": result })
}

fn error_response(id: Value, code: i32, message: &str) -> Value {
    json!({
        "jsonrpc": "2.0",
        "id": id,
        "error": { "code": code, "message": message },
    })
}

// -- FFI + IO plumbing --------------------------------------------------------

fn parse_c_manifest(payload: &str) -> *mut c_void {
    let payload_c = CString::new(payload).unwrap();
    let mut errmsg: *mut c_char = ptr::null_mut();
    let m = unsafe { parse_manifest(payload_c.as_ptr(), &mut errmsg) };
    if m.is_null() {
        let msg = process::take_c_errmsg(errmsg).unwrap_or_else(|| "unknown error".into());
        eprintln!("morloc mcp: failed to parse manifest: {}", msg);
        process::clean_exit(1);
    }
    m
}

/// Build the C `MorlocSocket` array (the canonical shared FFI type) from the
/// nexus's `PoolSocket`s. Returns the array plus the owned `CString`s that back
/// its pointers (kept alive by the caller for the session's lifetime).
///
/// `socket_filename` is stable across pool-crash recovery (recovery changes only
/// the SHM basename, not socket paths), so `daemon_dispatch` keeps working after
/// a recovery without rebuilding this array.
fn build_c_sockets(sockets: &[PoolSocket]) -> (Vec<MorlocSocket>, Vec<Vec<CString>>) {
    let mut c_sockets: Vec<MorlocSocket> = Vec::with_capacity(sockets.len());
    let mut keepalive: Vec<Vec<CString>> = Vec::new();

    for sock in sockets.iter() {
        let lang_c = CString::new(sock.lang.as_str()).unwrap();
        let socket_c = CString::new(sock.socket_path.as_str()).unwrap();

        let mut cmd_ptrs: Vec<*mut c_char> = Vec::new();
        let mut cmd_strs: Vec<CString> = Vec::new();
        for arg in &sock.syscmd {
            let c = CString::new(arg.to_bytes()).unwrap();
            cmd_ptrs.push(c.as_ptr() as *mut c_char);
            cmd_strs.push(c);
        }
        cmd_ptrs.push(ptr::null_mut());

        c_sockets.push(MorlocSocket {
            lang: lang_c.as_ptr() as *mut c_char,
            syscmd: cmd_ptrs.as_ptr() as *mut *mut c_char,
            socket_filename: socket_c.as_ptr() as *mut c_char,
            pid: sock.pid,
        });

        // The syscmd pointer array must also outlive the loop.
        std::mem::forget(cmd_ptrs);
        keepalive.push(cmd_strs);
        keepalive.push(vec![lang_c, socket_c]);
    }

    (c_sockets, keepalive)
}

/// A daemon response's result text; `null` when it has none.
unsafe fn result_text<'a>(p: *const c_char) -> Result<&'a str, String> {
    if p.is_null() {
        return Ok("null");
    }
    CStr::from_ptr(p)
        .to_str()
        .map_err(|e| format!("the daemon's result is not UTF-8 (byte {} is not)", e.valid_up_to()))
}

fn cstr_to_string(p: *const c_char) -> Option<String> {
    if p.is_null() {
        None
    } else {
        Some(unsafe { CStr::from_ptr(p).to_string_lossy().into_owned() })
    }
}

/// Write one JSON-RPC message to the protocol fd, newline-terminated. Never
/// uses `println!` (fd 1 is aliased to stderr). Errors on the protocol fd end
/// the session.
fn write_message(protocol_fd: RawFd, msg: &Value) {
    let mut bytes = msg.to_string().into_bytes();
    bytes.push(b'\n');
    let mut off = 0usize;
    while off < bytes.len() {
        let n = unsafe {
            libc::write(
                protocol_fd,
                bytes.as_ptr().add(off) as *const c_void,
                bytes.len() - off,
            )
        };
        if n < 0 {
            let e = std::io::Error::last_os_error();
            if e.raw_os_error() == Some(libc::EINTR) {
                continue;
            }
            eprintln!("morloc mcp: protocol write failed: {}", e);
            process::clean_exit(1);
        }
        if n == 0 {
            eprintln!("morloc mcp: protocol stream closed");
            process::clean_exit(0);
        }
        off += n as usize;
    }
}

#[derive(Debug)]
enum LineError {
    Eof,
    TooLong,
    NotText,
    Io(std::io::Error),
}

/// Iterator of newline-delimited lines with a hard per-line size cap. When a
/// line exceeds the cap it is discarded up to and including its terminating
/// newline before `TooLong` is yielded, so the next call resumes at a clean
/// line boundary rather than re-parsing the over-long line's tail.
fn read_lines_capped<R: BufRead>(mut reader: R) -> impl Iterator<Item = Result<String, LineError>> {
    std::iter::from_fn(move || {
        let mut buf: Vec<u8> = Vec::new();
        // Set once the line passes the cap: the rest of it (through its newline)
        // is drained and dropped instead of accumulated.
        let mut overflow = false;
        loop {
            let available = match reader.fill_buf() {
                Ok(b) => b,
                Err(ref e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
                Err(e) => return Some(Err(LineError::Io(e))),
            };
            if available.is_empty() {
                // EOF. Report an unterminated over-long line, else emit a
                // trailing partial line if any, else stop.
                if overflow {
                    return Some(Err(LineError::TooLong));
                }
                if buf.is_empty() {
                    return Some(Err(LineError::Eof));
                }
                return Some(String::from_utf8(buf).map_err(|_| LineError::NotText));
            }
            if let Some(pos) = available.iter().position(|&b| b == b'\n') {
                if overflow {
                    // End of the over-long line reached; drop it and report.
                    reader.consume(pos + 1);
                    return Some(Err(LineError::TooLong));
                }
                buf.extend_from_slice(&available[..pos]);
                reader.consume(pos + 1);
                if buf.len() > MAX_LINE_BYTES {
                    return Some(Err(LineError::TooLong));
                }
                return Some(String::from_utf8(buf).map_err(|_| LineError::NotText));
            } else {
                let consumed = available.len();
                if !overflow {
                    buf.extend_from_slice(available);
                    if buf.len() > MAX_LINE_BYTES {
                        // Stop accumulating; drain the remainder of this line.
                        overflow = true;
                        buf = Vec::new();
                    }
                }
                reader.consume(consumed);
            }
        }
    })
}

// ===========================================================================
// Streamable-HTTP transport (`mcp --http-port N`)
// ===========================================================================
//
// A second loop around the exact same message core (`handle_message`), tool
// shapes, argument inversion, `_render`/`@mime` media blocks, and
// `daemon_dispatch` backend the stdio server uses -- only the wire framing
// differs. Implements the MCP "Streamable HTTP" transport in its simplest
// spec-compliant form:
//
//   POST /mcp   -> JSON-RPC request in the body; single `application/json`
//                  response (200), or 202 for a notification (no reply).
//   GET  /mcp   -> 405 (this server offers no server-initiated SSE stream,
//                  which the spec explicitly permits).
//   DELETE /mcp -> terminate the session.
//
// Concurrency: connections and request reads run per-thread; a single global
// mutex serializes execution because the language pools are shared,
// single-socket, mutable processes -- two dispatches must never interleave on
// a pool socket. Clients are isolated by `Mcp-Session-Id`. Parallel execution
// (a pool-replication / worker model) is deliberately out of scope here.
//
// Because the endpoint is network-reachable, request reads are bounded (header
// and body size caps, total read deadlines, a cap on open connections) and
// the session table is bounded (idle TTL + a hard cap), so a slow or abusive
// client cannot exhaust memory or threads (model/runtime/network.md NET-2, NET-3).

/// Cap on connections served at once; past it a connection is answered 503.
const MAX_CONNECTIONS: usize = 128;

static OPEN_CONNECTIONS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// A place among the connections served at once, given back on drop.
pub(crate) struct ConnectionSlot;

impl Drop for ConnectionSlot {
    fn drop(&mut self) {
        OPEN_CONNECTIONS.fetch_sub(1, std::sync::atomic::Ordering::SeqCst);
    }
}

// NET-3
pub(crate) fn connection_slot() -> Option<ConnectionSlot> {
    use std::sync::atomic::Ordering;
    let mut n = OPEN_CONNECTIONS.load(Ordering::SeqCst);
    while n < MAX_CONNECTIONS {
        match OPEN_CONNECTIONS.compare_exchange_weak(n, n + 1, Ordering::SeqCst, Ordering::SeqCst) {
            Ok(_) => return Some(ConnectionSlot),
            Err(cur) => n = cur,
        }
    }
    None
}

/// A failed accept: with the descriptor table full, wait for one to free
/// instead of retrying at once; otherwise report it.
pub(crate) fn accept_failed(server: &str, e: &std::io::Error) {
    if matches!(e.raw_os_error(), Some(libc::EMFILE | libc::ENFILE | libc::ENOBUFS | libc::ENOMEM)) {
        std::thread::sleep(Duration::from_millis(50));
    } else {
        eprintln!("{server}: accept error: {e}");
    }
}

/// Answer a connection past the cap without reading from it.
pub(crate) fn refuse_busy(mut stream: TcpStream) {
    let _ = stream.set_nonblocking(true);
    let _ = stream.write_all(&http_json(503, br#"{"error":"too many connections"}"#, false));
    // NET-3: unread request bytes at close would reset the connection and lose the reply.
    let _ = stream.shutdown(std::net::Shutdown::Write);
    let mut buf = [0u8; 4096];
    for _ in 0..16 {
        if !matches!(stream.read(&mut buf), Ok(n) if n > 0) {
            break;
        }
    }
}

/// A connection read under a deadline that holds however the bytes trickle
/// in (NET-2): each read may wait only for the time left.
struct DeadlineReader {
    stream: TcpStream,
    until: std::rc::Rc<std::cell::Cell<Instant>>,
}

impl Read for DeadlineReader {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        let left = self.until.get().saturating_duration_since(Instant::now());
        if left.is_zero() {
            return Err(std::io::Error::new(std::io::ErrorKind::TimedOut, "the client took too long to send its request"));
        }
        self.stream.set_read_timeout(Some(left))?;
        self.stream.read(buf).map_err(|e| match e.kind() {
            std::io::ErrorKind::WouldBlock => std::io::Error::new(std::io::ErrorKind::TimedOut, e),
            _ => e,
        })
    }
}

/// Cap on a single request-line / header line. Longer -> the request is
/// rejected and the connection closed.
const MAX_HEADER_LINE_BYTES: u64 = 16 * 1024;

/// Cap on the number of header lines in one request.
const MAX_HEADERS: usize = 128;

/// Idle time after which a session is evicted (bounds the session table when
/// clients disconnect without sending `DELETE /mcp`).
const SESSION_TTL: Duration = Duration::from_secs(3600);

/// Hard cap on live sessions (backstop against initialize floods).
const MAX_SESSIONS: usize = 10_000;

/// One session's state: the handshake flag, a last-seen stamp for TTL
/// eviction, and the requests it has in progress.
struct SessionInfo {
    initialized: bool,
    last_seen: Instant,
    in_flight: usize,
}

/// The MCP sessions of an HTTP server, bounded by TTL + MAX_SESSIONS
/// (DAEMON-16).
struct Sessions(Mutex<HashMap<String, SessionInfo>>);

impl Sessions {
    fn new() -> Self {
        Sessions(Mutex::new(HashMap::new()))
    }

    /// Admit one request: the session it names, or a new one on `initialize`,
    /// with its handshake flag; otherwise the reply refusing it.
    fn begin(&self, method: &str, sid: Option<&str>, keep_alive: bool) -> Result<(String, bool), Vec<u8>> {
        let now = Instant::now();
        // PANIC-4
        let Ok(mut sessions) = self.0.lock() else { return Err(poisoned_reply()) };
        if method == "initialize" {
            if !prune_sessions(&mut sessions, now) {
                return Err(http_json(503, br#"{"error":"too many sessions"}"#, keep_alive));
            }
            let id = new_session_id();
            sessions.insert(id.clone(), SessionInfo { initialized: false, last_seen: now, in_flight: 1 });
            return Ok((id, false));
        }
        let Some(id) = sid else {
            return Err(http_json(400, br#"{"error":"missing Mcp-Session-Id header"}"#, keep_alive));
        };
        match sessions.get_mut(id) {
            Some(s) => {
                s.in_flight += 1;
                s.last_seen = now;
                Ok((id.to_string(), s.initialized))
            }
            None => Err(http_json(404, br#"{"error":"unknown or expired session; re-initialize"}"#, keep_alive)),
        }
    }

    /// End a request `begin` admitted; false if the table is poisoned.
    fn end(&self, id: &str, initialized: bool) -> bool {
        // PANIC-4
        let Ok(mut sessions) = self.0.lock() else { return false };
        if let Some(s) = sessions.get_mut(id) {
            s.in_flight -= 1;
            s.initialized |= initialized;
            s.last_seen = Instant::now();
        }
        true
    }

    fn remove(&self, id: &str) -> bool {
        // PANIC-4
        let Ok(mut sessions) = self.0.lock() else { return false };
        sessions.remove(id);
        true
    }
}

/// An MCP server over HTTP.
struct HttpServer {
    ctx: DispatchCtx,
    by_name: HashMap<&'static str, &'static McpToolShape>,
    tools_list: Vec<Value>,
    server_name: String,
    server_version: String,
    sessions: Sessions,
}

/// Serve the program's MCP tool surface over HTTP. Never returns.
pub fn serve_http(
    sockets: &mut [PoolSocket],
    shm_basename: &str,
    manifest_payload: &str,
    manifest: &Manifest,
    bind_host: &str,
    auth_token: Option<String>,
    allow_no_auth: bool,
    port: u16,
) -> ! {
    let manifest_c = parse_c_manifest(manifest_payload);

    // The C socket array and its backing CStrings must have stable,
    // process-lifetime addresses: `daemon_dispatch` reads them on every call,
    // from any connection thread. serve_http never returns, so leak both.
    let (c_sockets, keepalive) = build_c_sockets(sockets);
    let mut boxed = c_sockets.into_boxed_slice();
    let n_pools = boxed.len();
    let sockets_ptr = boxed.as_mut_ptr() as *mut c_void;
    std::mem::forget(boxed);
    std::mem::forget(keepalive);

    let shapes: &'static [McpToolShape] = Box::leak(build_tool_shapes(manifest).into_boxed_slice());
    let tools_list: Vec<Value> = shapes.iter().map(|s| s.tool.clone()).collect();

    let state = Arc::new(HttpServer {
        ctx: DispatchCtx {
            manifest_c,
            sockets_ptr,
            n_pools,
            shm: CString::new(shm_basename).unwrap(),
            calls: CallSlots::new(morloc_runtime_types::daemon_socket::daemon_workers(n_pools)),
        },
        by_name: shapes.iter().map(|s| (s.name.as_str(), s)).collect(),
        tools_list,
        server_name: manifest.name.clone(),
        server_version: manifest.build.morloc_version.clone(),
        sessions: Sessions::new(),
    });

    let addr = format!("{}:{}", bind_host, port);
    let listener = match TcpListener::bind(&addr) {
        Ok(l) => l,
        Err(e) => {
            eprintln!("morloc mcp: failed to bind {}: {}", addr, e);
            process::clean_exit(1);
        }
    };
    let bound = listener
        .local_addr()
        .map(|a| a.to_string())
        .unwrap_or_else(|_| addr.clone());
    // Fail closed: a non-loopback bind with no token would be an open,
    // unauthenticated endpoint on the network. Refuse unless explicitly
    // overridden (the manager passes --allow-no-auth for a loopback-only
    // publish, where the container nexus binds 0.0.0.0 but only loopback
    // reaches it).
    if open_bind_refused(bind_host, auth_token.is_some(), allow_no_auth) {
        eprintln!(
            "morloc mcp: refusing to serve on {} with no auth token (bind is not \
             loopback). Set --auth-token / MORLOC_MCP_TOKEN, or pass --allow-no-auth \
             to override.",
            bound
        );
        process::clean_exit(1);
    }
    eprintln!(
        "morloc mcp: serving \"{}\" over HTTP at http://{}/mcp",
        manifest.name, bound
    );

    let token = Arc::new(auth_token);
    for incoming in listener.incoming() {
        match incoming {
            Ok(stream) => {
                let Some(slot) = connection_slot() else {
                    refuse_busy(stream);
                    continue;
                };
                let st = Arc::clone(&state);
                let tk = Arc::clone(&token);
                std::thread::spawn(move || {
                    let _slot = slot;
                    serve_conn(stream, |req, ka| build_response(req, &st, tk.as_ref().as_deref(), ka))
                });
            }
            Err(e) => accept_failed("morloc mcp", &e),
        }
    }
    process::clean_exit(0);
}

/// One keep-alive HTTP connection: read requests until EOF/timeout/`close` and
/// reply, delegating each request to `respond`. Shared by the single-program
/// MCP server and the multi-module front-end, which differ only in how they
/// build the response.
pub(crate) fn serve_conn<F>(stream: TcpStream, mut respond: F)
where
    F: FnMut(&HttpRequest, bool) -> Vec<u8>,
{
    use morloc_runtime_types::net_limits::{body_limit, HEAD_LIMIT};
    let mut writer = match stream.try_clone() {
        Ok(w) => w,
        Err(_) => return,
    };
    let until = std::rc::Rc::new(std::cell::Cell::new(Instant::now() + HEAD_LIMIT));
    let mut reader = BufReader::new(DeadlineReader { stream, until: until.clone() });
    loop {
        // NET-2: the wait for a request, its line and headers share one deadline.
        until.set(Instant::now() + HEAD_LIMIT);
        let req = match read_http_request(&mut reader, |len| until.set(Instant::now() + body_limit(len))) {
            Ok(ReadOutcome::Request(r)) => r,
            Ok(ReadOutcome::TooLarge(why)) => {
                // NET-10
                use morloc_runtime_types::daemon_error::{error_body, http_status, LIMIT};
                let body = error_body(LIMIT, why);
                let _ = writer.write_all(&http_json(http_status(LIMIT, false) as u16, body.as_bytes(), false));
                let fd = std::os::unix::io::IntoRawFd::into_raw_fd(writer);
                unsafe { morloc_runtime_types::net_limits::linger_close(fd) };
                return;
            }
            Ok(ReadOutcome::Bad(why)) => {
                use morloc_runtime_types::daemon_error::{error_body, http_status, BAD_REQUEST};
                let body = error_body(BAD_REQUEST, &why);
                let _ = writer.write_all(&http_json(http_status(BAD_REQUEST, false) as u16, body.as_bytes(), false));
                let fd = std::os::unix::io::IntoRawFd::into_raw_fd(writer);
                unsafe { morloc_runtime_types::net_limits::linger_close(fd) };
                return;
            }
            _ => break, // EOF, malformed, or IO error -> close
        };
        let keep_alive = header_get(&req.headers, "connection")
            .map(|v| !v.eq_ignore_ascii_case("close"))
            .unwrap_or(true);
        let Some(request) = process::begin_request() else {
            let _ = writer.write_all(&http_json(503, br#"{"error":"server is shutting down"}"#, false));
            break;
        };
        let resp = match morloc_runtime_types::panic::catch(|| respond(&req, keep_alive)) {
            Ok(resp) => resp,
            Err(_) => {
                // PANIC-3
                process::refuse_new_work();
                let _ = writer.write_all(&http_json(500, br#"{"error":"internal error"}"#, false));
                let _ = writer.shutdown(std::net::Shutdown::Both);
                drop(request);
                process::end_after_panic();
            }
        };
        let resp = if req.method == "HEAD" { without_body(resp) } else { resp };
        if writer.write_all(&resp).is_err() {
            break;
        }
        let _ = writer.flush();
        drop(request);
        if !keep_alive {
            break;
        }
    }
}

/// A parsed HTTP request. Header names are lowercased for case-insensitive
/// lookup; the body is the exact Content-Length bytes.
pub(crate) struct HttpRequest {
    method: String,
    pub(crate) path: String,
    headers: Vec<(String, String)>,
    body: Vec<u8>,
}

/// What one read of a connection gave.
enum ReadOutcome {
    Request(HttpRequest),
    /// End of file before a request began.
    Closed,
    /// Refused for its size (NET-10): an over-long line or body, or too many
    /// headers.
    TooLarge(&'static str),
    /// Refused as malformed, with the reason.
    Bad(String),
}

/// Read one request from the buffered connection. Every line is size-capped
/// and the body is read incrementally up to Content-Length, so a hostile
/// Content-Length or header flood cannot force a large up-front allocation.
/// The head is parsed as every server parses it (NET-10).
fn read_http_request<R: BufRead>(reader: &mut R, on_body: impl FnOnce(usize)) -> std::io::Result<ReadOutcome> {
    let mut head: Vec<u8> = Vec::new();
    let mut lines = 0usize;
    loop {
        let start = head.len();
        let n = reader.take(MAX_HEADER_LINE_BYTES).read_until(b'\n', &mut head)?;
        if n == 0 {
            if head.is_empty() {
                return Ok(ReadOutcome::Closed);
            }
            return Ok(ReadOutcome::Bad("the connection closed inside the request head".into()));
        }
        if head.last() != Some(&b'\n') {
            if n as u64 >= MAX_HEADER_LINE_BYTES {
                return Ok(ReadOutcome::TooLarge(if lines == 0 {
                    "the request line is too long"
                } else {
                    "a request header is too long"
                }));
            }
            return Ok(ReadOutcome::Bad("the connection closed inside the request head".into()));
        }
        let blank = matches!(&head[start..], b"\r\n" | b"\n");
        if blank && lines == 0 {
            // RFC 9112 2.2: an empty line before the request line is ignored.
            head.clear();
            continue;
        }
        if blank {
            break;
        }
        lines += 1;
        if lines > MAX_HEADERS {
            return Ok(ReadOutcome::TooLarge("the request has too many headers"));
        }
    }
    let parsed = match morloc_runtime_types::http_head::parse(&head) {
        Ok(h) => h,
        Err(e) if e.too_large => return Ok(ReadOutcome::TooLarge("the request body is larger than this server takes")),
        Err(e) => return Ok(ReadOutcome::Bad(e.why)),
    };

    // Reject an absurd Content-Length rather than allocate it (same backstop the
    // stdio line cap provides). Read the body incrementally so the buffer grows
    // with the bytes actually received, not the client-declared length.
    let content_length = parsed.content_length;
    if content_length > MAX_LINE_BYTES {
        return Ok(ReadOutcome::TooLarge("the request body is larger than this server takes"));
    }
    let mut body = Vec::new();
    if content_length > 0 {
        on_body(content_length);
        reader.take(content_length as u64).read_to_end(&mut body)?;
        if body.len() < content_length {
            return Ok(ReadOutcome::Bad("the connection closed inside the request body".into()));
        }
    }
    let path = if parsed.query.is_empty() { parsed.path } else { format!("{}?{}", parsed.path, parsed.query) };
    Ok(ReadOutcome::Request(HttpRequest {
        method: parsed.method.to_string(),
        path,
        headers: parsed.headers,
        body,
    }))
}

/// Auth-check, route on method+path, and produce the full HTTP response bytes.
fn build_response(
    req: &HttpRequest,
    state: &HttpServer,
    token: Option<&str>,
    keep_alive: bool,
) -> Vec<u8> {
    if let Some(resp) = health_probe(req, keep_alive) {
        return resp;
    }
    if let Some(tok) = token {
        if !authorized(&req.headers, tok) {
            let extra = vec![("WWW-Authenticate".to_string(), "Bearer".to_string())];
            return http_response(401, br#"{"error":"unauthorized"}"#, keep_alive, &extra);
        }
    }

    // Route on the path only (ignore any query string).
    let path = req.path.split('?').next().unwrap_or("");
    if path != "/mcp" {
        return http_json(404, br#"{"error":"not found"}"#, keep_alive);
    }

    match req.method.as_str() {
        "POST" => handle_http_post(req, state, keep_alive),
        "DELETE" => handle_http_delete(req, state, keep_alive),
        _ => method_not_allowed("POST, DELETE", keep_alive),
    }
}

/// A `POST /mcp`: one JSON-RPC message in, one response out (or 202 for a
/// notification). Session created on `initialize`, required on everything else.
fn handle_http_post(
    req: &HttpRequest,
    state: &HttpServer,
    keep_alive: bool,
) -> Vec<u8> {
    let msg = match RpcMessage::parse(&req.body) {
        Some(m) => m,
        None => {
            let body = error_response(Value::Null, JSONRPC_PARSE_ERROR, "invalid JSON")
                .to_string()
                .into_bytes();
            return http_json(200, &body, keep_alive);
        }
    };
    let method = msg.method.as_deref().unwrap_or("");
    let sid_hdr = header_get(&req.headers, "mcp-session-id");
    let (session_id, prior_init) = match state.sessions.begin(method, sid_hdr, keep_alive) {
        Ok(admitted) => admitted,
        Err(reply) => return reply,
    };
    let mut sess = Session { initialized: prior_init };
    let resp_opt = handle_message(
        &msg,
        &mut sess,
        &state.tools_list,
        &state.by_name,
        &state.ctx,
        &state.server_name,
        &state.server_version,
    );
    if !state.sessions.end(&session_id, sess.initialized) {
        return poisoned_reply();
    }

    // A newly created session (only `initialize` mints one) is announced via the
    // Mcp-Session-Id header so the client echoes it on subsequent requests.
    let extra: Vec<(String, String)> = if method == "initialize" {
        vec![("Mcp-Session-Id".to_string(), session_id)]
    } else {
        Vec::new()
    };
    match resp_opt {
        Some(response) => http_response(200, &response.to_string().into_bytes(), keep_alive, &extra),
        // Notification (e.g. notifications/initialized): accepted, no JSON-RPC reply.
        None => http_response(202, b"", keep_alive, &extra),
    }
}

/// A `DELETE /mcp`: end the named session.
fn handle_http_delete(
    req: &HttpRequest,
    state: &HttpServer,
    keep_alive: bool,
) -> Vec<u8> {
    match header_get(&req.headers, "mcp-session-id") {
        Some(id) if state.sessions.remove(id) => http_json(200, br#"{"ok":true}"#, keep_alive),
        Some(_) => poisoned_reply(),
        None => http_json(400, br#"{"error":"missing Mcp-Session-Id header"}"#, keep_alive),
    }
}

/// Case-insensitive header lookup (names were lowercased on parse).
fn header_get<'a>(headers: &'a [(String, String)], name: &str) -> Option<&'a str> {
    headers
        .iter()
        .find(|(k, _)| k == name)
        .map(|(_, v)| v.as_str())
}

/// True when the request carries `Authorization: Bearer <token>` matching.
fn authorized(headers: &[(String, String)], token: &str) -> bool {
    morloc_runtime_types::bearer::authorizes(header_get(headers, "authorization"), token)
}

/// Whether a bind address keeps a listener on this machine.
pub(crate) fn is_loopback(host: &str) -> bool {
    matches!(host, "127.0.0.1" | "localhost" | "::1")
}

// NET-1
pub(crate) fn open_bind_refused(host: &str, has_token: bool, allow_no_auth: bool) -> bool {
    !is_loopback(host) && !has_token && !allow_no_auth
}

/// A fresh, unguessable session id: 16 random bytes hex-encoded (from
/// /dev/urandom), falling back to pid + counter + wall-clock nanos if the
/// random source is unavailable.
fn new_session_id() -> String {
    use std::fmt::Write as _;
    let mut buf = [0u8; 16];
    if let Ok(mut f) = std::fs::File::open("/dev/urandom") {
        if f.read_exact(&mut buf).is_ok() {
            let mut s = String::with_capacity(32);
            for b in &buf {
                let _ = write!(s, "{:02x}", b);
            }
            return s;
        }
    }
    static CTR: AtomicU64 = AtomicU64::new(0);
    let n = CTR.fetch_add(1, Ordering::Relaxed);
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    format!("{}-{}-{}", std::process::id(), n, nanos)
}

/// Bound the session table: drop sessions idle past `SESSION_TTL`, then evict
/// the oldest until there is room for one more below `MAX_SESSIONS`. Called on
/// `initialize` (before minting a new id), so a client that never sends
/// `DELETE /mcp` cannot grow the table without limit.
/// False when no session can go because every one has a request in progress.
fn prune_sessions(sessions: &mut HashMap<String, SessionInfo>, now: Instant) -> bool {
    // DAEMON-16
    sessions.retain(|_, s| s.in_flight > 0 || now.duration_since(s.last_seen) < SESSION_TTL);
    while sessions.len() >= MAX_SESSIONS {
        let oldest = sessions
            .iter()
            .filter(|(_, s)| s.in_flight == 0)
            .min_by_key(|(_, s)| s.last_seen)
            .map(|(k, _)| k.clone());
        match oldest {
            Some(k) => {
                sessions.remove(&k);
            }
            None => return false,
        }
    }
    true
}

/// Assemble a complete HTTP/1.1 response. The body is always JSON (the only
/// content type this transport emits).
/// A permissive CORS origin header, emitted on every response so browser-based
/// clients can read the API/MCP endpoints cross-origin. The bearer token (not
/// the origin) is the access gate.
const CORS_ALLOW_ORIGIN: &str = "Access-Control-Allow-Origin: *\r\n";

/// Assemble the HTTP response head (status line + standard headers + CORS +
/// any extras + the blank separator line). Shared by the JSON and binary
/// response builders so the header format lives in one place.
fn http_head(
    status: u16,
    content_type: &str,
    content_length: usize,
    keep_alive: bool,
    extra_headers: &[(String, String)],
) -> String {
    let reason = morloc_runtime_types::http_query::reason_phrase(status as i32);
    let mut head = format!(
        "HTTP/1.1 {} {}\r\nContent-Type: {}\r\nContent-Length: {}\r\nConnection: {}\r\n{}",
        status,
        reason,
        content_type,
        content_length,
        if keep_alive { "keep-alive" } else { "close" },
        CORS_ALLOW_ORIGIN,
    );
    for (k, v) in extra_headers {
        head.push_str(k);
        head.push_str(": ");
        head.push_str(v);
        head.push_str("\r\n");
    }
    head.push_str("\r\n");
    head
}

fn http_response(
    status: u16,
    body: &[u8],
    keep_alive: bool,
    extra_headers: &[(String, String)],
) -> Vec<u8> {
    // A trailing newline is appended to non-empty bodies. HTTP frames by
    // Content-Length, so it is optional for clients (serde ignores trailing
    // whitespace), but it keeps interactive `curl` output off the next shell
    // prompt and mirrors the newline-terminated stdio transport.
    let trailing: usize = if body.is_empty() { 0 } else { 1 };
    let head = http_head(status, "application/json", body.len() + trailing, keep_alive, extra_headers);
    let mut out = head.into_bytes();
    out.extend_from_slice(body);
    if trailing == 1 {
        out.push(b'\n');
    }
    out
}

fn poisoned_reply() -> Vec<u8> {
    http_json(503, br#"{"error":"server is shutting down"}"#, false)
}

/// A JSON response with no extra headers -- the common case.
pub(crate) fn http_json(status: u16, body: &[u8], keep_alive: bool) -> Vec<u8> {
    http_response(status, body, keep_alive, &[])
}

/// A response with its body removed and its headers, `Content-Length`
/// included, kept: the answer to a `HEAD` (RFC 9110 9.3.2).
fn without_body(mut resp: Vec<u8>) -> Vec<u8> {
    if let Some(end) = resp.windows(4).position(|w| w == b"\r\n\r\n") {
        resp.truncate(end + 4);
    }
    resp
}

/// The liveness probe: `GET`/`HEAD /health` answers that the
/// server is up, before any credential is checked, and says nothing else.
fn health_probe(req: &HttpRequest, keep_alive: bool) -> Option<Vec<u8>> {
    use morloc_runtime_types::bearer::{LIVENESS_BODY, LIVENESS_PATH};
    let path = req.path.split('?').next().unwrap_or("");
    (path == LIVENESS_PATH && (req.method == "GET" || req.method == "HEAD"))
        .then(|| http_json(200, LIVENESS_BODY, keep_alive))
}

/// A 405 with the `Allow` header naming the accepted method(s).
fn method_not_allowed(allow: &str, keep_alive: bool) -> Vec<u8> {
    let extra = vec![("Allow".to_string(), allow.to_string())];
    http_response(405, br#"{"error":"method not allowed"}"#, keep_alive, &extra)
}

// ===========================================================================
// Unified serving front-end (multi-module; forwards to per-module children)
// ===========================================================================
//
// The front-end runs NO morloc computation: it authenticates, tracks MCP
// sessions, resolves a call to (module, command), FORWARDS it to that module's
// child daemon via `router_forward`, and renders the reply. Because it never
// runs a pool/eval itself, a crashing call kills only that module's child (the
// supervisor restarts it), never the front-end. Two adapters share one listener
// and one set of children: `POST /mcp` (MCP) and `/call/<module>/<command>`
// (JSON API).

extern "C" {
    // Forward a parsed daemon request to `program`'s child daemon and return its
    // response; restarts a dead child transparently. See router_ffi::router_forward.
    fn router_forward(
        router: *mut c_void,
        program: *const c_char,
        request: *mut c_void,
        errmsg: *mut *mut c_char,
    ) -> *mut CDaemonResponse;
}

/// The router, as the front end's threads share it (DAEMON-16).
struct RouterHandle(*mut c_void);
unsafe impl Send for RouterHandle {}
unsafe impl Sync for RouterHandle {}

/// Shared front-end state. Runs no morloc compute; every call is forwarded.
struct Frontend {
    router: RouterHandle,
    /// MCP tools/list (union across MCP modules; names `<module>__<command>`).
    mcp_tools: Vec<Value>,
    /// Namespaced tool name -> (module, shape). The shape keeps its bare command
    /// name for dispatch.
    mcp_by_name: HashMap<String, (String, McpToolShape)>,
    /// Modules answering the `/call` JSON API.
    api_modules: std::collections::HashSet<String>,
    /// Per-API-module machine-readable help (`GET /discover/<module>`), keyed by
    /// module: each command's arguments, by position and by name.
    api_help: HashMap<String, Value>,
    /// Whether the sandboxed eval capability is exposed (an `eval` MCP tool +
    /// `/eval` route). Off unless the operator exposed it.
    eval_enabled: bool,
    /// eval's sandbox allow-list (`None` => no imports). Passed to the forked
    /// `morloc eval`; independent of the served module sets.
    eval_allow: Option<String>,
    /// Eval is exposed but must not be served: no bearer token is configured and
    /// the operator did not waive the requirement.
    ///
    /// Eval is the one exposed surface not bounded by what the author declared.
    /// `/call` runs the functions they chose, with arguments typed and checked
    /// at the boundary; eval compiles and runs an expression the caller writes,
    /// bounded only by the import allow-list and a sandbox that forbids
    /// directly-written IO but not what an allowed module's own functions do.
    /// It is also expensive in a way the rest is not -- an expression over a
    /// compiled language rebuilds a pool, which is seconds to tens of seconds of
    /// the container's CPU per call -- so an open eval is a denial-of-service
    /// lever in the hands of a caller who meant no harm.
    ///
    /// Unlike the bind address, which says nothing about exposure once a process
    /// is inside a container, whether eval is exposed is a fact the server knows
    /// about itself. So this gate keys on something real.
    eval_needs_token: bool,
    /// CPU-time budget (seconds) for a forked `morloc eval`; <=0 disables it.
    /// Mirrors the daemon's RLIMIT_CPU so a runaway expression can't burn a
    /// front-end thread's CPU indefinitely.
    eval_timeout: i32,
    server_name: String,
    server_version: String,
    sessions: Sessions,
}
unsafe impl Send for Frontend {}
unsafe impl Sync for Frontend {}

/// A successful forward's payload (owned so the C response is freed at once).
enum ForwardOk {
    Json(String),
    /// Raw output: content bytes, media type, whether the bytes are text, and
    /// the action that produced them.
    Media(Vec<u8>, String, bool, String),
}

impl Frontend {
    /// Forward `request_json` to `module`'s child daemon.
    fn forward(&self, module: &str, request_str: &str, selection: &Selection) -> Result<ForwardOk, (i32, String)> {
        use morloc_runtime_types::daemon_error::{BAD_REQUEST, INTERNAL};
        let req_c = CString::new(request_str)
            .map_err(|_| (BAD_REQUEST, "request contains a NUL byte".to_string()))?;
        let mut errmsg: *mut c_char = ptr::null_mut();
        let req =
            unsafe { daemon_parse_request(req_c.as_ptr(), request_str.len(), &mut errmsg) };
        if req.is_null() {
            let msg = process::take_c_errmsg(errmsg).unwrap_or_else(|| "bad request".into());
            return Err((BAD_REQUEST, format!("failed to build request: {}", msg)));
        }
        let module_c = CString::new(module).unwrap_or_default();
        let mut ferr: *mut c_char = ptr::null_mut();
        let resp = unsafe { router_forward(self.router.0, module_c.as_ptr(), req, &mut ferr) };
        unsafe { daemon_free_request(req) };
        if resp.is_null() {
            let msg = process::take_c_errmsg(ferr).unwrap_or_else(|| "forward failed".into());
            return Err((INTERNAL, msg));
        }
        let out = unsafe {
            if (*resp).success && !selection.applied_by(cstr_to_string((*resp).action).as_deref()) {
                Err((INTERNAL, format!(
                    "the daemon serving '{}' did not apply the requested output selection; \
                     it may be running another build of morloc",
                    module
                )))
            } else if (*resp).success {
                // Raw output arrives as bytes + mime (base64 over the socket
                // wire); otherwise a JSON value.
                if !(*resp).mime.is_null() && !(*resp).result_bytes.is_null() {
                    let bytes =
                        std::slice::from_raw_parts((*resp).result_bytes, (*resp).result_len).to_vec();
                    let mime = cstr_to_string((*resp).mime).unwrap_or_default();
                    let action = cstr_to_string((*resp).action).unwrap_or_else(|| "raw".into());
                    Ok(ForwardOk::Media(bytes, mime, (*resp).result_text, action))
                } else {
                    result_text((*resp).result_json)
                        .map(|t| ForwardOk::Json(t.to_string()))
                        .map_err(|e| (INTERNAL, e))
                }
            } else {
                Err(((*resp).error_kind, cstr_to_string((*resp).error)
                    .unwrap_or_else(|| "dispatch failed".to_string())))
            }
        };
        unsafe { daemon_free_response(resp as *mut c_void) };
        out
    }
}

use morloc_runtime_types::daemon_error::EVAL_NEEDS_TOKEN;

/// Check that a served module's pools can actually be spawned: every pool file
/// present, every interpreter on PATH.
///
/// Pool `exec` paths are stored relative to the manifest's own directory, so
/// they are resolved against it first -- the same resolution the child daemon
/// performs when it spawns them, and what makes the file check meaningful for a
/// module installed under the program database.
fn validate_served_pools(manifest: &Manifest, manifest_path: &str) -> Result<(), String> {
    let dir = std::path::Path::new(manifest_path)
        .parent()
        .unwrap_or_else(|| std::path::Path::new("."));
    let resolved: Vec<morloc_manifest::Pool> = manifest
        .pools
        .iter()
        .map(|pool| {
            let mut pool = pool.clone();
            if let Some(last) = pool.exec.last_mut() {
                if std::path::Path::new(last).is_relative() {
                    *last = dir.join(&*last).to_string_lossy().into_owned();
                }
            }
            pool
        })
        .collect();
    process::validate_pools(&resolved)
}

/// Serve a set of modules over one HTTP listener with MCP + API adapters,
/// forwarding to the supervisor's per-module children. Never returns.
pub fn serve_frontend(router: *mut c_void, fdb: &str, config: &crate::dispatch::NexusConfig) -> ! {
    // Load and parse each served program's manifest once (union of adapters);
    // both the MCP tool surface and the API discovery view derive from it.
    //
    // The declared set is served completely or not at all. Every module here was
    // named explicitly, so one that cannot answer is a broken contract, not a
    // degraded service: skipping it would leave the listener reporting healthy
    // and advertising a surface it cannot serve, and the caller would learn of it
    // one failed request at a time.
    let mut manifests: HashMap<String, Manifest> = HashMap::new();
    for m in &config.programs {
        let manifest_path = format!("{}/{}/{}-build/manifest.json", fdb, m, m);
        let payload = match crate::manifest::read_manifest_payload(&manifest_path) {
            Ok(p) => p,
            Err(e) => {
                eprintln!("morloc serve: cannot serve module '{}': {}", m, e);
                process::clean_exit(1);
            }
        };
        let mf = match crate::manifest::parse_manifest(&payload) {
            Ok(mf) => mf,
            Err(e) => {
                eprintln!("morloc serve: cannot serve module '{}': {}", m, e);
                process::clean_exit(1);
            }
        };
        // Pools are checked HERE, at startup, not when a request first arrives.
        // A module's child daemon is spawned lazily, so its own pool check would
        // otherwise run behind a listener that has already answered `/health` and
        // published the module's tools.
        if let Err(e) = validate_served_pools(&mf, &manifest_path) {
            eprintln!("morloc serve: cannot serve module '{}': {}", m, e);
            process::clean_exit(1);
        }
        manifests.insert(m.clone(), mf);
    }

    // Build MCP tool shapes from each MCP module's manifest, namespaced.
    let mut mcp_tools: Vec<Value> = Vec::new();
    let mut mcp_by_name: HashMap<String, (String, McpToolShape)> = HashMap::new();
    let mut server_version = String::new();
    for m in &config.mcp_programs {
        let manifest = match manifests.get(m) {
            Some(mf) => mf,
            None => continue,
        };
        if server_version.is_empty() {
            server_version = manifest.build.morloc_version.clone();
        }
        for s in build_tool_shapes(manifest) {
            let nsname = format!("{}__{}", m, s.name);
            // `__` is the namespace separator, so distinct (module, command)
            // pairs can only collide when a module or command name itself
            // contains `__`. Fail closed: a silent overwrite would make one
            // tool unreachable or route a call to the wrong module.
            if let Some((prev_m, prev_s)) = mcp_by_name.get(&nsname) {
                eprintln!(
                    "morloc serve: MCP tool name collision on '{}': {}::{} vs {}::{}. \
                     Rename a module or command to disambiguate.",
                    nsname, prev_m, prev_s.name, m, s.name
                );
                process::clean_exit(1);
            }
            let mut tool = s.tool.clone();
            tool["name"] = Value::String(nsname.clone());
            mcp_tools.push(tool);
            mcp_by_name.insert(nsname, (m.clone(), s));
        }
    }

    // Eval asks for a bearer token even where the rest of the endpoint does not
    // (see `Frontend::eval_needs_token`). An exposed-but-locked eval is not
    // advertised: a tool that answers every call with a refusal is worse than an
    // absent one, especially to an assistant reading the catalogue, and the
    // operator's signal belongs in the startup log where they are looking.
    let eval_needs_token = config.eval_enabled
        && config.mcp_auth_token.is_none()
        && !config.eval_allow_no_auth;
    if eval_needs_token {
        eprintln!(
            "morloc serve: eval is exposed but LOCKED, and is not advertised. {}",
            EVAL_NEEDS_TOKEN
        );
    }

    // The eval capability (sandboxed) is a single synthetic MCP tool, exposed
    // only when enabled and callable. It is NOT a module; it forks `morloc eval`
    // per call, so the `morloc` compiler must be on PATH in the serving
    // environment -- warn loudly at startup if it is not, since eval would
    // otherwise fail per call.
    if config.eval_enabled && !eval_needs_token {
        if !morloc_on_path() {
            eprintln!(
                "morloc serve: WARNING: eval is exposed but the `morloc` compiler is \
                 not on PATH; eval calls will fail. Ensure the serving image includes it."
            );
        }
        let allow_desc = config
            .eval_allowed_modules
            .clone()
            .unwrap_or_else(|| "(none)".to_string());
        mcp_tools.push(json!({
            "name": "eval",
            "description": format!(
                "Evaluate an arbitrary morloc expression (sandboxed; IO intrinsics \
                 forbidden; may import: {}).",
                allow_desc
            ),
            "inputSchema": {
                "type": "object",
                "additionalProperties": false,
                "properties": {
                    "expression": {
                        "type": "string",
                        "description": "A morloc expression, optionally with leading `import` lines."
                    }
                },
                "required": ["expression"]
            }
        }));
    }

    let api_modules: std::collections::HashSet<String> =
        config.api_programs.iter().cloned().collect();

    // API discovery: per-module machine-readable help (the lossless `--json-help`
    // view): each command's arguments in order, with the names `/call` takes.
    // MCP clients discover through `tools/list` instead.
    let mut api_help: HashMap<String, Value> = HashMap::new();
    for m in &config.api_programs {
        if let Some(manifest) = manifests.get(m) {
            api_help.insert(m.clone(), crate::json_help::build_json_help(manifest));
        }
    }
    // The parsed manifests have been distilled into `mcp_tools`/`api_help`;
    // `serve_frontend` never returns, so drop them rather than pin every
    // module's full manifest in memory for the process lifetime.
    drop(manifests);

    let bind_host = config
        .mcp_http_host
        .clone()
        .unwrap_or_else(|| "127.0.0.1".to_string());
    let port = config.http_port.unwrap_or(-1);
    if port < 0 {
        eprintln!("morloc serve: --http-port is required for the serving front-end");
        process::clean_exit(1);
    }
    let addr = format!("{}:{}", bind_host, port);
    let listener = match TcpListener::bind(&addr) {
        Ok(l) => l,
        Err(e) => {
            eprintln!("morloc serve: failed to bind {}: {}", addr, e);
            process::clean_exit(1);
        }
    };
    let bound = listener
        .local_addr()
        .map(|a| a.to_string())
        .unwrap_or_else(|_| addr.clone());
    // Fail closed: a non-loopback bind with no token would be an open,
    // unauthenticated endpoint (see the manager's loopback/expose logic).
    let auth_token = config.mcp_auth_token.clone();
    if open_bind_refused(&bind_host, auth_token.is_some(), config.mcp_allow_no_auth) {
        eprintln!(
            "morloc serve: refusing to serve on {} with no auth token (bind is not loopback). \
             Set --auth-token / MORLOC_MCP_TOKEN, or pass --allow-no-auth to override.",
            bound
        );
        process::clean_exit(1);
    }
    // Serving openly was asked for, which is ordinary inside a container: there
    // the bind address says nothing about who can reach the process, and what
    // can is decided outside it by a published port or a network. Say so once,
    // because the caller who arrives is then whoever that decision let in.
    if auth_token.is_none() && !is_loopback(&bind_host) {
        eprintln!(
            "morloc serve: no auth token set. Every caller that can reach {} can call every \
             exposed function. Access control is the operator's: publish to loopback \
             (-p 127.0.0.1:PORT:PORT), keep this on an internal network, or put a gateway in \
             front. Set MORLOC_MCP_TOKEN to require a bearer token here as well.",
            bound
        );
    }
    eprintln!(
        "morloc serve: MCP at http://{}/mcp ({} tools) | API at http://{}/call/<module>/<command> \
         | discovery at http://{}/discover",
        bound,
        mcp_tools.len(),
        bound,
        bound
    );

    let fe = Arc::new(Frontend {
        router: RouterHandle(router),
        mcp_tools,
        mcp_by_name,
        api_modules,
        api_help,
        eval_enabled: config.eval_enabled,
        eval_needs_token,
        eval_allow: config.eval_allowed_modules.clone(),
        eval_timeout: config.eval_timeout,
        server_name: "morloc".to_string(),
        server_version: if server_version.is_empty() {
            "unknown".to_string()
        } else {
            server_version
        },
        sessions: Sessions::new(),
    });
    let token = Arc::new(auth_token);
    for incoming in listener.incoming() {
        match incoming {
            Ok(stream) => {
                let Some(slot) = connection_slot() else {
                    refuse_busy(stream);
                    continue;
                };
                let fe = Arc::clone(&fe);
                let tk = Arc::clone(&token);
                std::thread::spawn(move || {
                    let _slot = slot;
                    serve_conn(stream, |req, ka| {
                        frontend_build_response(req, &fe, tk.as_ref().as_deref(), ka)
                    })
                });
            }
            Err(e) => accept_failed("morloc serve", &e),
        }
    }
    process::clean_exit(0);
}

/// One front-end connection: read requests (keep-alive) and reply. Dispatch runs
/// off any shared lock, so requests to different modules execute in parallel.
/// Auth (both adapters), then route on path: `/mcp` -> MCP, `/call/...` -> API.
fn frontend_build_response(
    req: &HttpRequest,
    fe: &Arc<Frontend>,
    token: Option<&str>,
    keep_alive: bool,
) -> Vec<u8> {
    // A CORS preflight (OPTIONS) carries no Authorization header, so it must be
    // answered before the auth gate; the browser sends the real, authenticated
    // request only if this 204 grants the method/headers.
    if req.method == "OPTIONS" {
        let extra = vec![
            ("Access-Control-Allow-Methods".to_string(), "GET, HEAD, POST, DELETE, OPTIONS".to_string()),
            (
                "Access-Control-Allow-Headers".to_string(),
                "Authorization, Content-Type, Mcp-Session-Id".to_string(),
            ),
            ("Access-Control-Max-Age".to_string(), "86400".to_string()),
        ];
        return http_response(204, b"", keep_alive, &extra);
    }
    let path = req.path.split('?').next().unwrap_or("");
    // The front end is up if it can answer; a child's health is per call.
    if let Some(resp) = health_probe(req, keep_alive) {
        return resp;
    }
    if let Some(tok) = token {
        if !authorized(&req.headers, tok) {
            let extra = vec![("WWW-Authenticate".to_string(), "Bearer".to_string())];
            return http_response(401, br#"{"error":"unauthorized"}"#, keep_alive, &extra);
        }
    }
    if path == "/mcp" {
        match req.method.as_str() {
            "POST" => frontend_mcp_post(req, fe, keep_alive),
            "DELETE" => frontend_mcp_delete(req, fe, keep_alive),
            _ => method_not_allowed("POST, DELETE", keep_alive),
        }
    } else if let Some(rest) = path.strip_prefix("/call/") {
        match req.method.as_str() {
            "POST" => frontend_call_api(rest, req, fe, keep_alive),
            _ => method_not_allowed("POST", keep_alive),
        }
    } else if path == "/eval" {
        if fe.eval_needs_token {
            use morloc_runtime_types::daemon_error::{error_body, FORBIDDEN};
            return http_json(403, error_body(FORBIDDEN, EVAL_NEEDS_TOKEN).as_bytes(), keep_alive);
        }
        match req.method.as_str() {
            "POST" => frontend_eval_api(req, fe, keep_alive),
            _ => method_not_allowed("POST", keep_alive),
        }
    } else if path == "/discover" {
        match req.method.as_str() {
            "GET" | "HEAD" => frontend_discover(fe, keep_alive),
            _ => method_not_allowed("GET", keep_alive),
        }
    } else if let Some(module) = path.strip_prefix("/discover/") {
        match req.method.as_str() {
            "GET" | "HEAD" => frontend_discover_module(module, fe, keep_alive),
            _ => method_not_allowed("GET", keep_alive),
        }
    } else {
        http_json(404, br#"{"error":"not found"}"#, keep_alive)
    }
}

/// `GET /discover`: the API index. Lists the JSON-API-exposed modules (with the
/// `/call` URL shape and a link to each module's argument help) and points MCP
/// clients at the protocol-native `tools/list`.
fn frontend_discover(fe: &Arc<Frontend>, keep_alive: bool) -> Vec<u8> {
    let mut modules: Vec<&String> = fe.api_help.keys().collect();
    modules.sort();
    let api_modules: Vec<Value> = modules
        .iter()
        .map(|m| {
            json!({
                "module": m,
                "call": format!("/call/{}/<command>", m),
                "help": format!("/discover/{}", m),
            })
        })
        .collect();
    let doc = json!({
        "api": {
            "modules": api_modules,
            "call": "/call/<module>/<command>",
            "note": "POST {\"args\": ...}: an array with one value per argument, or an \
                     object keyed by argument name, which may leave out an argument \
                     that has a default. GET /discover/<module> for each command's \
                     arguments.",
        },
        "mcp": {
            "endpoint": "/mcp",
            "tools": fe.mcp_tools.len(),
            "note": "Use the JSON-RPC `tools/list` method for the MCP tool catalog \
                     (tools are named <module>__<command> and take named arguments).",
        },
        "eval": {
            // Callable, not merely exposed. An eval that is locked for want of a
            // token cannot be used, and reporting it as enabled would send a
            // caller to an endpoint that refuses them.
            "enabled": fe.eval_enabled && !fe.eval_needs_token,
            "locked": fe.eval_needs_token,
            "endpoints": ["/eval", "mcp tool 'eval'"],
        },
    });
    http_json(200, doc.to_string().as_bytes(), keep_alive)
}

/// `GET /discover/<module>`: the machine-readable help for one API module (its
/// commands and their arguments). 404 unless the module is exposed on
/// the JSON API.
fn frontend_discover_module(module: &str, fe: &Arc<Frontend>, keep_alive: bool) -> Vec<u8> {
    match fe.api_help.get(module) {
        Some(help) => http_json(200, help.to_string().as_bytes(), keep_alive),
        None => http_json(404, br#"{"error":"module not exposed on the API"}"#, keep_alive),
    }
}

/// True if the `morloc` compiler is on PATH (the eval capability forks it).
fn morloc_on_path() -> bool {
    std::env::var_os("PATH")
        .map(|paths| {
            std::env::split_paths(&paths)
                .any(|dir| std::fs::metadata(dir.join("morloc")).map(|m| m.is_file()).unwrap_or(false))
        })
        .unwrap_or(false)
}

/// Run a sandboxed `morloc eval` as a child process (isolated: a crash or hang
/// in eval cannot take down the front-end). `--eval-sandbox` bans IO intrinsics;
/// `--eval-allowed-modules` bounds imports (empty => none). Returns eval's stdout
/// on success, else its stderr.
fn frontend_eval(expr: &str, fe: &Frontend) -> Result<String, (u16, String)> {
    let allow = fe.eval_allow.clone().unwrap_or_default();
    let mut cmd = std::process::Command::new("morloc");
    // Bound the child on both axes a runaway expression can exhaust
    // (eval-sandbox bans IO, so a hang can only be compute or memory). Memory
    // is capped by the child's own runtime, via an RTS block it strips from
    // argv before the program sees it; CPU is capped by RLIMIT_CPU below.
    cmd.arg("+RTS")
        .arg(EVAL_HEAP_LIMIT)
        .arg("-RTS")
        .arg("eval")
        .arg("--eval-sandbox")
        .arg("--eval-allowed-modules")
        .arg(&allow)
        .arg("-e")
        .arg(expr);
    let cpu_secs = fe.eval_timeout;
    if cpu_secs > 0 {
        use std::os::unix::process::CommandExt;
        unsafe {
            cmd.pre_exec(move || {
                let cpu = libc::rlimit {
                    rlim_cur: cpu_secs as libc::rlim_t,
                    rlim_max: (cpu_secs + 5) as libc::rlim_t,
                };
                if libc::setrlimit(libc::RLIMIT_CPU, &cpu) != 0 {
                    return Err(std::io::Error::last_os_error());
                }
                Ok(())
            });
        }
    }
    let wall = (cpu_secs > 0).then(|| Duration::from_secs(cpu_secs as u64 * EVAL_WALL_PER_CPU));
    let out = match output_within(cmd, wall) {
        Ok(Some(out)) => out,
        Ok(None) => {
            return Err((408, format!(
                "eval ran past its time limit ({} s of wall time) and was stopped",
                cpu_secs as u64 * EVAL_WALL_PER_CPU
            )))
        }
        Err(e) => {
            return Err((500, format!(
                "failed to run eval: {} (the eval capability requires the `morloc` \
                 compiler on PATH in the serving environment)",
                e
            )))
        }
    };
    if out.status.success() {
        return Ok(String::from_utf8_lossy(&out.stdout).trim_end().to_string());
    }
    Err(eval_failure_response(&out, cpu_secs))
}

/// The HTTP status and message of a failed eval child.
fn eval_failure_response(out: &std::process::Output, cpu_secs: i32) -> (u16, String) {
    use morloc_runtime_types::eval_status::{eval_failure, EvalFailure};
    use std::os::unix::process::ExitStatusExt;
    let said = || {
        let stderr = String::from_utf8_lossy(&out.stderr);
        let stdout = String::from_utf8_lossy(&out.stdout);
        let text = if !stderr.trim().is_empty() { stderr } else { stdout };
        if text.trim().is_empty() { "eval failed".to_string() } else { text.trim().to_string() }
    };
    match eval_failure(out.status.into_raw()) {
        EvalFailure::Timeout => (408, format!("eval exceeded its CPU budget ({} s)", cpu_secs)),
        // The child's own advice ("use +RTS -M<size>") is useless to an HTTP
        // caller, who cannot set it; say who imposed the ceiling instead.
        EvalFailure::HeapCeiling => {
            (500, format!("eval exceeded the server's heap ceiling ({})", EVAL_HEAP_LIMIT.trim_start_matches("-M")))
        }
        EvalFailure::Internal | EvalFailure::CouldNotStart => (500, said()),
        EvalFailure::Rejected => (400, said()),
    }
}

/// A blocked eval spends no CPU, so its CPU limit is backed by a wall limit
/// of this many times as long (model/runtime/daemon.md DAEMON-6).
const EVAL_WALL_PER_CPU: u64 = 4;

/// Process groups of running evals, killed when the front-end exits.
pub static FRONTEND_EVALS: morloc_runtime_types::child_group::ChildGroups =
    morloc_runtime_types::child_group::ChildGroups::new();

/// Whether child `pid` has ended, leaving it unreaped so its group id
/// stays its own.
fn ended_unreaped(pid: libc::pid_t) -> std::io::Result<bool> {
    loop {
        let mut info: libc::siginfo_t = unsafe { std::mem::zeroed() };
        let rc = unsafe {
            libc::waitid(libc::P_PID, pid as libc::id_t, &mut info, libc::WEXITED | libc::WNOHANG | libc::WNOWAIT)
        };
        if rc == 0 {
            return Ok(info.si_signo == libc::SIGCHLD);
        }
        let e = std::io::Error::last_os_error();
        if e.kind() != std::io::ErrorKind::Interrupted {
            return Err(e);
        }
    }
}

/// Run `cmd` in its own process group until it and everything holding its
/// output have finished, or for at most `wall`; `None` when it ran out,
/// after stopping the group.
fn output_within(
    mut cmd: std::process::Command,
    wall: Option<Duration>,
) -> std::io::Result<Option<std::process::Output>> {
    use std::os::unix::process::CommandExt;
    use std::process::Stdio;
    let mut child = cmd
        .process_group(0)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()?;
    let pid = child.id() as libc::pid_t;
    let Some(group) = FRONTEND_EVALS.add(pid) else {
        unsafe { libc::kill(-pid, libc::SIGKILL) };
        let _ = child.wait();
        return Err(std::io::Error::other("too many evals at once"));
    };
    let drain = |r: Option<Box<dyn Read + Send>>| {
        std::thread::spawn(move || {
            let mut buf = Vec::new();
            if let Some(mut r) = r {
                let _ = r.read_to_end(&mut buf);
            }
            buf
        })
    };
    let out = drain(child.stdout.take().map(|r| Box::new(r) as Box<dyn Read + Send>));
    let err = drain(child.stderr.take().map(|r| Box::new(r) as Box<dyn Read + Send>));
    let deadline = wall.map(|w| Instant::now() + w);
    let in_time = loop {
        if ended_unreaped(pid)? && out.is_finished() && err.is_finished() {
            break true;
        }
        if deadline.is_some_and(|d| Instant::now() >= d) {
            break false;
        }
        std::thread::sleep(Duration::from_millis(20));
    };
    if !in_time {
        group.signal(libc::SIGTERM);
        let grace = Instant::now() + Duration::from_secs(1);
        while !ended_unreaped(pid)? && Instant::now() < grace {
            std::thread::sleep(Duration::from_millis(20));
        }
        group.signal(libc::SIGKILL);
    }
    drop(group);
    let status = child.wait()?;
    if !in_time {
        return Ok(None);
    }
    Ok(Some(std::process::Output {
        status,
        stdout: out.join().unwrap_or_default(),
        stderr: err.join().unwrap_or_default(),
    }))
}

/// `POST /eval`: the API-side eval capability. Body is `{"expr":"..."}` (or
/// `{"expression":"..."}`, or a bare JSON string). 404 when eval is not exposed.
fn frontend_eval_api(req: &HttpRequest, fe: &Frontend, keep_alive: bool) -> Vec<u8> {
    if !fe.eval_enabled {
        use morloc_runtime_types::daemon_error::{error_body, EVAL_NOT_EXPOSED, NOT_FOUND};
        return http_json(404, error_body(NOT_FOUND, EVAL_NOT_EXPOSED).as_bytes(), keep_alive);
    }
    let Ok(body) = std::str::from_utf8(&req.body) else {
        use morloc_runtime_types::daemon_error::{error_body, BAD_REQUEST};
        return http_json(400, error_body(BAD_REQUEST, "the request body is not valid UTF-8").as_bytes(), keep_alive);
    };
    let expr: Option<String> = if body.trim_start().starts_with('{') {
        serde_json::from_str::<HashMap<String, Raw>>(&body).ok().and_then(|o| {
            let r = o.get("expr").or_else(|| o.get("expression"))?;
            serde_json::from_str::<String>(r.get()).ok()
        })
    } else {
        serde_json::from_str::<String>(&body).ok()
    };
    let expr = match expr {
        Some(e) => e,
        None => return http_json(400, br#"{"error":"expected {\"expr\":\"...\"}"}"#, keep_alive),
    };
    match frontend_eval(&expr, fe) {
        Ok(out) => {
            let body = json!({ "status": "ok", "result": out }).to_string();
            http_json(200, body.as_bytes(), keep_alive)
        }
        Err((status, message)) => {
            let class = morloc_runtime_types::daemon_error::class_of_status(status as i32);
            let body = json!({ "status": "error", "class": class, "error": message }).to_string();
            http_json(status, body.as_bytes(), keep_alive)
        }
    }
}

/// `POST /mcp`: one JSON-RPC message (DAEMON-16).
fn frontend_mcp_post(req: &HttpRequest, fe: &Arc<Frontend>, keep_alive: bool) -> Vec<u8> {
    let msg = match RpcMessage::parse(&req.body) {
        Some(m) => m,
        None => {
            let body = error_response(Value::Null, JSONRPC_PARSE_ERROR, "invalid JSON")
                .to_string()
                .into_bytes();
            return http_json(200, &body, keep_alive);
        }
    };
    let method = msg.method.as_deref().unwrap_or("");
    let sid_hdr = header_get(&req.headers, "mcp-session-id");
    let (session_id, prior_init) = match fe.sessions.begin(method, sid_hdr, keep_alive) {
        Ok(admitted) => admitted,
        Err(reply) => return reply,
    };
    let mut session = Session { initialized: prior_init };
    let resp_opt = frontend_handle_message(&msg, &mut session, fe);
    if !fe.sessions.end(&session_id, session.initialized) {
        return poisoned_reply();
    }
    let extra: Vec<(String, String)> = if method == "initialize" {
        vec![("Mcp-Session-Id".to_string(), session_id)]
    } else {
        Vec::new()
    };
    match resp_opt {
        Some(response) => {
            http_response(200, &response.to_string().into_bytes(), keep_alive, &extra)
        }
        None => http_response(202, b"", keep_alive, &extra),
    }
}

/// `DELETE /mcp`: end the named session.
fn frontend_mcp_delete(req: &HttpRequest, fe: &Arc<Frontend>, keep_alive: bool) -> Vec<u8> {
    match header_get(&req.headers, "mcp-session-id") {
        Some(id) if fe.sessions.remove(id) => http_json(200, br#"{"ok":true}"#, keep_alive),
        Some(_) => poisoned_reply(),
        None => http_json(400, br#"{"error":"missing Mcp-Session-Id header"}"#, keep_alive),
    }
}

/// MCP message core for the front-end (mirrors `handle_message`, but tools/call
/// forwards to a per-module child instead of dispatching in-process).
fn frontend_handle_message(msg: &RpcMessage, session: &mut Session, fe: &Frontend) -> Option<Value> {
    let id = msg.id.clone();
    let is_request = id.is_some();
    let method = match msg.method.as_deref() {
        Some(m) => m,
        None => {
            return id.map(|id| error_response(id, JSONRPC_INVALID_REQUEST, "missing 'method'"))
        }
    };
    match method {
        "initialize" => {
            let Some(id) = id else { return None };
            let version = match msg.param_str("protocolVersion") {
                Some(v) if v == SERVER_PROTOCOL_VERSION => v,
                _ => SERVER_PROTOCOL_VERSION.to_string(),
            };
            Some(result_response(
                id,
                json!({
                    "protocolVersion": version,
                    "capabilities": { "tools": { "listChanged": false } },
                    "serverInfo": { "name": fe.server_name, "version": fe.server_version },
                }),
            ))
        }
        "notifications/initialized" => {
            session.initialized = true;
            None
        }
        "ping" => id.map(|id| result_response(id, json!({}))),
        "tools/list" => {
            let Some(id) = id else { return None };
            if !session.initialized {
                return Some(error_response(
                    id,
                    JSONRPC_INVALID_REQUEST,
                    "received tools/list before initialization completed",
                ));
            }
            Some(result_response(id, json!({ "tools": fe.mcp_tools })))
        }
        "tools/call" => {
            let Some(id) = id else { return None };
            if !session.initialized {
                return Some(error_response(
                    id,
                    JSONRPC_INVALID_REQUEST,
                    "received tools/call before initialization completed",
                ));
            }
            Some(frontend_tools_call(id, msg, fe))
        }
        other => {
            if is_request {
                Some(error_response(
                    id.unwrap_or(Value::Null),
                    JSONRPC_METHOD_NOT_FOUND,
                    &format!("unknown method '{}'", other),
                ))
            } else {
                None
            }
        }
    }
}

/// A front-end `tools/call`: resolve the namespaced tool to (module, command),
/// validate + invert arguments, forward to the module's child, render the reply.
fn frontend_tools_call(id: Value, msg: &RpcMessage, fe: &Frontend) -> Value {
    let (name, arguments) = match tool_call_params(msg) {
        Ok(p) => p,
        Err(e) => return error_response(id, JSONRPC_INVALID_PARAMS, e),
    };
    // The synthetic eval capability (not a module): forks a sandboxed
    // `morloc eval`, keeping the front-end's no-in-process-compute invariant.
    if name == "eval" {
        if !fe.eval_enabled {
            return error_response(id, JSONRPC_INVALID_PARAMS, "unknown tool 'eval'");
        }
        // The same gate as the HTTP route. Without it the tool is a way around
        // it, since both reach the same forked compiler.
        if fe.eval_needs_token {
            return error_response(id, JSONRPC_INVALID_PARAMS, EVAL_NEEDS_TOKEN);
        }
        let expr = match arg_str(&arguments, "expression") {
            Ok(Some(e)) => e,
            Ok(None) => return error_response(id, JSONRPC_INVALID_PARAMS, "missing 'expression'"),
            Err(e) => return error_response(id, JSONRPC_INVALID_PARAMS, &e),
        };
        return match frontend_eval(&expr, fe) {
            Ok(out) => result_response(id, json!({ "content": [ { "type": "text", "text": out } ] })),
            Err((_, message)) => result_response(
                id,
                json!({ "content": [ { "type": "text", "text": message } ], "isError": true }),
            ),
        };
    }
    let (module, shape) = match fe.mcp_by_name.get(name.as_str()) {
        Some(t) => t,
        None => {
            return error_response(id, JSONRPC_INVALID_PARAMS, &format!("unknown tool '{}'", name))
        }
    };
    let selection = match tool_selection(shape, &arguments) {
        Ok(sel) => sel,
        Err(e) => return error_response(id, JSONRPC_INVALID_PARAMS, &e),
    };
    let args = named_args(&arguments);
    let request = call_request(&shape.name, Some(&args), &selection);
    let result = match fe.forward(module, &request, &selection) {
        Ok(ForwardOk::Json(result_json)) => tool_result_object(&result_json),
        Ok(ForwardOk::Media(bytes, mime, text, action)) => {
            media_result(&bytes, &mime, text, &shape.name, &action)
        }
        Err((kind, message)) if kind == DAEMON_ERROR_BAD_REQUEST || kind == DAEMON_ERROR_NOT_FOUND => {
            return error_response(id, JSONRPC_INVALID_PARAMS, &message)
        }
        // A request past a limit is the caller's, not a failed call.
        Err((morloc_runtime_types::daemon_error::LIMIT, message)) => {
            return error_response(id, JSONRPC_INVALID_REQUEST, &message)
        }
        Err((_, message)) => Err(message),
    };
    match result {
        Ok(r) => result_response(id, r),
        Err(message) => result_response(id, tool_error(&message)),
    }
}

/// `POST /call/<module>/<command>`: JSON API adapter. Body is the arguments
/// array, or `{"args": ...}` holding the array or a named-argument object.
/// Stateless (no session).
fn frontend_call_api(
    rest: &str,
    req: &HttpRequest,
    fe: &Frontend,
    keep_alive: bool,
) -> Vec<u8> {
    let mut it = rest.splitn(2, '/');
    let module = it.next().unwrap_or("");
    let command = it.next().unwrap_or("");
    if module.is_empty() || command.is_empty() {
        use morloc_runtime_types::daemon_error::{error_body, BAD_REQUEST};
        return http_json(400, error_body(BAD_REQUEST, "expected /call/<module>/<command>").as_bytes(), keep_alive);
    }
    if !fe.api_modules.contains(module) {
        use morloc_runtime_types::daemon_error::{error_body, NOT_FOUND};
        return http_json(404, error_body(NOT_FOUND, "module not exposed on the API").as_bytes(), keep_alive);
    }
    // The args stay the text they arrived in.
    let args = match morloc_runtime_types::call_body::args_of(&req.body) {
        Ok(a) => a,
        Err(e) => {
            use morloc_runtime_types::daemon_error::{error_body, BAD_REQUEST};
            return http_json(400, error_body(BAD_REQUEST, &e).as_bytes(), keep_alive);
        }
    };
    let query = req.path.split_once('?').map(|(_, q)| q).unwrap_or("");
    let selection = match morloc_runtime_types::http_query::render_selection(query) {
        Ok(Some(r)) => Selection::Named(r.to_string()),
        Ok(None) => Selection::Default,
        Err(e) => {
            use morloc_runtime_types::daemon_error::{error_body, BAD_REQUEST};
            return http_json(400, error_body(BAD_REQUEST, e).as_bytes(), keep_alive);
        }
    };
    let request_str = call_request(command, args, &selection);
    match fe.forward(module, &request_str, &selection) {
        Ok(ForwardOk::Json(result_json)) => {
            let body = format!("{{\"status\":\"ok\",\"result\":{}}}", result_json);
            http_json(200, body.as_bytes(), keep_alive)
        }
        // A media (`@mime`) return goes out as the raw content bytes with the
        // declared Content-Type (a real image/PDF/...), not a JSON envelope.
        Ok(ForwardOk::Media(bytes, mime, _, _)) => http_binary_response(200, &mime, &bytes, keep_alive),
        Err((kind, message)) => {
            use morloc_runtime_types::daemon_error::{error_body, http_status, RECOVERING};
            let body = error_body(kind, &message);
            let extra: Vec<(String, String)> = if kind == RECOVERING {
                vec![("Retry-After".to_string(), "1".to_string())]
            } else {
                Vec::new()
            };
            http_response(http_status(kind, false) as u16, body.as_bytes(), keep_alive, &extra)
        }
    }
}

/// An HTTP response carrying raw bytes with an explicit Content-Type and no
/// trailing newline (for `@mime` media returns on the API adapter).
fn http_binary_response(status: u16, content_type: &str, body: &[u8], keep_alive: bool) -> Vec<u8> {
    let mut out = http_head(status, content_type, body.len(), keep_alive, &[]).into_bytes();
    out.extend_from_slice(body);
    out
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    #[test]
    fn a_rejected_expression_is_a_bad_request_and_a_crash_is_an_internal_error() {
        use std::os::unix::process::ExitStatusExt;
        let out = |raw: i32, stderr: &str| std::process::Output {
            status: std::process::ExitStatus::from_raw(raw),
            stdout: Vec::new(),
            stderr: stderr.as_bytes().to_vec(),
        };
        assert_eq!(super::eval_failure_response(&out(1 << 8, "type error"), 5), (400, "type error".to_string()));
        assert_eq!(super::eval_failure_response(&out(70 << 8, "bug"), 5).0, 500);
        assert_eq!(super::eval_failure_response(&out(libc::SIGSEGV, ""), 5).0, 500);
        assert_eq!(super::eval_failure_response(&out(libc::SIGXCPU, ""), 5).0, 408);
    }

    use super::*;

    fn raw_of(v: &Value) -> Raw {
        RawValue::from_string(v.to_string()).expect("a serialized value is JSON")
    }

    fn shape() -> McpToolShape {
        McpToolShape { name: "t".into(), tool: json!({ "name": "t" }), actions: Vec::new() }
    }

    fn args(v: Value) -> Args {
        match v {
            Value::Object(m) => m.iter().map(|(k, v)| (k.clone(), raw_of(v))).collect(),
            _ => panic!("test args must be an object"),
        }
    }

    #[test]
    fn a_liveness_probe_needs_no_token_and_a_head_answer_has_no_body() {
        let req = |method: &str, path: &str| HttpRequest {
            method: method.into(),
            path: path.into(),
            headers: Vec::new(),
            body: Vec::new(),
        };
        let state = test_server();
        let get = build_response(&req("GET", "/health"), &state, Some("s3cret"), true);
        let get = String::from_utf8(get).unwrap();
        assert!(get.starts_with("HTTP/1.1 200"), "{get}");
        assert!(get.ends_with("{\"status\":\"ok\"}\n"), "{get}");
        let refused = build_response(&req("POST", "/mcp"), &state, Some("s3cret"), true);
        assert!(String::from_utf8(refused).unwrap().starts_with("HTTP/1.1 401"));
        let head = String::from_utf8(without_body(get.clone().into_bytes())).unwrap();
        assert!(head.ends_with("\r\n\r\n"), "{head}");
        assert_eq!(head, get[..get.find("\r\n\r\n").unwrap() + 4]);
    }

    #[test]
    fn an_output_selection_is_raw_an_action_or_the_default() {
        let mut with_actions = shape();
        with_actions.actions = vec!["png".into()];
        let plain = shape();
        let sel = |s: &McpToolShape, a: Value| tool_selection(s, &args(a));
        assert!(matches!(sel(&with_actions, json!({})).unwrap(), Selection::Default));
        assert!(matches!(sel(&plain, json!({})).unwrap(), Selection::None));
        assert!(matches!(sel(&with_actions, json!({ "_render": "png" })).unwrap(), Selection::Named(r) if r == "png"));
        assert!(matches!(sel(&with_actions, json!({ "_render": "raw" })).unwrap(), Selection::Named(r) if r == "raw"));
        assert!(sel(&with_actions, json!({ "_render": "gif" })).is_err());
        assert!(sel(&with_actions, json!({ "_render": 5 })).is_err());
        assert!(sel(&with_actions, json!({ "_render": null })).is_err());
        assert!(sel(&with_actions, json!({ "_render": ["png"] })).is_err());
        assert!(arg_str(&args(json!({ "expression": 1 })), "expression").is_err());
        assert_eq!(arg_str(&args(json!({})), "expression").unwrap(), None);
    }

    /// A one-pool manifest written into a fresh directory, returned with the
    /// path to its `manifest.json`. The pool file is created so the check under
    /// test is the interpreter, not the artifact.
    fn manifest_with_pool(tag: &str, exec: &[&str], write_pool_file: bool) -> (String, String) {
        let dir = std::env::temp_dir().join(format!(
            "morloc-serve-pools-{}-{}-{}",
            tag,
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map(|d| d.as_nanos())
                .unwrap_or(0)
        ));
        std::fs::create_dir_all(dir.join("pools/py")).unwrap();
        if write_pool_file {
            std::fs::write(dir.join("pools/py/pool.py"), "").unwrap();
        }
        let quoted: Vec<String> = exec.iter().map(|e| format!("\"{e}\"")).collect();
        let manifest_path = dir.join("manifest.json");
        std::fs::write(
            &manifest_path,
            format!(
                r#"{{"name":"t","build":{{"path":".","time":0,"morloc_version":"{}"}},
                    "pools":[{{"lang":"py","exec":[{}],"socket":"pipe-py"}}]}}"#,
                env!("CARGO_PKG_VERSION"),
                quoted.join(",")
            ),
        )
        .unwrap();
        (
            dir.to_string_lossy().into_owned(),
            manifest_path.to_string_lossy().into_owned(),
        )
    }

    #[test]
    fn a_served_module_with_no_interpreter_is_refused() {
        // The failure this catches: the router answers /health and publishes the
        // module's tools, then every call dies in the pool daemon it spawns.
        let (dir, path) = manifest_with_pool(
            "nointerp",
            &["morloc-no-such-interpreter", "pools/py/pool.py"],
            true,
        );
        let payload = morloc_manifest::read_manifest_payload(&path).unwrap();
        let mf = morloc_manifest::parse_manifest(&payload).unwrap();
        let err = validate_served_pools(&mf, &path).unwrap_err();
        assert!(err.contains("morloc-no-such-interpreter"), "{err}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn a_served_module_resolves_pool_files_against_its_manifest() {
        // Pool paths are stored relative to the manifest, so a check run from any
        // other working directory has to resolve them first or it reports every
        // installed program as missing its artifacts.
        let (dir, path) = manifest_with_pool("relative", &["/bin/sh", "pools/py/pool.py"], true);
        let payload = morloc_manifest::read_manifest_payload(&path).unwrap();
        let mf = morloc_manifest::parse_manifest(&payload).unwrap();
        assert!(validate_served_pools(&mf, &path).is_ok());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn a_served_module_missing_its_pool_file_is_refused() {
        // The shape a truncated deployment artifact takes: the manifest travels,
        // the pools do not.
        let (dir, path) = manifest_with_pool("nopool", &["/bin/sh", "pools/py/pool.py"], false);
        let payload = morloc_manifest::read_manifest_payload(&path).unwrap();
        let mf = morloc_manifest::parse_manifest(&payload).unwrap();
        let err = validate_served_pools(&mf, &path).unwrap_err();
        assert!(err.contains("pool.py"), "{err}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    // A tool call's arguments reach the pool as the text the client sent:
    // a value nested past any tree parser's limit and an integer wider than
    // a double both pass through unchanged.
    #[test]
    fn tool_arguments_pass_through_as_text() {
        let deep = format!("{}1{}", "[".repeat(400), "]".repeat(400));
        let text = format!(
            "{{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{{\"name\":\"t\",\"arguments\":{{\"big\":18446744073709551617,\"deep\":{deep}}}}}}}"
        );
        let msg = RpcMessage::parse(text.as_bytes()).unwrap();
        assert_eq!(msg.id, Some(json!(1)));
        assert_eq!(msg.method.as_deref(), Some("tools/call"));
        let (name, arguments) = tool_call_params(&msg).unwrap();
        assert_eq!(name, "t");
        assert_eq!(
            call_request("t", Some(&named_args(&arguments)), &Selection::None),
            format!("{{\"method\":\"call\",\"command\":\"t\",\"args\":{{\"big\":18446744073709551617,\"deep\":{deep}}}}}")
        );
        let with_render = RpcMessage::parse(br#"{"method":"tools/call","params":{"name":"t","arguments":{"_render":"png","a":1}}}"#).unwrap();
        assert_eq!(named_args(&tool_call_params(&with_render).unwrap().1), r#"{"a":1}"#);
        let twice = RpcMessage::parse(br#"{"method":"tools/call","params":{"name":"t","arguments":{"a":1,"a":2}}}"#).unwrap();
        assert_eq!(tool_call_params(&twice).unwrap_err(), "an argument is given twice");
        assert!(call_request("t", Some("[]"), &Selection::Default).ends_with(",\"render_default\":true}"));
        assert!(call_request("t", Some("[]"), &Selection::Named("png".into())).ends_with(",\"render\":\"png\"}"));
        // Arguments that are not an object are rejected, as is a message
        // without params.
        let bad = RpcMessage::parse(b"{\"method\":\"tools/call\",\"params\":{\"name\":\"t\",\"arguments\":[1]}}").unwrap();
        assert_eq!(tool_call_params(&bad).unwrap_err(), "'arguments' must be an object");
        let none = RpcMessage::parse(b"{\"method\":\"tools/call\"}").unwrap();
        assert_eq!(tool_call_params(&none).unwrap_err(), "missing params");
        // A null id still marks a request.
        let nul = RpcMessage::parse(b"{\"id\":null,\"method\":\"ping\"}").unwrap();
        assert_eq!(nul.id, Some(Value::Null));
    }

    // A result keeps every digit of a wide integer in both the text and
    // the structured mirror, and a result nested past the tree parser's
    // limit is still delivered as text.
    #[test]
    fn result_text_is_exact() {
        let r = tool_result_object("{\"n\":18446744073709551617}").unwrap();
        assert_eq!(r["content"][0]["text"], "{\"n\":18446744073709551617}");
        assert_eq!(r["structuredContent"].to_string(), "{\"n\":18446744073709551617}");
        let deep = format!("{}1{}", "[".repeat(400), "]".repeat(400));
        let r = tool_result_object(&deep).unwrap();
        assert_eq!(r["content"][0]["text"], deep);
    }

    fn text_by_tree(json: &str) -> String {
        serde_json::from_str::<Value>(json).map(|v| v.to_string()).unwrap_or_else(|_| json.to_string())
    }

    // The text of a result that is not an object is what reading it into a
    // tree and writing it back gives.
    #[test]
    fn compact_text_is_the_text_of_the_tree() {
        let cases = [
            "42", " -0 ", "[-0,-0.0,-0e1]", "1.0", "1E+5", "1e05", "1E-05", "-2.5e-3", "0e0", "-9223372036854775809", "18446744073709551617", "true", "null",
            "\"\\/tmp:1:False\"", "\"a\\\"b\\\\c\\/d\\n\\r\\t\\b\\f\"",
            "\"\\u0001\\u001F\\u007f\\u0041\\u00e9\\u2028\"", "\"\\ud83d\\ude00 \u{e9}\u{1F600}\"",
            "[ 1 , [ ] , { } , { \"a\" : [ \"x\\/y\" , null ] } ]\n",
            "[{\"name\":\"gene1\",\"start\":10,\"score\":0.37},{\"name\":\"g\\/2\",\"start\":20,\"score\":1e-300}]",
            "\"\\ud800\"", "\"\\udc00x\"", "\"\\ud800\\u0041\"",
        ];
        for json in cases {
            let want = text_by_tree(json);
            let got = compact_json(json).unwrap_or_else(|| json.to_string());
            assert_eq!(got, want, "for {json}");
        }
        let mut seed: u64 = 0x2545F4914F6CDD1D;
        let mut next = || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            seed
        };
        for _ in 0..2000 {
            let len = (next() % 12) as usize;
            let s: String = (0..len)
                .map(|_| char::from_u32((next() % 0x300) as u32).unwrap_or('?'))
                .collect();
            let json = format!("[{}, {:?}, \"{}\"]", serde_json::to_string(&s).unwrap(), s, s.replace('\\', "\\/").replace('"', "\\u0022"));
            if serde_json::from_str::<Value>(&json).is_ok() {
                assert_eq!(compact_json(&json).unwrap(), text_by_tree(&json), "for {json}");
            }
        }
    }

    #[test]
    fn a_repeated_key_reads_as_its_tree_writes_it() {
        for json in [
            "[{\"a\":1,\"a\":2}]",
            "[{\"a\":1,\"\\u0061\":2}]",
            "[{\"a\":{\"b\":1,\"b\":[2]},\"c\":3}]",
            "[{\"a\":1},{\"a\":2},[{\"a\":3,\"b\":{\"a\":4}}]]",
        ] {
            let r = tool_result_object(json).unwrap();
            assert_eq!(r["content"][0]["text"], text_by_tree(json), "for {json}");
        }
        assert!(compact_json("[{\"a\":1},{\"a\":2}]").is_some(), "keys of sibling objects are not repeats");
    }

    #[test]
    fn a_string_result_reads_as_its_tree_writes_it() {
        let r = tool_result_object("\"\\/tmp:1:False\"").unwrap();
        assert_eq!(r["content"][0]["text"], "\"/tmp:1:False\"");
        let r = tool_result_object("[\"a\\/b\", 1.50]").unwrap();
        assert_eq!(r["content"][0]["text"], "[\"a/b\",1.50]");
    }

    #[test]
    fn scalar_result_has_text_only() {
        let r = tool_result_object("42").unwrap();
        assert_eq!(r["isError"], json!(false));
        assert_eq!(r["content"][0]["type"], "text");
        assert_eq!(r["content"][0]["text"], "42");
        assert!(r.get("structuredContent").is_none());
    }

    #[test]
    fn an_object_result_has_structured_content_and_an_array_does_not() {
        let r = tool_result_object("{\"a\":1}").unwrap();
        assert_eq!(r["structuredContent"], json!({ "a": 1 }));
        assert_eq!(r["content"][0]["text"], "{\"a\":1}");
        let r = tool_result_object("[1,2]").unwrap();
        assert!(r.get("structuredContent").is_none());
        assert_eq!(r["content"][0]["text"], "[1,2]");
    }

    #[test]
    fn a_raster_image_is_an_image_block_named_by_its_media_type() {
        let r = media_result(&[137, 80, 78, 71], "IMAGE/PNG; x=1", false, "draw", "png").unwrap();
        assert_eq!(r["isError"], json!(false));
        assert_eq!(r["content"][0]["type"], "image");
        assert_eq!(r["content"][0]["mimeType"], "image/png");
        assert_eq!(r["content"][0]["data"], base64_encode(&[137, 80, 78, 71]));
        assert!(r.get("structuredContent").is_none());
    }

    #[test]
    fn text_output_is_a_text_resource_keeping_its_media_type() {
        let svg = b"<svg/>";
        let r = media_result(svg, "image/svg+xml", true, "draw", "svg").unwrap();
        assert_eq!(r["content"][0]["type"], "resource");
        assert_eq!(r["content"][0]["resource"]["mimeType"], "image/svg+xml");
        assert_eq!(r["content"][0]["resource"]["text"], "<svg/>");
        let pdb = media_result(b"ATOM", "chemical/x-pdb", true, "s", "pdb").unwrap();
        assert_eq!(pdb["content"][0]["resource"]["text"], "ATOM");
    }

    #[test]
    fn binary_output_is_a_blob_resource_with_a_uri_of_its_own() {
        let a = media_result(&[1, 2, 3], "application/octet-stream", false, "f", "raw").unwrap();
        let b = media_result(&[1, 2, 3], "application/octet-stream", false, "f", "raw").unwrap();
        assert_eq!(a["content"][0]["type"], "resource");
        assert_eq!(a["content"][0]["resource"]["blob"], base64_encode(&[1, 2, 3]));
        let uri = a["content"][0]["resource"]["uri"].as_str().unwrap();
        assert!(uri.starts_with("morloc://result/f/raw/"), "{uri}");
        assert_ne!(a["content"][0]["resource"]["uri"], b["content"][0]["resource"]["uri"]);
        // Bytes the daemon did not mark as text stay bytes.
        let c = media_result(b"hi", "text/plain", false, "f", "raw").unwrap();
        assert!(c["content"][0]["resource"].get("blob").is_some());
    }

    #[test]
    fn the_escaped_length_counts_what_json_writes() {
        assert_eq!(json_escaped_len(b"ab"), 2);
        assert_eq!(json_escaped_len(b"\"\\\n"), 6);
        assert_eq!(json_escaped_len(&[0x01]), 6);
        assert_eq!(json_escaped_len(&[0x01]), serde_json::to_string("\u{1}").unwrap().len() - 2);
    }

    // -- handshake / dispatch of non-FFI methods -----------------------------

    fn empty_by_name() -> HashMap<&'static str, &'static McpToolShape> {
        HashMap::new()
    }

    fn call(msg: Value, session: &mut Session, tools: &[Value]) -> Option<Value> {
        let msg = RpcMessage::parse(msg.to_string().as_bytes()).expect("test messages are objects");
        // These tests exercise only non-FFI methods (initialize / tools/list /
        // ping / unknown), which never call `ctx.dispatch`, so a null-pointer
        // context is never dereferenced, and none waits for a call slot.
        let ctx = DispatchCtx {
            manifest_c: ptr::null_mut(),
            sockets_ptr: ptr::null_mut(),
            n_pools: 0,
            shm: CString::new("").unwrap(),
            calls: CallSlots::new(0),
        };
        handle_message(&msg, session, tools, &empty_by_name(), &ctx, "prog", "1.2.3")
    }

    #[test]
    fn initialize_reports_version_and_server_info() {
        let mut s = Session::new();
        let resp = call(
            json!({ "jsonrpc": "2.0", "id": 1, "method": "initialize",
                    "params": { "protocolVersion": SERVER_PROTOCOL_VERSION } }),
            &mut s,
            &[],
        )
        .expect("initialize is a request");
        assert_eq!(resp["id"], json!(1));
        assert_eq!(resp["result"]["protocolVersion"], SERVER_PROTOCOL_VERSION);
        assert_eq!(resp["result"]["serverInfo"]["name"], "prog");
        assert_eq!(resp["result"]["capabilities"]["tools"]["listChanged"], json!(false));
    }

    #[test]
    fn tools_list_gated_on_initialization() {
        let mut s = Session::new();
        let tools = vec![json!({ "name": "a" }), json!({ "name": "b" })];
        // Before the initialized notification: an error.
        let early = call(
            json!({ "jsonrpc": "2.0", "id": 2, "method": "tools/list" }),
            &mut s,
            &tools,
        )
        .expect("request");
        assert!(early.get("error").is_some());

        // The initialized notification carries no id and gets no response.
        assert!(call(
            json!({ "jsonrpc": "2.0", "method": "notifications/initialized" }),
            &mut s,
            &tools,
        )
        .is_none());
        assert!(s.initialized);

        // After: the tools are served.
        let ok = call(
            json!({ "jsonrpc": "2.0", "id": 3, "method": "tools/list" }),
            &mut s,
            &tools,
        )
        .expect("request");
        assert_eq!(ok["result"]["tools"].as_array().unwrap().len(), 2);
    }

    #[test]
    fn ping_answered_before_initialize() {
        let mut s = Session::new();
        let resp = call(
            json!({ "jsonrpc": "2.0", "id": 9, "method": "ping" }),
            &mut s,
            &[],
        )
        .expect("request");
        assert_eq!(resp["result"], json!({}));
    }

    #[test]
    fn unknown_method_request_is_method_not_found() {
        let mut s = Session::new();
        let resp = call(
            json!({ "jsonrpc": "2.0", "id": 4, "method": "does/notExist" }),
            &mut s,
            &[],
        )
        .expect("request");
        assert_eq!(resp["error"]["code"], json!(JSONRPC_METHOD_NOT_FOUND));
    }

    #[test]
    fn unknown_notification_is_ignored() {
        let mut s = Session::new();
        assert!(call(
            json!({ "jsonrpc": "2.0", "method": "notifications/cancelled" }),
            &mut s,
            &[],
        )
        .is_none());
    }

    #[test]
    fn request_methods_sent_as_notifications_are_ignored() {
        // A request-only method with no `id` is a notification: it must get no
        // response, and (for tools/call) must not execute the tool. `call` uses
        // a null DispatchCtx, so a `tools/call` that reached the backend would
        // dereference it -- returning None proves it never does.
        let mut s = Session::new();
        s.initialized = true;
        for method in ["initialize", "tools/list", "tools/call"] {
            assert!(
                call(json!({ "jsonrpc": "2.0", "method": method }), &mut s, &[]).is_none(),
                "{} without an id must be ignored",
                method
            );
        }
    }

    #[test]
    fn read_lines_splits_and_keeps_partial_tail() {
        let input: &[u8] = b"one\ntwo\n\npartial";
        let mut it = read_lines_capped(input);
        assert_eq!(it.next().unwrap().unwrap(), "one");
        assert_eq!(it.next().unwrap().unwrap(), "two");
        assert_eq!(it.next().unwrap().unwrap(), ""); // blank line preserved
        assert_eq!(it.next().unwrap().unwrap(), "partial"); // unterminated tail
        assert!(matches!(it.next(), Some(Err(LineError::Eof))));
    }

    // -- HTTP transport helpers ---------------------------------------------

    fn hdr(pairs: &[(&str, &str)]) -> Vec<(String, String)> {
        pairs
            .iter()
            .map(|(k, v)| (k.to_string(), v.to_string()))
            .collect()
    }

    fn test_server() -> HttpServer {
        HttpServer {
            ctx: DispatchCtx {
                manifest_c: std::ptr::null_mut(),
                sockets_ptr: std::ptr::null_mut(),
                n_pools: 0,
                shm: CString::new("x").unwrap(),
                calls: CallSlots::new(1),
            },
            by_name: HashMap::new(),
            tools_list: Vec::new(),
            server_name: String::new(),
            server_version: String::new(),
            sessions: Sessions::new(),
        }
    }

    fn poisoned_state() -> Arc<HttpServer> {
        let state = Arc::new(test_server());
        let s = Arc::clone(&state);
        let _ = std::thread::spawn(move || {
            let _g = s.sessions.0.lock().unwrap();
            panic!("torn");
        })
        .join();
        assert!(state.sessions.0.is_poisoned());
        state
    }

    #[test]
    fn a_session_with_a_call_in_flight_survives_pruning_and_a_deleted_one_stays_deleted() {
        let sessions = Sessions::new();
        let (busy, _) = sessions.begin("initialize", None, false).unwrap();
        let (idle, _) = sessions.begin("initialize", None, false).unwrap();
        assert!(sessions.end(&idle, true));
        let late = Instant::now() + SESSION_TTL + Duration::from_secs(1);
        prune_sessions(&mut sessions.0.lock().unwrap(), late);
        let held = sessions.0.lock().unwrap().keys().cloned().collect::<Vec<_>>();
        assert_eq!(held, vec![busy.clone()], "pruning took a session with a call in flight");

        let (again, init) = sessions.begin("tools/call", Some(&busy), false).unwrap();
        assert!(!init);
        assert!(sessions.end(&busy, true), "first request");
        assert!(sessions.remove(&again));
        assert!(sessions.end(&again, true));
        assert!(sessions.0.lock().unwrap().is_empty(), "a call ending revived a deleted session");
        let refused = sessions.begin("ping", Some(&again), false).unwrap_err();
        assert!(String::from_utf8_lossy(&refused).starts_with("HTTP/1.1 404"));
    }

    #[test]
    fn a_late_call_does_not_undo_a_finished_handshake() {
        let sessions = Sessions::new();
        let (id, _) = sessions.begin("initialize", None, false).unwrap();
        assert!(sessions.end(&id, false));
        let (_, before) = sessions.begin("tools/list", Some(&id), false).unwrap();
        assert!(!before);
        sessions.begin("notifications/initialized", Some(&id), false).unwrap();
        assert!(sessions.end(&id, true));
        assert!(sessions.end(&id, before));
        assert!(sessions.0.lock().unwrap()[&id].initialized);
    }

    #[test]
    fn call_slots_admit_at_most_their_count_at_once() {
        let slots = Arc::new(CallSlots::new(2));
        let peak = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let now = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let threads: Vec<_> = (0..6)
            .map(|_| {
                let (slots, peak, now) = (Arc::clone(&slots), Arc::clone(&peak), Arc::clone(&now));
                std::thread::spawn(move || {
                    let _slot = slots.take();
                    let n = now.fetch_add(1, Ordering::SeqCst) + 1;
                    peak.fetch_max(n, Ordering::SeqCst);
                    std::thread::sleep(Duration::from_millis(50));
                    now.fetch_sub(1, Ordering::SeqCst);
                })
            })
            .collect();
        threads.into_iter().for_each(|t| t.join().unwrap());
        assert_eq!(peak.load(Ordering::SeqCst), 2);
        assert_eq!(*slots.free.lock().unwrap(), 2);
    }

    #[test]
    fn a_request_finding_the_server_state_poisoned_is_refused_without_using_it() {
        let state = poisoned_state();
        let req = HttpRequest {
            method: "DELETE".into(),
            path: "/mcp".into(),
            headers: vec![("mcp-session-id".into(), "s".into())],
            body: Vec::new(),
        };
        let resp = handle_http_delete(&req, &state, false);
        assert!(String::from_utf8_lossy(&resp).starts_with("HTTP/1.1 503"));
    }

    #[test]
    fn http_response_frames_status_headers_and_body() {
        let extra = vec![("Mcp-Session-Id".to_string(), "abc".to_string())];
        let bytes = http_response(200, b"{\"ok\":1}", true, &extra);
        let text = String::from_utf8(bytes).unwrap();
        assert!(text.starts_with("HTTP/1.1 200 OK\r\n"));
        assert!(text.contains("Content-Type: application/json\r\n"));
        // Content-Length counts the appended trailing newline (8 + 1).
        assert!(text.contains("Content-Length: 9\r\n"));
        assert!(text.contains("Connection: keep-alive\r\n"));
        assert!(text.contains("Mcp-Session-Id: abc\r\n"));
        assert!(text.ends_with("\r\n\r\n{\"ok\":1}\n"));
    }

    #[test]
    fn http_response_close_when_not_keep_alive() {
        let bytes = http_response(202, b"", false, &[]);
        let text = String::from_utf8(bytes).unwrap();
        assert!(text.contains("Connection: close\r\n"));
        assert!(text.contains("Content-Length: 0\r\n"));
    }

    #[test]
    fn connections_past_the_cap_get_no_slot() {
        let held: Vec<_> = (0..MAX_CONNECTIONS).map(|_| connection_slot().expect("a slot below the cap")).collect();
        assert!(connection_slot().is_none());
        drop(held);
        assert!(connection_slot().is_some());
    }

    #[test]
    fn a_request_trickling_in_ends_at_its_deadline() {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let addr = listener.local_addr().unwrap();
        let dripper = std::thread::spawn(move || {
            let mut c = TcpStream::connect(addr).unwrap();
            for b in b"POST /mcp HTTP/1.1\r\nHost: x\r\nX-Pad: aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\r\n" {
                if c.write_all(&[*b]).is_err() {
                    break;
                }
                std::thread::sleep(Duration::from_millis(10));
            }
        });
        let (stream, _) = listener.accept().unwrap();
        let start = Instant::now();
        let until = std::rc::Rc::new(std::cell::Cell::new(start + Duration::from_millis(300)));
        let mut reader = BufReader::new(DeadlineReader { stream, until });
        let got = read_http_request(&mut reader, |_| {});
        assert!(matches!(&got, Err(e) if e.kind() == std::io::ErrorKind::TimedOut), "{:?}", got.map(|r| matches!(r, ReadOutcome::Request(_))));
        assert!(start.elapsed() < Duration::from_millis(800));
        drop(reader);
        dripper.join().unwrap();
    }

    #[test]
    fn an_open_bind_needs_a_token_or_an_explicit_waiver() {
        assert!(open_bind_refused("0.0.0.0", false, false));
        assert!(!open_bind_refused("0.0.0.0", true, false));
        assert!(!open_bind_refused("0.0.0.0", false, true));
        for host in ["127.0.0.1", "localhost", "::1"] {
            assert!(!open_bind_refused(host, false, false));
        }
    }

    #[test]
    fn authorized_requires_exact_bearer_token() {
        assert!(authorized(&hdr(&[("authorization", "Bearer s3cret")]), "s3cret"));
        assert!(!authorized(&hdr(&[("authorization", "Bearer nope")]), "s3cret"));
        assert!(!authorized(&hdr(&[("authorization", "Basic s3cret")]), "s3cret"));
        assert!(!authorized(&hdr(&[]), "s3cret"));
    }

    #[test]
    fn header_get_is_case_insensitive_on_lowercased_names() {
        // Parser lowercases names; lookup uses the lowercased key.
        let h = hdr(&[("mcp-session-id", "xyz"), ("content-length", "10")]);
        assert_eq!(header_get(&h, "mcp-session-id"), Some("xyz"));
        assert_eq!(header_get(&h, "missing"), None);
    }

    #[test]
    fn session_ids_are_unique_and_hex_when_random_available() {
        let a = new_session_id();
        let b = new_session_id();
        assert_ne!(a, b);
        // On a normal system /dev/urandom yields a 32-char hex id.
        if a.len() == 32 {
            assert!(a.chars().all(|c| c.is_ascii_hexdigit()));
        }
    }

    #[test]
    fn read_http_request_parses_request_line_headers_and_body() {
        // A localhost listener lets us exercise the real BufReader<TcpStream>
        // path without a client library.
        use std::io::Write as _;
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let addr = listener.local_addr().unwrap();
        let body = br#"{"jsonrpc":"2.0","id":1,"method":"ping"}"#;
        let req = format!(
            "POST /mcp?x=1 HTTP/1.1\r\nHost: localhost\r\nMcp-Session-Id: sid\r\n\
             Content-Length: {}\r\n\r\n",
            body.len()
        );
        let handle = std::thread::spawn(move || {
            let mut c = TcpStream::connect(addr).unwrap();
            c.write_all(req.as_bytes()).unwrap();
            c.write_all(body).unwrap();
            c.flush().unwrap();
            // Keep the connection open briefly so the server-side read completes.
            std::thread::sleep(std::time::Duration::from_millis(50));
        });
        let (stream, _) = listener.accept().unwrap();
        let mut reader = BufReader::new(stream);
        let parsed = match read_http_request(&mut reader, |_| {}).unwrap() { ReadOutcome::Request(r) => r, _ => panic!("no request") };
        assert_eq!(parsed.method, "POST");
        assert_eq!(parsed.path, "/mcp?x=1");
        assert_eq!(header_get(&parsed.headers, "mcp-session-id"), Some("sid"));
        assert_eq!(parsed.body, body);
        handle.join().unwrap();
    }

    // -- request-read hardening (generic over BufRead, exercised via slices) --

    #[test]
    fn read_http_request_rejects_overlong_header_line() {
        // One header line past MAX_HEADER_LINE_BYTES is refused for its size.
        let big = "a".repeat(MAX_HEADER_LINE_BYTES as usize + 1024);
        let raw = format!("GET /mcp HTTP/1.1\r\nX: {big}\r\n\r\n");
        let mut slice = raw.as_bytes();
        assert!(matches!(read_http_request(&mut slice, |_| {}).unwrap(), ReadOutcome::TooLarge(_)));
    }

    #[test]
    fn read_http_request_rejects_header_flood() {
        // More than MAX_HEADERS short headers -> rejected before the blank line.
        let mut raw = String::from("GET /mcp HTTP/1.1\r\n");
        for i in 0..(MAX_HEADERS + 2) {
            raw.push_str(&format!("H{i}: v\r\n"));
        }
        raw.push_str("\r\n");
        let mut slice = raw.as_bytes();
        assert!(matches!(read_http_request(&mut slice, |_| {}).unwrap(), ReadOutcome::TooLarge(_)));
    }

    #[test]
    fn read_http_request_body_bounded_to_content_length() {
        // Exactly Content-Length bytes are taken; trailing bytes (a pipelined
        // next request) are left for the following read, not swallowed.
        let raw = b"POST /mcp HTTP/1.1\r\nContent-Length: 5\r\n\r\nHELLOEXTRA";
        let mut slice = &raw[..];
        let parsed = match read_http_request(&mut slice, |_| {}).unwrap() { ReadOutcome::Request(r) => r, _ => panic!("no request") };
        assert_eq!(parsed.body, b"HELLO");
        assert_eq!(slice, b"EXTRA"); // remainder preserved
    }

    #[test]
    fn read_http_request_refuses_a_head_or_body_it_cannot_read_one_way() {
        for raw in [
            &b"POST /mcp HTTP/1.1\r\nContent-Length: 5x\r\n\r\nHELLO"[..],
            b"POST /mcp HTTP/1.1\r\nContent-Length: 2\r\ncontent-length: 5\r\n\r\nHELLO",
            b"POST /mcp HTTP/1.1\r\nContent-Length: 9\r\n\r\nHELLO",
            b"POST /mcp HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nHELLO\r\n0\r\n\r\n",
            b"GET  /health HTTP/1.1\r\n\r\n",
            b"GET /health\r\n\r\n",
            b"GET /health HTTP/1.1\r\nHost",
        ] {
            let mut slice = raw;
            assert!(matches!(read_http_request(&mut slice, |_| {}).unwrap(), ReadOutcome::Bad(_)));
        }
    }

    #[test]
    fn read_http_request_reads_a_header_that_is_not_utf8() {
        let mut slice = &b"\r\nGET /health?x=1 HTTP/1.1\r\nUser-Agent: \xe9t\xe9\r\n\r\n"[..];
        let parsed = match read_http_request(&mut slice, |_| {}).unwrap() { ReadOutcome::Request(r) => r, _ => panic!("no request") };
        assert_eq!((parsed.method.as_str(), parsed.path.as_str()), ("GET", "/health?x=1"));
    }

    #[test]
    fn prune_sessions_evicts_idle_and_enforces_cap() {
        // Use a `now` in the future so the "old" entry is idle past the TTL
        // without depending on wall-clock/uptime (avoids Instant underflow).
        let base = Instant::now();
        let future = base + SESSION_TTL + Duration::from_secs(1);
        let mut m: HashMap<String, SessionInfo> = HashMap::new();
        m.insert("old".into(), SessionInfo { initialized: true, last_seen: base, in_flight: 0 });
        m.insert("fresh".into(), SessionInfo { initialized: false, last_seen: future, in_flight: 0 });
        prune_sessions(&mut m, future);
        assert!(!m.contains_key("old"), "idle session should be evicted");
        assert!(m.contains_key("fresh"), "current session should survive");

        // Hard cap: fill to MAX_SESSIONS (all current), prune makes room for one.
        let mut full: HashMap<String, SessionInfo> = HashMap::new();
        for i in 0..MAX_SESSIONS {
            full.insert(format!("s{i}"), SessionInfo { initialized: false, last_seen: base, in_flight: 0 });
        }
        prune_sessions(&mut full, base);
        assert!(full.len() < MAX_SESSIONS, "cap backstop should evict the oldest");

        for s in full.values_mut() {
            s.in_flight = 1;
        }
        while full.len() < MAX_SESSIONS {
            full.insert(format!("t{}", full.len()), SessionInfo { initialized: false, last_seen: base, in_flight: 1 });
        }
        assert!(!prune_sessions(&mut full, base), "a full table of busy sessions made room");
        assert_eq!(full.len(), MAX_SESSIONS);
    }

    #[test]
    fn a_frontend_eval_past_its_wall_limit_is_stopped_with_everything_it_started() {
        let mut cmd = std::process::Command::new("sh");
        cmd.arg("-c").arg("sleep 600 & echo $! > \"$0\"; exec sleep 600");
        let pidfile = std::env::temp_dir().join(format!("morloc-eval-wall-{}", std::process::id()));
        cmd.arg(&pidfile);
        let began = Instant::now();
        let out = output_within(cmd, Some(Duration::from_millis(500))).expect("spawn");
        let waited = began.elapsed();
        let grandchild: i32 = std::fs::read_to_string(&pidfile).expect("pid file").trim().parse().unwrap();
        let _ = std::fs::remove_file(&pidfile);
        let gone = (0..200).any(|_| {
            if unsafe { libc::kill(grandchild, 0) } == -1 {
                return true;
            }
            std::thread::sleep(Duration::from_millis(10));
            false
        });
        if !gone {
            unsafe { libc::kill(grandchild, libc::SIGKILL) };
        }
        assert!(out.is_none());
        assert!(gone, "process {grandchild} started by the eval outlived its limit");
        assert!(waited < Duration::from_secs(3), "stopping took {waited:?}");
    }

    #[test]
    fn a_frontend_eval_within_its_limit_returns_its_output() {
        let mut cmd = std::process::Command::new("sh");
        cmd.arg("-c").arg("echo out; echo err >&2; exit 3");
        let out = output_within(cmd, Some(Duration::from_secs(30))).expect("spawn").expect("in time");
        assert_eq!(out.stdout, b"out\n");
        assert_eq!(out.stderr, b"err\n");
        assert_eq!(out.status.code(), Some(3));
    }
}
