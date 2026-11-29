use super::*;

// Daemon result-form policy (set in `daemon_run` from `DaemonConfig`).
// `G_DAEMON_OUTPUT_PACKET` selects raw-packet output for `call` results over
// the length-prefixed (Unix socket / TCP) transports; `G_DAEMON_COMPRESSION`
// is the zstd preset applied to those packets. HTTP and control methods are
// unaffected -- see `CURRENT_OUTPUT_PACKET` below.
pub(super) static G_DAEMON_OUTPUT_PACKET: AtomicBool = AtomicBool::new(false);
pub(super) static G_DAEMON_COMPRESSION: AtomicU8 = AtomicU8::new(0);

thread_local! {
    /// Per-thread flag: when set, `daemon_dispatch`'s `call` path returns a
    /// raw morloc data packet on `resp.result_bytes` instead of a JSON string
    /// on `resp.result_json`. Set by `handle_lp_connection` (the only caller
    /// that speaks the raw-packet wire) for the duration of one dispatch, and
    /// restored afterward; the HTTP handler and MCP/router callers never set
    /// it, so their dispatches stay JSON even on a packet-configured daemon.
    static CURRENT_OUTPUT_PACKET: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Read the current thread's packet-output flag.
pub(super) fn current_output_packet() -> bool {
    CURRENT_OUTPUT_PACKET.with(|c| c.get())
}

/// Set the current thread's packet-output flag, returning the previous value
/// so the caller can restore it after the dispatch completes.
pub(super) fn set_current_output_packet(new: bool) -> bool {
    CURRENT_OUTPUT_PACKET.with(|c| {
        let old = c.get();
        c.set(new);
        old
    })
}

thread_local! {
    /// Per-thread flag: when set, `daemon_dispatch`'s `call` path returns the
    /// raw content bytes of a media-typed (`@mime`) return on
    /// `resp.result_bytes` plus the media type on `resp.mime`, instead of a JSON
    /// string. Set for one dispatch and restored afterward by the two callers
    /// that can consume raw media -- `handle_http_connection` (emits a
    /// `Content-Type`) and the in-process MCP server (base64s the bytes into a
    /// content block, via `daemon_set_output_media_bytes`). Off for everyone
    /// else, so their dispatches stay JSON.
    static CURRENT_OUTPUT_MEDIA_BYTES: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Read the current thread's raw-media-output flag.
pub(super) fn current_output_media_bytes() -> bool {
    CURRENT_OUTPUT_MEDIA_BYTES.with(|c| c.get())
}

/// Set the current thread's raw-media-output flag, returning the previous value.
pub(super) fn set_current_output_media_bytes(new: bool) -> bool {
    CURRENT_OUTPUT_MEDIA_BYTES.with(|c| {
        let old = c.get();
        c.set(new);
        old
    })
}

/// C-ABI entry point for the in-process MCP server to request the raw-media
/// response form for its next `daemon_dispatch` on this thread (a media-typed
/// `@mime` return comes back as raw content bytes + media type instead of a
/// JSON int array). Returns the previous value so the caller can restore it.
/// The HTTP handler sets the same flag directly. Off by default.
pub(crate) fn daemon_set_output_media_bytes(on: bool) -> bool {
    set_current_output_media_bytes(on)
}

pub(super) unsafe fn resolve_render_target<'a>(
    mv: *const crate::manifest_ffi::Manifest,
    cmd: &'a crate::manifest_ffi::ManifestCommand,
    render: *const c_char,
    use_default: bool,
) -> Result<(&'a crate::manifest_ffi::ManifestCommand, Option<&'a crate::manifest_ffi::ManifestTerminal>), String> {
    let cmd_name = || CStr::from_ptr(cmd.name).to_string_lossy();
    let (terminal, named) = if !render.is_null() {
        let r = CStr::from_ptr(render).to_str().unwrap_or("");
        if r == "raw" {
            return Ok((cmd, None));
        }
        match find_terminal(cmd, Some(r)) {
            Some(t) => (Some(t), Some(r)),
            None => return Err(format!("unknown render '{}' for command '{}'", r, cmd_name())),
        }
    } else if use_default {
        (find_terminal(cmd, None), None)
    } else {
        (None, None)
    };
    let Some(t) = terminal else { return Ok((cmd, None)) };
    let which = || match named {
        Some(r) => format!("render '{}'", r),
        None => "the default render".to_string(),
    };
    if t.entry.is_null() {
        return Err(format!(
            "{} of command '{}' runs only from the command line; select raw for \
             the command's own output",
            which(),
            cmd_name()
        ));
    }
    // DAEMON-15
    if t.kind == 2 {
        return Err(format!(
            "{} of command '{}' streams its output, which reaches a caller only \
             from the command line; select raw or another action",
            which(),
            cmd_name()
        ));
    }
    let m: &'a crate::manifest_ffi::Manifest = &*mv;
    let entry = m.command_by_name(CStr::from_ptr(t.entry)).ok_or_else(|| {
        format!("render entry '{}' not found", CStr::from_ptr(t.entry).to_string_lossy())
    })?;
    Ok((entry, Some(t)))
}

unsafe fn find_terminal<'a>(
    cmd: &'a crate::manifest_ffi::ManifestCommand,
    match_long: Option<&str>,
) -> Option<&'a crate::manifest_ffi::ManifestTerminal> {
    (0..cmd.n_terminals).map(|i| &*cmd.terminals.add(i)).find(|t| match match_long {
        Some(l) => !t.long.is_null() && CStr::from_ptr(t.long).to_str().map_or(false, |x| x == l),
        None => t.default,
    })
}

pub(crate) unsafe fn fail(resp: *mut DaemonResponse, kind: i32, msg: &str) -> *mut DaemonResponse {
    let bytes = msg.as_bytes();
    fail_with(resp, kind, strdup_bytes(&bytes[..bytes.iter().position(|&b| b == 0).unwrap_or(bytes.len())]))
}

pub(super) unsafe fn fail_with(resp: *mut DaemonResponse, kind: i32, error: *mut c_char) -> *mut DaemonResponse {
    (*resp).success = false;
    (*resp).error_kind = kind;
    (*resp).error = error;
    resp
}

unsafe fn set_packet_error(
    resp: *mut DaemonResponse,
    err: *mut *mut c_char,
    default_msg: &str,
) {
    if (*err).is_null() {
        fail(resp, DAEMON_ERROR_FAILED, default_msg);
    } else {
        fail_with(resp, DAEMON_ERROR_FAILED, *err);
        *err = ptr::null_mut();
    }
}

/// Flatten an existing morloc data packet to self-contained bytes (reading SHM
/// for RPTR sources and applying zstd `compression`), storing them on
/// `resp.result_bytes`/`result_len` and marking success. On failure the error
/// fields on `resp` are set instead. The caller owns `packet` and frees it.
pub(super) unsafe fn packetize_data_packet(
    resp: *mut DaemonResponse,
    packet: *const u8,
    compression: u8,
) {
    use crate::packet_ffi::{morloc_packet_size_from_header, normalized_packet, read_morloc_packet_header};
    let normalized = read_morloc_packet_header(packet)
        .and_then(|h| normalized_packet(packet, morloc_packet_size_from_header(h), compression));
    let (out, outlen) = match normalized {
        Ok(n) => n,
        Err(e) => {
            let mut err: *mut c_char = ptr::null_mut();
            set_errmsg(&mut err, &e);
            fail_with(resp, DAEMON_ERROR_FAILED, err);
            return;
        }
    };
    (*resp).success = true;
    (*resp).result_bytes = out;
    (*resp).result_len = outlen;
}

/// Wrap a result voidstar in a morloc data packet and flatten it to bytes via
/// [`packetize_data_packet`]. MUST run while the eval arena is still alive (the
/// voidstar and the RPTR packet reference SHM the arena owns).
pub(super) unsafe fn packetize_result_voidstar(
    resp: *mut DaemonResponse,
    voidstar: *mut c_void,
    schema: *const CSchema,
    compression: u8,
    err: *mut *mut c_char,
) {
    let pkt = crate::cli::wrap_voidstar_as_packet(voidstar, schema, err);
    if pkt.is_null() || !(*err).is_null() {
        set_packet_error(resp, err, "failed to build result packet");
        if !pkt.is_null() {
            libc::free(pkt as *mut c_void);
        }
        return;
    }
    packetize_data_packet(resp, pkt, compression);
    libc::free(pkt as *mut c_void);
}

/// Fill `resp` with the raw content bytes of a media-typed (`@mime`) return:
/// serialize `voidstar` to its `-f raw` bytes and, on success, set
/// `result_bytes`/`result_len` + strdup the media type onto `mime`; on failure
/// set the error fields. `voidstar` is the result value (pure eval) or the
/// pool packet's value (remote). Mirrors the `packetize_*` result helpers.
pub(super) unsafe fn emit_raw_media(
    resp: *mut DaemonResponse,
    voidstar: *mut c_void,
    schema: *const CSchema,
    mime: *const c_char,
) {
    use morloc_runtime_types::schema::SerialType;
    let rs = CSchema::to_rust(schema);
    let textual = rs.serial_type == SerialType::String
        || (rs.serial_type == SerialType::Array
            && rs.parameters.first().is_some_and(|p| p.serial_type == SerialType::String));
    let (raw, raw_len) = if morloc_runtime_types::is_top_null(schema, voidstar as *const u8) {
        (libc::malloc(1) as *mut u8, 0)
    } else {
        let mut err: *mut c_char = ptr::null_mut();
        let mut raw_len: usize = 0;
        let raw = crate::json_ffi::voidstar_to_raw_bytes(voidstar, schema, &mut raw_len, &mut err);
        if raw.is_null() || !err.is_null() {
            set_packet_error(resp, &mut err, "failed to serialize media return");
            return;
        }
        (raw, raw_len)
    };
    let utf8 = textual && std::str::from_utf8(std::slice::from_raw_parts(raw, raw_len)).is_ok();
    (*resp).success = true;
    (*resp).result_bytes = raw;
    (*resp).result_len = raw_len;
    (*resp).result_text = utf8;
    (*resp).mime = if !mime.is_null() {
        libc::strdup(mime)
    } else if utf8 {
        libc::strdup(c"text/plain; charset=utf-8".as_ptr())
    } else {
        libc::strdup(c"application/octet-stream".as_ptr())
    };
}

pub(crate) unsafe fn top_level_err(want_packet: bool, voidstar: *const c_void, schema: *const CSchema) -> Option<String> {
    use morloc_runtime_types::schema::SerialType;
    if want_packet || voidstar.is_null() || (*schema).serial_type != SerialType::Variant as u32 {
        return None;
    }
    let rs = CSchema::to_rust(schema);
    let tag = *(voidstar as *const u8) as usize;
    if rs.keys.get(tag).map(String::as_str) != Some("Err") {
        return None;
    }
    let mut err: *mut c_char = ptr::null_mut();
    let out = crate::intrinsics::mlc_show(voidstar, schema, &mut err);
    if out.is_null() {
        let msg = if err.is_null() {
            "the call returned Err".to_string()
        } else {
            let m = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            m
        };
        return Some(msg);
    }
    let text = CStr::from_ptr(out).to_string_lossy().into_owned();
    libc::free(out as *mut c_void);
    Some(text)
}

// SHM-3
pub(super) struct ReplyRef(crate::shm::AbsPtr);

impl Drop for ReplyRef {
    fn drop(&mut self) {
        if !self.0.is_null() {
            // SHM-14: the reply's reference is the daemon's, never an arena's.
            let _ = crate::shm::release(self.0);
        }
    }
}

/// # Safety
/// `packet` must be a well-formed morloc packet.
pub(super) unsafe fn reply_reference(packet: *const u8) -> ReplyRef {
    // SHM-3: the pool took this reference for the daemon before the reply left.
    match crate::packet_ffi::packet_rptr_block(packet) {
        Ok(Some(block)) => ReplyRef(block),
        Ok(None) => ReplyRef(ptr::null_mut()),
        Err(e) => {
            eprintln!("morloc: the daemon could not take the reference a reply carries: {e}");
            ReplyRef(ptr::null_mut())
        }
    }
}
