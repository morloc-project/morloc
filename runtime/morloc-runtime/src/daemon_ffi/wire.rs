use super::*;

pub(super) const DEFAULT_XXHASH_SEED: u64 = 0;
pub(crate) const MAX_LP_MESSAGE: u32 = 64 * 1024 * 1024;

pub const DAEMON_ERROR_OK: i32 = morloc_runtime_types::daemon_error::OK;
pub const DAEMON_ERROR_BAD_REQUEST: i32 = morloc_runtime_types::daemon_error::BAD_REQUEST;
pub const DAEMON_ERROR_NOT_FOUND: i32 = morloc_runtime_types::daemon_error::NOT_FOUND;
pub const DAEMON_ERROR_TIMEOUT: i32 = morloc_runtime_types::daemon_error::TIMEOUT;
pub const DAEMON_ERROR_RECOVERING: i32 = morloc_runtime_types::daemon_error::RECOVERING;
pub const DAEMON_ERROR_INTERNAL: i32 = morloc_runtime_types::daemon_error::INTERNAL;
pub const DAEMON_ERROR_FAILED: i32 = morloc_runtime_types::daemon_error::FAILED;
pub const DAEMON_ERROR_LIMIT: i32 = morloc_runtime_types::daemon_error::LIMIT;
pub const DAEMON_ERROR_REPLY_LIMIT: i32 = morloc_runtime_types::daemon_error::REPLY_LIMIT;

pub fn daemon_error_kind_to_http_status(kind: i32, success: bool) -> i32 {
    morloc_runtime_types::daemon_error::http_status(kind, success)
}

pub(crate) unsafe fn daemon_parse_request(json: *const c_char, len: usize, errmsg: *mut *mut c_char) -> *mut DaemonRequest {
    parse_request(json, len, errmsg)
}

pub(crate) unsafe fn parse_request(
    json: *const c_char,
    len: usize,
    errmsg: *mut *mut c_char,
) -> *mut DaemonRequest {
    clear_errmsg(errmsg);

    let slice = std::slice::from_raw_parts(json as *const u8, len);
    let text = match std::str::from_utf8(slice) {
        Ok(s) => s,
        Err(_) => {
            set_errmsg(errmsg, &MorlocError::Other("Invalid UTF-8 in request".into()));
            return ptr::null_mut();
        }
    };

    let parsed: morloc_runtime_types::daemon_wire::Request = match serde_json::from_str(text) {
        Ok(r) => r,
        Err(e) => {
            set_errmsg(
                errmsg,
                &MorlocError::Other(format!("Failed to parse request JSON: {}", e)),
            );
            return ptr::null_mut();
        }
    };

    let req = libc::calloc(1, std::mem::size_of::<DaemonRequest>()) as *mut DaemonRequest;
    if req.is_null() {
        set_errmsg(
            errmsg,
            &MorlocError::Other("Failed to allocate daemon_request_t".into()),
        );
        return ptr::null_mut();
    }

    if let Some(id) = &parsed.id {
        let c = CString::new(id.as_ref()).unwrap_or_default();
        (*req).id = libc::strdup(c.as_ptr());
    }

    if let Some(method) = &parsed.method {
        (*req).method = match DaemonMethod::from_name(method) {
            Some(m) => m,
            None => {
                daemon_free_request(req);
                set_errmsg(
                    errmsg,
                    &MorlocError::Other(format!("Unknown method: {}", method)),
                );
                return ptr::null_mut();
            }
        };
    }

    if let Some(cmd) = &parsed.command {
        let c = CString::new(cmd.as_ref()).unwrap_or_default();
        (*req).command = libc::strdup(c.as_ptr());
    }

    if let Some(args) = &parsed.args {
        let text = match morloc_runtime_types::call_body::args_value(args.get()) {
            Ok(t) => t,
            Err(e) => {
                daemon_free_request(req);
                set_errmsg(errmsg, &MorlocError::Other(e));
                return ptr::null_mut();
            }
        };
        let c = CString::new(text).unwrap_or_default();
        (*req).args_json = libc::strdup(c.as_ptr());
    }

    if let Some(expr) = &parsed.expr {
        let c = CString::new(expr.as_ref()).unwrap_or_default();
        (*req).expr = libc::strdup(c.as_ptr());
    }

    if let Some(name) = &parsed.name {
        let c = CString::new(name.as_ref()).unwrap_or_default();
        (*req).name = libc::strdup(c.as_ptr());
    }

    (*req).media = parsed.media.unwrap_or(false);
    (*req).render_default = parsed.render_default.unwrap_or(false);
    if let Some(r) = &parsed.render {
        match serde_json::from_str::<String>(r.get()) {
            Ok(name) if !(*req).render_default => {
                let c = CString::new(name).unwrap_or_default();
                (*req).render = libc::strdup(c.as_ptr());
            }
            Ok(_) => {
                daemon_free_request(req);
                set_errmsg(errmsg, &MorlocError::Other("'render' and 'render_default' are exclusive".into()));
                return ptr::null_mut();
            }
            Err(_) => {
                daemon_free_request(req);
                set_errmsg(errmsg, &MorlocError::Other("'render' must be a string".into()));
                return ptr::null_mut();
            }
        }
    }

    req
}

#[derive(serde::Deserialize)]
struct JsonResponse<'a> {
    id: Option<String>,
    status: Option<String>,
    /// The value as text: it is user data of any depth and width, and
    /// passes through untouched.
    #[serde(borrow)]
    result: Option<&'a serde_json::value::RawValue>,
    error: Option<String>,
    /// Media (`@mime`) return: base64 content + media type (see
    /// daemon_serialize_response). Reconstructed onto result_bytes/mime.
    result_b64: Option<String>,
    mime: Option<String>,
    action: Option<String>,
    text: Option<bool>,
    class: Option<String>,
}

pub(crate) unsafe fn daemon_parse_response(
    json: *const c_char,
    len: usize,
    errmsg: *mut *mut c_char,
) -> *mut DaemonResponse {
    clear_errmsg(errmsg);

    let slice = std::slice::from_raw_parts(json as *const u8, len);
    let text = match std::str::from_utf8(slice) {
        Ok(s) => s,
        Err(_) => {
            set_errmsg(errmsg, &MorlocError::Other("Invalid UTF-8 in response".into()));
            return ptr::null_mut();
        }
    };

    let parsed: JsonResponse = match serde_json::from_str(text) {
        Ok(r) => r,
        Err(e) => {
            set_errmsg(
                errmsg,
                &MorlocError::Other(format!("Failed to parse response JSON: {}", e)),
            );
            return ptr::null_mut();
        }
    };

    let resp = libc::calloc(1, std::mem::size_of::<DaemonResponse>()) as *mut DaemonResponse;
    if resp.is_null() {
        set_errmsg(
            errmsg,
            &MorlocError::Other("Failed to allocate daemon_response_t".into()),
        );
        return ptr::null_mut();
    }

    if let Some(id) = &parsed.id {
        let c = CString::new(id.as_str()).unwrap_or_default();
        (*resp).id = libc::strdup(c.as_ptr());
    }

    (*resp).success = parsed
        .status
        .as_deref()
        .map(|s| s == "ok")
        .unwrap_or(false);
    (*resp).error_kind = if (*resp).success {
        DAEMON_ERROR_OK
    } else {
        morloc_runtime_types::daemon_error::kind_of_class(parsed.class.as_deref().unwrap_or("failure"))
    };

    // Media (`@mime`) return: decode base64 back to raw bytes + mime, mirroring
    // the in-process dispatch response so downstream renders identically.
    if let (Some(b64), Some(mime)) = (&parsed.result_b64, &parsed.mime) {
        use base64::Engine;
        // Fail closed: a decode or allocation error must not leave a "success"
        // response with a null payload (which downstream would render as a bare
        // JSON `null`). Convert it into a real error instead.
        let media_err: Option<String> =
            match base64::engine::general_purpose::STANDARD.decode(b64) {
                Ok(bytes) => {
                    let len = bytes.len();
                    let buf = libc::malloc(len.max(1)) as *mut u8;
                    if buf.is_null() {
                        Some("Failed to allocate media result buffer".to_string())
                    } else {
                        ptr::copy_nonoverlapping(bytes.as_ptr(), buf, len);
                        (*resp).result_bytes = buf;
                        (*resp).result_len = len;
                        let c = CString::new(mime.as_str()).unwrap_or_default();
                        (*resp).mime = libc::strdup(c.as_ptr());
                        (*resp).result_text = parsed.text.unwrap_or(false);
                        None
                    }
                }
                Err(e) => Some(format!("Failed to decode media result: {}", e)),
            };
        if let Some(msg) = media_err {
            fail(resp, DAEMON_ERROR_INTERNAL, &msg);
        }
    } else if let Some(result) = parsed.result {
        (*resp).result_json = strdup_bytes(result.get().as_bytes());
    }

    if let Some(error) = &parsed.error {
        let c = CString::new(error.as_str()).unwrap_or_default();
        (*resp).error = libc::strdup(c.as_ptr());
    }
    if let Some(action) = &parsed.action {
        let c = CString::new(action.as_str()).unwrap_or_default();
        (*resp).action = libc::strdup(c.as_ptr());
    }

    resp
}

pub(crate) unsafe fn daemon_free_request(req: *mut DaemonRequest) {
    if req.is_null() {
        return;
    }
    if !(*req).id.is_null() {
        libc::free((*req).id as *mut c_void);
    }
    if !(*req).command.is_null() {
        libc::free((*req).command as *mut c_void);
    }
    if !(*req).args_json.is_null() {
        libc::free((*req).args_json as *mut c_void);
    }
    if !(*req).expr.is_null() {
        libc::free((*req).expr as *mut c_void);
    }
    if !(*req).name.is_null() {
        libc::free((*req).name as *mut c_void);
    }
    if !(*req).render.is_null() {
        libc::free((*req).render as *mut c_void);
    }
    libc::free(req as *mut c_void);
}

pub(crate) unsafe fn daemon_free_response(resp: *mut DaemonResponse) {
    if resp.is_null() {
        return;
    }
    if !(*resp).id.is_null() {
        libc::free((*resp).id as *mut c_void);
    }
    if !(*resp).result_json.is_null() {
        libc::free((*resp).result_json as *mut c_void);
    }
    if !(*resp).error.is_null() {
        libc::free((*resp).error as *mut c_void);
    }
    if !(*resp).result_bytes.is_null() {
        libc::free((*resp).result_bytes as *mut c_void);
    }
    if !(*resp).mime.is_null() {
        libc::free((*resp).mime as *mut c_void);
    }
    if !(*resp).action.is_null() {
        libc::free((*resp).action as *mut c_void);
    }
    libc::free(resp as *mut c_void);
}

/// The text of a JSON value with the whitespace around it dropped, or why
/// it is not one.
fn json_value_text(bytes: &[u8]) -> Result<&str, String> {
    let text = std::str::from_utf8(bytes).map_err(|e| {
        format!(
            "the result is not UTF-8 (byte {} of {} is not), so it cannot be sent as JSON",
            e.valid_up_to(),
            bytes.len()
        )
    })?;
    serde_json::from_str::<&serde_json::value::RawValue>(text)
        .map(|raw| raw.get())
        .map_err(|e| format!("the result is not valid JSON ({e}), so it cannot be sent"))
}

/// A reply envelope as three runs of bytes: `head`, the result text the
/// response holds, and `tail`. The member order is the wire order: id,
/// status, class, action, result_b64, mime, text, result, error.
pub(crate) struct Envelope<'a> {
    head: Vec<u8>,
    result: &'a [u8],
    tail: &'static [u8],
    pub(crate) success: bool,
    pub(crate) kind: i32,
}

impl<'a> Envelope<'a> {
    pub(crate) fn len(&self) -> usize {
        self.head.len() + self.result.len() + self.tail.len()
    }

    pub(crate) fn parts(&self) -> [&[u8]; 3] {
        [&self.head, self.result, self.tail]
    }
}

struct Members(Vec<u8>);

impl Members {
    fn key(&mut self, key: &str) {
        self.0.push(if self.0.is_empty() { b'{' } else { b',' });
        let _ = serde_json::to_writer(&mut self.0, key);
        self.0.push(b':');
    }

    fn string(&mut self, key: &str, value: &str) {
        self.key(key);
        let _ = serde_json::to_writer(&mut self.0, value);
    }
}

unsafe fn lossy<'a>(p: *const c_char) -> Option<std::borrow::Cow<'a, str>> {
    (!p.is_null()).then(|| CStr::from_ptr(p).to_string_lossy())
}

/// The envelope of `response`, borrowing its result text.
pub(crate) unsafe fn envelope<'a>(response: *const DaemonResponse) -> Envelope<'a> {
    let r = &*response;
    let media = r.success && !r.mime.is_null() && !r.result_bytes.is_null();
    let checked: Result<Option<&'a str>, String> = if r.success && !media && !r.result_json.is_null() {
        json_value_text(CStr::from_ptr(r.result_json).to_bytes()).map(Some)
    } else {
        Ok(None)
    };
    let (success, kind, result, error) = match checked {
        Ok(result) => (r.success, r.error_kind, result, None),
        Err(why) => (false, DAEMON_ERROR_INTERNAL, None, Some(why)),
    };
    let mut head = Members(Vec::with_capacity(96));
    if let Some(id) = lossy(r.id) {
        head.string("id", &id);
    }
    head.string("status", if success { "ok" } else { "error" });
    if !success {
        head.string("class", morloc_runtime_types::daemon_error::class_name(kind));
    }
    if let Some(action) = lossy(r.action) {
        head.string("action", &action);
    }
    if media && success {
        use base64::Engine;
        let bytes = std::slice::from_raw_parts(r.result_bytes, r.result_len);
        head.string("result_b64", &base64::engine::general_purpose::STANDARD.encode(bytes));
        if let Some(mime) = lossy(r.mime) {
            head.string("mime", &mime);
        }
        if r.result_text {
            head.key("text");
            head.0.extend_from_slice(b"true");
        }
    }
    let result = match result {
        Some(text) => {
            head.key("result");
            text.as_bytes()
        }
        None => &[],
    };
    if !success {
        match error {
            Some(why) => head.string("error", &why),
            None => {
                if let Some(e) = lossy(r.error) {
                    head.string("error", &e);
                }
            }
        }
    }
    Envelope { head: head.0, result, tail: b"}", success, kind }
}

pub(crate) unsafe fn serialize_response(
    response: *mut DaemonResponse,
    out_len: *mut usize,
) -> *mut c_char {
    let env = envelope(response);
    let len = env.len();
    let buf = libc::malloc(len + 1) as *mut u8;
    if buf.is_null() {
        return ptr::null_mut();
    }
    let mut at = 0;
    for part in env.parts() {
        ptr::copy_nonoverlapping(part.as_ptr(), buf.add(at), part.len());
        at += part.len();
    }
    *buf.add(len) = 0;
    if !out_len.is_null() {
        *out_len = len;
    }
    buf as *mut c_char
}

pub(super) unsafe fn write_http_envelope(fd: i32, resp: *mut DaemonResponse) {
    let env = envelope(resp);
    let status = daemon_error_kind_to_http_status(env.kind, env.success);
    let [head, result, tail] = env.parts();
    let extra: &CStr = if status == 503 { c"Retry-After: 1\r\n" } else { c"" };
    crate::http_ffi::write_response_parts(fd, status, "application/json", &[head, result, tail, b"\n"], extra);
}

pub(super) unsafe fn write_lp_envelope(fd: i32, resp: *mut DaemonResponse, errmsg: *mut *mut c_char) -> bool {
    let env = envelope(resp);
    if env.len() > u32::MAX as usize {
        // NET-10
        write_lp_error(fd, DAEMON_ERROR_REPLY_LIMIT, &too_large_reply(env.len()));
        return true;
    }
    write_lp_parts(fd, &env.parts(), errmsg)
}

pub(crate) unsafe fn daemon_build_discovery(manifest: *mut crate::manifest_ffi::Manifest) -> *mut c_char {
    use crate::manifest_ffi::manifest_to_discovery_json;
    manifest_to_discovery_json(manifest)
}

/// How long a client may take to send a message.
enum ReadLimit<'a> {
    // NET-2
    Until(std::time::Instant),
    // NET-5
    WhileAlive(&'a crate::ipc_ffi::Peer),
    Socket,
}

unsafe fn recv_exact(fd: i32, buf: *mut u8, len: usize, limit: &ReadLimit) -> Result<(), usize> {
    let mut total = 0;
    while total < len {
        let got = match limit {
            ReadLimit::Until(until) => morloc_runtime_types::net_limits::recv_by(fd, buf.add(total), len - total, *until),
            ReadLimit::WhileAlive(peer) => peer.recv(fd, buf.add(total), len - total),
            ReadLimit::Socket => {
                let n = libc::recv(fd, buf.add(total) as *mut c_void, len - total, 0);
                if n < 0 && crate::utility::errno_val() == libc::EINTR {
                    continue;
                }
                if n < 0 { Err(std::io::Error::last_os_error()) } else { Ok(n as usize) }
            }
        };
        match got {
            Ok(n) if n > 0 => total += n,
            _ => return Err(total),
        }
    }
    Ok(())
}

pub(super) unsafe fn read_lp_message(
    fd: i32,
    remote: bool,
    out_len: *mut usize,
    errmsg: *mut *mut c_char,
    too_large: &mut bool,
) -> *mut c_char {
    *too_large = false;
    use morloc_runtime_types::net_limits::{body_limit, HEAD_LIMIT};
    clear_errmsg(errmsg);

    let mut len_buf = [0u8; 4];
    let peer = if remote { None } else { crate::ipc_ffi::Peer::of(fd) };
    let limit = |remote_limit: std::time::Duration| match (&peer, remote) {
        (_, true) => ReadLimit::Until(std::time::Instant::now() + remote_limit),
        (Some(p), false) => ReadLimit::WhileAlive(p),
        (None, false) => ReadLimit::Socket,
    };
    if recv_exact(fd, len_buf.as_mut_ptr(), 4, &limit(HEAD_LIMIT)).is_err() {
        set_errmsg(
            errmsg,
            &MorlocError::Other("Failed to read message length prefix".into()),
        );
        return ptr::null_mut();
    }

    let msg_len = ((len_buf[0] as u32) << 24)
        | ((len_buf[1] as u32) << 16)
        | ((len_buf[2] as u32) << 8)
        | (len_buf[3] as u32);

    if msg_len > MAX_LP_MESSAGE {
        *too_large = true;
        if !out_len.is_null() {
            *out_len = msg_len as usize;
        }
        set_errmsg(
            errmsg,
            &MorlocError::Other(format!("Message too large: {} bytes", msg_len)),
        );
        return ptr::null_mut();
    }

    // NET-10: the buffer grows as the body arrives.
    const CHUNK: usize = 1 << 20;
    let want = msg_len as usize;
    let lim = limit(body_limit(want));
    let mut msg: *mut c_char = ptr::null_mut();
    let mut cap = 0usize;
    let mut got = 0usize;
    loop {
        let n = (want - got).min(CHUNK);
        if got + n + 1 > cap {
            cap = (cap * 2).max(got + n + 1).min(want + 1);
            let grown = libc::realloc(msg as *mut c_void, cap) as *mut c_char;
            if grown.is_null() {
                libc::free(msg as *mut c_void);
                set_errmsg(errmsg, &MorlocError::Other("Failed to allocate message buffer".into()));
                return ptr::null_mut();
            }
            msg = grown;
        }
        if let Err(total) = recv_exact(fd, msg.add(got) as *mut u8, n, &lim) {
            libc::free(msg as *mut c_void);
            set_errmsg(
                errmsg,
                &MorlocError::Other(format!(
                    "Failed to read message body (got {} of {} bytes)",
                    got + total, msg_len
                )),
            );
            return ptr::null_mut();
        }
        got += n;
        if got == want {
            break;
        }
    }
    *msg.add(want) = 0;

    if !out_len.is_null() {
        *out_len = msg_len as usize;
    }
    msg
}

pub(super) unsafe fn write_lp_message(
    fd: i32,
    data: *const c_char,
    len: usize,
    errmsg: *mut *mut c_char,
) -> bool {
    let body: &[u8] = if len == 0 { &[] } else { std::slice::from_raw_parts(data as *const u8, len) };
    write_lp_parts(fd, &[body], errmsg)
}

unsafe fn write_lp_parts(fd: i32, parts: &[&[u8]], errmsg: *mut *mut c_char) -> bool {
    clear_errmsg(errmsg);
    let len: usize = parts.iter().map(|p| p.len()).sum();
    // NET-10
    if len > u32::MAX as usize {
        set_errmsg(errmsg, &MorlocError::Other(format!("a {len}-byte message exceeds the socket protocol's 4 GiB frame")));
        return false;
    }
    note_reply_started();
    let len_buf = (len as u32).to_be_bytes();
    let mut iov: Vec<libc::iovec> = Vec::with_capacity(parts.len() + 1);
    iov.push(libc::iovec { iov_base: len_buf.as_ptr() as *mut c_void, iov_len: 4 });
    iov.extend(parts.iter().map(|p| libc::iovec { iov_base: p.as_ptr() as *mut c_void, iov_len: p.len() }));
    if crate::ipc_ffi::send_parts(fd, &mut iov).is_err() {
        set_errmsg(errmsg, &MorlocError::Other("Failed to write message".into()));
        return false;
    }
    true
}

// NET-10: the payload alone is past the frame, so the envelope is never built.
pub(super) unsafe fn reply_past_frame(resp: *mut DaemonResponse) -> Option<usize> {
    let payload = if !(*resp).success {
        0
    } else if !(*resp).mime.is_null() && !(*resp).result_bytes.is_null() {
        (*resp).result_len.div_ceil(3).saturating_mul(4)
    } else if !(*resp).result_json.is_null() {
        libc::strlen((*resp).result_json)
    } else {
        0
    };
    (payload > u32::MAX as usize).then_some(payload)
}

pub(super) fn too_large_reply(len: usize) -> String {
    format!("the reply is {len} bytes, more than the socket protocol's 4 GiB frame carries")
}

pub(super) unsafe fn write_lp_error(fd: i32, kind: i32, message: &str) {
    let mut resp: DaemonResponse = std::mem::zeroed();
    fail(&mut resp, kind, message);
    let mut len: usize = 0;
    let json = serialize_response(&mut resp, &mut len);
    let mut err: *mut c_char = ptr::null_mut();
    write_lp_message(fd, json, len, &mut err);
    libc::free(json as *mut c_void);
    libc::free(resp.error as *mut c_void);
    if !err.is_null() {
        libc::free(err as *mut c_void);
    }
}
