use super::*;

pub(super) unsafe fn handle_lp_connection(
    client_fd: i32,
    remote: bool,
    manifest: *mut c_void,
    sockets: *mut MorlocSocket,
    shm_basename: *const c_char,
) {
    let mut errmsg: *mut c_char = ptr::null_mut();
    let mut msg_len: usize = 0;

    // Peek to distinguish a probe connection (immediate EOF) from a real
    // client.  The router's readiness check connects then closes without
    // sending data; silently ignore those.
    let mut peek_buf = [0u8; 1];
    let peek_n = libc::recv(client_fd, peek_buf.as_mut_ptr() as *mut c_void, 1, libc::MSG_PEEK);
    if peek_n == 0 {
        // Clean EOF -- probe connection, silently close.
        libc::close(client_fd);
        return;
    }

    let mut too_large = false;
    let msg = read_lp_message(client_fd, remote, &mut msg_len, &mut errmsg, &mut too_large);
    if !errmsg.is_null() {
        let err_str = CStr::from_ptr(errmsg).to_string_lossy().into_owned();
        libc::free(errmsg as *mut c_void);
        if too_large {
            // NET-10
            write_lp_error(client_fd, DAEMON_ERROR_LIMIT, &format!(
                "the request is {msg_len} bytes; this daemon's socket takes at most {MAX_LP_MESSAGE}"
            ));
            linger_close(client_fd);
            return;
        }
        eprintln!("morloc-daemon: read error: {}", err_str);
        libc::close(client_fd);
        return;
    }

    let req = parse_request(msg, msg_len, &mut errmsg);
    libc::free(msg as *mut c_void);
    if !errmsg.is_null() {
        write_lp_error(client_fd, DAEMON_ERROR_BAD_REQUEST, &CStr::from_ptr(errmsg).to_string_lossy());
        libc::free(errmsg as *mut c_void);
        libc::close(client_fd);
        return;
    }

    let transport = if remote { Transport::Tcp } else { Transport::Unix };
    if let Some((kind, msg)) = eval_refusal((*req).method, transport) {
        write_lp_error(client_fd, kind, &msg);
        daemon_free_request(req);
        libc::close(client_fd);
        return;
    }

    // Packet output applies only to `call` results on this raw-packet (Unix
    // socket / TCP) wire. Scoped per-thread around the dispatch so the shared
    // `daemon_dispatch` stays JSON for HTTP and control methods.
    let want_packet = G_DAEMON_OUTPUT_PACKET.load(Ordering::Relaxed)
        && (*req).method == DaemonMethod::Call;
    REPLY_IS_PACKET.with(|r| r.set(want_packet));
    let prev = set_current_output_packet(want_packet);
    // The raw-media form (an `@mime` return as result_bytes+mime, conveyed as
    // base64 in the JSON envelope) is requested per-request by the serving
    // front-end's forward (`media:true`). Direct length-prefixed clients leave
    // it off and keep the JSON `result`. Packet mode already returns raw bytes.
    let want_media = (*req).media && !want_packet;
    let prev_media = set_current_output_media_bytes(want_media);
    let resp = dispatch(manifest as *mut crate::manifest_ffi::Manifest, req, sockets, shm_basename);
    set_current_output_media_bytes(prev_media);
    set_current_output_packet(prev);

    let mut write_err: *mut c_char = ptr::null_mut();
    if want_packet && !(*resp).result_bytes.is_null() && (*resp).result_len > u32::MAX as usize {
        // NET-10
        let fail = morloc_runtime_types::packet::make_fail_packet_bytes(&too_large_reply((*resp).result_len));
        write_lp_message(client_fd, fail.as_ptr() as *const c_char, fail.len(), &mut write_err);
    } else if want_packet && !(*resp).result_bytes.is_null() {
        // Success (or a forwarded FAIL packet): raw bytes, no JSON envelope.
        write_lp_message(
            client_fd,
            (*resp).result_bytes as *const c_char,
            (*resp).result_len,
            &mut write_err,
        );
    } else if want_packet {
        // An error was raised before packet construction; synthesize a FAIL
        // packet so a packet-mode client always reads exactly one packet.
        let msg = if !(*resp).error.is_null() {
            CStr::from_ptr((*resp).error).to_string_lossy().into_owned()
        } else {
            "unknown daemon error".to_string()
        };
        let fail = morloc_runtime_types::packet::make_fail_packet_bytes(&msg);
        write_lp_message(
            client_fd,
            fail.as_ptr() as *const c_char,
            fail.len(),
            &mut write_err,
        );
    } else if let Some(len) = reply_past_frame(resp) {
        // NET-10
        write_lp_error(client_fd, DAEMON_ERROR_REPLY_LIMIT, &too_large_reply(len));
    } else {
        write_lp_envelope(client_fd, resp, &mut write_err);
    }
    if !write_err.is_null() {
        let err_str = CStr::from_ptr(write_err).to_string_lossy();
        eprintln!("morloc-daemon: write error: {}", err_str);
        libc::free(write_err as *mut c_void);
    }

    daemon_free_request(req);
    daemon_free_response(resp);
    libc::close(client_fd);
}

pub(super) unsafe fn handle_http_connection(
    client_fd: i32,
    manifest: *mut c_void,
    sockets: *mut MorlocSocket,
    shm_basename: *const c_char,
) {
    use crate::http_ffi::http_parse_request;
    use crate::http_ffi::http_to_daemon_request;

    REPLY_WITHOUT_BODY.with(|r| r.set(false));
    let mut http_req = match http_parse_request(client_fd) {
        Ok(r) => r,
        Err(refusal) => {
            // NET-10
            let kind = if refusal.too_large { DAEMON_ERROR_LIMIT } else { DAEMON_ERROR_BAD_REQUEST };
            let body = morloc_runtime_types::daemon_error::error_body(kind, &refusal.why);
            crate::http_ffi::write_response(
                client_fd,
                morloc_runtime_types::daemon_error::http_status(kind, false),
                c"application/json".as_ptr(),
                body.as_ptr() as *const c_char,
                body.len(),
            );
            linger_close(client_fd);
            return;
        }
    };
    let mut errmsg: *mut c_char = ptr::null_mut();

    let head = http_req.method == HttpMethod::Head;
    REPLY_WITHOUT_BODY.with(|r| r.set(head));
    if head {
        http_req.method = HttpMethod::Get;
    }
    // NET-1: the liveness probe needs no token.
    let is_probe = http_req.method == HttpMethod::Get
        && http_req.path == morloc_runtime_types::bearer::LIVENESS_PATH;
    if is_probe && !http_req.authorized {
        let body = morloc_runtime_types::bearer::LIVENESS_BODY;
        crate::http_ffi::write_response(
            client_fd,
            200,
            c"application/json".as_ptr(),
            body.as_ptr() as *const c_char,
            body.len(),
        );
        libc::close(client_fd);
        return;
    }
    // CORS preflight short-circuit. Browser-issued OPTIONS requests
    // should get 204 No Content with the standard CORS headers, never
    // reaching daemon_dispatch (which would otherwise process them
    // through the Health pipeline -- including the recovery gate).
    // NET-1
    if http_req.method != HttpMethod::Options && !http_req.authorized {
        let body = b"{\"status\":\"error\",\"class\":\"unauthorized\",\"error\":\"unauthorized\"}";
        crate::http_ffi::write_response_ex(
            client_fd,
            401,
            c"application/json".as_ptr(),
            body.as_ptr() as *const c_char,
            body.len(),
            c"WWW-Authenticate: Bearer\r\n".as_ptr(),
        );
        libc::close(client_fd);
        return;
    }

    if http_req.method == HttpMethod::Options {
        let ct = b"application/json\0";
        crate::http_ffi::write_response(
            client_fd,
            204,
            ct.as_ptr() as *const c_char,
            ptr::null(),
            0,
        );
        libc::close(client_fd);
        return;
    }

    if let Some(method) = crate::http_ffi::eval_route(&http_req) {
        if let Some((kind, msg)) = eval_refusal(method, Transport::Http) {
            let body = morloc_runtime_types::daemon_error::error_body(kind, msg);
            crate::http_ffi::write_response(
                client_fd,
                daemon_error_kind_to_http_status(kind, false),
                c"application/json".as_ptr(),
                body.as_ptr() as *const c_char,
                body.len(),
            );
            libc::close(client_fd);
            return;
        }
    }
    let mut route_kind: i32 = DAEMON_ERROR_BAD_REQUEST;
    let req = http_to_daemon_request(&http_req, &mut errmsg, &mut route_kind);
    drop(http_req);
    if req.is_null() {
        let err_str = if errmsg.is_null() {
            "the request could not be routed".to_string()
        } else {
            CStr::from_ptr(errmsg).to_string_lossy().into_owned()
        };
        let body = format!(
            "{{\"status\":\"error\",\"class\":\"{}\",\"error\":{}}}\n",
            morloc_runtime_types::daemon_error::class_name(route_kind),
            serde_json::Value::String(err_str)
        );
        let body_c = CString::new(body.as_str()).unwrap_or_default();
        let status = daemon_error_kind_to_http_status(route_kind, false);
        let ct = b"application/json\0";
        crate::http_ffi::write_response(
            client_fd,
            status,
            ct.as_ptr() as *const c_char,
            body_c.as_ptr(),
            body.len(),
        );
        libc::free(errmsg as *mut c_void);
        libc::close(client_fd);
        return;
    }

    // For the duration of this dispatch, enable HTTP `?render=` resolution and
    // the raw-media response form: a return whose type carries a `@mime` comes
    // back as raw bytes + media type rather than JSON, so we can set
    // `Content-Type` below.
    let prev_media = set_current_output_media_bytes(true);
    let resp = dispatch(manifest as *mut crate::manifest_ffi::Manifest, req, sockets, shm_basename);
    set_current_output_media_bytes(prev_media);

    if (*resp).success && !(*resp).mime.is_null() && !(*resp).result_bytes.is_null() {
        // Media-typed return (`@mime`): send the raw content bytes with the
        // declared Content-Type instead of the JSON envelope, so an HTTP client
        // gets a real image/PDF/... it can save. Errors still go out as JSON.
        crate::http_ffi::write_response(
            client_fd,
            daemon_error_kind_to_http_status((*resp).error_kind, true),
            (*resp).mime,
            (*resp).result_bytes as *const c_char,
            (*resp).result_len,
        );
    } else {
        write_http_envelope(client_fd, resp);
    }

    daemon_free_request(req);
    daemon_free_response(resp);
    libc::close(client_fd);
}
