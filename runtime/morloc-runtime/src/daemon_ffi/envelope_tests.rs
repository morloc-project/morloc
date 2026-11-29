use super::*;

unsafe fn c_bytes(b: &[u8]) -> *mut c_char {
    let p = libc::malloc(b.len() + 1) as *mut u8;
    ptr::copy_nonoverlapping(b.as_ptr(), p, b.len());
    *p.add(b.len()) = 0;
    p as *mut c_char
}

unsafe fn response(
    success: bool,
    kind: i32,
    id: Option<&str>,
    action: Option<&str>,
    result: Option<&[u8]>,
    error: Option<&str>,
) -> *mut DaemonResponse {
    let r = libc::calloc(1, std::mem::size_of::<DaemonResponse>()) as *mut DaemonResponse;
    (*r).success = success;
    (*r).error_kind = kind;
    (*r).id = id.map_or(ptr::null_mut(), |s| c_bytes(s.as_bytes()));
    (*r).action = action.map_or(ptr::null_mut(), |s| c_bytes(s.as_bytes()));
    (*r).result_json = result.map_or(ptr::null_mut(), |b| c_bytes(b));
    (*r).error = error.map_or(ptr::null_mut(), |s| c_bytes(s.as_bytes()));
    r
}

unsafe fn serialized(r: *mut DaemonResponse) -> Vec<u8> {
    let mut len = 0usize;
    let p = serialize_response(r, &mut len);
    let out = CStr::from_ptr(p).to_bytes().to_vec();
    assert_eq!(out.len(), len);
    libc::free(p as *mut c_void);
    out
}

fn ok_of(result: &str) -> Vec<u8> {
    format!("{{\"status\":\"ok\",\"result\":{result}}}").into_bytes()
}

fn check(r: *mut DaemonResponse, want: &[u8]) {
    unsafe {
        let got = serialized(r);
        assert_eq!(String::from_utf8_lossy(&got), String::from_utf8_lossy(want));
        daemon_free_response(r);
    }
}

#[test]
fn a_scalar_result_keeps_its_bytes() {
    let r = unsafe { response(true, 0, Some("7"), None, Some(b"42"), None) };
    check(r, b"{\"id\":\"7\",\"status\":\"ok\",\"result\":42}");
}

#[test]
fn a_string_result_keeps_its_escapes() {
    let text = "\"a\\\"b\\\\c\\/d\\n\\u0001\u{e9}\"";
    let r = unsafe { response(true, 0, None, None, Some(text.as_bytes()), None) };
    check(r, &ok_of(text));
}

#[test]
fn whitespace_around_a_result_is_dropped() {
    let r = unsafe { response(true, 0, None, None, Some(b" [1, 2] \n"), None) };
    check(r, &ok_of("[1, 2]"));
}

#[test]
fn a_large_array_result_keeps_its_bytes() {
    let items: Vec<String> = (0..200_000).map(|i| format!("{}", i as f64 * 1.000123 + 0.5)).collect();
    let text = format!("[{}]", items.join(","));
    let r = unsafe { response(true, 0, None, None, Some(text.as_bytes()), None) };
    check(r, &ok_of(&text));
}

#[test]
fn a_record_result_follows_its_action() {
    let text = "{\"name\":\"x\",\"n\":[1,2.5e-3,18446744073709551617],\"r\":{\"a\":null,\"b\":true}}";
    let r = unsafe { response(true, 0, Some("r1"), Some("json"), Some(text.as_bytes()), None) };
    check(r, format!("{{\"id\":\"r1\",\"status\":\"ok\",\"action\":\"json\",\"result\":{text}}}").as_bytes());
}

#[test]
fn an_error_names_its_class_and_escapes_its_message() {
    let r = unsafe {
        response(false, DAEMON_ERROR_NOT_FOUND, Some("q\"1"), None, Some(b"1"),
                 Some("no \"such\" command\n\ttab \u{1} \u{e9}"))
    };
    check(r, "{\"id\":\"q\\\"1\",\"status\":\"error\",\"class\":\"not-found\",\
                  \"error\":\"no \\\"such\\\" command\\n\\ttab \\u0001 \u{e9}\"}".as_bytes());
}

#[test]
fn a_media_result_is_base64_with_its_type() {
    unsafe {
        let r = response(true, 0, Some("m"), Some("png"), None, None);
        let bytes: &[u8] = b"\x89PNG\x00\xff";
        (*r).result_bytes = libc::malloc(bytes.len()) as *mut u8;
        ptr::copy_nonoverlapping(bytes.as_ptr(), (*r).result_bytes, bytes.len());
        (*r).result_len = bytes.len();
        (*r).mime = c_bytes(b"text/plain; charset=\"utf-8\"");
        (*r).result_text = true;
        check(r, b"{\"id\":\"m\",\"status\":\"ok\",\"action\":\"png\",\"result_b64\":\"iVBORwD/\",\
                       \"mime\":\"text/plain; charset=\\\"utf-8\\\"\",\"text\":true}");
    }
}

#[test]
fn a_success_without_a_result_has_no_result_member() {
    let r = unsafe { response(true, 0, None, None, None, None) };
    check(r, b"{\"status\":\"ok\"}");
}

#[test]
fn a_deep_result_is_carried_whole() {
    let text = format!("{}1{}", "[".repeat(100_000), "]".repeat(100_000));
    let r = unsafe { response(true, 0, None, None, Some(text.as_bytes()), None) };
    check(r, &ok_of(&text));
}

#[test]
fn a_result_that_is_not_json_is_a_failure() {
    unsafe {
        let r = response(true, 0, Some("1"), None, Some(b"Int -> Int"), None);
        let got = String::from_utf8(serialized(r)).unwrap();
        let v: serde_json::Value = serde_json::from_str(&got).unwrap();
        assert_eq!(v["status"], "error", "{got}");
        assert!(v["error"].as_str().unwrap().contains("not valid JSON"), "{got}");
        assert!(v.get("result").is_none(), "{got}");
        daemon_free_response(r);
    }
}

#[test]
fn a_result_that_is_not_utf8_is_a_failure() {
    unsafe {
        let r = response(true, 0, None, None, Some(b"\"a\xffb\""), None);
        let got = String::from_utf8(serialized(r)).unwrap();
        let v: serde_json::Value = serde_json::from_str(&got).unwrap();
        assert_eq!(v["status"], "error", "{got}");
        assert!(v["error"].as_str().unwrap().contains("UTF-8"), "{got}");
        daemon_free_response(r);
    }
}

unsafe fn command_output(stdout: &[u8]) -> *mut DaemonResponse {
    let r = libc::calloc(1, std::mem::size_of::<DaemonResponse>()) as *mut DaemonResponse;
    set_command_output(r, "eval", stdout);
    r
}

unsafe fn result_text(r: *mut DaemonResponse) -> Option<String> {
    (!(*r).result_json.is_null()).then(|| CStr::from_ptr((*r).result_json).to_str().unwrap().to_string())
}

unsafe fn error_text(r: *mut DaemonResponse) -> String {
    CStr::from_ptr((*r).error).to_str().unwrap().to_string()
}

#[test]
fn command_output_with_a_nul_byte_is_a_failure() {
    unsafe {
        let r = command_output(b"[\"a\0b\"]\n");
        assert!(!(*r).success);
        assert_eq!(result_text(r), None);
        assert!(error_text(r).contains("NUL"), "{}", error_text(r));
        daemon_free_response(r);
    }
}

#[test]
fn command_output_that_is_not_utf8_is_a_failure() {
    unsafe {
        let r = command_output(b"\"caf\xe9\"\n");
        assert!(!(*r).success);
        assert_eq!(result_text(r), None);
        assert!(error_text(r).contains("UTF-8"), "{}", error_text(r));
        daemon_free_response(r);
    }
}

#[test]
fn command_output_that_is_json_is_kept() {
    unsafe {
        let r = command_output(b"{\"a\": [1, 2]}\r\n\n");
        assert!((*r).success);
        assert_eq!(result_text(r).as_deref(), Some("{\"a\": [1, 2]}"));
        daemon_free_response(r);
    }
}

#[test]
fn command_output_that_is_text_becomes_a_json_string() {
    unsafe {
        let r = command_output(b"Int -> \"Str\"\n");
        assert!((*r).success);
        assert_eq!(result_text(r).as_deref(), Some("\"Int -> \\\"Str\\\"\""));
        daemon_free_response(r);
    }
}

fn socket_pair() -> (i32, i32) {
    let mut fds = [0i32; 2];
    assert_eq!(
        unsafe { morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds.as_mut_ptr()) },
        0
    );
    (fds[0], fds[1])
}

fn read_to_end(fd: i32) -> Vec<u8> {
    let mut out = Vec::new();
    let mut buf = [0u8; 65536];
    loop {
        let n = unsafe { libc::read(fd, buf.as_mut_ptr() as *mut c_void, buf.len()) };
        if n <= 0 {
            return out;
        }
        out.extend_from_slice(&buf[..n as usize]);
    }
}

fn http_bytes(write: impl FnOnce(i32) + Send + 'static) -> Vec<u8> {
    let (a, b) = socket_pair();
    let t = std::thread::spawn(move || {
        write(a);
        unsafe { libc::close(a) };
    });
    let out = read_to_end(b);
    t.join().unwrap();
    unsafe { libc::close(b) };
    out
}

#[test]
fn an_http_reply_is_the_envelope_and_a_newline() {
    let text: String = format!("[{}]", (0..50_000).map(|i| i.to_string()).collect::<Vec<_>>().join(","));
    for (success, kind) in [(true, 0), (false, DAEMON_ERROR_RECOVERING), (false, DAEMON_ERROR_TIMEOUT)] {
        let text = text.clone();
        let want = {
            let text = text.clone();
            http_bytes(move |fd| unsafe {
                let r = response(success, kind, Some("h"), None, Some(text.as_bytes()), Some("busy"));
                let mut body = serialized(r);
                body.push(b'\n');
                let status = daemon_error_kind_to_http_status(kind, success);
                if status == 503 {
                    crate::http_ffi::write_response_ex(fd, status, c"application/json".as_ptr(),
                        body.as_ptr() as *const c_char, body.len(), c"Retry-After: 1\r\n".as_ptr());
                } else {
                    crate::http_ffi::write_response(fd, status, c"application/json".as_ptr(),
                        body.as_ptr() as *const c_char, body.len());
                }
                daemon_free_response(r);
            })
        };
        let got = http_bytes(move |fd| unsafe {
            let r = response(success, kind, Some("h"), None, Some(text.as_bytes()), Some("busy"));
            write_http_envelope(fd, r);
            daemon_free_response(r);
        });
        assert_eq!(String::from_utf8_lossy(&got), String::from_utf8_lossy(&want));
    }
}

#[test]
fn a_socket_reply_is_the_envelope_in_one_frame() {
    let text: String = format!("[{}]", (0..50_000).map(|i| i.to_string()).collect::<Vec<_>>().join(","));
    let (a, b) = socket_pair();
    let want = unsafe {
        let r = response(true, 0, Some("s"), Some("json"), Some(text.as_bytes()), None);
        let want = serialized(r);
        let t = {
            let r = r as usize;
            std::thread::spawn(move || {
                let mut err: *mut c_char = ptr::null_mut();
                let ok = write_lp_envelope(a, r as *mut DaemonResponse, &mut err);
                assert!(ok && err.is_null());
            })
        };
        let mut len = 0usize;
        let mut err: *mut c_char = ptr::null_mut();
        let msg = read_lp_message(b, false, &mut len, &mut err, &mut false);
        t.join().unwrap();
        assert!(err.is_null());
        let got = std::slice::from_raw_parts(msg as *const u8, len).to_vec();
        libc::free(msg as *mut c_void);
        daemon_free_response(r);
        assert_eq!(got, want);
        want
    };
    assert!(!want.is_empty());
    unsafe {
        libc::close(a);
        libc::close(b);
    }
}
