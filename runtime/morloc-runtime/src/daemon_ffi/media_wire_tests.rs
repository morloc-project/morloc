use super::*;

// A JSON result crosses the socket wire as the text the pool produced.
#[test]
fn json_result_round_trips_as_text() {
    unsafe {
        let deep = format!("{}1{}", "[".repeat(400), "]".repeat(400));
        let value = format!("[18446744073709551617, {deep}]");
        let mut resp: DaemonResponse = std::mem::zeroed();
        resp.success = true;
        let v = CString::new(value.as_str()).unwrap();
        resp.result_json = libc::strdup(v.as_ptr());
        let mut len: usize = 0;
        let json = serialize_response(&mut resp, &mut len);
        let text = CStr::from_ptr(json).to_str().unwrap();
        assert_eq!(text, format!("{{\"status\":\"ok\",\"result\":{value}}}"));
        let mut err: *mut c_char = ptr::null_mut();
        let parsed = daemon_parse_response(json, len, &mut err);
        assert!(err.is_null());
        assert!((*parsed).success);
        assert_eq!(CStr::from_ptr((*parsed).result_json).to_str().unwrap(), value);
        libc::free(json as *mut c_void);
        libc::free(resp.result_json as *mut c_void);
        daemon_free_response(parsed);
    }
}

// A media (@mime) return must survive the daemon response wire: serialize
// sets result_b64+mime; parse reconstructs the raw bytes + mime byte-for-byte.
// This is what carries @mime across the front-end forward.
#[test]
fn media_response_round_trips() {
    unsafe {
        let mut resp: DaemonResponse = std::mem::zeroed();
        resp.success = true;
        let bytes: &[u8] = b"\x89PNG\r\n\x1a\n\x00\xff\x01binary";
        resp.result_bytes = libc::malloc(bytes.len()) as *mut u8;
        ptr::copy_nonoverlapping(bytes.as_ptr(), resp.result_bytes, bytes.len());
        resp.result_len = bytes.len();
        let mime_c = CString::new("image/png").unwrap();
        resp.mime = libc::strdup(mime_c.as_ptr());

        let mut len: usize = 0;
        let json = serialize_response(&mut resp, &mut len);
        assert!(!json.is_null());

        let mut err: *mut c_char = ptr::null_mut();
        let parsed = daemon_parse_response(json, len, &mut err);
        assert!(err.is_null());
        assert!(!parsed.is_null());
        assert!((*parsed).success);
        assert!(!(*parsed).mime.is_null());
        assert!(!(*parsed).result_bytes.is_null());
        assert_eq!((*parsed).result_len, bytes.len());
        let out = std::slice::from_raw_parts((*parsed).result_bytes, (*parsed).result_len);
        assert_eq!(out, bytes);
        let mime = CStr::from_ptr((*parsed).mime).to_string_lossy();
        assert_eq!(mime, "image/png");

        libc::free(json as *mut c_void);
        libc::free(resp.result_bytes as *mut c_void);
        libc::free(resp.mime as *mut c_void);
        daemon_free_response(parsed);
    }
}
