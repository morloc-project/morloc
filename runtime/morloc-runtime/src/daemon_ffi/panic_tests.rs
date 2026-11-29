use super::*;

#[test]
fn a_command_that_exits_with_the_internal_error_status_is_an_internal_error() {
    let status = morloc_runtime_types::panic::PANIC_EXIT_STATUS << 8;
    let (_, kind) = classify_failed_command(status, "eval", b"", b"morloc: internal error");
    assert_eq!(kind, DAEMON_ERROR_INTERNAL);
    let (_, kind) = classify_failed_command(1 << 8, "eval", b"", b"type error");
    assert_eq!(kind, DAEMON_ERROR_BAD_REQUEST);
}

fn pair() -> [i32; 2] {
    use std::os::fd::IntoRawFd;
    let (a, b) = std::os::unix::net::UnixStream::pair().unwrap();
    [a.into_raw_fd(), b.into_raw_fd()]
}

fn read_all(fd: i32) -> Vec<u8> {
    let mut out = Vec::new();
    let mut buf = [0u8; 4096];
    loop {
        let n = unsafe { libc::read(fd, buf.as_mut_ptr() as *mut c_void, buf.len()) };
        if n <= 0 {
            return out;
        }
        out.extend_from_slice(&buf[..n as usize]);
    }
}

#[test]
fn a_panicking_request_is_answered_500_and_the_daemon_shuts_down_as_failed() {
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let sv = pair();
        let job = DaemonJob { client_fd: sv[0], conn_type: 2 };
        let panicked = serve_job(job, |_| panic!("a bug in a handler"));
        let reply = String::from_utf8_lossy(&read_all(sv[1])).into_owned();
        let ok = panicked
            && reply.starts_with("HTTP/1.1 500")
            && WORKER_PANICKED.load(Ordering::SeqCst)
            && SHUTDOWN_REQUESTED.load(Ordering::SeqCst);
        if !ok {
            eprintln!("panicked {panicked}, reply {reply:?}");
        }
        ok
    }));
}

#[test]
fn a_liveness_probe_needs_no_token_and_says_only_that_the_daemon_answers() {
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        http_access().token = Some("s3cret".into());
        let ask = |request: &[u8]| -> String {
            let sv = pair();
            unsafe {
                libc::write(sv[1], request.as_ptr() as *const c_void, request.len());
                libc::shutdown(sv[1], libc::SHUT_WR);
                handle_http_connection(sv[0], ptr::null_mut(), ptr::null_mut(), ptr::null());
            }
            String::from_utf8_lossy(&read_all(sv[1])).into_owned()
        };
        let get = ask(b"GET /health HTTP/1.1\r\nHost: x\r\n\r\n");
        let head = ask(b"HEAD /health HTTP/1.1\r\nHost: x\r\n\r\n");
        let head_other = ask(b"HEAD /discover HTTP/1.1\r\nHost: x\r\n\r\n");
        let call = ask(b"POST /call/f HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\n[]");
        let ok = get.starts_with("HTTP/1.1 200")
            && get.ends_with("{\"status\":\"ok\"}")
            && head.starts_with("HTTP/1.1 200")
            && head.contains("Content-Length: 15\r\n")
            && head.ends_with("\r\n\r\n")
            && head_other.starts_with("HTTP/1.1 401")
            && head_other.ends_with("\r\n\r\n")
            && call.starts_with("HTTP/1.1 401");
        if !ok {
            eprintln!("get {get:?}\nhead {head:?}\nhead_other {head_other:?}\ncall {call:?}");
        }
        ok
    }));
}

fn lp_frame(body: &[u8]) -> Vec<u8> {
    let mut out = (body.len() as u32).to_be_bytes().to_vec();
    out.extend_from_slice(body);
    out
}

#[test]
fn a_packet_request_that_panics_is_answered_with_a_fail_packet() {
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let sv = pair();
        let job = DaemonJob { client_fd: sv[0], conn_type: 0 };
        let panicked = serve_job(job, |_| {
            REPLY_IS_PACKET.with(|r| r.set(true));
            panic!("a bug in a handler")
        });
        let reply = read_all(sv[1]);
        let want = lp_frame(&morloc_runtime_types::packet::make_fail_packet_bytes(
            "the daemon failed while serving this request and is restarting",
        ));
        panicked && reply == want
    }));
}

#[test]
fn a_handler_that_panics_after_replying_gets_no_second_reply() {
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let sv = pair();
        let job = DaemonJob { client_fd: sv[0], conn_type: 0 };
        let panicked = serve_job(job, |fd| unsafe {
            let mut err: *mut c_char = ptr::null_mut();
            write_lp_message(fd, b"done".as_ptr() as *const c_char, 4, &mut err);
            panic!("a bug while cleaning up")
        });
        let reply = read_all(sv[1]);
        panicked && reply == lp_frame(b"done")
    }));
}

#[test]
fn a_connection_with_no_descriptor_to_spare_is_closed_unserved() {
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let sv = pair();
        let highest = (0..4096).filter(|fd| unsafe { libc::fcntl(*fd, libc::F_GETFD) } >= 0).max().unwrap_or(0);
        let limit = libc::rlimit { rlim_cur: (highest + 1) as libc::rlim_t, rlim_max: libc::RLIM_INFINITY };
        unsafe { libc::setrlimit(libc::RLIMIT_NOFILE, &limit) };
        // Every free number below the limit taken, so no dup can succeed.
        while unsafe { libc::fcntl(0, libc::F_DUPFD_CLOEXEC, 0) } >= 0 {}
        let job = DaemonJob { client_fd: sv[0], conn_type: 2 };
        let ran = std::cell::Cell::new(false);
        let panicked = serve_job(job, |_| ran.set(true));
        let reply = read_all(sv[1]);
        !panicked && !ran.get() && reply.is_empty()
    }));
}

#[test]
fn a_failure_before_serving_starts_is_not_forgotten() {
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        morloc_daemon_fail();
        begin_serving();
        SHUTDOWN_REQUESTED.load(Ordering::SeqCst)
    }));
}

#[test]
fn a_request_that_does_not_panic_is_closed_after_its_handler() {
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let sv = pair();
        let job = DaemonJob { client_fd: sv[0], conn_type: 2 };
        let panicked = serve_job(job, |fd| unsafe {
            libc::write(fd, b"ok".as_ptr() as *const c_void, 2);
            libc::close(fd);
        });
        let reply = read_all(sv[1]);
        !panicked && reply == b"ok" && !WORKER_PANICKED.load(Ordering::SeqCst)
    }));
}
