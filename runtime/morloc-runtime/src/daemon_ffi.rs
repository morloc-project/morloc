//! C ABI wrappers for daemon subsystems.
//! Replaces daemon.c. Uses serde_json, HashMap, VecDeque, and std::thread.

use std::collections::HashMap;
use std::collections::VecDeque;
use std::ffi::{c_char, c_void, CStr, CString};
use std::ptr;
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU64, AtomicU8, Ordering};
use std::sync::{Arc, Condvar, Mutex};

use crate::cschema::CSchema;
use crate::error::{clear_errmsg, set_errmsg, MorlocError};
use morloc_runtime_types::hash;
use crate::http_ffi::{DaemonMethod, DaemonRequest, HttpMethod};
use morloc_runtime_types::eval_status::{EVAL_HEAP_LIMIT, EVAL_WALL_PER_CPU};
pub use morloc_runtime_types::daemon_socket::{DaemonConfig, DaemonResponse, MorlocSocket};
use morloc_runtime_types::net_limits::linger_close;

mod binding;
mod connection;
mod dispatch;
mod endpoint;
mod eval;
mod gate;
mod reply;
mod server;
mod wire;

pub use binding::*;
use connection::*;
pub(crate) use dispatch::*;
pub(crate) use endpoint::*;
pub(crate) use eval::*;
pub use gate::*;
pub(crate) use reply::*;
pub(crate) use server::*;
pub use wire::*;

#[cfg(test)]
mod media_wire_tests;
#[cfg(test)]
mod recovery_gate_tests;
#[cfg(test)]
mod lp_message_tests;
#[cfg(test)]
mod panic_tests;
#[cfg(test)]
mod child_output_tests;
#[cfg(test)]
mod envelope_tests;

#[cfg(test)]
mod fail_tests {
    use super::*;

    #[test]
    fn a_failure_message_holding_a_nul_keeps_the_text_before_it() {
        let mut resp: DaemonResponse = unsafe { std::mem::zeroed() };
        unsafe { fail(&mut resp, DAEMON_ERROR_BAD_REQUEST, "bad input\0after") };
        assert!(!resp.success);
        assert_eq!(resp.error_kind, DAEMON_ERROR_BAD_REQUEST);
        assert_eq!(unsafe { CStr::from_ptr(resp.error) }.to_str().unwrap(), "bad input");
        unsafe { libc::free(resp.error as *mut c_void) };
    }
}

#[cfg(test)]
mod frame_limit_tests {
    use super::*;

    #[test]
    fn a_reply_is_refused_before_it_is_built_only_when_its_payload_is_past_the_frame() {
        let mut resp: DaemonResponse = unsafe { std::mem::zeroed() };
        resp.success = true;
        resp.result_bytes = ptr::NonNull::dangling().as_ptr();
        resp.result_len = 3_300_000_000;
        assert_eq!(unsafe { reply_past_frame(&mut resp) }, None, "bytes without a media type are not sent");
        resp.mime = c"image/png".as_ptr() as *mut c_char;
        assert_eq!(unsafe { reply_past_frame(&mut resp) }, Some(4_400_000_000));
        resp.success = false;
        assert_eq!(unsafe { reply_past_frame(&mut resp) }, None, "a failure carries no payload");
    }

    #[test]
    fn a_message_past_the_frame_is_refused_unsent() {
        let mut fds = [0i32; 2];
        assert_eq!(unsafe { morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds.as_mut_ptr()) }, 0);
        let mut err: *mut c_char = ptr::null_mut();
        let sent = unsafe { write_lp_message(fds[0], ptr::NonNull::dangling().as_ptr(), u32::MAX as usize + 1, &mut err) };
        assert!(!sent);
        let msg = unsafe { CStr::from_ptr(err) }.to_string_lossy().into_owned();
        assert!(msg.contains("4 GiB"), "{msg}");
        let mut b = [0u8; 1];
        let n = unsafe { libc::recv(fds[1], b.as_mut_ptr() as *mut c_void, 1, libc::MSG_DONTWAIT) };
        assert_eq!(n, -1, "bytes of a refused message were sent");
        unsafe {
            libc::free(err as *mut c_void);
            libc::close(fds[0]);
            libc::close(fds[1]);
        }
    }
}

#[cfg(test)]
mod endpoint_tests {
    use super::*;

    #[test]
    fn a_daemon_removes_only_the_endpoint_files_it_made() {
        let _endpoints = super::ENDPOINT_TESTS.lock().unwrap_or_else(|e| e.into_inner());
        let dir = crate::test_support::TempDir::new("endpoints");
        let ours = dir.join("ours.sock");
        let taken = dir.join("taken.port");
        std::fs::write(&ours, "").unwrap();
        std::fs::write(&taken, "first").unwrap();
        let path = |p: &std::path::Path| -> *const c_char {
            Box::leak(std::ffi::CString::new(p.to_str().unwrap()).unwrap().into_boxed_c_str()).as_ptr()
        };
        unsafe {
            record_endpoint(SOCKET_ENDPOINT, path(&ours));
            record_endpoint(PORT_FILE_ENDPOINT, path(&taken));
        }
        let replacement = dir.join("replacement");
        std::fs::write(&replacement, "another daemon's").unwrap();
        std::fs::rename(&replacement, &taken).unwrap();
        unsafe { morloc_daemon_remove_endpoints() };
        assert!(!ours.exists());
        assert_eq!(std::fs::read_to_string(&taken).unwrap(), "another daemon's");
    }
}

#[cfg(test)]
mod request_parse_tests {
    use super::*;

    fn parse(text: &str) -> (*mut DaemonRequest, Option<String>) {
        let mut err: *mut c_char = ptr::null_mut();
        let req = unsafe { parse_request(text.as_ptr() as *const c_char, text.len(), &mut err) };
        let msg = if err.is_null() {
            None
        } else {
            let m = unsafe { CStr::from_ptr(err) }.to_string_lossy().into_owned();
            unsafe { libc::free(err as *mut c_void) };
            Some(m)
        };
        (req, msg)
    }

    // The args travel to the pool as the text the client sent: an integer
    // past the range of a double keeps every digit, and a value nested
    // deeper than a tree-shaped JSON parser allows still parses.
    #[test]
    fn args_pass_through_as_text() {
        let deep = format!("{}1{}", "[".repeat(400), "]".repeat(400));
        let text = format!(
            "{{\"method\":\"call\",\"command\":\"f\",\"args\":[18446744073709551617, {deep}, \"s\"]}}"
        );
        let (req, err) = parse(&text);
        assert_eq!(err, None);
        assert!(!req.is_null());
        let args = unsafe { CStr::from_ptr((*req).args_json) }.to_string_lossy().into_owned();
        assert_eq!(args, format!("[18446744073709551617, {deep}, \"s\"]"));
        unsafe { daemon_free_request(req) };
    }

    #[test]
    fn malformed_args_are_rejected() {
        let (req, err) = parse("{\"method\":\"call\",\"args\":[1,}");
        assert!(req.is_null());
        assert!(err.unwrap().contains("Failed to parse request JSON"));
    }
}

#[cfg(test)]
mod reaped_ring_tests {
    use super::*;

    #[test]
    fn an_exit_recorded_before_a_spawn_is_not_the_new_childs() {
        let pid = 0x3fff_fff1;
        morloc_note_child_exit(pid, 7);
        let since = morloc_reaped_sequence();
        assert_eq!(take_noted_child_exit(pid, since), None, "a recycled pid was answered with a stale exit");
        morloc_note_child_exit(pid, 9);
        assert_eq!(take_noted_child_exit(pid, since), Some(9));
        let _ = take_noted_child_exit(pid, 0);
    }
}

#[cfg(test)]
mod binding_tests {
    use super::*;

    #[test]
    fn a_second_bind_of_one_expression_waits_for_the_first() {
        let dir = std::env::temp_dir().join(format!("morloc_bind_test_{}", std::process::id()));
        binding_store().get_or_insert_with(|| BindingStore::new(dir.to_str().unwrap()));
        let hv = 0x5eed_0001;
        assert!(matches!(claim_binding(hv, None), BindClaim::Compile(_)));
        let (tx, rx) = std::sync::mpsc::channel();
        let second = std::thread::spawn(move || {
            let bound = matches!(claim_binding(hv, Some("again")), BindClaim::Bound);
            tx.send(bound).unwrap();
        });
        let early = rx.recv_timeout(std::time::Duration::from_millis(200));
        finish_binding(hv, "expr", None, Some("artifact".into()));
        let late = rx.recv_timeout(std::time::Duration::from_secs(5));
        second.join().unwrap();
        let _ = std::fs::remove_dir_all(&dir);
        assert!(early.is_err(), "a second bind ran while the first was compiling");
        assert_eq!(late, Ok(true), "the second bind did not see the first's result");
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn morloc_daemon_remove_endpoints() {
        // PANIC-1
        morloc_runtime_types::panic::signal_frame(|| {
            super::morloc_daemon_remove_endpoints()
        })
    }

    #[no_mangle]
    pub extern "C" fn morloc_claim_exit() -> bool {
        super::morloc_claim_exit()
    }

    #[no_mangle]
    pub extern "C" fn daemon_set_output_media_bytes(on: bool) -> bool {
        super::daemon_set_output_media_bytes(on)
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_daemon_is_shutting_down() -> bool {
        super::morloc_daemon_is_shutting_down()
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_daemon_begin_recovery() -> bool {
        super::morloc_daemon_begin_recovery()
    }

    #[no_mangle]
    pub extern "C" fn morloc_daemon_wait_for_requests(timeout_ms: u64) -> bool {
        super::morloc_daemon_wait_for_requests(timeout_ms)
    }

    /// DAEMON-1: null while recovery runs; give it back with `morloc_shm_user_leave`.
    #[no_mangle]
    pub extern "C" fn morloc_shm_user_enter() -> *mut c_void {
        match super::enter_shm_user() {
            Some(u) => Box::into_raw(Box::new(u)) as *mut c_void,
            None => std::ptr::null_mut(),
        }
    }

    /// # Safety
    ///
    /// `user` is null or came from `morloc_shm_user_enter` and is given back once.
    #[no_mangle]
    pub unsafe extern "C" fn morloc_shm_user_leave(user: *mut c_void) {
        if !user.is_null() {
            drop(Box::from_raw(user as *mut super::ShmUser));
        }
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_daemon_end_recovery() {
        super::morloc_daemon_end_recovery()
    }

    #[no_mangle]
    pub extern "C" fn morloc_stop_child_groups() {
        // PANIC-1
        morloc_runtime_types::panic::signal_frame(|| {
            super::morloc_stop_child_groups()
        })
    }

    #[no_mangle]
    pub extern "C" fn morloc_child_group_leader_exited(pid: libc::c_int) {
        // PANIC-1
        morloc_runtime_types::panic::signal_frame(|| {
            super::morloc_child_group_leader_exited(pid)
        })
    }

    #[no_mangle]
    pub unsafe extern "C" fn daemon_parse_request(json: *const c_char, len: usize, errmsg: *mut *mut c_char) -> *mut DaemonRequest {
        super::daemon_parse_request(json, len, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn daemon_free_request(req: *mut DaemonRequest) {
        super::daemon_free_request(req)
    }

    /// # Safety
    /// `voidstar` is null or a value of `schema`.
    #[no_mangle]
    pub unsafe extern "C" fn morloc_top_level_err(voidstar: *const c_void, schema: *const CSchema) -> *mut c_char {
        match super::top_level_err(false, voidstar, schema) {
            Some(msg) => {
                let c = CString::new(msg).unwrap_or_default();
                libc::strdup(c.as_ptr())
            }
            None => ptr::null_mut(),
        }
    }

    #[no_mangle]
    pub unsafe extern "C" fn daemon_free_response(resp: *mut DaemonResponse) {
        super::daemon_free_response(resp)
    }

    #[no_mangle]
    pub extern "C" fn daemon_set_eval_exposure(exposed: bool, allow_no_auth: bool) {
        super::daemon_set_eval_exposure(exposed, allow_no_auth)
    }

    #[no_mangle]
    pub unsafe extern "C" fn daemon_set_eval_policy(sandbox: bool, allowed: *const c_char) {
        super::daemon_set_eval_policy(sandbox, allowed)
    }

    #[no_mangle]
    pub unsafe extern "C" fn daemon_set_http_access(address: u32, token: *const c_char) {
        super::daemon_set_http_access(address, token)
    }

    #[no_mangle]
    pub extern "C" fn morloc_note_child_exit(pid: i32, status: i32) {
        // PANIC-1
        morloc_runtime_types::panic::signal_frame(|| {
            super::morloc_note_child_exit(pid, status)
        })
    }

    #[no_mangle]
    pub extern "C" fn morloc_reaped_sequence() -> u64 {
        super::morloc_reaped_sequence()
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_take_noted_child_exit(pid: i32, since: u64, status: *mut i32) -> i32 {
        super::morloc_take_noted_child_exit(pid, since, status)
    }

    #[no_mangle]
    pub unsafe extern "C" fn daemon_dispatch(manifest: *mut crate::manifest_ffi::Manifest, request: *mut DaemonRequest, sockets: *mut MorlocSocket, shm_basename: *const c_char) -> *mut DaemonResponse {
        super::daemon_dispatch(manifest, request, sockets, shm_basename)
    }

    #[no_mangle]
    pub unsafe extern "C" fn daemon_run(config: *mut DaemonConfig, manifest: *mut crate::manifest_ffi::Manifest, sockets: *mut MorlocSocket, n_pools: usize, shm_basename: *const c_char) -> bool {
        super::daemon_run(config, manifest, sockets, n_pools, shm_basename)
    }

    #[no_mangle]
    pub extern "C" fn morloc_daemon_fail() {
        super::morloc_daemon_fail()
    }

    #[no_mangle]
    pub extern "C" fn morloc_daemon_worker_panicked() -> bool {
        super::morloc_daemon_worker_panicked()
    }
}

#[cfg(test)]
mod endpoint_claim_tests {
    use super::*;
    use std::os::unix::fs::MetadataExt;

    fn unbound(path: &std::path::Path) -> (i32, libc::sockaddr_un) {
        let fd = unsafe { morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0) };
        let addr = crate::utility::unix_socket_addr(path.to_str().unwrap().as_bytes()).unwrap();
        (fd, addr)
    }

    #[test]
    fn a_live_listener_keeps_its_path_and_a_stale_file_is_replaced() {
        let _endpoints = ENDPOINT_TESTS.lock().unwrap_or_else(|e| e.into_inner());
        assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
            let dir = crate::test_support::TempDir::new("mlc_claim");
            let path = dir.join("d.sock");
            let cpath = CString::new(path.to_str().unwrap()).unwrap();

            let live = std::os::unix::net::UnixListener::bind(&path).unwrap();
            let ino = std::fs::metadata(&path).unwrap().ino();
            let (fd, addr) = unbound(&path);
            let refused = unsafe { claim_and_bind(fd, &cpath, &addr) };
            unsafe { libc::close(fd) };
            assert!(refused.unwrap_err().contains("already serving"));
            assert!(ENDPOINTS[LOCK_ENDPOINT + SOCKET_ENDPOINT].path.load(Ordering::SeqCst).is_null(), "a refused claim left its lock file to be removed");
            assert_eq!(std::fs::metadata(&path).unwrap().ino(), ino);
            assert!(std::os::unix::net::UnixStream::connect(&path).is_ok());

            drop(live);
            let (fd, addr) = unbound(&path);
            unsafe { claim_and_bind(fd, &cpath, &addr) }.unwrap();
            unsafe { libc::listen(fd, 1) };
            assert!(std::os::unix::net::UnixStream::connect(&path).is_ok());

            let (fd2, addr2) = unbound(&path);
            let second = unsafe { claim_and_bind(fd2, &cpath, &addr2) };
            let second = second.unwrap_err();
            assert!(second.contains("another daemon holds"), "{second}");
            true
        }));
    }
}

#[cfg(test)]
mod reply_tests {
    use super::*;

    // SHM-3, SHM-14: the reference a reply carries is released when the
    // daemon is done with it, without touching the arena.
    #[test]
    fn a_replys_reference_is_released_with_its_guard() {
        let _shm = crate::init_test_shm();
        let cs = crate::cschema::CSchema::from_rust(&morloc_runtime_types::schema::parse_schema("i8").unwrap());
        let block = crate::shm::shmalloc(8).unwrap();
        unsafe { crate::shm::shincref(block) }.unwrap();
        let packet = unsafe { crate::packet_ffi::make_standard_data_packet(crate::shm::abs2rel(block).unwrap(), cs) };
        let g = crate::eval_arena::enter().unwrap();
        let held = {
            let _reply = unsafe { reply_reference(packet) };
            unsafe { crate::shm::reference_count(block) }.unwrap()
        };
        let recorded = crate::eval_arena::has_entry(block);
        drop(g);
        let left = unsafe { crate::shm::reference_count(block) }.unwrap();
        crate::shm::release(block).unwrap();
        unsafe {
            libc::free(packet as *mut c_void);
            crate::cschema::CSchema::free(cs);
        }
        assert_eq!((held, left), (2, 1));
        assert!(!recorded);
    }
}
