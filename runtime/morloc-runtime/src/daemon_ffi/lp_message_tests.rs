use super::*;

extern "C" fn ignore(_: i32) {}

#[test]
fn a_signal_during_a_read_does_not_drop_the_message() {
    unsafe {
        let mut sa: libc::sigaction = std::mem::zeroed();
        sa.sa_sigaction = ignore as *const () as usize;
        sa.sa_flags = libc::SA_RESTART;
        libc::sigemptyset(&mut sa.sa_mask);
        libc::sigaction(libc::SIGUSR2, &sa, ptr::null_mut());

        let mut fds = [0i32; 2];
        assert_eq!(morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds.as_mut_ptr()), 0);
        let (reader, writer) = (fds[0], fds[1]);
        let tv = libc::timeval { tv_sec: 10, tv_usec: 0 };
        libc::setsockopt(
            reader,
            libc::SOL_SOCKET,
            libc::SO_RCVTIMEO,
            &tv as *const _ as *const c_void,
            std::mem::size_of::<libc::timeval>() as libc::socklen_t,
        );

        let (tid_tx, tid_rx) = std::sync::mpsc::channel::<libc::pthread_t>();
        let read = std::thread::spawn(move || {
            tid_tx.send(libc::pthread_self()).unwrap();
            let mut len = 0usize;
            let mut err: *mut c_char = ptr::null_mut();
            let msg = read_lp_message(reader, false, &mut len, &mut err, &mut false);
            let ok = !msg.is_null() && err.is_null() && len == 5
                && std::slice::from_raw_parts(msg as *const u8, 5) == b"hello";
            if !msg.is_null() {
                libc::free(msg as *mut c_void);
            }
            ok
        });
        let tid = tid_rx.recv().unwrap();
        libc::send(writer, [0u8, 0, 0].as_ptr() as *const c_void, 3, 0);
        std::thread::sleep(std::time::Duration::from_millis(100));
        libc::pthread_kill(tid, libc::SIGUSR2);
        std::thread::sleep(std::time::Duration::from_millis(100));
        libc::send(writer, [5u8, b'h', b'e'].as_ptr() as *const c_void, 3, 0);
        std::thread::sleep(std::time::Duration::from_millis(100));
        libc::pthread_kill(tid, libc::SIGUSR2);
        std::thread::sleep(std::time::Duration::from_millis(100));
        libc::send(writer, b"llo".as_ptr() as *const c_void, 3, 0);
        let ok = read.join().unwrap();
        libc::close(reader);
        libc::close(writer);
        assert!(ok, "a signal during the read dropped the message");
    }
}
