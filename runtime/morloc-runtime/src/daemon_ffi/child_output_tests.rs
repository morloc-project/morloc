use super::*;

fn write_all(fd: i32, byte: u8, n: usize) -> bool {
    crate::utility::write_all_to_fd(fd, &vec![byte; n]).is_ok()
}

/// A child that writes more than a pipe holds to each of its two outputs
/// is drained to the end of both, whatever order it writes in.
#[test]
fn both_outputs_of_a_child_are_drained() {
    const N: usize = 1 << 20;
    unsafe {
        let mut o = [0 as libc::c_int; 2];
        let mut e = [0 as libc::c_int; 2];
        assert_eq!(morloc_runtime_types::fd::pipe(o.as_mut_ptr()), 0);
        assert_eq!(morloc_runtime_types::fd::pipe(e.as_mut_ptr()), 0);
        let since = morloc_reaped_sequence();
        let pid = libc::fork();
        assert!(pid >= 0);
        if pid == 0 {
            libc::close(o[0]);
            libc::close(e[0]);
            let ok = write_all(e[1], b'e', N) && write_all(o[1], b'o', N);
            libc::_exit(if ok { 0 } else { 1 });
        }
        libc::close(o[1]);
        libc::close(e[1]);
        let (out, err, finished) = drain_pair(o[0], e[0], None);
        assert!(finished);
        libc::close(o[0]);
        libc::close(e[0]);
        assert_eq!(wait_child(pid, since), Some(0));
        assert_eq!((out.len(), err.len()), (N, N));
        assert!(out.iter().all(|&b| b == b'o') && err.iter().all(|&b| b == b'e'));
    }
}

#[test]
fn draining_a_writer_that_never_closes_stops_at_the_deadline() {
    let mut p = [0 as libc::c_int; 2];
    assert_eq!(unsafe { morloc_runtime_types::fd::pipe(p.as_mut_ptr()) }, 0);
    let began = std::time::Instant::now();
    let (_, _, finished) = unsafe {
        drain_pair(p[0], -1, Some(began + std::time::Duration::from_millis(200)))
    };
    let waited = began.elapsed();
    unsafe {
        libc::close(p[0]);
        libc::close(p[1]);
    }
    assert!(!finished);
    assert!(waited < std::time::Duration::from_secs(5), "drained for {waited:?}");
}

#[test]
fn an_eval_leader_outlives_a_term_until_it_is_released() {
    let mut out_pipe = [0i32; 2];
    let mut err_pipe = [0i32; 2];
    assert!(unsafe { two_pipes(&mut out_pipe, &mut err_pipe) });
    let (sh, dash_c, script) =
        (CString::new("sh").unwrap(), CString::new("-c").unwrap(), CString::new("exit 3").unwrap());
    let argv = [sh.as_ptr(), dash_c.as_ptr(), script.as_ptr(), ptr::null()];
    let child = unsafe { spawn_morloc(&argv, &out_pipe, &err_pipe, 0) }.expect("spawn");
    unsafe {
        libc::close(out_pipe[1]);
        libc::close(err_pipe[1]);
    }
    let (_, _, finished) = unsafe { drain_child(&child, out_pipe[0], err_pipe[0], 0) };
    assert!(finished);
    child.signal(libc::SIGTERM);
    std::thread::sleep(std::time::Duration::from_millis(300));
    let mut st = 0;
    let alive = unsafe { libc::waitpid(child.pid, &mut st, libc::WNOHANG) } == 0;
    let status = unsafe { child.finish() };
    unsafe {
        libc::close(out_pipe[0]);
        libc::close(err_pipe[0]);
    }
    assert!(alive, "the leader ended while registered");
    assert!(status.is_some_and(|st| libc::WIFEXITED(st) && libc::WEXITSTATUS(st) == 3), "status {status:?}");
}

#[test]
fn an_eval_past_its_wall_limit_is_stopped_with_everything_it_started() {
    let mut out_pipe = [0i32; 2];
    let mut err_pipe = [0i32; 2];
    assert!(unsafe { two_pipes(&mut out_pipe, &mut err_pipe) });
    let script = CString::new("sleep 600 & echo $!; exec sleep 600").unwrap();
    let (sh, dash_c) = (CString::new("sh").unwrap(), CString::new("-c").unwrap());
    let argv = [sh.as_ptr(), dash_c.as_ptr(), script.as_ptr(), ptr::null()];
    let child = unsafe { spawn_morloc(&argv, &out_pipe, &err_pipe, 1) }.expect("spawn");
    unsafe {
        libc::close(out_pipe[1]);
        libc::close(err_pipe[1]);
    }
    let began = std::time::Instant::now();
    let (out, _, finished) = unsafe { drain_child(&child, out_pipe[0], err_pipe[0], 1) };
    let waited = began.elapsed();
    unsafe {
        libc::close(out_pipe[0]);
        libc::close(err_pipe[0]);
    }
    let status = unsafe { child.finish() };
    assert!(status.is_some_and(|st| libc::WIFSIGNALED(st)), "status {status:?}");
    let grandchild: i32 = String::from_utf8_lossy(&out).trim().parse().expect("grandchild pid");
    let gone = (0..200).any(|_| {
        if unsafe { libc::kill(grandchild, 0) } == -1 {
            return true;
        }
        std::thread::sleep(std::time::Duration::from_millis(10));
        false
    });
    if !gone {
        crate::signal_test_child(grandchild, libc::SIGKILL);
    }
    assert!(!finished);
    assert!(gone, "process {grandchild} started by the eval outlived its limit");
    assert!(waited < std::time::Duration::from_millis(5500), "stopping took {waited:?}");
}
