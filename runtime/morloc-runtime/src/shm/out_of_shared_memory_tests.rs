use super::*;
use crate::test_support::{child_test, is_test_child, rerun};

#[test]
fn outside_a_pool_running_out_is_an_ordinary_error() {
    OUT_OF_SPACE.with(|f| f.set(true));
    let e = out_of_shared_memory(64, MorlocError::Shm("full".into()));
    assert!(matches!(e, MorlocError::Shm(ref m) if m == "full"), "{e}");
}

#[test]
fn a_pool_that_runs_out_of_shared_memory_exits_with_its_own_status() {
    assert_eq!(rerun(child_test!(child_pool_runs_out), &[]), morloc_runtime_types::EXIT_SHARED_MEMORY_LOST);
}

#[test]
fn a_pool_failure_that_is_not_lack_of_space_is_an_ordinary_error() {
    assert_eq!(rerun(child_test!(child_pool_fails_otherwise), &[]), 3);
}

#[test]
#[ignore]
fn child_pool_fails_otherwise() {
    if !is_test_child() {
        return;
    }
    let socket = std::ffi::CString::new("/tmp/morloc-shm17-test.sock").unwrap();
    unsafe { crate::ipc_ffi::mlc_set_self_socket(socket.as_ptr()) };
    let _ = out_of_shared_memory(64, MorlocError::Shm("too many open files".into()));
    unsafe { libc::_exit(3) };
}

fn resolve_in_pool(idx: usize, made: u32) {
    let _shm = crate::init_test_shm();
    let socket = std::ffi::CString::new("/tmp/morloc-shm17-test.sock").unwrap();
    unsafe { crate::ipc_ffi::mlc_set_self_socket(socket.as_ptr()) };
    let primary = published_header(PRIMARY_VOLUME).unwrap();
    unsafe { (*primary).next_index.store(made, Ordering::Release) };
    let rel = morloc_runtime_types::shm_types::encode_relptr(idx, 64);
    let e = rel2abs(rel).unwrap_err();
    exit_if_shared_memory_lost(&e.to_string());
    unsafe { libc::_exit(3) };
}

#[test]
fn a_defect_reading_a_made_volume_that_cannot_be_mapped_ends_every_pool() {
    assert_eq!(rerun(child_test!(child_reads_an_unmappable_volume), &[]), morloc_runtime_types::EXIT_SHARED_MEMORY_LOST);
}

#[test]
#[ignore]
fn child_reads_an_unmappable_volume() {
    if is_test_child() {
        resolve_in_pool(7, 8);
    }
}

#[test]
fn a_reference_past_every_volume_made_is_not_lost_shared_memory() {
    assert_eq!(rerun(child_test!(child_reads_past_every_volume), &[]), 3);
}

#[test]
#[ignore]
fn child_reads_past_every_volume() {
    if is_test_child() {
        resolve_in_pool(7, 2);
    }
}

#[test]
fn a_failed_release_never_ends_the_pool() {
    assert_eq!(rerun(child_test!(child_releases_into_an_unmappable_volume), &[]), 3);
}

#[test]
fn a_free_of_a_block_already_free_ends_the_process() {
    assert_eq!(rerun(child_test!(child_frees_a_block_twice), &[]), morloc_runtime_types::EXIT_SHARED_MEMORY_LOST);
}

#[test]
#[ignore]
fn child_frees_a_block_twice() {
    if !is_test_child() {
        return;
    }
    let _shm = crate::init_test_shm();
    let p = shmalloc(64).unwrap();
    shfree(p).unwrap();
    let _ = shfree(p);
    unsafe { libc::_exit(3) };
}

#[test]
#[ignore]
fn child_releases_into_an_unmappable_volume() {
    if is_test_child() {
        let _shm = crate::init_test_shm();
        let socket = std::ffi::CString::new("/tmp/morloc-shm17-test.sock").unwrap();
        unsafe { crate::ipc_ffi::mlc_set_self_socket(socket.as_ptr()) };
        let primary = published_header(PRIMARY_VOLUME).unwrap();
        unsafe { (*primary).next_index.store(8, Ordering::Release) };
        let mut err: *mut std::ffi::c_char = std::ptr::null_mut();
        let p = unsafe { crate::ffi::rel2abs(morloc_runtime_types::shm_types::encode_relptr(7, 64), &mut err) };
        assert!(p.is_null());
        unsafe { libc::_exit(3) };
    }
}

#[test]
#[ignore]
fn child_pool_runs_out() {
    if !is_test_child() {
        return;
    }
    let socket = std::ffi::CString::new("/tmp/morloc-shm17-test.sock").unwrap();
    unsafe { crate::ipc_ffi::mlc_set_self_socket(socket.as_ptr()) };
    OUT_OF_SPACE.with(|f| f.set(true));
    let _ = out_of_shared_memory(64, MorlocError::Shm("full".into()));
    unsafe { libc::_exit(3) };
}
