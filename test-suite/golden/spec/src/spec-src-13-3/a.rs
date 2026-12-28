/// 1 when the slice is in a mapping of shared memory, which the heap is not.
#[cfg(not(target_os = "macos"))]
pub fn place(xs: &[u8]) -> i64 {
    let at = xs.as_ptr() as usize;
    let maps = std::fs::read_to_string("/proc/self/maps").unwrap();
    maps.lines().any(|l| {
        let (lo, hi) = l.split_once(' ').unwrap().0.split_once('-').unwrap();
        let inside = usize::from_str_radix(lo, 16).unwrap() <= at && at < usize::from_str_radix(hi, 16).unwrap();
        inside && (l.contains("/dev/shm/mlc-") || l.contains("/memfd:/mlc-"))
    }) as i64
}

#[cfg(target_os = "macos")]
extern "C" {
    fn malloc_zone_from_ptr(p: *const std::ffi::c_void) -> *mut std::ffi::c_void;
}

/// 1 when no malloc zone holds the slice.
#[cfg(target_os = "macos")]
pub fn place(xs: &[u8]) -> i64 {
    unsafe { malloc_zone_from_ptr(xs.as_ptr().cast()) }.is_null() as i64
}
