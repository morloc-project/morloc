use super::*;

/// The file that records the shared-memory object `name` (with its leading
/// `/`): `<fallback dir>/<name>.shm`. Every process of a program shares the
/// fallback directory, so listing it names every object the program made --
/// macOS offers no other way to enumerate them. `None` when no fallback
/// directory is set.
pub(crate) fn marker_path(name: &str) -> Option<std::ffi::CString> {
    let dir = get_fallback_dir()?;
    std::ffi::CString::new(morloc_runtime_types::shm_names::marker_file(&dir, name)).ok()
}

/// Remove the shared-memory object `name`, then its marker. In this order a
/// crash between the two leaves a marker naming nothing, which is harmless,
/// never an object that no listing finds.
pub(crate) fn unlink_segment(name: &std::ffi::CStr) {
    unsafe { libc::shm_unlink(name.as_ptr()) };
    if let Some(m) = marker_path(&name.to_string_lossy()) {
        unsafe { libc::unlink(m.as_ptr()) };
    }
}

/// A named shared segment this process created and mapped: an allocator
/// volume or a companion. `label` is the tmpfs name, or the file path when
/// the segment lives in the fallback directory.
pub struct Segment {
    pub ptr:   *mut u8,
    pub len:   usize,
    pub label: String,
    pub object: bool,
}

/// Create segment `name` of `full_size` bytes and map it, or `None` when
/// the name is taken. The tmpfs name is the claim on the name: it is
/// created exclusively, and when the segment must live in the fallback
/// directory instead (tmpfs too small), the tmpfs name stays behind,
/// emptied, as a stub that sends readers there (`open_segment`). So every
/// creator contends for the one namespace and at most one wins. Without a
/// usable tmpfs, the fallback file is the only namespace and is created
/// exclusively.
// DAEMON-5: set once teardown begins, before its sweep of recorded segments.
static SEGMENTS_CLOSED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

pub(crate) fn morloc_refuse_new_segments() {
    SEGMENTS_CLOSED.store(true, std::sync::atomic::Ordering::SeqCst);
}

fn segments_closed() -> MorlocError {
    MorlocError::Shm("the process is shutting down; no shared memory can be made".into())
}

// DAEMON-5: a segment made as teardown began is removed here; one made
// before is recorded by then, so the teardown's sweep removes it.
pub(crate) fn create_segment(name: &str, full_size: usize) -> Result<Option<Segment>, MorlocError> {
    create_segment_with(name, full_size, false)
}

// DAEMON-5, SHM-18
pub(super) fn create_segment_with(name: &str, full_size: usize, sparse: bool) -> Result<Option<Segment>, MorlocError> {
    use std::sync::atomic::Ordering;
    if SEGMENTS_CLOSED.load(Ordering::SeqCst) {
        return Err(segments_closed());
    }
    let made = make_segment(name, full_size, sparse)?;
    if let (Some(seg), true) = (&made, SEGMENTS_CLOSED.load(Ordering::SeqCst)) {
        discard_segment(seg, name);
        return Err(segments_closed());
    }
    Ok(made)
}

// DAEMON-5, SHM-12
pub(super) fn discard_segment(seg: &Segment, name: &str) {
    // SAFETY: DAEMON-5, SHM-12
    unsafe { libc::munmap(seg.ptr as *mut libc::c_void, seg.len) };
    if let (true, Ok(c)) = (seg.object, std::ffi::CString::new(name)) {
        unlink_segment(&c);
    }
    if seg.label != name {
        let _ = std::fs::remove_file(&seg.label);
    }
}

// SHM-18: a sparse segment is made on tmpfs only, with its first page committed.
fn make_segment(name: &str, full_size: usize, sparse: bool) -> Result<Option<Segment>, MorlocError> {
    let name_cstr = std::ffi::CString::new(name)
        .map_err(|_| MorlocError::Shm(format!("volume name '{}' contains NUL", name)))?;
    // Record the object before making it, so no object exists unrecorded. A
    // marker already present belongs to whoever is creating, or created, the
    // object; the exclusive shm_open below settles who that is.
    let marker = marker_path(name);
    let mut own_marker = false;
    if let Some(m) = &marker {
        let fd = unsafe { libc::open(m.as_ptr(), libc::O_WRONLY | libc::O_CREAT | libc::O_EXCL | libc::O_CLOEXEC, 0o600) };
        if fd >= 0 {
            unsafe { libc::close(fd) };
            own_marker = true;
        } else {
            let e = std::io::Error::last_os_error();
            if e.raw_os_error() != Some(libc::EEXIST) {
                return Err(MorlocError::Shm(format!(
                    "cannot record shared-memory object '{}' at '{}': {}",
                    name,
                    m.to_string_lossy(),
                    e
                )));
            }
        }
    }
    let fd = unsafe {
        libc::shm_open(name_cstr.as_ptr(), libc::O_RDWR | libc::O_CREAT | libc::O_EXCL, 0o666)
    };
    if fd < 0 {
        let e = std::io::Error::last_os_error();
        if e.raw_os_error() == Some(libc::EEXIST) {
            return Ok(None);
        }
        // No object was made, so it needs no record.
        if let (true, Some(m)) = (own_marker, &marker) {
            unsafe { libc::unlink(m.as_ptr()) };
        }
        if sparse {
            return Err(MorlocError::Shm(format!("no tmpfs for a large volume: shm_open: {e}")));
        }
        return create_file_segment(name, full_size, &format!("shm_open: {e}"));
    }
    let size = libc::off_t::try_from(full_size)
        .map_err(|_| MorlocError::Shm(format!("volume size {} overflows", full_size)))?;
    // SAFETY: fd is the tmpfs object just created; every path below closes it.
    unsafe {
        if libc::ftruncate(fd, size) != 0 {
            let why = format!("ftruncate: {}", std::io::Error::last_os_error());
            libc::close(fd);
            if sparse {
                unlink_segment(&name_cstr);
                return Err(MorlocError::Shm(format!("no tmpfs for a large volume: {why}")));
            }
            return create_file_segment_behind_stub(&name_cstr, name, full_size, &why);
        }
        let ptr = libc::mmap(
            std::ptr::null_mut(),
            full_size,
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_SHARED,
            fd,
            0,
        );
        if ptr == libc::MAP_FAILED {
            let e = std::io::Error::last_os_error();
            libc::close(fd);
            unlink_segment(&name_cstr);
            return Err(MorlocError::Shm(format!(
                "Failed to mmap shared-memory volume '{}' ({} bytes): {}",
                name, full_size, e
            )));
        }
        if sparse {
            #[cfg(target_os = "linux")]
            let first = libc::madvise(ptr, page_size().min(full_size), libc::MADV_POPULATE_WRITE);
            #[cfg(not(target_os = "linux"))]
            let first = -1;
            libc::close(fd);
            if first != 0 {
                libc::munmap(ptr, full_size);
                unlink_segment(&name_cstr);
                return Err(MorlocError::Shm("tmpfs has no room for a large volume's header".into()));
            }
            return Ok(Some(Segment { ptr: ptr as *mut u8, len: full_size, label: name.to_string(), object: true }));
        }
        // Reserve every page now, so a tmpfs too small for the volume is
        // found here rather than by a SIGBUS on some later write.
        if parallel_reserve_pages(fd, ptr as *mut u8, full_size) != 0 {
            libc::munmap(ptr, full_size);
            // Emptying the object releases the pages already reserved and
            // turns it into the stub.
            let emptied = libc::ftruncate(fd, 0) == 0;
            libc::close(fd);
            if !emptied {
                unlink_segment(&name_cstr);
                return Err(MorlocError::Shm(format!(
                    "tmpfs has no room for volume '{}' ({} bytes) and it could not be moved",
                    name, full_size
                )));
            }
            return create_file_segment_behind_stub(&name_cstr, name, full_size, "no room left in tmpfs");
        }
        libc::close(fd);
        Ok(Some(Segment { ptr: ptr as *mut u8, len: full_size, label: name.to_string(), object: true }))
    }
}

/// The fallback-directory half of `create_segment` once the empty tmpfs
/// stub holds the name. The stub is removed again if no segment results.
fn create_file_segment_behind_stub(
    stub: &std::ffi::CStr,
    name: &str,
    full_size: usize,
    why: &str,
) -> Result<Option<Segment>, MorlocError> {
    let made = create_file_segment(name, full_size, why);
    if !matches!(made, Ok(Some(_))) {
        unlink_segment(stub);
    }
    made.map(|m| m.map(|seg| Segment { object: true, ..seg }))
}

/// Create segment `name` in the fallback directory, exclusively. `why` says
/// why it could not be a shared-memory object.
pub(super) fn create_file_segment(name: &str, full_size: usize, why: &str) -> Result<Option<Segment>, MorlocError> {
    let fallback = get_fallback_dir().ok_or_else(|| {
        OUT_OF_SPACE.with(|f| f.set(true));
        MorlocError::Shm(format!(
            "Failed to allocate SHM '{}' ({} bytes): no shared-memory object ({}) and no fallback directory is set",
            name,
            full_size,
            why
        ))
    })?;
    let file_path = fallback_file(&fallback, name);
    let path_cstr = std::ffi::CString::new(file_path.as_str())
        .map_err(|_| MorlocError::Shm(format!("volume path '{}' contains NUL", file_path)))?;
    let fd = unsafe {
        libc::open(path_cstr.as_ptr(), libc::O_RDWR | libc::O_CREAT | libc::O_EXCL | libc::O_CLOEXEC, 0o666)
    };
    if fd == -1 {
        let e = std::io::Error::last_os_error();
        if e.raw_os_error() == Some(libc::EEXIST) {
            return Ok(None);
        }
        return Err(MorlocError::Shm(format!(
            "Failed to create file-backed volume '{}' (no shared-memory object: {}): {}",
            file_path, why, e
        )));
    }
    let size = libc::off_t::try_from(full_size)
        .map_err(|_| MorlocError::Shm(format!("volume size {} overflows", full_size)))?;
    // SAFETY: fd is the file just created; every path below closes it.
    unsafe {
        let rc = preallocate_fd(fd, size);
        if rc != 0 {
            if rc == libc::ENOSPC || rc == libc::EDQUOT {
                OUT_OF_SPACE.with(|f| f.set(true));
            }
            libc::close(fd);
            libc::unlink(path_cstr.as_ptr());
            return Err(MorlocError::Shm(format!(
                "Failed to allocate file-backed volume '{}' ({} bytes): {}",
                file_path,
                full_size,
                std::io::Error::from_raw_os_error(rc)
            )));
        }
        let ptr = libc::mmap(
            std::ptr::null_mut(),
            full_size,
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_SHARED,
            fd,
            0,
        );
        if ptr == libc::MAP_FAILED {
            libc::close(fd);
            libc::unlink(path_cstr.as_ptr());
            return Err(MorlocError::Shm(format!(
                "Failed to mmap file-backed volume '{}' ({} bytes)",
                file_path, full_size
            )));
        }
        // A working but slower path: data lives on whatever backs the
        // fallback directory. The usual cause is a small /dev/shm in a
        // container.
        eprintln!(
            "morloc warning: no shared-memory object for a {} allocation ({}); \
             falling back to file-backed '{}'.",
            human_bytes(full_size),
            why,
            file_path,
        );
        libc::close(fd);
        Ok(Some(Segment { ptr: ptr as *mut u8, len: full_size, label: file_path, object: false }))
    }
}
