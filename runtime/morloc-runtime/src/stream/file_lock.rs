use super::*;

pub(super) fn file_identity_of(f: &std::fs::File) -> (u64, u64) {
    use std::os::unix::fs::MetadataExt;
    f.metadata().map_or((0, 0), |m| (m.dev(), m.ino()))
}

/// A process joining a stream opens its file by path; refuse it unless that
/// is still the file the stream was opened on. Another file renamed over
/// the path would be read through the original's index, or written instead.
pub(super) fn check_identity(
    handle: i64,
    expected: (u64, u64),
    path: &str,
    found: (u64, u64),
) -> Result<(), MorlocError> {
    if expected.1 != 0 && expected != found {
        return Err(MorlocError::Other(format!(
            "stream handle {:#x}: the file '{}' was replaced after the stream was opened",
            handle, path,
        )));
    }
    Ok(())
}

/// The device and inode of an open file, or zeros if they cannot be read.
pub(super) fn file_identity(fd: libc::c_int) -> (u64, u64) {
    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    if unsafe { libc::fstat(fd, &mut st) } != 0 {
        return (0, 0);
    }
    (st.st_dev as u64, st.st_ino as u64)
}

/// Close a descriptor this process locked for a stream that never
/// opened, releasing the lock for any child forked in between.
pub(crate) fn unlock_and_close(fd: libc::c_int) {
    let _ = unlock_and_close_checked(fd);
}

pub(super) struct LockedFd(pub(super) libc::c_int);

impl LockedFd {
    pub(super) fn raw(&self) -> libc::c_int {
        self.0
    }

    pub(super) fn hand_over(self) {
        std::mem::forget(self);
    }
}

impl Drop for LockedFd {
    fn drop(&mut self) {
        unlock_and_close(self.0);
    }
}

/// `unlock_and_close`, with the error `close` reports (a filesystem that
/// writes back at close, such as NFS, reports a failed write there).
pub(crate) fn unlock_and_close_checked(fd: libc::c_int) -> std::io::Result<()> {
    LOCKED_FDS.lock().retain(|&f| f != fd);
    unsafe {
        libc::flock(fd, libc::LOCK_UN);
        if libc::close(fd) != 0 {
            return Err(std::io::Error::last_os_error());
        }
    }
    Ok(())
}

/// Descriptors of this process that hold a stream file's lock. A forked
/// child closes its copies: the lock is the opener's, and a copy in a child
/// would keep the file locked after the opener ended the stream or died.
pub(crate) static LOCKED_FDS: Held<Vec<libc::c_int>> = Held::new(3, Vec::new());

pub(super) fn note_locked_fd(fd: libc::c_int) {
    LOCKED_FDS.lock().push(fd);
}

// FORK-4: the child closes its copies; its slots reattach on next use.
pub(crate) fn after_fork_in_child(locked_fds: &mut Vec<libc::c_int>) {
    for fd in locked_fds.drain(..) {
        unsafe { libc::close(fd); }
    }
}

/// Why a stream file could not be opened for writing.
pub(super) enum WriteOpenError {
    Open(std::io::Error),
    Lock(String),
}

/// Open `path` to write a stream and take the file's lock, retrying until
/// the locked file is still the one the path names. A file renamed over the
/// path between the open and the lock would otherwise be locked and written
/// in its place, out of reach.
pub(super) fn open_locked_for_writing(path: &str) -> Result<LockedFd, WriteOpenError> {
    let c_path = std::ffi::CString::new(path.as_bytes()).map_err(|e| {
        WriteOpenError::Open(std::io::Error::new(std::io::ErrorKind::InvalidInput, e))
    })?;
    for _ in 0..8 {
        let fd = unsafe {
            libc::open(c_path.as_ptr(), libc::O_RDWR | libc::O_CREAT | libc::O_CLOEXEC, 0o644)
        };
        if fd < 0 {
            return Err(WriteOpenError::Open(std::io::Error::last_os_error()));
        }
        #[cfg(test)]
        {
            let mut armed = BEFORE_STREAM_LOCK.lock().unwrap();
            if armed.as_ref().is_some_and(|(p, _)| p == path) {
                let (_, hook) = armed.take().expect("checked above");
                drop(armed);
                hook();
            }
        }
        if let Err(why) = lock_stream_file(fd) {
            unsafe { libc::close(fd); }
            return Err(WriteOpenError::Lock(why));
        }
        let fd = LockedFd(fd);
        if path_names(&c_path, fd.raw()) {
            return Ok(fd);
        }
    }
    Err(WriteOpenError::Lock("the file kept being replaced while it was opened".into()))
}

/// Whether `path` still names the file open on `fd`.
pub(crate) fn path_names(path: &std::ffi::CStr, fd: libc::c_int) -> bool {
    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    if unsafe { libc::stat(path.as_ptr(), &mut st) } != 0 {
        return false;
    }
    (st.st_dev as u64, st.st_ino as u64) == file_identity(fd)
}

/// Put a fresh, locked, empty file where `path` names the non-empty file
/// locked on `old_fd`, and release the old one. A file being rewritten may
/// be mapped by readers; truncating it in place would pull pages from
/// under them (SIGBUS), while a new file leaves them the one they opened.
/// A symbolic link stays a link: the file it names is the one replaced.
pub(super) fn replace_with_fresh_file(old: LockedFd, path: &str) -> Result<LockedFd, MorlocError> {
    use std::os::unix::ffi::OsStrExt;
    let fail = MorlocError::Io;
    let invalid = |e| std::io::Error::new(std::io::ErrorKind::InvalidInput, e);
    let target = std::fs::canonicalize(path).map_err(fail)?;
    let c_target = std::ffi::CString::new(target.as_os_str().as_bytes()).map_err(|e| fail(invalid(e)))?;
    // A link re-pointed since the lock was taken would name a file this
    // process never locked.
    if !path_names(&c_target, old.raw()) {
        return Err(MorlocError::Other(format!(
            "@open OStream '{}': the file changed while it was being opened", path,
        )));
    }
    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    if unsafe { libc::fstat(old.raw(), &mut st) } != 0 {
        return Err(fail(std::io::Error::last_os_error()));
    }
    // The path cannot take a new file (a directory this process may not
    // write, a file mounted on its own): rewrite in place if no stream of
    // this program is reading the file.
    let identity = (st.st_dev as u64, st.st_ino as u64);
    let in_place = |e: &std::io::Error| {
        matches!(e.raw_os_error(), Some(libc::EBUSY | libc::EXDEV | libc::EACCES | libc::EPERM | libc::EROFS))
            && !file_is_being_read(identity)
    };
    let (tmp, fd) = match crate::utility::create_beside(&target, 0o600) {
        Ok(created) => created,
        Err(e) if in_place(&e) => return Ok(old),
        Err(e) => return Err(fail(e)),
    };
    let c_tmp = std::ffi::CString::new(tmp.as_os_str().as_bytes()).map_err(|e| fail(invalid(e)))?;
    let locked = unsafe {
        libc::fchmod(fd, (st.st_mode & 0o7777) as libc::mode_t) == 0
            && libc::flock(fd, libc::LOCK_EX | libc::LOCK_NB) == 0
    };
    if !locked {
        let e = std::io::Error::last_os_error();
        unsafe {
            libc::unlink(c_tmp.as_ptr());
            libc::close(fd);
        }
        return Err(fail(e));
    }
    note_locked_fd(fd);
    let fresh = LockedFd(fd);
    if unsafe { libc::rename(c_tmp.as_ptr(), c_target.as_ptr()) } != 0 {
        let e = std::io::Error::last_os_error();
        unsafe { libc::unlink(c_tmp.as_ptr()); }
        drop(fresh);
        return if in_place(&e) { Ok(old) } else { Err(fail(e)) };
    }
    if let Some(dir) = target.parent() {
        if let Ok(d) = std::fs::File::open(dir) {
            let _ = d.sync_all();
        }
    }
    drop(old);
    Ok(fresh)
}

/// Whether an input stream of this program has the file `identity` open.
pub(super) fn file_is_being_read(identity: (u64, u64)) -> bool {
    use std::sync::atomic::Ordering;
    registry_slots().iter().any(|slot| {
        slot.state.load(Ordering::Acquire) == SLOT_STATE_OPEN_SHARED
            && (slot.kind.get() == MLC_KIND_IFILE || slot.kind.get() == MLC_KIND_ISTREAM)
            && (slot.file_dev.get(), slot.file_ino.get()) == identity
    })
}

/// Run between opening the named stream file for writing and locking it.
#[cfg(test)]
pub(crate) static BEFORE_STREAM_LOCK: Mutex<Option<(String, Box<dyn Fn() + Send>)>> = Mutex::new(None);

/// Take the exclusive lock on a stream file opened for writing. Returns
/// the reason the lock was refused.
pub(crate) fn lock_stream_file(fd: libc::c_int) -> Result<(), String> {
    if unsafe { libc::flock(fd, libc::LOCK_EX | libc::LOCK_NB) } == 0 {
        note_locked_fd(fd);
        return Ok(());
    }
    Err(std::io::Error::last_os_error().to_string())
}
