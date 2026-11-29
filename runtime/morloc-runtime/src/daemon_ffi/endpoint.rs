use super::*;

pub(super) static SHUTDOWN_REQUESTED: AtomicBool = AtomicBool::new(false);
pub(super) static SHUTDOWN_ESCALATED: AtomicBool = AtomicBool::new(false);
pub(super) static POOLS_STOPPED: AtomicBool = AtomicBool::new(false);
static EXIT_CLAIMED: AtomicBool = AtomicBool::new(false);

// DAEMON-10: the socket and port file this daemon made, by path and identity.
pub(super) static ENDPOINTS: [Endpoint; 4] = [const { Endpoint::new() }; 4];
pub(super) const SOCKET_ENDPOINT: usize = 0;
pub(super) const PORT_FILE_ENDPOINT: usize = 1;
// NET-6: a lock file goes after its endpoint, while its lock is still held.
pub(super) const LOCK_ENDPOINT: usize = 2;

pub(super) struct Endpoint {
    pub(super) path: std::sync::atomic::AtomicPtr<c_char>,
    dev: std::sync::atomic::AtomicU64,
    ino: std::sync::atomic::AtomicU64,
}

impl Endpoint {
    const fn new() -> Endpoint {
        Endpoint {
            path: std::sync::atomic::AtomicPtr::new(ptr::null_mut()),
            dev: std::sync::atomic::AtomicU64::new(0),
            ino: std::sync::atomic::AtomicU64::new(0),
        }
    }
}

#[cfg(test)]
pub(super) static ENDPOINT_TESTS: Mutex<()> = Mutex::new(());

// NET-6: each endpoint's lock, held for the life of the process.
static ENDPOINT_LOCKS: [std::sync::atomic::AtomicI32; 2] =
    [std::sync::atomic::AtomicI32::new(-1), std::sync::atomic::AtomicI32::new(-1)];

pub(super) enum LockRefused {
    /// Another process holds the lock.
    Held(String),
    /// The lock file cannot be opened or kept.
    Unusable(String),
}

/// The lock beside an endpoint, released on drop unless kept.
pub(super) struct EndpointLock {
    fd: i32,
    path: Option<CString>,
}

impl EndpointLock {
    // NET-6: kept for the life of the process; its file is removed after its endpoint.
    pub(super) unsafe fn keep(mut self, which: usize) {
        ENDPOINT_LOCKS[which].store(self.fd, Ordering::SeqCst);
        if let Some(path) = self.path.take() {
            record_endpoint(LOCK_ENDPOINT + which, path.into_raw());
        }
        self.fd = -1;
    }
}

impl Drop for EndpointLock {
    fn drop(&mut self) {
        if self.fd >= 0 {
            unsafe { libc::close(self.fd) };
        }
    }
}

/// Take the exclusive lock on `<path>.lock`, refusing when another process
/// holds it.
pub(super) fn lock_beside(path: &str) -> Result<EndpointLock, LockRefused> {
    let lock_path = CString::new(format!("{path}.lock")).map_err(|e| LockRefused::Unusable(e.to_string()))?;
    for _ in 0..8 {
        // NET-6
        let fd = unsafe {
            libc::open(lock_path.as_ptr(), libc::O_RDWR | libc::O_CREAT | libc::O_CLOEXEC | libc::O_NOFOLLOW, 0o600)
        };
        if fd < 0 {
            return Err(LockRefused::Unusable(format!(
                "cannot open {}: {}",
                lock_path.to_string_lossy(),
                std::io::Error::last_os_error()
            )));
        }
        let mut lock = EndpointLock { fd, path: None };
        if unsafe { libc::flock(fd, libc::LOCK_EX | libc::LOCK_NB) } != 0 {
            return Err(LockRefused::Held(format!("another daemon holds {path}")));
        }
        // NET-6: a lock on a file already removed from the path guards nothing; start over.
        let mut st: libc::stat = unsafe { std::mem::zeroed() };
        let locked = (unsafe { libc::fstat(fd, &mut st) } == 0).then(|| (st.st_dev as u64, st.st_ino as u64));
        if locked.is_some() && locked == unsafe { identity(lock_path.as_ptr()) } {
            lock.path = Some(lock_path);
            return Ok(lock);
        }
    }
    Err(LockRefused::Unusable(format!("the lock file beside {path} keeps changing")))
}

/// Bind `sock_fd` to `path` under its lock, replacing a socket file only
/// when nothing answers there.
pub(super) unsafe fn claim_and_bind(sock_fd: i32, path: &CStr, addr: &libc::sockaddr_un) -> Result<(), String> {
    let shown = path.to_string_lossy();
    let lock = lock_beside(&shown).map_err(|(LockRefused::Held(e) | LockRefused::Unusable(e))| e)?;
    let len = std::mem::size_of::<libc::sockaddr_un>() as libc::socklen_t;
    let bind = || libc::bind(sock_fd, addr as *const libc::sockaddr_un as *const libc::sockaddr, len) == 0;
    if !bind() {
        if std::io::Error::last_os_error().raw_os_error() != Some(libc::EADDRINUSE) {
            return Err(format!("failed to bind unix socket {shown}: {}", std::io::Error::last_os_error()));
        }
        let probe = morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0);
        let answered = probe >= 0 && libc::connect(probe, addr as *const libc::sockaddr_un as *const libc::sockaddr, len) == 0;
        if probe >= 0 {
            libc::close(probe);
        }
        if answered {
            return Err(format!("a daemon is already serving {shown}"));
        }
        libc::unlink(path.as_ptr());
        if !bind() {
            return Err(format!("failed to bind unix socket {shown}: {}", std::io::Error::last_os_error()));
        }
    }
    lock.keep(SOCKET_ENDPOINT);
    Ok(())
}

unsafe fn identity(path: *const c_char) -> Option<(u64, u64)> {
    let mut st: libc::stat = std::mem::zeroed();
    (libc::lstat(path, &mut st) == 0).then_some((st.st_dev as u64, st.st_ino as u64))
}

// DAEMON-10: `path` must outlive the process.
pub(super) unsafe fn record_endpoint(which: usize, path: *const c_char) {
    if let Some((dev, ino)) = identity(path) {
        let e = &ENDPOINTS[which];
        e.dev.store(dev, Ordering::SeqCst);
        e.ino.store(ino, Ordering::SeqCst);
        e.path.store(path as *mut c_char, Ordering::SeqCst);
    }
}

// DAEMON-10: callable from a signal handler.
pub(crate) unsafe fn morloc_daemon_remove_endpoints() {
    for e in &ENDPOINTS {
        let path = e.path.swap(ptr::null_mut(), Ordering::SeqCst);
        if !path.is_null() && identity(path) == Some((e.dev.load(Ordering::SeqCst), e.ino.load(Ordering::SeqCst))) {
            libc::unlink(path);
        }
    }
}

// DAEMON-6: one of the watchdog and the normal exit ends the process.
pub(crate) fn morloc_claim_exit() -> bool {
    !EXIT_CLAIMED.swap(true, Ordering::SeqCst)
}
