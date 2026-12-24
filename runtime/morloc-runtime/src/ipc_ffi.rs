//! C ABI wrappers for IPC functions.
//! Replaces ipc.c with Rust implementations of Unix domain socket operations.

use std::ffi::{c_char, c_void, CStr};
use std::ptr;

use crate::error::{clear_errmsg, set_errmsg, MorlocError};
use morloc_runtime_types::packet::PKT_HEADER_SIZE;

// Mirrors C `language_daemon_t` in morloc.h; layout must stay in sync.
#[repr(C)]
pub struct LanguageDaemon {
    pub socket_path: *mut c_char,
    pub tmpdir: *mut c_char,
    pub shm_basename: *mut c_char,
    pub shm: *mut crate::shm::ShmHeader,
    pub shm_default_size: usize,
    pub server_fd: i32,
    /// The socket file this pool bound, as (device, inode); (0, 0) if unknown.
    pub socket_dev: u64,
    pub socket_ino: u64,
    /// Holds that file so its inode number cannot be reused (-1 if none).
    pub socket_hold: i32,
}

// Whether the accept loop still peeks each new connection for a readiness ping.
// True until the first non-ping request is seen (readiness pings precede all
// real calls), after which steady-state accepts skip the extra peek syscall.
static PING_PEEK_ACTIVE: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(true);

// A polled fd is ready to read when data is available or the peer has
// hung up / errored (so the following recv observes EOF or the error).
#[inline]
unsafe fn pfd_ready(pfd: &libc::pollfd) -> bool {
    pfd.revents & (libc::POLLIN | libc::POLLHUP | libc::POLLERR) != 0
}

// Wait on file descriptors with poll(2). Used in preference to ppoll(2) because
// the latter is not bound by the libc crate on Apple targets; plain poll is
// portable and matches the pool/nexus poll loops. Callers handle EINTR and the
// post-wait readiness checks themselves.
//
// The timeout arrives as a nanosecond `timespec` (or null for an unbounded
// wait) and must be converted to poll's millisecond `c_int`:
//   - null       -> -1  (block indefinitely; a naive numeric convert would give
//                        0, an immediate return that busy-loops the caller)
//   - positive   -> round UP with a 1 ms floor, so a sub-millisecond request
//                   never collapses to 0 (which would fire spurious timeouts and
//                   defeat retry loops). Values are clamped to c_int range.
#[inline]
unsafe fn poll_wait(
    fds: *mut libc::pollfd,
    nfds: libc::nfds_t,
    timeout_ptr: *const libc::timespec,
) -> libc::c_int {
    let timeout_ms: libc::c_int = if timeout_ptr.is_null() {
        -1
    } else {
        let ts = &*timeout_ptr;
        let ms = ts.tv_sec as i64 * 1000 + (ts.tv_nsec as i64 + 999_999) / 1_000_000;
        // A non-null (i.e. bounded) timeout must never round down to 0, or poll
        // would return immediately instead of waiting.
        debug_assert!(ms >= 1, "poll_wait: bounded timeout rounded to {} ms", ms);
        ms.clamp(1, libc::c_int::MAX as i64) as libc::c_int
    };
    libc::poll(fds, nfds, timeout_ms)
}

// Ceiling on a zero-progress wait for socket writability in send_all, for a
// peer that cannot be named (a remote client, or a process in another pid
// namespace). A reader that drains at all resets the window.
const SEND_STALL_TIMEOUT_MS: i64 = 120_000;

#[cfg(test)]
thread_local! {
    static SEND_STALL_LIMIT: std::cell::Cell<Option<std::time::Duration>> = const { std::cell::Cell::new(None) };
}

fn send_stall_limit() -> std::time::Duration {
    #[cfg(test)]
    if let Some(d) = SEND_STALL_LIMIT.with(|l| l.get()) {
        return d;
    }
    std::time::Duration::from_millis(SEND_STALL_TIMEOUT_MS as u64)
}

// Send an entire buffer over a (possibly non-blocking) socket, polling for
// writability on EAGAIN/EWOULDBLOCK rather than treating it as failure.
//
// macOS's BSD accept() inherits O_NONBLOCK onto the accepted client fd (Linux
// does not), so a packet whose size exceeds the socket send buffer makes
// send() return -1/EAGAIN part-way through. A bare `bytes_sent <= 0` check
// misreads that as a fatal error, closes the socket mid-packet, and the peer's
// read then fails with "Connection closed early". The recv path already
// retries on EAGAIN; this mirrors it for the send side. Returns true only when
// every byte was sent, false on a closed/hung peer.
pub(crate) unsafe fn send_all(fd: i32, buf: *const u8, len: usize) -> bool {
    let mut parts = [libc::iovec { iov_base: buf as *mut c_void, iov_len: len }];
    send_parts(fd, &mut parts).is_ok()
}

/// Why a send ended before every byte went out.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum SendFail {
    /// The peer's end was closed: no byte sent from here on reached it.
    PeerClosed(String),
    Other(String),
}

fn os_reason(errno: i32) -> String {
    std::io::Error::from_raw_os_error(errno).to_string()
}

/// Send `parts` in order as one stream of bytes. The iovecs are consumed.
pub(crate) unsafe fn send_parts(fd: i32, parts: &mut [libc::iovec]) -> Result<(), SendFail> {
    let stall_dur = send_stall_limit();
    let stall = libc::timespec {
        tv_sec: stall_dur.as_secs() as libc::time_t,
        tv_nsec: stall_dur.subsec_nanos() as libc::c_long,
    };
    // Wall-clock deadline for a zero-progress stall, started when a send
    // first stalls and cleared on every byte sent.
    // Bounding on elapsed time (not just per-poll timeout) prevents a signal
    // storm -- e.g. SIGCHLD from exiting pool workers -- from turning
    // send->EAGAIN->poll->EINTR->send into an unbounded busy-loop that never
    // trips the per-poll ceiling.
    let mut stalled_since: Option<std::time::Instant> = None;
    // NET-5: a stalled send to a local peer that can be named waits as long
    // as that peer lives; only one that cannot be named has the bound.
    let mut peer: Option<Option<Peer>> = None;
    let mut first = 0;
    while first < parts.len() {
        if parts[first].iov_len == 0 {
            first += 1;
            continue;
        }
        let mut msg: libc::msghdr = std::mem::zeroed();
        msg.msg_iov = parts[first..].as_mut_ptr();
        msg.msg_iovlen = (parts.len() - first) as _;
        let n = libc::sendmsg(fd, &msg, crate::utility::SEND_NOSIGNAL);
        if n > 0 {
            let mut left = n as usize;
            while left > 0 {
                let take = left.min(parts[first].iov_len);
                parts[first].iov_base = (parts[first].iov_base as *mut u8).add(take) as *mut c_void;
                parts[first].iov_len -= take;
                left -= take;
                if parts[first].iov_len == 0 {
                    first += 1;
                }
            }
            stalled_since = None;
            continue;
        }
        if n == 0 {
            return Err(SendFail::Other("the send accepted no bytes".into()));
        }
        let e = crate::utility::errno_val();
        if e == libc::EINTR {
            continue;
        }
        if e == libc::EPIPE || e == libc::ECONNRESET || e == libc::ENOTCONN {
            return Err(SendFail::PeerClosed(os_reason(e)));
        }
        if e == libc::EAGAIN || e == libc::EWOULDBLOCK {
            // Send buffer full on a non-blocking socket. Bail if the peer has
            // accepted zero bytes for the whole stall window (checked on
            // wall-clock so an EINTR-interrupted poll can't reset it), else wait
            // (bounded) for writability and retry the same offset. A dead peer
            // surfaces as POLLHUP/POLLERR -> the next send returns EPIPE.
            let mut pfd = libc::pollfd { fd, events: libc::POLLOUT, revents: 0 };
            if let Some(p) = peer.get_or_insert_with(|| Peer::of(fd)) {
                if poll_wait(&mut pfd, 1, &PEER_CHECK) == 0 && !p.alive() {
                    return Err(SendFail::PeerClosed("the receiving process ended".into()));
                }
                continue;
            }
            if stalled_since.get_or_insert_with(std::time::Instant::now).elapsed() >= stall_dur {
                return Err(SendFail::Other(format!("no byte was taken for {stall_dur:?}")));
            }
            let _ = poll_wait(&mut pfd, 1, &stall); // EINTR just re-loops (deadline still bounds it)
            continue;
        }
        return Err(SendFail::Other(os_reason(e)));
    }
    Ok(())
}

// Outcome of peeking a freshly accepted connection for a readiness ping.
enum PingPeek {
    Answered, // it was a ping; pong sent and fd closed -- do not enqueue
    NotPing,  // a full, non-ping header was seen -- hand the fd to a worker
    Unknown,  // header not yet fully arrived (EAGAIN/partial) -- hand off
}

// Answer a readiness ping directly from the accept loop, which is always
// available, instead of handing it to a language worker that may still be
// initializing (e.g. a Python pool importing numpy in a post-fork worker).
//
// The nexus's readiness probe uses a short (10 ms) timeout: if the ping is
// queued behind a not-yet-ready worker it times out, the nexus abandons the
// connection and retries on a fresh one, and the worker later answers into a
// closed socket ("job failed: broken pipe"). Handling the ping here makes the
// readiness signal honest -- a pool that can accept can answer.
//
// Peeks the fixed 32-byte header with MSG_PEEK (which does NOT consume), so a
// non-ping request is left fully intact for the worker to read.
unsafe fn try_answer_ping(fd: i32) -> PingPeek {
    let mut hdr = [0u8; PKT_HEADER_SIZE];
    let peeked = libc::recv(fd, hdr.as_mut_ptr() as *mut c_void, PKT_HEADER_SIZE, libc::MSG_PEEK);
    if peeked != PKT_HEADER_SIZE as isize {
        return PingPeek::Unknown; // partial/absent header: let a worker handle it
    }
    let mut e: *mut c_char = ptr::null_mut();
    let is_ping = crate::packet_ffi::packet_is_ping(hdr.as_ptr(), &mut e);
    if !e.is_null() {
        libc::free(e as *mut c_void);
        e = ptr::null_mut();
    }
    if !is_ping {
        return PingPeek::NotPing;
    }
    // A genuine ping is EXACTLY the 32-byte header (offset==0, length==0).
    // packet_is_ping only checks magic+command-type, so a malformed 32-byte
    // "ping" with a nonzero length would make return_ping copy 32+offset+length
    // bytes -- reading past our 32-byte stack buffer. Refuse to answer such a
    // packet here; hand it to a worker, which reads the full packet off the
    // socket into a correctly sized heap buffer.
    let size = crate::packet_ffi::morloc_packet_size(hdr.as_ptr(), &mut e);
    if !e.is_null() {
        libc::free(e as *mut c_void);
        e = ptr::null_mut();
    }
    if size != PKT_HEADER_SIZE {
        return PingPeek::NotPing;
    }
    // Drain the ping (exactly the 32-byte header) now that it is classified,
    // then echo it back as the pong from this always-ready accept loop. The
    // pong send is best-effort and non-blocking (the fd is O_NONBLOCK): a
    // 32-byte pong on a fresh socket effectively never blocks, but if the send
    // buffer were somehow full we drop it rather than let a not-reading peer
    // head-of-line-block the single accept loop (the nexus retries the probe).
    let mut sink = [0u8; PKT_HEADER_SIZE];
    let _ = libc::recv(fd, sink.as_mut_ptr() as *mut c_void, PKT_HEADER_SIZE, 0);
    let pong = crate::packet_ffi::return_ping(hdr.as_ptr(), &mut e);
    if !pong.is_null() {
        let _ = libc::send(fd, pong as *const c_void, PKT_HEADER_SIZE, crate::utility::SEND_NOSIGNAL);
        libc::free(pong as *mut c_void);
    }
    if !e.is_null() {
        libc::free(e as *mut c_void);
    }
    if trace_close_enabled() {
        eprintln!("[MLC_IPC] pid={} ping-answered fd={}", libc::getpid(), fd);
    }
    close_socket(fd);
    PingPeek::Answered
}

fn trace_close_enabled() -> bool {
    crate::log::trace("ipc")
}

pub(crate) unsafe fn close_socket(socket_id: i32) {
    if socket_id >= 0 {
        if trace_close_enabled() {
            eprintln!(
                "[MLC_CLOSE] pid={} fd={}\n{}",
                libc::getpid(),
                socket_id,
                std::backtrace::Backtrace::force_capture()
            );
        }
        let _ = REQUEST.try_with(|r| {
            let mut request = r.get();
            if request.caller == Caller::Socket(socket_id) {
                request.caller = Caller::Nobody;
                r.set(request);
            }
        });
        libc::close(socket_id);
    }
}

pub(crate) unsafe fn close_daemon(daemon_ptr: *mut *mut LanguageDaemon) {
    if daemon_ptr.is_null() || (*daemon_ptr).is_null() {
        return;
    }
    let daemon = *daemon_ptr;

    close_socket((*daemon).server_fd);

    if !(*daemon).socket_path.is_null() {
        // DAEMON-10
        unlink_if_ours((*daemon).socket_path, ((*daemon).socket_dev, (*daemon).socket_ino));
        libc::free((*daemon).socket_path as *mut c_void);
    }
    if (*daemon).socket_hold >= 0 {
        libc::close((*daemon).socket_hold);
    }
    if !(*daemon).tmpdir.is_null() {
        libc::free((*daemon).tmpdir as *mut c_void);
    }
    if !(*daemon).shm_basename.is_null() {
        libc::free((*daemon).shm_basename as *mut c_void);
    }

    // DAEMON-5
    let _ = crate::shm::shretire();

    libc::free(daemon as *mut c_void);
    *daemon_ptr = ptr::null_mut();
}

/// The (device, inode) of the file at `path`, not following a symlink.
fn socket_file_id(path: *const c_char) -> Option<(u64, u64)> {
    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    (unsafe { libc::lstat(path, &mut st) } == 0).then(|| (st.st_dev as u64, st.st_ino as u64))
}

/// Hold the socket file at `path` open where the platform allows it, so its
/// inode number is not reused while this pool lives, and return its identity.
fn hold_socket_file(path: *const c_char) -> (i32, Option<(u64, u64)>) {
    #[cfg(target_os = "linux")]
    {
        let fd = unsafe { libc::open(path, libc::O_PATH | libc::O_NOFOLLOW | libc::O_CLOEXEC) };
        if fd >= 0 {
            let mut st: libc::stat = unsafe { std::mem::zeroed() };
            if unsafe { libc::fstat(fd, &mut st) } == 0 {
                return (fd, Some((st.st_dev as u64, st.st_ino as u64)));
            }
            unsafe { libc::close(fd) };
        }
    }
    (-1, socket_file_id(path))
}

/// Remove `path` only while it is still the file with identity `id`.
unsafe fn unlink_if_ours(path: *const c_char, id: (u64, u64)) {
    if id != (0, 0) && socket_file_id(path) == Some(id) {
        libc::unlink(path);
    }
}

unsafe fn new_socket(errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    let fd = morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0);
    if fd < 0 {
        set_errmsg(errmsg, &MorlocError::Ipc("Error creating socket".into()));
        return -1;
    }
    crate::utility::set_nosigpipe(fd);
    fd
}

unsafe fn new_server_addr(socket_path: *const c_char) -> Result<libc::sockaddr_un, MorlocError> {
    crate::utility::unix_socket_addr(CStr::from_ptr(socket_path).to_bytes())
}

unsafe fn new_server(socket_path: *const c_char, errmsg: *mut *mut c_char) -> i32 {
    let server_fd = new_socket(errmsg);
    if server_fd < 0 {
        return -1;
    }

    let addr = match new_server_addr(socket_path) {
        Ok(a) => a,
        Err(e) => {
            close_socket(server_fd);
            set_errmsg(errmsg, &e);
            return -1;
        }
    };

    // Remove any existing socket file
    libc::unlink(socket_path);

    if libc::bind(server_fd, &addr as *const libc::sockaddr_un as *const libc::sockaddr,
                  std::mem::size_of::<libc::sockaddr_un>() as u32) < 0 {
        close_socket(server_fd);
        set_errmsg(errmsg, &MorlocError::Ipc("Error binding socket".into()));
        return -1;
    }

    if libc::listen(server_fd, libc::SOMAXCONN) < 0 {
        close_socket(server_fd);
        set_errmsg(errmsg, &MorlocError::Ipc("Error listening on socket".into()));
        return -1;
    }

    server_fd
}

/// Whether the last call failed for want of a descriptor or kernel memory.
pub(crate) fn out_of_descriptors() -> bool {
    matches!(
        std::io::Error::last_os_error().raw_os_error(),
        Some(libc::EMFILE | libc::ENFILE | libc::ENOBUFS | libc::ENOMEM)
    )
}

pub(crate) unsafe fn start_daemon(
    socket_path: *const c_char,
    tmpdir: *const c_char,
    shm_basename: *const c_char,
    shm_default_size: usize,
    errmsg: *mut *mut c_char,
) -> *mut LanguageDaemon {
    morloc_runtime_types::fd::fill_standard_descriptors();
    clear_errmsg(errmsg);

    crate::utility::raise_nofile_limit();

    let daemon = libc::calloc(1, std::mem::size_of::<LanguageDaemon>()) as *mut LanguageDaemon;
    if daemon.is_null() {
        set_errmsg(errmsg, &MorlocError::Ipc("Calloc for language_daemon_t failed".into()));
        return ptr::null_mut();
    }

    (*daemon).server_fd = -1;
    (*daemon).socket_hold = -1;
    (*daemon).socket_path = libc::strdup(socket_path);
    (*daemon).tmpdir = libc::strdup(tmpdir);
    (*daemon).shm_basename = libc::strdup(shm_basename);

    // FORK-16: the run directory, where this process's temp root lives.
    if !tmpdir.is_null() && crate::shm::get_fallback_dir().is_none_or(|d| d.is_empty()) {
        crate::shm::shm_set_fallback_dir(&CStr::from_ptr(tmpdir).to_string_lossy());
    }
    if (*daemon).socket_path.is_null() || (*daemon).tmpdir.is_null() || (*daemon).shm_basename.is_null() {
        close_daemon(&mut (daemon as *mut LanguageDaemon));
        set_errmsg(errmsg, &MorlocError::Ipc("strdup failed in start_daemon".into()));
        return ptr::null_mut();
    }

    (*daemon).shm_default_size = shm_default_size;

    // Set fallback dir for file-backed SHM
    crate::shm::shm_set_fallback_dir(&CStr::from_ptr(tmpdir).to_string_lossy());

    // Init shared memory
    let mut err: *mut c_char = ptr::null_mut();
    let shm = crate::ffi::shinit(shm_basename, shm_default_size, &mut err);
    if !err.is_null() {
        close_daemon(&mut (daemon as *mut LanguageDaemon));
        *errmsg = err;
        return ptr::null_mut();
    }
    (*daemon).shm = shm;

    // Attach the daemon to the shared stream registry. If the nexus
    // already bootstrapped it, this is a fast no-op (the segment is
    // mapped via shopen and the cached state is recorded). If the
    // daemon is the first to call it (e.g. unit-test harness with no
    // nexus), the bootstrap CAS handles allocation.
    let slot_count = crate::ffi::stream_registry_init(&mut err);
    if slot_count == usize::MAX {
        close_daemon(&mut (daemon as *mut LanguageDaemon));
        *errmsg = err;
        return ptr::null_mut();
    }

    // Create server socket
    (*daemon).server_fd = new_server(socket_path, &mut err);
    if !err.is_null() {
        close_daemon(&mut (daemon as *mut LanguageDaemon));
        *errmsg = err;
        return ptr::null_mut();
    }
    // DAEMON-10
    let (hold, id) = hold_socket_file(socket_path);
    (*daemon).socket_hold = hold;
    if let Some((dev, ino)) = id {
        (*daemon).socket_dev = dev;
        (*daemon).socket_ino = ino;
    }

    // Set non-blocking mode
    let flags = libc::fcntl((*daemon).server_fd, libc::F_GETFL);
    if flags == -1 || libc::fcntl((*daemon).server_fd, libc::F_SETFL, flags | libc::O_NONBLOCK) == -1 {
        let errno_msg = std::ffi::CStr::from_ptr(libc::strerror(crate::utility::errno_val()))
            .to_string_lossy().into_owned();
        close_daemon(&mut (daemon as *mut LanguageDaemon));
        set_errmsg(errmsg, &MorlocError::Ipc(format!("Failed to set non-blocking mode: {}", errno_msg)));
        return ptr::null_mut();
    }

    daemon
}

/// The process at the other end of a local socket, as it connected.
pub(crate) enum Peer {
    /// Its pid and start stamp, read when the connection was taken.
    Stamped { pid: u32, start: u64 },
    /// Asked of the socket only when a wait stalls: the kernel keeps the
    /// connecting process's identity with the socket, safe against pid reuse.
    #[cfg(target_os = "linux")]
    Deferred { fd: i32 },
}

impl Peer {
    pub(crate) fn of(fd: i32) -> Option<Peer> {
        Self::deferred(fd).or_else(|| Self::stamped(fd))
    }

    fn stamped(fd: i32) -> Option<Peer> {
        let pid = peer_pid(fd)?;
        Some(Peer::Stamped { pid, start: morloc_runtime_types::process::start_time(pid) })
    }

    #[cfg(target_os = "linux")]
    fn deferred(fd: i32) -> Option<Peer> {
        use std::sync::atomic::{AtomicU8, Ordering};
        const UNKNOWN: u8 = 0;
        const YES: u8 = 1;
        const NO: u8 = 2;
        static SUPPORTED: AtomicU8 = AtomicU8::new(UNKNOWN);
        match SUPPORTED.load(Ordering::Relaxed) {
            YES => Some(Peer::Deferred { fd }),
            NO => None,
            _ => match peer_pid(fd).map(|_| peer_pidfd(fd))? {
                Err(e) if e.raw_os_error() == Some(libc::ENOPROTOOPT) => {
                    SUPPORTED.store(NO, Ordering::Relaxed);
                    None
                }
                Ok(pidfd) => {
                    unsafe { libc::close(pidfd) };
                    SUPPORTED.store(YES, Ordering::Relaxed);
                    Some(Peer::Deferred { fd })
                }
                Err(_) => None,
            },
        }
    }

    #[cfg(not(target_os = "linux"))]
    fn deferred(_fd: i32) -> Option<Peer> {
        None
    }

    pub(crate) fn alive(&self) -> bool {
        match *self {
            Peer::Stamped { pid, start } => morloc_runtime_types::process::alive(pid, start),
            #[cfg(target_os = "linux")]
            Peer::Deferred { fd } => deferred_alive(fd),
        }
    }

    /// Read up to `len` bytes from `fd`, waiting as long as this peer lives.
    /// `Ok(0)` is end of file.
    // NET-5
    pub(crate) unsafe fn recv(&self, fd: i32, buf: *mut u8, len: usize) -> std::io::Result<usize> {
        loop {
            let n = libc::recv(fd, buf as *mut c_void, len, libc::MSG_DONTWAIT);
            if n >= 0 {
                return Ok(n as usize);
            }
            let e = std::io::Error::last_os_error();
            match e.kind() {
                std::io::ErrorKind::Interrupted => continue,
                std::io::ErrorKind::WouldBlock => {}
                _ => return Err(e),
            }
            let mut pfd = libc::pollfd { fd, events: libc::POLLIN, revents: 0 };
            if poll_wait(&mut pfd, 1, &PEER_CHECK) == 0 && !self.alive() {
                return Err(std::io::Error::new(std::io::ErrorKind::BrokenPipe, "the sending process is gone"));
            }
        }
    }
}

#[cfg(target_os = "linux")]
fn peer_pid(fd: i32) -> Option<u32> {
    let mut cred: libc::ucred = unsafe { std::mem::zeroed() };
    let mut len = std::mem::size_of::<libc::ucred>() as libc::socklen_t;
    let rc = unsafe { libc::getsockopt(fd, libc::SOL_SOCKET, libc::SO_PEERCRED, &mut cred as *mut _ as *mut c_void, &mut len) };
    (rc == 0 && cred.pid > 0).then_some(cred.pid as u32)
}

#[cfg(target_os = "linux")]
const SO_PEERPIDFD: libc::c_int = 77;

/// A pidfd for the process that connected to `fd`. Fails with ENOPROTOOPT
/// on kernels before 6.5, and EINVAL or ESRCH once that process is reaped.
#[cfg(target_os = "linux")]
fn peer_pidfd(fd: i32) -> std::io::Result<i32> {
    let mut pidfd: libc::c_int = -1;
    let mut len = std::mem::size_of::<libc::c_int>() as libc::socklen_t;
    let rc = unsafe { libc::getsockopt(fd, libc::SOL_SOCKET, SO_PEERPIDFD, &mut pidfd as *mut _ as *mut c_void, &mut len) };
    if rc == 0 { Ok(pidfd) } else { Err(std::io::Error::last_os_error()) }
}

/// A pidfd polls readable once its process has exited, reaped or not; a
/// stopped process has not.
#[cfg(target_os = "linux")]
fn deferred_alive(fd: i32) -> bool {
    match peer_pidfd(fd) {
        Ok(pidfd) => {
            let mut pfd = libc::pollfd { fd: pidfd, events: libc::POLLIN, revents: 0 };
            let exited = unsafe { libc::poll(&mut pfd, 1, 0) } == 1;
            unsafe { libc::close(pidfd) };
            !exited
        }
        Err(e) => !matches!(e.raw_os_error(), Some(libc::EINVAL) | Some(libc::ESRCH)),
    }
}

#[cfg(target_os = "macos")]
fn peer_pid(fd: i32) -> Option<u32> {
    let mut pid: libc::pid_t = 0;
    let mut len = std::mem::size_of::<libc::pid_t>() as libc::socklen_t;
    let rc = unsafe { libc::getsockopt(fd, libc::SOL_LOCAL, libc::LOCAL_PEERPID, &mut pid as *mut _ as *mut c_void, &mut len) };
    (rc == 0 && pid > 0).then_some(pid as u32)
}

/// How long a sender whose process cannot be named may stall.
const UNNAMED_SENDER_STALL: libc::timespec = libc::timespec { tv_sec: 30, tv_nsec: 0 };

/// How often a wait on a living sender checks that it still lives.
const PEER_CHECK: libc::timespec = libc::timespec { tv_sec: 1, tv_nsec: 0 };

/// How long a read waits for the sender's next bytes.
enum Wait<'a> {
    /// While this process lives (NET-5).
    Peer(&'a Peer),
    /// Until no byte has arrived for a sender that cannot be named.
    Stall,
    /// Until the sender's end closes.
    Forever,
}

// NET-5: with a peer, no time limit: a wait ends on end of file or when the peer is gone.
unsafe fn read_packet(client_fd: i32, wait: Wait, reply: bool, errmsg: *mut *mut c_char) -> *mut u8 {
    clear_errmsg(errmsg);
    match read_packet_raw(client_fd, wait, reply) {
        // NET-11: this connection carries one packet, so bytes behind it are a defect.
        Ok(p) if p.past_end => {
            libc::free(p.packet as *mut c_void);
            set_errmsg(errmsg, &MorlocError::Ipc("a reply was followed by more bytes on its connection".into()));
            ptr::null_mut()
        }
        Ok(p) => p.packet,
        Err(ReadFailure::Packet(e)) => {
            *errmsg = e;
            ptr::null_mut()
        }
        Err(ReadFailure::Io(why)) => {
            set_errmsg(errmsg, &MorlocError::Ipc(why.into()));
            ptr::null_mut()
        }
        Err(ReadFailure::Alloc) => {
            set_errmsg(errmsg, &MorlocError::Ipc("malloc failure".into()));
            ptr::null_mut()
        }
    }
}

pub(crate) enum ReadFailure {
    Io(&'static str),
    /// This process could not hold the packet.
    Alloc,
    /// A malformed header; the C string is the caller's to free.
    Packet(*mut c_char),
}

/// One packet read from a socket. `past_end`: the read also took bytes
/// that follow the packet, which are not kept (NET-11).
pub(crate) struct ReadPacket {
    pub(crate) packet: *mut u8,
    pub(crate) past_end: bool,
}

unsafe fn read_packet_raw(client_fd: i32, wait: Wait, reply: bool) -> Result<ReadPacket, ReadFailure> {
    let mut reader = PacketReader {
        fd: client_fd,
        pfd: libc::pollfd { fd: client_fd, events: libc::POLLIN, revents: 0 },
        wait,
        spurious: 0,
        wait_first: reply,
    };
    let mut head = [0u8; HEAD_READ];
    let mut have = 0usize;
    while have < morloc_runtime_types::packet::PKT_HEADER_SIZE {
        match reader.recv(head.as_mut_ptr().add(have), HEAD_READ - have, have == 0) {
            Ok(n) => have += n,
            Err(why) => return Err(ReadFailure::Io(why)),
        }
    }

    let mut packet_err: *mut c_char = ptr::null_mut();
    let packet_length = crate::packet_ffi::morloc_packet_size(head.as_ptr(), &mut packet_err);
    if !packet_err.is_null() {
        return Err(ReadFailure::Packet(packet_err));
    }
    let result = libc::malloc(packet_length.max(1)) as *mut u8;
    if result.is_null() {
        return Err(ReadFailure::Alloc);
    }
    // NET-11: a read past the packet is reported; its caller ends the connection.
    let past_end = have > packet_length;
    let copied = have.min(packet_length);
    ptr::copy_nonoverlapping(head.as_ptr(), result, copied);
    let mut got = copied;
    while got < packet_length {
        match reader.recv(result.add(got), packet_length - got, false) {
            Ok(n) => got += n,
            Err(why) => {
                libc::free(result as *mut c_void);
                return Err(ReadFailure::Io(if why == TIMEOUT_INITIAL { "Timeout waiting for remaining data" } else { why }));
            }
        }
    }
    Ok(ReadPacket { packet: result, past_end })
}

/// Bytes read before the header is parsed: a whole small packet.
const HEAD_READ: usize = 4096;

const TIMEOUT_INITIAL: &str = "Timeout waiting for initial data";

/// The sender closed before the first byte of a packet.
pub(crate) const CLOSED_BY_PEER: &str = "Connection closed by peer";

// NET-5: a reply waits as long as the callee's process lives; a callee that
// cannot be named is waited on until its end closes.
fn reply_wait(peer: &Option<Peer>) -> Wait<'_> {
    match peer {
        Some(p) => Wait::Peer(p),
        None => Wait::Forever,
    }
}

// NET-5
pub(crate) unsafe fn recv_frame(fd: i32) -> Result<Vec<u8>, &'static str> {
    let peer = Peer::of(fd);
    let mut reader = PacketReader {
        fd,
        pfd: libc::pollfd { fd, events: libc::POLLIN, revents: 0 },
        wait: reply_wait(&peer),
        spurious: 0,
        wait_first: true,
    };
    let mut fill = |buf: &mut [u8], first: bool| -> Result<(), &'static str> {
        let mut got = 0usize;
        while got < buf.len() {
            got += reader.recv(buf.as_mut_ptr().add(got), buf.len() - got, first && got == 0)?;
        }
        Ok(())
    };
    let mut len = [0u8; 4];
    fill(&mut len, true)?;
    let len = u32::from_be_bytes(len) as usize;
    // NET-10: memory follows the bytes that arrive, not the length declared.
    const CHUNK: usize = 1 << 20;
    let mut body: Vec<u8> = Vec::new();
    while body.len() < len {
        let at = body.len();
        let n = (len - at).min(CHUNK);
        if at + n > body.capacity() {
            body.reserve_exact((body.capacity() * 2).max(at + n).min(len) - at);
        }
        body.resize(at + n, 0);
        fill(&mut body[at..], false)?;
    }
    Ok(body)
}

struct PacketReader<'a> {
    fd: i32,
    pfd: libc::pollfd,
    wait: Wait<'a>,
    spurious: u32,
    /// A reply is not there yet when its read begins.
    wait_first: bool,
}

impl PacketReader<'_> {
    /// Receive at least one byte into `dst`, waiting as `wait` allows.
    /// `first` says no byte of the packet has arrived yet.
    unsafe fn recv(&mut self, dst: *mut u8, len: usize, first: bool) -> Result<usize, &'static str> {
        // A non-blocking socket can report readable yet return EAGAIN (an
        // accepted fd inherits the listener's flag on macOS); a sender that
        // keeps the fd readable without delivering data is bounded here.
        const MAX_SPURIOUS_WAKEUPS: u32 = 1024;
        let mut polled = false;
        if self.wait_first {
            self.wait_first = false;
            self.wait_readable()?;
            polled = true;
        }
        loop {
            let n = libc::recv(self.fd, dst as *mut c_void, len, libc::MSG_DONTWAIT);
            if n > 0 {
                return Ok(n as usize);
            }
            if n == 0 {
                if trace_close_enabled() {
                    eprintln!("[MLC_IPC] pid={} recv EOF (0 bytes) fd={}", libc::getpid(), self.fd);
                }
                return Err(if first { CLOSED_BY_PEER } else { "Connection closed early" });
            }
            let e = crate::utility::errno_val();
            if e == libc::EINTR {
                continue;
            }
            if e != libc::EWOULDBLOCK && e != libc::EAGAIN {
                return Err("Recv error");
            }
            if polled {
                self.spurious += 1;
                if self.spurious > MAX_SPURIOUS_WAKEUPS {
                    return Err(TIMEOUT_INITIAL);
                }
            }
            self.wait_readable()?;
            polled = true;
        }
    }

    unsafe fn wait_readable(&mut self) -> Result<(), &'static str> {
        let (timeout_ptr, peer) = match self.wait {
            Wait::Peer(p) => (&PEER_CHECK as *const libc::timespec, Some(p)),
            Wait::Stall => (&UNNAMED_SENDER_STALL as *const libc::timespec, None),
            Wait::Forever => (ptr::null(), None),
        };
        loop {
            let ready = poll_wait(&mut self.pfd, 1, timeout_ptr);
            if ready < 0 {
                if crate::utility::errno_val() == libc::EINTR {
                    continue;
                }
                return Err("poll error");
            }
            if ready == 0 {
                if peer.is_some_and(Peer::alive) {
                    continue;
                }
                return Err(if peer.is_some() { "The sending process is gone" } else { TIMEOUT_INITIAL });
            }
            if !pfd_ready(&self.pfd) {
                return Err("Bad client file descriptor");
            }
            return Ok(());
        }
    }
}

pub(crate) unsafe fn stream_from_client(
    client_fd: i32,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);
    match read_request(client_fd) {
        Ok(p) => p,
        Err(ReadFailure::Packet(e)) => {
            *errmsg = e;
            ptr::null_mut()
        }
        Err(ReadFailure::Io(why)) => {
            set_errmsg(errmsg, &MorlocError::Ipc(why.into()));
            ptr::null_mut()
        }
        Err(ReadFailure::Alloc) => {
            set_errmsg(errmsg, &MorlocError::Ipc("malloc failure".into()));
            ptr::null_mut()
        }
    }
}

pub(crate) unsafe fn read_request(client_fd: i32) -> Result<*mut u8, ReadFailure> {
    // NET-7: a held descriptor's number repeats, so nothing of the last request carries over.
    REQUEST.with(|r| {
        let mut request = r.get();
        request.caller = Caller::Nobody;
        request.asked = false;
        request.replied_kept = false;
        r.set(request);
    });
    // NET-5: a sender that cannot be named has its stalls bounded instead.
    let read = match Peer::of(client_fd) {
        Some(peer) => read_packet_raw(client_fd, Wait::Peer(&peer), false),
        None => read_packet_raw(client_fd, Wait::Stall, false),
    }?;
    // NET-11: nothing follows a request (NET-7), so one with bytes behind it is not run.
    if read.past_end {
        libc::free(read.packet as *mut c_void);
        return Err(ReadFailure::Io("a request was followed by more bytes on its connection"));
    }
    let request = read.packet;
    let asked = take_keep_bit(request);
    begin_request(Caller::Socket(client_fd), asked);
    Ok(request)
}

/// Who waits for the reply to the request a thread serves.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Caller {
    Nobody,
    Socket(i32),
    // SOLO-1
    ThisProcess,
}

/// Record the request this thread serves from here on. What fails while it
/// runs is counted from now.
pub(crate) fn begin_request(caller: Caller, asked: bool) {
    REQUEST.with(|r| r.set(Request {
        caller,
        generation: crate::fork_policy::generation(),
        failures: Failures::now(),
        asked,
        replied_kept: false,
    }));
    LAST_PEER_DEATH.with(|m| m.borrow_mut().take());
    take_conversion_failure();
    morloc_quiet_conversions(false);
}

pub(crate) fn end_request() {
    begin_request(Caller::Nobody, false);
}

#[derive(Clone, Copy)]
struct Request {
    caller: Caller,
    generation: u64,
    failures: Failures,
    asked: bool,
    replied_kept: bool,
}

// NET-7
pub(crate) fn request_asked_keep(client_fd: i32) -> bool {
    let request = REQUEST.with(|r| r.get());
    request.caller == Caller::Socket(client_fd) && request.asked
}

// NET-9
pub(crate) fn take_replied_kept(client_fd: i32) -> bool {
    REQUEST.with(|r| {
        let mut request = r.get();
        let kept = request.caller == Caller::Socket(client_fd) && request.replied_kept;
        request.replied_kept = false;
        r.set(request);
        kept
    })
}

// NET-9: a fork worker keeps a connection whose caller asked.
fn reply_keeps(client_fd: i32) -> bool {
    request_asked_keep(client_fd) && crate::fork_pool::keeps_connections()
}

fn note_replied_kept(client_fd: i32) {
    REQUEST.with(|r| {
        let mut request = r.get();
        if request.caller == Caller::Socket(client_fd) {
            request.replied_kept = true;
            r.set(request);
        }
    });
}

thread_local! {
    static REQUEST: std::cell::Cell<Request> = const {
        std::cell::Cell::new(Request {
            caller: Caller::Nobody,
            generation: 0,
            failures: Failures { peer_deaths: 0, pipe_closes: 0, conversions: 0 },
            asked: false,
            replied_kept: false,
        })
    };
    // LIFE-5
    static LAST_PEER_DEATH: std::cell::RefCell<Option<String>> = const { std::cell::RefCell::new(None) };
    // FMT-15
    static CONVERSION_FAILURE: std::cell::RefCell<Option<Vec<u8>>> = const { std::cell::RefCell::new(None) };
    static CONVERSIONS_QUIET: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

// FMT-15: a word a process shares with those user code forks from it.
static CONVERSION_FAILURES: std::sync::atomic::AtomicPtr<std::sync::atomic::AtomicU64> =
    std::sync::atomic::AtomicPtr::new(ptr::null_mut());

fn conversion_failures() -> Option<&'static std::sync::atomic::AtomicU64> {
    // SAFETY: FMT-15: null or a word mapped for the life of the process.
    unsafe { CONVERSION_FAILURES.load(std::sync::atomic::Ordering::Acquire).as_ref() }
}

// FMT-15: called as a process that serves requests starts.
pub(crate) fn count_conversion_failures() -> std::io::Result<()> {
    // SAFETY: FMT-15: a new zeroed page, never unmapped.
    let word = unsafe {
        libc::mmap(
            ptr::null_mut(),
            std::mem::size_of::<std::sync::atomic::AtomicU64>(),
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_SHARED | libc::MAP_ANONYMOUS,
            -1,
            0,
        )
    };
    if word == libc::MAP_FAILED {
        return Err(std::io::Error::last_os_error());
    }
    CONVERSION_FAILURES.store(word.cast(), std::sync::atomic::Ordering::Release);
    Ok(())
}

// LIFE-5
static PEER_DEATHS: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
static PIPE_CLOSES: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

#[derive(Clone, Copy, PartialEq)]
struct Failures {
    peer_deaths: u64,
    pipe_closes: u64,
    conversions: u64,
}

impl Failures {
    fn now() -> Self {
        use std::sync::atomic::Ordering::SeqCst;
        Failures {
            peer_deaths: PEER_DEATHS.load(SeqCst),
            pipe_closes: PIPE_CLOSES.load(SeqCst),
            conversions: conversion_failures().map_or(0, |n| n.load(SeqCst)),
        }
    }
}

// LIFE-5
fn note_peer_death(message: String) {
    PEER_DEATHS.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
    LAST_PEER_DEATH.with(|m| *m.borrow_mut() = Some(message));
}

// LIFE-5
pub(crate) fn note_pipe_closed() -> i32 {
    PIPE_CLOSES.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
    morloc_runtime_types::MLC_RESULT_PIPE_CLOSED
}

// LIFE-5
fn failure_since_request(caller: Caller) -> Option<*mut u8> {
    let request = REQUEST.with(|r| r.get());
    if request.caller != caller {
        return None;
    }
    let now = Failures::now();
    if now.pipe_closes != request.failures.pipe_closes {
        let msg = std::ffi::CString::new("downstream pipe closed").ok()?;
        return Some(unsafe { crate::packet_ffi::make_pipe_closed_packet(msg.as_ptr()) });
    }
    if now.peer_deaths != request.failures.peer_deaths {
        let msg = LAST_PEER_DEATH.with(|m| m.borrow().clone())
            .unwrap_or_else(|| "a pool this call depended on ended during the call".to_string());
        return Some(crate::packet_ffi::make_peer_died_packet(&msg));
    }
    None
}

// FMT-15: whether this thread itself serves the request, or works for the
// thread that does and hands it the note (WPOOL-3).
fn notes_reach_the_request() -> bool {
    let request = REQUEST.with(|r| r.get());
    (request.caller != Caller::Nobody && request.generation == crate::fork_policy::generation()) || crate::par_pool::is_helper()
}

// FMT-15: true when the failure is kept for the reply of this thread.
pub(crate) fn morloc_note_conversion_failure(message: &[u8]) -> bool {
    let reaches = notes_reach_the_request();
    if CONVERSIONS_QUIET.with(|q| q.get()) {
        return reaches;
    }
    if reaches {
        CONVERSION_FAILURE.with(|m| {
            m.borrow_mut().get_or_insert_with(|| message.to_vec());
        });
    } else if let Some(n) = conversion_failures() {
        n.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
    }
    reaches
}

pub(crate) fn take_conversion_failure() -> Option<Vec<u8>> {
    CONVERSION_FAILURE.with(|m| m.borrow_mut().take())
}

// FMT-15: the count when the work this thread does began; none on a thread user
// code started.
pub(crate) fn conversions_before() -> Option<u64> {
    let request = REQUEST.with(|r| r.get());
    if request.caller != Caller::Nobody { Some(request.failures.conversions) } else { crate::par_pool::helper_conversions() }
}

// FMT-15: what to report if a conversion failed in the work this thread does.
pub(crate) fn conversion_failed() -> Option<Vec<u8>> {
    CONVERSION_FAILURE.with(|m| m.borrow().clone()).or_else(|| {
        conversions_before()
            .is_some_and(|before| Failures::now().conversions != before)
            .then(|| b"a value could not be converted between languages".to_vec())
    })
}

// FMT-15: a thread user code started cannot tell its failures from others.
pub(crate) fn conversion_may_have_failed() -> bool {
    conversion_failed().is_some() || (conversions_before().is_none() && Failures::now().conversions != 0)
}

pub(crate) fn serves_a_request() -> bool {
    notes_reach_the_request()
}

// FMT-15: the last value given is the thread's; returns the one before it.
pub(crate) fn morloc_quiet_conversions(quiet: bool) -> bool {
    CONVERSIONS_QUIET.with(|q| q.replace(quiet))
}

// FMT-15
unsafe fn conversion_failure_since_request(caller: Caller, packet: *const u8) -> Option<*mut u8> {
    let request = REQUEST.with(|r| r.get());
    if request.caller != caller {
        return None;
    }
    let noted = conversion_failed()?;
    take_conversion_failure();
    let mut err: *mut c_char = ptr::null_mut();
    let own = crate::packet_ffi::get_morloc_data_packet_error_message(packet, &mut err);
    if !err.is_null() { libc::free(err as *mut c_void); }
    let text = if own.is_null() { noted } else {
        let t = CStr::from_ptr(own).to_bytes().to_vec();
        libc::free(own as *mut c_void);
        t
    };
    Some(crate::packet_ffi::make_conversion_failure_packet(&text))
}

/// The failure to reply with in place of `packet`, when one was noted while
/// this thread served the request (LIFE-5, FMT-15).
pub(crate) unsafe fn substitute_reply(caller: Caller, packet: *const u8) -> Option<*mut u8> {
    let substitute = failure_since_request(caller).or_else(|| conversion_failure_since_request(caller, packet));
    if substitute.is_some_and(|p| p.is_null()) {
        morloc_runtime_types::panic::fatal("out of memory building a failure reply");
    }
    substitute
}

// FORK-12
fn refuse_a_reply_from_a_fork(client_fd: i32) {
    let request = REQUEST.with(|r| r.get());
    if request.caller == Caller::Socket(client_fd) {
        exit_if_forked_since(request.generation);
    }
}

// FORK-12: called as soon as user code returns, on the thread that read the request.
pub(crate) fn morloc_exit_if_forked() {
    let request = REQUEST.with(|r| r.get());
    if request.caller != Caller::Nobody {
        exit_if_forked_since(request.generation);
    }
}

pub(crate) fn exit_if_forked_since(generation: u64) {
    if generation != crate::fork_policy::generation() {
        exit_forked();
    }
}

pub(crate) fn exit_forked() -> ! {
    let msg = b"morloc: a process forked during a call returned into the runtime; it exits instead of replying\n";
    unsafe {
        libc::write(2, msg.as_ptr() as *const c_void, msg.len());
        libc::_exit(1);
    }
}

/// The socket this process serves, when it is a pool. Set before any worker
/// is forked, so forked workers inherit it.
pub(crate) static SELF_SOCKET: crate::fork_policy::Held<Option<std::path::PathBuf>> = crate::fork_policy::Held::new(13, None);

fn forbid_self_call() -> bool {
    use morloc_runtime_types::env;
    static FORBID: morloc_runtime_types::publish_once::PublishOnce<bool> = morloc_runtime_types::publish_once::PublishOnce::new();
    *FORBID.get_or_init(|| !env::TEST_SELF_CALL.get().unwrap_or_else(|e| env::exit_on(e)))
}

/// Record the socket this pool serves. Called from pool startup.
pub(crate) unsafe fn mlc_set_self_socket(socket_path: *const c_char) {
    if socket_path.is_null() {
        return;
    }
    let path = std::path::PathBuf::from(CStr::from_ptr(socket_path).to_string_lossy().into_owned());
    *SELF_SOCKET.lock() = Some(path);
    crate::role::set_pool();
}

fn is_self_socket(socket_path: *const c_char) -> bool {
    let target = std::path::PathBuf::from(unsafe { CStr::from_ptr(socket_path) }.to_string_lossy().into_owned());
    same_socket(SELF_SOCKET.lock().as_deref(), &target)
}

/// Compared component by component, so `dir/x` and `dir//x` or a trailing
/// separator on the directory still match.
fn same_socket(own: Option<&std::path::Path>, target: &std::path::Path) -> bool {
    own.is_some_and(|own| own.components().eq(target.components()))
}

#[cfg(test)]
mod self_call_tests {
    use super::same_socket;
    use std::path::Path;

    #[test]
    fn a_pool_recognizes_its_own_socket_however_it_is_spelled() {
        let own = Path::new("/tmp/morloc.abc/pipe-cpp");
        assert!(same_socket(Some(own), Path::new("/tmp/morloc.abc/pipe-cpp")));
        assert!(same_socket(Some(own), Path::new("/tmp/morloc.abc//pipe-cpp")));
        assert!(same_socket(Some(own), Path::new("/tmp/morloc.abc/./pipe-cpp")));
    }

    #[test]
    fn another_pool_or_no_registration_is_not_a_self_call() {
        let own = Path::new("/tmp/morloc.abc/pipe-cpp");
        assert!(!same_socket(Some(own), Path::new("/tmp/morloc.abc/pipe-py")));
        assert!(!same_socket(Some(own), Path::new("/tmp/morloc.xyz/pipe-cpp")));
        assert!(!same_socket(None, Path::new("/tmp/morloc.abc/pipe-cpp")));
    }
}

unsafe fn self_call_error(socket_path: *const c_char, packet: *const u8) -> MorlocError {
    let mid = match crate::packet_ffi::read_morloc_packet_header(packet) {
        Ok(header) if (*header).command_type() == crate::packet::PACKET_TYPE_CALL => {
            format!("{}", { (*header).command.call.midx })
        }
        _ => "?".into(),
    };
    MorlocError::Ipc(format!(
        "MORLOC_TEST_SELF_CALL=off: pool called its own socket '{}' (mid {})",
        CStr::from_ptr(socket_path).to_string_lossy(),
        mid
    ))
}

// NET-7: every caller connection's descriptor, so the fork handler can
// close a child's copies of them without a lock.
const CONN_SLOTS: usize = 256;
static CONN_FDS: [std::sync::atomic::AtomicI32; CONN_SLOTS] =
    [const { std::sync::atomic::AtomicI32::new(-1) }; CONN_SLOTS];

// NET-7: sequentially consistent with the fork count `connect_to` reads after it.
fn track_conn(fd: i32) -> bool {
    use std::sync::atomic::Ordering;
    CONN_FDS.iter().any(|s| s.compare_exchange(-1, fd, Ordering::SeqCst, Ordering::Relaxed).is_ok())
}

fn untrack_conn(fd: i32) {
    use std::sync::atomic::Ordering;
    for s in CONN_FDS.iter() {
        if s.compare_exchange(fd, -1, Ordering::AcqRel, Ordering::Relaxed).is_ok() {
            return;
        }
    }
}

// NET-7: untracked before it is closed, so a child never closes a reused number.
unsafe fn drop_conn(fd: i32) {
    untrack_conn(fd);
    close_socket(fd);
}

// NET-7: a forked child closes its copies of its parent's connections.
pub(crate) fn after_fork_in_child() {
    use std::sync::atomic::Ordering;
    crate::fork_pool::after_fork_in_child();
    for s in CONN_FDS.iter() {
        let fd = s.swap(-1, Ordering::AcqRel);
        if fd >= 0 {
            unsafe { libc::close(fd) };
        }
    }
}

struct CachedConn {
    path: Vec<u8>,
    fd: i32,
    generation: u64,
}

struct ConnCache(Vec<CachedConn>);

impl Drop for ConnCache {
    fn drop(&mut self) {
        // FORK-14: an entry from before a fork was closed by the fork handler.
        let generation = crate::fork_policy::generation();
        for c in self.0.drain(..) {
            if c.generation == generation {
                unsafe { drop_conn(c.fd) };
            }
        }
    }
}

thread_local! {
    // NET-7
    static CONN_CACHE: std::cell::RefCell<ConnCache> = const { std::cell::RefCell::new(ConnCache(Vec::new())) };
}

fn take_cached(path: &[u8]) -> Option<i32> {
    // FORK-14
    let generation = crate::fork_policy::generation();
    CONN_CACHE
        .try_with(|cache| {
            let mut cache = cache.borrow_mut();
            let i = cache.0.iter().position(|c| c.path == path)?;
            let c = cache.0.swap_remove(i);
            (c.generation == generation).then_some(c.fd)
        })
        .ok()
        .flatten()
}

fn put_cached(path: &[u8], fd: i32) -> bool {
    let generation = crate::fork_policy::generation();
    CONN_CACHE
        .try_with(|cache| cache.borrow_mut().0.push(CachedConn { path: path.to_vec(), fd, generation }))
        .is_ok()
}

// WPOOL-10: NET-7's connections of an idle thread, so it pins no worker of
// another pool (NET-8, NET-9).
pub(crate) fn close_kept_connections() {
    let generation = crate::fork_policy::generation();
    let kept: Vec<CachedConn> = CONN_CACHE.try_with(|c| c.borrow_mut().0.drain(..).collect()).unwrap_or_default();
    for c in kept {
        // FORK-14
        if c.generation == generation {
            unsafe { drop_conn(c.fd) };
        }
    }
}

#[cfg(test)]
pub(crate) fn keep_connection_for_test(path: &[u8], fd: i32) -> bool {
    put_cached(path, fd)
}

/// How many connections this thread holds open for reuse.
#[cfg(test)]
pub(crate) fn cached_connections() -> usize {
    CONN_CACHE.with(|c| c.borrow().0.len())
}

#[cfg(test)]
pub(crate) fn drop_cached_connections() {
    CONN_CACHE.with(|c| {
        for e in c.borrow_mut().0.drain(..) {
            unsafe { drop_conn(e.fd) };
        }
    });
}

/// Connect to `socket_path`, retrying while the pool starts. The descriptor
/// is tracked when there is room, which allows it to be reused.
enum ConnectFail {
    // LIFE-5
    PeerGone(String),
    Local(MorlocError),
}

unsafe fn connect_to(socket_path: *const c_char) -> Result<(i32, bool), ConnectFail> {
    let (client_fd, tracked) = loop {
        let seq = crate::fork_policy::fork_seq_settled();
        let mut err: *mut c_char = ptr::null_mut();
        let fd = new_socket(&mut err);
        if fd < 0 {
            let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            return Err(ConnectFail::Local(MorlocError::Ipc(msg)));
        }
        let tracked = track_conn(fd);
        if crate::fork_policy::fork_seq() == seq {
            break (fd, tracked);
        }
        // NET-7: a child forked before the socket was tracked keeps a copy
        // the fork handler does not close; it has carried nothing yet.
        drop_conn(fd);
    };
    let fail = |e: ConnectFail| {
        drop_conn(client_fd);
        Err(e)
    };
    let addr = match new_server_addr(socket_path) {
        Ok(a) => a,
        Err(e) => return fail(ConnectFail::Local(e)),
    };
    let mut attempts = 0;
    loop {
        let retcode = libc::connect(client_fd, &addr as *const libc::sockaddr_un as *const libc::sockaddr,
                                    std::mem::size_of::<libc::sockaddr_un>() as u32);
        if retcode == 0 {
            return Ok((client_fd, tracked));
        }
        let errno = std::io::Error::last_os_error();
        attempts += 1;
        if crate::daemon_ffi::is_recovering() || crate::daemon_ffi::is_shutting_down() {
            return fail(ConnectFail::Local(MorlocError::Ipc(format!(
                "Failed to connect to pipe '{}': the daemon is {}",
                CStr::from_ptr(socket_path).to_string_lossy(),
                if crate::daemon_ffi::is_recovering() { "recovering from a pool crash" } else { "shutting down" }
            ))));
        }
        if attempts > 300 { // ~30 seconds with 100ms sleep
            let gone = matches!(errno.raw_os_error(), Some(libc::ECONNREFUSED) | Some(libc::ENOENT));
            let why = format!("cannot connect: {errno}");
            return fail(if gone {
                ConnectFail::PeerGone(why)
            } else {
                ConnectFail::Local(MorlocError::Ipc(format!(
                    "Failed to connect to pipe '{}': {errno}",
                    CStr::from_ptr(socket_path).to_string_lossy()
                )))
            });
        }
        libc::usleep(100_000); // 100ms
    }
}

/// Send `packet` on `fd`, asking the callee to keep the connection when
/// `keep`.
// NET-7: the header goes from a copy, since the packet may be the language's own value.
unsafe fn send_request(fd: i32, packet: *const u8, size: usize, keep: bool) -> Result<(), SendFail> {
    use morloc_runtime_types::packet::{MODE_KEEP, PKT_HEADER_SIZE, PKT_MODE_OFF};
    if !keep || size < PKT_HEADER_SIZE {
        let mut parts = [libc::iovec { iov_base: packet as *mut c_void, iov_len: size }];
        return send_parts(fd, &mut parts);
    }
    let mut header = [0u8; PKT_HEADER_SIZE];
    ptr::copy_nonoverlapping(packet, header.as_mut_ptr(), PKT_HEADER_SIZE);
    let mode = u16::from_le_bytes([header[PKT_MODE_OFF], header[PKT_MODE_OFF + 1]]) | MODE_KEEP;
    header[PKT_MODE_OFF..PKT_MODE_OFF + 2].copy_from_slice(&mode.to_le_bytes());
    let mut parts = [
        libc::iovec { iov_base: header.as_mut_ptr() as *mut c_void, iov_len: PKT_HEADER_SIZE },
        libc::iovec { iov_base: packet.add(PKT_HEADER_SIZE) as *mut c_void, iov_len: size - PKT_HEADER_SIZE },
    ];
    send_parts(fd, &mut parts)
}

/// Whether `packet`'s mode asks to keep the connection; clears the bit.
pub(crate) unsafe fn take_keep_bit(packet: *mut u8) -> bool {
    use morloc_runtime_types::packet::{MODE_KEEP, PKT_MODE_OFF};
    let at = packet.add(PKT_MODE_OFF);
    let mode = u16::from_le_bytes([*at, *at.add(1)]);
    if mode & MODE_KEEP == 0 {
        return false;
    }
    let cleared = (mode & !MODE_KEEP).to_le_bytes();
    *at = cleared[0];
    *at.add(1) = cleared[1];
    true
}

// NET-7
unsafe fn is_not_run(packet: *const u8) -> bool {
    use morloc_runtime_types::packet::{MODE_NOT_RUN, PKT_MODE_OFF};
    let at = packet.add(PKT_MODE_OFF);
    u16::from_le_bytes([*at, *at.add(1)]) & MODE_NOT_RUN != 0
}

/// Set the keep bit on a reply the callee is about to send.
pub(crate) unsafe fn set_keep_bit(packet: *mut u8) {
    use morloc_runtime_types::packet::{MODE_KEEP, PKT_MODE_OFF};
    let at = packet.add(PKT_MODE_OFF);
    let mode = (u16::from_le_bytes([*at, *at.add(1)]) | MODE_KEEP).to_le_bytes();
    *at = mode[0];
    *at.add(1) = mode[1];
}

pub(crate) unsafe fn send_and_receive_over_socket(
    socket_path: *const c_char,
    packet: *const u8,
    errmsg: *mut *mut c_char,
) -> *mut u8 {
    clear_errmsg(errmsg);
    // NET-9: a worker waiting on another pool counts busy.
    let _busy = crate::fork_pool::busy();

    if forbid_self_call() && is_self_socket(socket_path) {
        set_errmsg(errmsg, &self_call_error(socket_path, packet));
        return ptr::null_mut();
    }

    let mut err: *mut c_char = ptr::null_mut();
    let packet_size = crate::packet_ffi::morloc_packet_size(packet, &mut err);
    if !err.is_null() {
        *errmsg = err;
        return ptr::null_mut();
    }

    // NET-7: a reused connection whose callee is gone fails its send with
    // the peer closed, which delivered nothing; that alone is retried.
    let path = CStr::from_ptr(socket_path).to_bytes();
    let mut cached = take_cached(path);
    let (client_fd, tracked, past_end, result) = loop {
        let reused = cached.is_some();
        let (fd, tracked) = match cached.take() {
            Some(fd) => (fd, true),
            None => match connect_to(socket_path) {
                Ok(c) => c,
                Err(ConnectFail::PeerGone(why)) => return peer_died(socket_path, &why),
                Err(ConnectFail::Local(e)) => {
                    set_errmsg(errmsg, &e);
                    return ptr::null_mut();
                }
            },
        };
        match send_request(fd, packet, packet_size, tracked) {
            Ok(()) => {}
            Err(SendFail::PeerClosed(_)) if reused => {
                drop_conn(fd);
                continue;
            }
            Err(SendFail::PeerClosed(why) | SendFail::Other(why)) => {
                drop_conn(fd);
                return peer_died(socket_path, &format!("the request could not be sent: {why}"));
            }
        }

        if trace_close_enabled() {
            eprintln!("[MLC_IPC] pid={} sent request fd={} bytes={} to '{}'",
                libc::getpid(), fd, packet_size,
                CStr::from_ptr(socket_path).to_string_lossy());
        }

        let peer = Peer::of(fd);
        let (past_end, result) = match read_packet_raw(fd, reply_wait(&peer), true) {
            Ok(p) => (p.past_end, p.packet),
            Err(ReadFailure::Io(why)) => {
                drop_conn(fd);
                return peer_died(socket_path, why);
            }
            Err(ReadFailure::Alloc) => {
                drop_conn(fd);
                set_errmsg(errmsg, &MorlocError::Ipc("malloc failure".into()));
                return ptr::null_mut();
            }
            Err(ReadFailure::Packet(e)) => {
                drop_conn(fd);
                *errmsg = e;
                return ptr::null_mut();
            }
        };
        // NET-7: a callee that let a kept connection go did not run the request on it.
        if is_not_run(result) {
            libc::free(result as *mut c_void);
            drop_conn(fd);
            if reused {
                continue;
            }
            set_errmsg(errmsg, &MorlocError::Ipc(format!(
                "'{}' answered a call on a new connection with a not-run notice",
                CStr::from_ptr(socket_path).to_string_lossy()
            )));
            return ptr::null_mut();
        }
        break (fd, tracked, past_end, result);
    };
    let reply_header = &*(result as *const morloc_runtime_types::packet::PacketHeader);
    if reply_header.is_pipe_closed() {
        note_pipe_closed();
    }
    // FMT-15
    if reply_header.is_conversion_failure() {
        let mut err: *mut c_char = ptr::null_mut();
        let msg = crate::packet_ffi::get_morloc_data_packet_error_message(result, &mut err);
        if !err.is_null() { libc::free(err as *mut c_void); }
        if !msg.is_null() {
            morloc_note_conversion_failure(CStr::from_ptr(msg).to_bytes());
            libc::free(msg as *mut c_void);
        }
    }
    if reply_header.is_peer_died() {
        let mut err: *mut c_char = ptr::null_mut();
        let msg = crate::packet_ffi::get_morloc_data_packet_error_message(result, &mut err);
        if !err.is_null() { libc::free(err as *mut c_void); }
        let text = if msg.is_null() { String::new() } else {
            let t = CStr::from_ptr(msg).to_string_lossy().into_owned();
            libc::free(msg as *mut c_void);
            t
        };
        note_peer_death(text);
    }

    let kept = take_keep_bit(result);
    // NET-11: bytes behind the reply can only be a revoke's notice.
    if !(kept && tracked && !past_end && put_cached(path, client_fd)) {
        drop_conn(client_fd);
    }
    // SHM-8
    if let Err(e) = crate::packet_ffi::inherit_reply(result) {
        crate::shm::exit_if_shared_memory_lost(&e.to_string());
        libc::free(result as *mut c_void);
        set_errmsg(errmsg, &e);
        return ptr::null_mut();
    }
    result
}

// LIFE-5
unsafe fn peer_died(socket_path: *const c_char, why: &str) -> *mut u8 {
    let path = CStr::from_ptr(socket_path).to_string_lossy();
    let name = path.rsplit('/').next().unwrap_or(&path);
    let pool = name.strip_prefix(morloc_runtime_types::POOL_SOCKET_PREFIX).unwrap_or(name);
    let message = format!("the {pool} pool ended during the call ({why})");
    let packet = crate::packet_ffi::make_peer_died_packet(&message);
    if packet.is_null() {
        morloc_runtime_types::panic::fatal("out of memory building a dead-peer reply");
    }
    note_peer_death(message);
    packet
}

// -- mlc_spawn ----------------------------------------------------------------

/// Start the producer of the channel `handle`: a local call to manifold `mid`
/// in the pool at `socket_path`, made and watched by the nexus. The watcher
/// must outlive the producer, and any pool process -- this one included --
/// may be the one that runs the producer, or be reaped once idle.
pub(crate) unsafe fn mlc_spawn(
    socket_path: *const c_char,
    mid: u32,
    args: *const *const u8,
    nargs: usize,
    handle: i64,
    errmsg: *mut *mut c_char,
) -> bool {
    clear_errmsg(errmsg);
    let mut packets: Vec<&[u8]> = Vec::with_capacity(nargs);
    for i in 0..nargs {
        let p = *args.add(i);
        let mut err: *mut c_char = ptr::null_mut();
        let size = crate::packet_ffi::morloc_packet_size(p, &mut err);
        if !err.is_null() {
            *errmsg = err;
            return false;
        }
        packets.push(std::slice::from_raw_parts(p, size));
    }
    let path = CStr::from_ptr(socket_path).to_bytes();
    match crate::stream::nexus_spawn(handle, mid, path, &packets) {
        Ok(()) => true,
        Err(e) => {
            set_errmsg(errmsg, &e);
            false
        }
    }
}

/// Start a local call to manifold `mid` in the pool at `socket_path` without
/// waiting for its reply: the producer of the channel `handle`. A thread of
/// this process waits for the reply instead. The call ends only when the
/// producer does, so a failed producer -- or its pool dying -- is recorded
/// on the channel, where every reader of it (in any pool) will see it after
/// the batches already queued. The call is a dispatch of its own, so the
/// producer runs alongside whatever its pool does next. Run by the nexus.
pub(crate) unsafe fn mlc_spawn_watched(
    socket_path: *const c_char,
    mid: u32,
    args: *const *const u8,
    nargs: usize,
    handle: i64,
    errmsg: *mut *mut c_char,
) -> bool {
    clear_errmsg(errmsg);
    let mut err: *mut c_char = ptr::null_mut();
    let packet = crate::packet_ffi::make_morloc_local_call_packet(mid, args, nargs, &mut err);
    if !err.is_null() {
        *errmsg = err;
        return false;
    }
    // SOLO-11
    if crate::role::role() == crate::role::Role::Standalone {
        let ended = move |reply| end_producer(handle, reply, ptr::null_mut());
        if let Err(e) = crate::pool_ffi::start_call_in_process(packet, ended) {
            set_errmsg(errmsg, &MorlocError::Ipc(format!("cannot start a thread for the producer: {e}")));
            return false;
        }
        return true;
    }
    let fd = new_socket(&mut err);
    if fd < 0 {
        libc::free(packet as *mut c_void);
        *errmsg = err;
        return false;
    }
    let addr = match new_server_addr(socket_path) {
        Ok(a) => a,
        Err(e) => {
            close_socket(fd);
            libc::free(packet as *mut c_void);
            set_errmsg(errmsg, &e);
            return false;
        }
    };
    let mut attempts = 0;
    while libc::connect(fd, &addr as *const libc::sockaddr_un as *const libc::sockaddr,
                        std::mem::size_of::<libc::sockaddr_un>() as u32) != 0 {
        attempts += 1;
        if attempts > 300 {
            close_socket(fd);
            libc::free(packet as *mut c_void);
            set_errmsg(errmsg, &MorlocError::Ipc(format!(
                "Failed to connect to pipe '{}'", CStr::from_ptr(socket_path).to_string_lossy()
            )));
            return false;
        }
        libc::usleep(100_000);
    }
    let size = crate::packet_ffi::morloc_packet_size(packet, &mut err);
    let sent = err.is_null() && send_all(fd, packet, size);
    libc::free(packet as *mut c_void);
    if !sent {
        close_socket(fd);
        if err.is_null() {
            set_errmsg(errmsg, &MorlocError::Ipc("Failed to send the producer's call".into()));
        } else {
            *errmsg = err;
        }
        return false;
    }
    // DAEMON-1
    let Some(user) = crate::daemon_ffi::enter_shm_user() else {
        close_socket(fd);
        set_errmsg(errmsg, &MorlocError::Ipc("the daemon is recovering from a pool crash".into()));
        return false;
    };
    std::thread::spawn(move || {
        let _user = user;
        let mut err: *mut c_char = ptr::null_mut();
        let result = read_packet(fd, Wait::Forever, true, &mut err);
        close_socket(fd);
        end_producer(handle, result, err);
    });
    true
}

/// Record on the channel `handle` how its producer ended, from the reply to
/// its call and the error in receiving it; frees both.
unsafe fn end_producer(handle: i64, result: *mut u8, err: *mut c_char) {
    // SHM-8
    if let Err(e) = crate::packet_ffi::inherit_reply(result) {
        crate::shm::exit_if_shared_memory_lost(&e.to_string());
        libc::free(result as *mut c_void);
        if !err.is_null() {
            libc::free(err as *mut c_void);
        }
        let _ = crate::stream::shared_channel_fail(handle, &e.to_string());
        return;
    }
    if !err.is_null() {
        libc::free(err as *mut c_void);
        let _ = crate::stream::shared_channel_fail(
            handle, "the process parsing this stream stopped before it finished",
        );
        return;
    }
    let mut perr: *mut c_char = ptr::null_mut();
    let msg = crate::packet_ffi::get_morloc_data_packet_error_message(result, &mut perr);
    if !perr.is_null() {
        libc::free(perr as *mut c_void);
    }
    if msg.is_null() {
        let _ = crate::stream::shared_channel_ended(handle);
    } else {
        let text = CStr::from_ptr(msg).to_string_lossy().into_owned();
        libc::free(msg as *mut c_void);
        let _ = if crate::packet_ffi::morloc_packet_is_conversion_failure(result) {
            crate::stream::shared_channel_unconverted(handle, &text)
        } else {
            crate::stream::shared_channel_fail(handle, &text)
        };
    }
    crate::packet_ffi::release_received_packet(result);
}

pub(crate) unsafe fn send_packet_to_foreign_server(
    client_fd: i32,
    packet: *mut u8,
    errmsg: *mut *mut c_char,
) -> usize {
    send_reply_to_foreign_server(client_fd, packet, None, errmsg)
}

/// Send a dispatch's reply, running `release` once the reply holds the
/// caller's own reference to its value and before any of it is sent. A pool
/// passes the release of everything the dispatch still holds: a caller that
/// has its value can ask for the next one at once, and if that request is
/// answered while this dispatch still holds the previous value, both are in
/// memory together. `release` runs whether or not the send succeeds.
pub(crate) unsafe fn send_reply_to_foreign_server(
    client_fd: i32,
    packet: *mut u8,
    release: Option<unsafe extern "C" fn()>,
    errmsg: *mut *mut c_char,
) -> usize {
    refuse_a_reply_from_a_fork(client_fd);
    clear_errmsg(errmsg);
    // LIFE-5: the dispatch's own value is released as usual and not sent.
    let substitute = substitute_reply(Caller::Socket(client_fd), packet);
    if let Some(p) = substitute {
        // NET-7: the substitute answers the keep request the reply did.
        use morloc_runtime_types::packet::PKT_MODE_OFF;
        std::ptr::copy_nonoverlapping(packet.add(PKT_MODE_OFF), p.add(PKT_MODE_OFF), 2);
    }
    let keep = reply_keeps(client_fd);
    let sent = send_reply_packet(client_fd, substitute.unwrap_or(packet), release, keep, errmsg);
    if let Some(p) = substitute {
        libc::free(p as *mut c_void);
    }
    // NET-9: held only once the whole reply saying so is out.
    if keep && sent > 0 {
        note_replied_kept(client_fd);
    }
    sent
}

unsafe fn send_reply_packet(
    client_fd: i32,
    packet: *mut u8,
    release: Option<unsafe extern "C" fn()>,
    keep: bool,
    errmsg: *mut *mut c_char,
) -> usize {
    let mut err: *mut c_char = ptr::null_mut();
    let size = crate::packet_ffi::morloc_packet_size(packet, &mut err);
    if !err.is_null() {
        if let Some(f) = release { f(); }
        *errmsg = err;
        return 0;
    }

    // The result carries its own reference from here, taken before the packet
    // leaves this process. See `donate_packet_reference`.
    let donated = crate::packet_ffi::donate_packet_reference(packet);
    if let Some(f) = release { f(); }
    if let Err(e) = donated {
        set_errmsg(errmsg, &e);
        return 0;
    }

    if send_request(client_fd, packet, size, keep).is_err() {
        // Nobody received the packet, so nobody will release the reference
        // taken for its recipient.
        crate::packet_ffi::revoke_packet_reference(packet);
        set_errmsg(errmsg, &MorlocError::Ipc(format!(
            "Failed to send over client {}", client_fd
        )));
        return 0;
    }

    size
}

/// What a wait on a listening socket, and on descriptors watched beside
/// it, saw.
pub(crate) enum Accepted {
    /// A connection to serve.
    Client(i32),
    /// The watched descriptor at this index is readable or has hung up.
    Watched(usize),
    /// Nothing to act on: the wait timed out or was interrupted, or a
    /// readiness ping was answered here.
    Nothing,
}

/// Wait up to `timeout_us` (none if 0) for a connection on `server_fd` or
/// for one of `watch` to become readable, and accept the connection.
pub(crate) unsafe fn accept_or_watch(server_fd: i32, timeout_us: i32, watch: &[i32]) -> Result<Accepted, MorlocError> {
    // poll() instead of pselect/FD_SET so any fd value is accepted (an fd_set
    // caps at FD_SETSIZE=1024).
    let mut pfds: Vec<libc::pollfd> = std::iter::once(server_fd)
        .chain(watch.iter().copied())
        .map(|fd| libc::pollfd { fd, events: libc::POLLIN, revents: 0 })
        .collect();

    let mut ts: libc::timespec = std::mem::zeroed();
    let timeout_ptr = if timeout_us > 0 {
        ts.tv_sec = (timeout_us / 1000000) as i64;
        ts.tv_nsec = ((timeout_us % 1000000) * 1000) as i64;
        &ts as *const libc::timespec
    } else {
        ptr::null()
    };

    let ready = poll_wait(pfds.as_mut_ptr(), pfds.len() as libc::nfds_t, timeout_ptr);
    if ready < 0 {
        if crate::utility::errno_val() == libc::EINTR {
            return Ok(Accepted::Nothing);
        }
        return Err(MorlocError::Ipc("poll error".into()));
    }
    if ready == 0 {
        return Ok(Accepted::Nothing);
    }
    if let Some(i) = pfds[1..].iter().position(|p| pfd_ready(p)) {
        return Ok(Accepted::Watched(i));
    }
    if pfds[0].revents & libc::POLLIN == 0 {
        return Ok(Accepted::Nothing);
    }
    let selected_fd = morloc_runtime_types::fd::accept_nonblocking(server_fd);
    if selected_fd < 0 {
        if out_of_descriptors() {
            std::thread::sleep(std::time::Duration::from_millis(50));
        }
        return Ok(Accepted::Nothing);
    }
    if trace_close_enabled() {
        eprintln!("[MLC_IPC] pid={} accept fd={}", libc::getpid(), selected_fd);
    }
    crate::utility::set_nosigpipe(selected_fd);

    // Short-circuit readiness pings here (see try_answer_ping) so they
    // never wait on a possibly-initializing worker. Peeking costs one
    // extra recv per accept, so only do it during startup: readiness
    // pings always precede the first real call, so once a non-ping
    // request is seen the peek is disabled and steady-state calls pay
    // nothing (a later recovery ping falls through to a now-warm worker,
    // with the pool-side silent-pong-drop as backstop).
    if PING_PEEK_ACTIVE.load(std::sync::atomic::Ordering::Relaxed) {
        match try_answer_ping(selected_fd) {
            PingPeek::Answered => return Ok(Accepted::Nothing),
            PingPeek::NotPing => {
                PING_PEEK_ACTIVE.store(false, std::sync::atomic::Ordering::Relaxed);
            }
            PingPeek::Unknown => {}
        }
    }
    Ok(Accepted::Client(selected_fd))
}

#[cfg(test)]
mod tests {
    use super::*;

    // send_all must deliver every byte of a payload larger than the socket
    // send buffer even when the sending fd is non-blocking -- the exact macOS
    // condition (BSD accept inherits O_NONBLOCK) that made the old bare
    // `bytes_sent <= 0` send loop truncate a packet and close the socket
    // mid-message ("Connection closed early"). A slow reader forces the send
    // buffer to fill, so send() returns EAGAIN part-way and send_all must poll
    // for writability and resume rather than bail.
    #[test]
    fn send_all_completes_across_eagain_on_nonblocking_socket() {
        unsafe {
            let mut fds = [0i32; 2];
            assert_eq!(
                morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds.as_mut_ptr()),
                0
            );
            let (send_fd, recv_fd) = (fds[0], fds[1]);

            // Shrink both buffers so a modest payload overflows the pipe and
            // forces EAGAIN, then make the sender non-blocking.
            let small: libc::c_int = 4096;
            libc::setsockopt(
                send_fd,
                libc::SOL_SOCKET,
                libc::SO_SNDBUF,
                &small as *const _ as *const c_void,
                std::mem::size_of::<libc::c_int>() as libc::socklen_t,
            );
            libc::setsockopt(
                recv_fd,
                libc::SOL_SOCKET,
                libc::SO_RCVBUF,
                &small as *const _ as *const c_void,
                std::mem::size_of::<libc::c_int>() as libc::socklen_t,
            );
            let flags = libc::fcntl(send_fd, libc::F_GETFL, 0);
            libc::fcntl(send_fd, libc::F_SETFL, flags | libc::O_NONBLOCK);

            const N: usize = 1 << 20; // 1 MiB, far exceeds the 4 KiB buffer
            let payload: Vec<u8> = (0..N).map(|i| (i & 0xff) as u8).collect();

            // Slow reader on another thread: drains in small chunks with brief
            // pauses so the sender's buffer genuinely fills (yields EAGAIN).
            let reader = std::thread::spawn(move || {
                let mut got = vec![0u8; N];
                let mut total = 0usize;
                while total < N {
                    let n = libc::recv(
                        recv_fd,
                        got.as_mut_ptr().add(total) as *mut c_void,
                        (N - total).min(1024),
                        0,
                    );
                    if n > 0 {
                        total += n as usize;
                    } else if n == 0 {
                        break;
                    }
                    std::thread::yield_now();
                }
                libc::close(recv_fd);
                (got, total)
            });

            let ok = send_all(send_fd, payload.as_ptr(), N);
            libc::close(send_fd);
            let (got, total) = reader.join().unwrap();

            assert!(ok, "send_all reported failure on a non-blocking socket");
            assert_eq!(total, N, "reader did not receive the whole payload");
            assert_eq!(got, payload, "payload corrupted in transit");
        }
    }

    // The accept loop must answer a readiness ping itself (echo the pong) so a
    // still-initializing worker never sees it, and must leave a non-ping request
    // fully intact (MSG_PEEK does not consume) for the worker to read.
    #[test]
    fn try_answer_ping_handles_ping_and_leaves_calls_intact() {
        unsafe {
            // -- ping: answered in-loop, pong echoed back --
            let mut fds = [0i32; 2];
            assert_eq!(
                morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds.as_mut_ptr()),
                0
            );
            let (peer, server) = (fds[0], fds[1]);
            let ping = morloc_runtime_types::packet::PacketHeader::ping().to_bytes();
            assert_eq!(send_all(peer, ping.as_ptr(), PKT_HEADER_SIZE), true);

            assert!(
                matches!(try_answer_ping(server), PingPeek::Answered),
                "ping was not answered by the accept loop"
            );

            let mut pong = [0u8; PKT_HEADER_SIZE];
            let n = libc::recv(peer, pong.as_mut_ptr() as *mut c_void, PKT_HEADER_SIZE, 0);
            assert_eq!(n, PKT_HEADER_SIZE as isize, "no pong echoed back");
            let mut e: *mut c_char = ptr::null_mut();
            assert!(crate::packet_ffi::packet_is_ping(pong.as_ptr(), &mut e));
            if !e.is_null() { libc::free(e as *mut c_void); }
            libc::close(peer);

            // -- non-ping: not consumed, left for the worker --
            let mut fds2 = [0i32; 2];
            assert_eq!(
                morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds2.as_mut_ptr()),
                0
            );
            let (peer2, server2) = (fds2[0], fds2[1]);
            // 32 bytes that are not a valid morloc ping header.
            let junk = [0x7fu8; PKT_HEADER_SIZE];
            assert_eq!(send_all(peer2, junk.as_ptr(), PKT_HEADER_SIZE), true);

            assert!(
                matches!(try_answer_ping(server2), PingPeek::NotPing),
                "non-ping request was wrongly treated as a ping"
            );
            // The bytes must still be readable (MSG_PEEK did not consume them).
            let mut got = [0u8; PKT_HEADER_SIZE];
            let n2 = libc::recv(server2, got.as_mut_ptr() as *mut c_void, PKT_HEADER_SIZE, 0);
            assert_eq!(n2, PKT_HEADER_SIZE as isize, "non-ping payload was consumed by try_answer_ping");
            assert_eq!(got, junk, "non-ping payload was altered");
            libc::close(peer2);
            libc::close(server2);
        }
    }

    // A malformed 32-byte "ping" (valid magic + PING command type but a nonzero
    // length) must NOT be answered from the accept loop: return_ping would read
    // 32+length bytes past the 32-byte peek buffer. It must be classified NotPing
    // and left intact for a worker to read the full packet off the socket.
    #[test]
    fn try_answer_ping_rejects_oversized_ping_header() {
        unsafe {
            let mut fds = [0i32; 2];
            assert_eq!(
                morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds.as_mut_ptr()),
                0
            );
            let (peer, server) = (fds[0], fds[1]);
            // Start from a genuine ping header, then forge a nonzero length so
            // morloc_packet_size(hdr) != 32.
            let mut hdr = morloc_runtime_types::packet::PacketHeader::ping().to_bytes();
            // PacketHeader length is the last 4 bytes (see morloc_packet_size =
            // 32 + offset + length); set a large length to force the over-read.
            hdr[28] = 0x00; hdr[29] = 0x10; hdr[30] = 0x00; hdr[31] = 0x00;
            let mut e: *mut c_char = ptr::null_mut();
            // Only run the assertion if this still parses as a ping by type;
            // otherwise the guard is trivially satisfied via the is_ping path.
            let looks_ping = crate::packet_ffi::packet_is_ping(hdr.as_ptr(), &mut e);
            if !e.is_null() { libc::free(e as *mut c_void); e = ptr::null_mut(); }
            let sz = crate::packet_ffi::morloc_packet_size(hdr.as_ptr(), &mut e);
            if !e.is_null() { libc::free(e as *mut c_void); }
            assert_eq!(send_all(peer, hdr.as_ptr(), PKT_HEADER_SIZE), true);
            let outcome = try_answer_ping(server);
            if looks_ping && sz != PKT_HEADER_SIZE {
                assert!(
                    matches!(outcome, PingPeek::NotPing),
                    "oversized ping header must be handed to a worker, not answered"
                );
            }
            libc::close(peer);
            libc::close(server);
        }
    }
}

#[cfg(test)]
mod dispatch_fork_tests {
    use super::*;

    // A pool's accept loop learns of a watched descriptor's end, such as
    // the nexus's lifeline, without a thread of its own blocked on it.
    #[test]
    fn an_accept_wait_reports_a_watched_descriptor_that_ended() {
        let (server, _path, _dir) = listening_socket();
        // A shutdown reaches the other end even when concurrent tests' forked
        // children hold copies of this descriptor; a close would not.
        let mut p = [0 as libc::c_int; 2];
        assert_eq!(unsafe { morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, p.as_mut_ptr()) }, 0);
        let quiet = unsafe { accept_or_watch(server, 20_000, &[p[0]]) }.unwrap();
        unsafe { libc::shutdown(p[1], libc::SHUT_WR) };
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        let ended = loop {
            let got = unsafe { accept_or_watch(server, 1_000_000, &[p[0]]) }.unwrap();
            if !matches!(got, Accepted::Nothing) || std::time::Instant::now() > deadline {
                break got;
            }
        };
        unsafe {
            libc::close(p[0]);
            libc::close(p[1]);
            libc::close(server);
        }
        assert!(matches!(quiet, Accepted::Nothing), "a live descriptor was reported");
        assert!(matches!(ended, Accepted::Watched(0)), "the ended descriptor was not reported");
    }

    fn listening_socket() -> (i32, std::ffi::CString, crate::test_support::TempDir) {
        let dir = crate::test_support::TempDir::new("mlc_peer");
        let path = dir.join("s");
        let c = std::ffi::CString::new(path.to_str().unwrap()).unwrap();
        let fd = unsafe { morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0) };
        let mut addr: libc::sockaddr_un = unsafe { std::mem::zeroed() };
        addr.sun_family = libc::AF_UNIX as libc::sa_family_t;
        for (d, b) in addr.sun_path.iter_mut().zip(c.as_bytes()) {
            *d = *b as c_char;
        }
        let len = std::mem::size_of::<libc::sockaddr_un>() as libc::socklen_t;
        assert_eq!(unsafe { libc::bind(fd, &addr as *const _ as *const libc::sockaddr, len) }, 0);
        assert_eq!(unsafe { libc::listen(fd, 4) }, 0);
        (fd, c, dir)
    }

    // A child that connects `fd`, made by the caller, to `path`, then runs
    // `then`; only async-signal-safe calls follow the fork.
    unsafe fn connecting_child(path: &std::ffi::CStr, fd: i32, then: impl FnOnce(i32)) -> libc::pid_t {
        assert!(fd >= 0);
        let mut addr: libc::sockaddr_un = std::mem::zeroed();
        addr.sun_family = libc::AF_UNIX as libc::sa_family_t;
        for (d, b) in addr.sun_path.iter_mut().zip(path.to_bytes()) {
            *d = *b as c_char;
        }
        let pid = libc::fork();
        if pid == 0 {
            let len = std::mem::size_of::<libc::sockaddr_un>() as libc::socklen_t;
            if libc::connect(fd, &addr as *const _ as *const libc::sockaddr, len) != 0 {
                libc::_exit(2);
            }
            then(fd);
            libc::_exit(0);
        }
        assert!(pid > 0, "fork failed");
        pid
    }

    fn big_buffer() -> Vec<u8> {
        vec![7u8; 8 << 20]
    }

    #[test]
    fn a_reply_to_a_stopped_reader_waits_until_it_resumes() {
        let (listener, path, _dir) = listening_socket();
        let client = unsafe { morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0) };
        let want = big_buffer().len();
        let child = unsafe {
            connecting_child(&path, client, |fd| {
                libc::raise(libc::SIGSTOP);
                let mut buf = vec![0u8; 1 << 16];
                let mut got = 0usize;
                loop {
                    let n = libc::read(fd, buf.as_mut_ptr() as *mut c_void, buf.len());
                    if n <= 0 {
                        break;
                    }
                    got += n as usize;
                }
                libc::_exit(if got == want { 0 } else { 3 });
            })
        };
        unsafe { libc::close(client) };
        let conn = unsafe { morloc_runtime_types::fd::accept(listener, ptr::null_mut(), ptr::null_mut()) };
        assert!(conn >= 0);
        unsafe { libc::fcntl(conn, libc::F_SETFL, libc::O_NONBLOCK) };
        let mut status = 0;
        assert_eq!(unsafe { libc::waitpid(child, &mut status, libc::WUNTRACED) }, child);
        let resumer = std::thread::spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(2500));
            crate::signal_test_child(child, libc::SIGCONT);
        });
        SEND_STALL_LIMIT.with(|l| l.set(Some(std::time::Duration::from_millis(1000))));
        let buf = big_buffer();
        let sent = unsafe { send_all(conn, buf.as_ptr(), buf.len()) };
        SEND_STALL_LIMIT.with(|l| l.set(None));
        unsafe { libc::close(conn) };
        resumer.join().unwrap();
        assert_eq!(unsafe { libc::waitpid(child, &mut status, 0) }, child);
        unsafe { libc::close(listener) };
        assert!(sent, "a stopped reader is alive, so the send waits for it");
        assert!(libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 0, "the reader got every byte: {status}");
    }

    /// A pipe whose read end a child waits on until the test closes the
    /// write end (or 30 s pass, since concurrent tests' children may hold
    /// copies of it).
    fn hold_pipe() -> [libc::c_int; 2] {
        let mut p = [0 as libc::c_int; 2];
        assert_eq!(unsafe { morloc_runtime_types::fd::pipe(p.as_mut_ptr()) }, 0);
        p
    }

    /// In a forked child: fork a grandchild that keeps this process's
    /// descriptors open until `hold` is released, then return.
    unsafe fn leave_a_holder(hold: &[libc::c_int; 2]) {
        let grandchild = libc::fork();
        if grandchild == 0 {
            libc::close(hold[1]);
            let mut pfd = libc::pollfd { fd: hold[0], events: libc::POLLIN, revents: 0 };
            libc::poll(&mut pfd, 1, 30_000);
            libc::_exit(0);
        }
        if grandchild < 0 {
            libc::_exit(5);
        }
    }

    #[test]
    fn a_reply_to_a_reader_that_died_ends_though_its_fd_lives_on() {
        let (listener, path, _dir) = listening_socket();
        let client = unsafe { morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0) };
        let hold = hold_pipe();
        let child = unsafe { connecting_child(&path, client, move |_| leave_a_holder(&hold)) };
        unsafe {
            libc::close(client);
            libc::close(hold[0]);
        }
        let mut status = 0;
        assert_eq!(unsafe { libc::waitpid(child, &mut status, 0) }, child);
        assert!(libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 0, "the child failed: {status}");
        let conn = unsafe { morloc_runtime_types::fd::accept(listener, ptr::null_mut(), ptr::null_mut()) };
        assert!(conn >= 0);
        unsafe { libc::fcntl(conn, libc::F_SETFL, libc::O_NONBLOCK) };
        let started = std::time::Instant::now();
        let buf = big_buffer();
        let sent = unsafe { send_all(conn, buf.as_ptr(), buf.len()) };
        let took = started.elapsed();
        unsafe {
            libc::close(hold[1]);
            libc::close(conn);
            libc::close(listener);
        }
        assert!(!sent, "the reader is gone");
        assert!(took < std::time::Duration::from_secs(5), "noticed within the liveness check: {took:?}");
    }

    #[test]
    fn a_request_whose_header_arrives_in_pieces_is_read_whole() {
        let (listener, path, _dir) = listening_socket();
        let client = unsafe { morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0) };
        let mut packet = crate::packet::PacketHeader::ping().to_bytes().to_vec();
        let payload = b"0123456789abcdef";
        let len = payload.len() as u64;
        packet[morloc_runtime_types::packet::PKT_HEADER_SIZE - 8..].copy_from_slice(&len.to_le_bytes());
        packet.extend_from_slice(payload);
        let sent = packet.clone();
        let child = unsafe {
            connecting_child(&path, client, move |fd| {
                libc::write(fd, sent.as_ptr() as *const c_void, 10);
                libc::usleep(200_000);
                libc::write(fd, sent[10..].as_ptr() as *const c_void, sent.len() - 10);
                libc::sleep(2);
            })
        };
        unsafe { libc::close(client) };
        let conn = unsafe { morloc_runtime_types::fd::accept(listener, ptr::null_mut(), ptr::null_mut()) };
        assert!(conn >= 0);
        let mut err: *mut c_char = ptr::null_mut();
        let got = unsafe { stream_from_client(conn, &mut err) };
        unsafe {
            crate::signal_test_child(child, libc::SIGKILL);
            libc::waitpid(child, ptr::null_mut(), 0);
            libc::close(conn);
            libc::close(listener);
        }
        assert!(err.is_null(), "{}", unsafe { CStr::from_ptr(err) }.to_string_lossy());
        let size = unsafe { crate::packet_ffi::morloc_packet_size(got, &mut err) };
        let bytes = unsafe { std::slice::from_raw_parts(got, size) }.to_vec();
        unsafe { libc::free(got as *mut c_void) };
        assert_eq!(bytes, packet);
    }

    #[test]
    fn a_caller_whose_callee_died_stops_waiting_though_the_fd_lives_on() {
        let dir = crate::test_support::TempDir::new("mlc_reply_gone");
        let path = dir.join("pipe");
        let cpath = std::ffi::CString::new(path.to_str().unwrap()).unwrap();
        // The callee makes its own listener: a caller names its callee by the
        // process that listened. Prepared here, as the child must not allocate.
        let mut addr: libc::sockaddr_un = unsafe { std::mem::zeroed() };
        addr.sun_family = libc::AF_UNIX as libc::sa_family_t;
        for (d, b) in addr.sun_path.iter_mut().zip(cpath.as_bytes()) {
            *d = *b as c_char;
        }
        let ready = hold_pipe();
        let hold = hold_pipe();
        let callee = unsafe { libc::fork() };
        assert!(callee >= 0, "fork failed");
        if callee == 0 {
            unsafe {
                let lfd = morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0);
                let len = std::mem::size_of::<libc::sockaddr_un>() as libc::socklen_t;
                if lfd < 0 || libc::bind(lfd, &addr as *const _ as *const libc::sockaddr, len) != 0 || libc::listen(lfd, 1) != 0 {
                    libc::_exit(2);
                }
                libc::write(ready[1], b"r".as_ptr() as *const c_void, 1);
                let conn = morloc_runtime_types::fd::accept(lfd, ptr::null_mut(), ptr::null_mut());
                if conn < 0 {
                    libc::_exit(2);
                }
                let mut header = [0u8; morloc_runtime_types::packet::PKT_HEADER_SIZE];
                let mut got = 0usize;
                while got < header.len() {
                    let n = libc::read(conn, header.as_mut_ptr().add(got) as *mut c_void, header.len() - got);
                    if n <= 0 {
                        break;
                    }
                    got += n as usize;
                }
                leave_a_holder(&hold);
                libc::_exit(0);
            }
        }
        unsafe {
            libc::close(hold[0]);
            libc::close(ready[1]);
        }
        let mut b = 0u8;
        assert_eq!(unsafe { libc::read(ready[0], &mut b as *mut u8 as *mut c_void, 1) }, 1, "the callee did not start");
        unsafe { libc::close(ready[0]) };
        let reaper = std::thread::spawn(move || unsafe { libc::waitpid(callee, ptr::null_mut(), 0) });
        let req = crate::packet::PacketHeader::ping().to_bytes();
        let started = std::time::Instant::now();
        let mut err: *mut c_char = ptr::null_mut();
        let reply = unsafe { send_and_receive_over_socket(cpath.as_ptr(), req.as_ptr(), &mut err) };
        let took = started.elapsed();
        reaper.join().unwrap();
        unsafe { libc::close(hold[1]) };
        assert!(!reply.is_null() && unsafe { (*(reply as *const crate::packet::PacketHeader)).is_peer_died() }, "the death was not reported");
        unsafe { libc::free(reply as *mut c_void) };
        assert!(took < std::time::Duration::from_secs(5), "the dead callee was noticed: {took:?}");
    }

    #[test]
    fn a_stopped_sender_keeps_its_request() {
        let (listener, path, _dir) = listening_socket();
        let ping = crate::packet::PacketHeader::ping().to_bytes();
        let client = unsafe { morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0) };
        let child = unsafe {
            connecting_child(&path, client, |fd| {
                libc::raise(libc::SIGSTOP);
                libc::write(fd, ping.as_ptr() as *const c_void, ping.len());
            })
        };
        unsafe { libc::close(client) };
        let conn = unsafe { morloc_runtime_types::fd::accept(listener, ptr::null_mut(), ptr::null_mut()) };
        assert!(conn >= 0);
        let resumer = std::thread::spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(2500));
            crate::signal_test_child(child, libc::SIGCONT);
        });
        let mut err: *mut c_char = ptr::null_mut();
        let request = unsafe { stream_from_client(conn, &mut err) };
        resumer.join().unwrap();
        let mut status = 0;
        unsafe { libc::waitpid(child, &mut status, 0) };
        assert!(err.is_null(), "{}", unsafe { CStr::from_ptr(err) }.to_string_lossy());
        assert!(!request.is_null());
        unsafe {
            libc::free(request as *mut c_void);
            libc::close(conn);
            libc::close(listener);
        }
    }

    #[test]
    fn a_sender_counts_as_alive_until_it_exits_in_either_identity() {
        let (listener, path, _dir) = listening_socket();
        let client = unsafe { morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0) };
        let child = unsafe {
            connecting_child(&path, client, |_| {
                libc::raise(libc::SIGSTOP);
            })
        };
        let conn = unsafe { morloc_runtime_types::fd::accept(listener, ptr::null_mut(), ptr::null_mut()) };
        assert!(conn >= 0);
        let mut status = 0;
        assert_eq!(unsafe { libc::waitpid(child, &mut status, libc::WUNTRACED) }, child);
        assert!(libc::WIFSTOPPED(status));
        let stamped = Peer::stamped(conn).unwrap();
        let deferred = Peer::deferred(conn);
        assert!(stamped.alive(), "a stopped sender is alive");
        if let Some(d) = &deferred {
            assert!(d.alive(), "a stopped sender is alive");
        }
        crate::signal_test_child(child, libc::SIGKILL);
        let mut info: libc::siginfo_t = unsafe { std::mem::zeroed() };
        assert_eq!(unsafe { libc::waitid(libc::P_PID, child as libc::id_t, &mut info, libc::WEXITED | libc::WNOWAIT) }, 0);
        assert!(!stamped.alive(), "an unreaped sender is gone");
        if let Some(d) = &deferred {
            assert!(!d.alive(), "an unreaped sender is gone");
        }
        assert_eq!(unsafe { libc::waitpid(child, &mut status, 0) }, child);
        assert!(!stamped.alive(), "a reaped sender is gone");
        if let Some(d) = &deferred {
            assert!(!d.alive(), "a reaped sender is gone");
        }
        unsafe {
            libc::close(client);
            libc::close(conn);
            libc::close(listener);
        }
    }

    #[test]
    fn a_request_whose_sender_is_gone_ends_though_its_fd_lives_on() {
        let (listener, path, _dir) = listening_socket();
        let client = unsafe { morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0) };
        let child = unsafe { connecting_child(&path, client, |_| {}) };
        let mut status = 0;
        assert_eq!(unsafe { libc::waitpid(child, &mut status, 0) }, child);
        assert!(libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 0, "the child could not connect: {status}");
        let conn = unsafe { morloc_runtime_types::fd::accept(listener, ptr::null_mut(), ptr::null_mut()) };
        assert!(conn >= 0);
        let (done, finished) = std::sync::mpsc::channel::<()>();
        let watchdog = std::thread::spawn(move || {
            if finished.recv_timeout(std::time::Duration::from_secs(10)).is_err() {
                unsafe { libc::shutdown(client, libc::SHUT_WR) };
            }
        });
        let began = std::time::Instant::now();
        let mut err: *mut c_char = ptr::null_mut();
        let request = unsafe { stream_from_client(conn, &mut err) };
        let waited = began.elapsed();
        let _ = done.send(());
        watchdog.join().unwrap();
        unsafe {
            libc::close(client);
            libc::close(conn);
            libc::close(listener);
        }
        assert!(request.is_null());
        assert!(!err.is_null());
        unsafe { libc::free(err as *mut c_void) };
        assert!(waited < std::time::Duration::from_secs(5), "waited {waited:?}");
    }

    #[test]
    fn a_failed_send_names_the_os_error() {
        let p = hold_pipe();
        let mut byte = 0u8;
        let mut parts = [libc::iovec { iov_base: &mut byte as *mut u8 as *mut c_void, iov_len: 1 }];
        let got = unsafe { send_parts(p[1], &mut parts) };
        unsafe {
            libc::close(p[0]);
            libc::close(p[1]);
        }
        let want = std::io::Error::from_raw_os_error(libc::ENOTSOCK).to_string();
        assert_eq!(got, Err(SendFail::Other(want)));
    }

    #[test]
    fn a_send_on_a_socket_with_no_peer_is_peer_closed() {
        let fd = unsafe { morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0) };
        assert!(fd >= 0);
        let mut byte = 0u8;
        let mut parts = [libc::iovec { iov_base: &mut byte as *mut u8 as *mut c_void, iov_len: 1 }];
        let got = unsafe { send_parts(fd, &mut parts) };
        unsafe { libc::close(fd) };
        let want = std::io::Error::from_raw_os_error(libc::ENOTCONN).to_string();
        assert_eq!(got, Err(SendFail::PeerClosed(want)));
    }

    fn drain(fd: i32) -> Vec<u8> {
        let mut out = Vec::new();
        let mut buf = [0u8; 4096];
        loop {
            let mut pfd = libc::pollfd { fd, events: libc::POLLIN, revents: 0 };
            if unsafe { libc::poll(&mut pfd, 1, 200) } <= 0 {
                return out;
            }
            let n = unsafe { libc::read(fd, buf.as_mut_ptr() as *mut c_void, buf.len()) };
            if n <= 0 {
                return out;
            }
            out.extend_from_slice(&buf[..n as usize]);
        }
    }

    unsafe fn send(fd: i32, msg: &std::ffi::CStr) {
        let mut err: *mut c_char = ptr::null_mut();
        let packet = crate::packet_ffi::make_fail_packet(msg.as_ptr());
        send_reply_to_foreign_server(fd, packet, None, &mut err);
        libc::free(packet as *mut c_void);
    }

    #[test]
    fn a_child_forked_during_a_dispatch_exits_instead_of_replying() {
        let mut sv = [0 as libc::c_int; 2];
        assert_eq!(unsafe { morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, sv.as_mut_ptr()) }, 0);
        let (server, peer) = (sv[0], sv[1]);
        unsafe { send(peer, c"request") };
        let mut err: *mut c_char = ptr::null_mut();
        let request = unsafe { stream_from_client(server, &mut err) };
        assert!(!request.is_null());
        unsafe { libc::free(request as *mut c_void) };
        let child = unsafe { libc::fork() };
        assert!(child >= 0);
        if child == 0 {
            unsafe { libc::alarm(5) };
            unsafe { send(server, c"from-the-child") };
            unsafe { libc::_exit(0) };
        }
        let mut status = 0;
        unsafe { libc::waitpid(child, &mut status, 0) };
        unsafe { send(server, c"from-the-parent") };
        unsafe { libc::close(server) };
        let got = drain(peer);
        unsafe { libc::close(peer) };
        let has = |needle: &[u8]| got.windows(needle.len()).any(|w| w == needle);
        assert!(!has(b"from-the-child"), "a child forked during a dispatch replied to its parent's request");
        // LIFE-5: a concurrent test's peer death may turn the parent's reply into a dead-peer packet.
        let mut err: *mut c_char = ptr::null_mut();
        let size = if got.len() < morloc_runtime_types::packet::PKT_HEADER_SIZE {
            0
        } else {
            unsafe { crate::packet_ffi::morloc_packet_size(got.as_ptr(), &mut err) }
        };
        assert!(err.is_null() && size > 0 && size == got.len(), "the peer did not get exactly the parent's reply: {} bytes", got.len());
        assert!(libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 1, "child status {status}");
    }
}

#[cfg(test)]
mod reply_tests {
    //! A pool's release of what a dispatch holds must be done before the
    //! caller can see the reply: a caller that already has its value can ask
    //! the same pool for the next one at once, and if that request is
    //! answered while the previous value is still held, both are in memory
    //! together.
    use super::*;
    use crate::cschema::CSchema;
    use crate::shm::AbsPtr;
    use std::cell::Cell;

    thread_local! {
        static HELD: Cell<AbsPtr> = const { Cell::new(ptr::null_mut()) };
        static PEER: Cell<i32> = const { Cell::new(-1) };
        static SEEN_COUNT: Cell<Option<u32>> = const { Cell::new(None) };
        static PEER_HAD_DATA: Cell<Option<bool>> = const { Cell::new(None) };
    }

    unsafe extern "C" fn release_dispatch() {
        let abs = HELD.with(|h| h.get());
        SEEN_COUNT.with(|c| c.set(crate::shm::reference_count(abs)));
        let peer = PEER.with(|p| p.get());
        if peer >= 0 {
            let mut pfd = libc::pollfd { fd: peer, events: libc::POLLIN, revents: 0 };
            PEER_HAD_DATA.with(|d| d.set(Some(libc::poll(&mut pfd, 1, 0) > 0)));
        }
        crate::shm::shfree(abs).expect("dispatch release");
    }

    unsafe fn rptr_packet(abs: AbsPtr) -> (*mut u8, *mut CSchema) {
        let rel = crate::shm::abs2rel(abs).expect("relptr");
        let cs = CSchema::from_root(&crate::test_support::root("u1"));
        let packet = crate::packet_ffi::make_standard_data_packet(rel, cs);
        assert!(!packet.is_null(), "expected an RPTR packet");
        (packet, cs)
    }

    #[test]
    fn the_dispatch_lets_go_before_the_caller_sees_the_reply() {
        let _shm = crate::own_test_registry();
        unsafe {
            let abs = crate::shm::shmalloc(64).expect("allocate");
            let (packet, cs) = rptr_packet(abs);
            let mut fds = [0i32; 2];
            assert_eq!(morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds.as_mut_ptr()), 0);
            HELD.with(|h| h.set(abs));
            PEER.with(|p| p.set(fds[1]));

            let mut err: *mut c_char = ptr::null_mut();
            let sent = send_reply_to_foreign_server(fds[0], packet, Some(release_dispatch), &mut err);
            assert!(err.is_null() && sent > 0, "the reply was not sent");

            assert_eq!(SEEN_COUNT.with(|c| c.get()), Some(2),
                "the release ran before the reply held the caller's reference");
            assert_eq!(PEER_HAD_DATA.with(|d| d.get()), Some(false),
                "the caller could see the reply before the dispatch let go");
            assert_eq!(crate::shm::reference_count(abs), Some(1),
                "the caller should hold the only reference");

            crate::shm::shfree(abs).expect("caller release");
            libc::close(fds[0]);
            libc::close(fds[1]);
            libc::free(packet as *mut c_void);
            CSchema::free(cs);
        }
    }

    #[test]
    fn a_reply_that_reaches_nobody_holds_nothing() {
        let _shm = crate::own_test_registry();
        unsafe {
            let abs = crate::shm::shmalloc(64).expect("allocate");
            let (packet, cs) = rptr_packet(abs);
            let mut fds = [0i32; 2];
            assert_eq!(morloc_runtime_types::fd::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds.as_mut_ptr()), 0);
            libc::close(fds[1]);
            crate::utility::set_nosigpipe(fds[0]);
            HELD.with(|h| h.set(abs));
            PEER.with(|p| p.set(-1));

            let mut err: *mut c_char = ptr::null_mut();
            let sent = send_reply_to_foreign_server(fds[0], packet, Some(release_dispatch), &mut err);
            assert_eq!(sent, 0);
            assert!(!err.is_null(), "a failed send must say so");
            libc::free(err as *mut c_void);
            assert_eq!(SEEN_COUNT.with(|c| c.get()), Some(2), "the release did not run");
            assert_eq!(crate::shm::reference_count(abs), Some(0),
                "a reply that reached nobody left a reference behind");

            libc::close(fds[0]);
            libc::free(packet as *mut c_void);
            CSchema::free(cs);
        }
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn close_socket(socket_id: i32) {
        super::close_socket(socket_id)
    }

    #[no_mangle]
    pub unsafe extern "C" fn close_daemon(daemon_ptr: *mut *mut LanguageDaemon) {
        super::close_daemon(daemon_ptr)
    }

    #[no_mangle]
    pub unsafe extern "C" fn stream_from_client(client_fd: i32, errmsg: *mut *mut c_char) -> *mut u8 {
        super::stream_from_client(client_fd, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_note_conversion_failure(message: *const c_char) -> bool {
        super::morloc_note_conversion_failure(if message.is_null() { b"" } else { CStr::from_ptr(message).to_bytes() })
    }

    #[no_mangle]
    pub extern "C" fn morloc_serves_request() -> bool {
        super::serves_a_request()
    }

    #[no_mangle]
    pub extern "C" fn morloc_quiet_conversions(quiet: bool) -> bool {
        super::morloc_quiet_conversions(quiet)
    }

    #[no_mangle]
    pub extern "C" fn morloc_exit_if_forked() {
        super::morloc_exit_if_forked()
    }

    /// FORK-17: called when a sourced call returns, with the generation it
    /// recorded on entry.
    #[no_mangle]
    pub extern "C" fn mlc_exit_if_forked_since(generation: u64) {
        super::exit_if_forked_since(generation)
    }

    /// FORK-17: a binding that found its own record of the call stale.
    #[no_mangle]
    pub extern "C" fn mlc_exit_forked() {
        super::exit_forked()
    }

    #[no_mangle]
    pub unsafe extern "C" fn send_and_receive_over_socket(socket_path: *const c_char, packet: *const u8, errmsg: *mut *mut c_char) -> *mut u8 {
        super::send_and_receive_over_socket(socket_path, packet, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_spawn(socket_path: *const c_char, mid: u32, args: *const *const u8, nargs: usize, handle: i64, errmsg: *mut *mut c_char) -> bool {
        super::mlc_spawn(socket_path, mid, args, nargs, handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn mlc_spawn_watched(socket_path: *const c_char, mid: u32, args: *const *const u8, nargs: usize, handle: i64, errmsg: *mut *mut c_char) -> bool {
        super::mlc_spawn_watched(socket_path, mid, args, nargs, handle, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn send_reply_to_foreign_server(client_fd: i32, packet: *mut u8, release: Option<unsafe extern "C" fn()>, errmsg: *mut *mut c_char) -> usize {
        super::send_reply_to_foreign_server(client_fd, packet, release, errmsg)
    }
}

#[cfg(test)]
mod reuse_tests {
    use super::*;
    use morloc_runtime_types::packet::{PacketHeader, MODE_KEEP, MODE_NOT_RUN, PKT_HEADER_SIZE, PKT_MODE_OFF};
    use std::io::{Read, Write};
    use std::os::unix::net::{UnixListener, UnixStream};
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::{Arc, Mutex};

    #[derive(Clone, Copy, PartialEq)]
    enum Callee {
        Keep,
        Close,
        DieAfterRead,
        // NET-7: answers with `return_ping` and closes, as the accept loop
        // answers a ping.
        Pong,
        // NET-7: keeps, then answers the next request on the connection
        // with a not-run notice and closes, as a fork worker revokes.
        Revoke,
        // NET-7: answers every request with a not-run notice.
        NotRun,
        // NET-11: on its first connection, writes a kept reply of this many
        // bytes and a revoke's notice in one write, waits until the next
        // request has arrived, and closes without reading it; later
        // connections keep.
        RevokeCoalesced(usize),
    }

    struct TestCallee {
        path: std::ffi::CString,
        dir: std::path::PathBuf,
        accepts: Arc<AtomicUsize>,
        runs: Arc<AtomicUsize>,
        eofs: Arc<AtomicUsize>,
        conns: Arc<Mutex<Vec<UnixStream>>>,
    }

    fn mode_of(header: &[u8]) -> u16 {
        u16::from_le_bytes([header[PKT_MODE_OFF], header[PKT_MODE_OFF + 1]])
    }

    fn callee(behaviour: Callee) -> TestCallee {
        use std::os::fd::AsRawFd;
        let dir = std::env::temp_dir().join(format!("mlc-reuse-{}-{:?}", std::process::id(), std::thread::current().id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        let sock = dir.join("pipe");
        let listener = UnixListener::bind(&sock).unwrap();
        let t = TestCallee {
            path: std::ffi::CString::new(sock.to_str().unwrap()).unwrap(),
            dir,
            accepts: Arc::new(AtomicUsize::new(0)),
            runs: Arc::new(AtomicUsize::new(0)),
            eofs: Arc::new(AtomicUsize::new(0)),
            conns: Arc::new(Mutex::new(Vec::new())),
        };
        let (accepts, runs, eofs, conns) = (t.accepts.clone(), t.runs.clone(), t.eofs.clone(), t.conns.clone());
        std::thread::spawn(move || {
            for conn in listener.incoming() {
                let Ok(mut conn) = conn else { return };
                accepts.fetch_add(1, Ordering::SeqCst);
                if !matches!(behaviour, Callee::Pong | Callee::RevokeCoalesced(_)) {
                    conns.lock().unwrap().push(conn.try_clone().unwrap());
                }
                let (runs, eofs) = (runs.clone(), eofs.clone());
                let first = accepts.load(Ordering::SeqCst) == 1;
                let mut served = 0;
                std::thread::spawn(move || loop {
                    let mut header = [0u8; PKT_HEADER_SIZE];
                    if conn.read_exact(&mut header).is_err() {
                        eofs.fetch_add(1, Ordering::SeqCst);
                        return;
                    }
                    if behaviour == Callee::NotRun || (behaviour == Callee::Revoke && served == 1) {
                        let mut notice = PacketHeader::ping().to_bytes();
                        notice[PKT_MODE_OFF..PKT_MODE_OFF + 2].copy_from_slice(&MODE_NOT_RUN.to_le_bytes());
                        let _ = conn.write_all(&notice);
                        return;
                    }
                    served += 1;
                    runs.fetch_add(1, Ordering::SeqCst);
                    if let (Callee::RevokeCoalesced(size), true) = (behaviour, first) {
                        let mut reply = PacketHeader::ping();
                        reply.length = (size - PKT_HEADER_SIZE) as u64;
                        let mut bytes = reply.to_bytes().to_vec();
                        bytes[PKT_MODE_OFF..PKT_MODE_OFF + 2].copy_from_slice(&MODE_KEEP.to_le_bytes());
                        bytes.resize(size, 0);
                        let mut notice = PacketHeader::ping().to_bytes();
                        notice[PKT_MODE_OFF..PKT_MODE_OFF + 2].copy_from_slice(&MODE_NOT_RUN.to_le_bytes());
                        bytes.extend_from_slice(&notice);
                        conn.write_all(&bytes).unwrap();
                        let mut peek = [0u8; PKT_HEADER_SIZE];
                        loop {
                            let n = unsafe {
                                libc::recv(conn.as_raw_fd(), peek.as_mut_ptr() as *mut c_void, PKT_HEADER_SIZE, libc::MSG_PEEK)
                            };
                            if n <= 0 || n as usize == PKT_HEADER_SIZE {
                                return;
                            }
                            std::thread::sleep(std::time::Duration::from_millis(1));
                        }
                    }
                    if behaviour == Callee::DieAfterRead {
                        let _ = conn.shutdown(std::net::Shutdown::Both);
                        return;
                    }
                    if behaviour == Callee::Pong {
                        let mut err: *mut c_char = ptr::null_mut();
                        let pong = unsafe { crate::packet_ffi::return_ping(header.as_ptr(), &mut err) };
                        assert!(!pong.is_null(), "return_ping refused a ping");
                        let _ = conn.write_all(unsafe { std::slice::from_raw_parts(pong, PKT_HEADER_SIZE) });
                        unsafe { libc::free(pong as *mut c_void) };
                        return;
                    }
                    let keep = matches!(behaviour, Callee::Keep | Callee::Revoke) && mode_of(&header) & MODE_KEEP != 0;
                    let mut reply = PacketHeader::ping().to_bytes();
                    if keep {
                        reply[PKT_MODE_OFF..PKT_MODE_OFF + 2].copy_from_slice(&MODE_KEEP.to_le_bytes());
                    }
                    if conn.write_all(&reply).is_err() || !keep {
                        return;
                    }
                });
            }
        });
        t
    }

    fn call(t: &TestCallee) -> Result<u16, String> {
        let req = PacketHeader::ping().to_bytes();
        let mut err: *mut c_char = ptr::null_mut();
        let reply = unsafe { send_and_receive_over_socket(t.path.as_ptr(), req.as_ptr(), &mut err) };
        if reply.is_null() {
            let m = unsafe { CStr::from_ptr(err) }.to_string_lossy().into_owned();
            unsafe { libc::free(err as *mut c_void) };
            return Err(m);
        }
        if unsafe { (*(reply as *const PacketHeader)).is_peer_died() } {
            unsafe { libc::free(reply as *mut c_void) };
            return Err("the callee died".into());
        }
        let mode = mode_of(unsafe { std::slice::from_raw_parts(reply, PKT_HEADER_SIZE) });
        unsafe { libc::free(reply as *mut c_void) };
        Ok(mode)
    }

    fn eventually(what: impl Fn() -> bool) -> bool {
        for _ in 0..100 {
            if what() {
                return true;
            }
            std::thread::sleep(std::time::Duration::from_millis(10));
        }
        what()
    }

    #[test]
    fn a_kept_connection_carries_the_next_calls() {
        let t = callee(Callee::Keep);
        for _ in 0..3 {
            assert_eq!(call(&t), Ok(0), "the keep bit never reaches the caller's caller");
        }
        assert_eq!(t.accepts.load(Ordering::SeqCst), 1);
        assert_eq!(t.runs.load(Ordering::SeqCst), 3);
        assert_eq!(cached_connections(), 1);
        drop_cached_connections();
        assert!(eventually(|| t.eofs.load(Ordering::SeqCst) == 1), "closing the cache ends the callee's wait");
        let _ = std::fs::remove_dir_all(&t.dir);
    }

    // NET-7: a pong keeps the connection only if the callee says so itself;
    // one that answers and closes is never reused.
    #[test]
    fn a_ping_answered_by_a_callee_that_closes_is_not_kept() {
        let t = callee(Callee::Pong);
        for _ in 0..3 {
            assert_eq!(call(&t), Ok(0));
            assert_eq!(cached_connections(), 0, "a pong from a closing callee was kept");
        }
        assert_eq!(t.accepts.load(Ordering::SeqCst), 3);
        let _ = std::fs::remove_dir_all(&t.dir);
    }

    #[test]
    fn a_callee_that_does_not_keep_gets_a_connection_per_call() {
        let t = callee(Callee::Close);
        for _ in 0..3 {
            assert_eq!(call(&t), Ok(0));
        }
        assert_eq!(t.accepts.load(Ordering::SeqCst), 3);
        assert_eq!(cached_connections(), 0);
        let _ = std::fs::remove_dir_all(&t.dir);
    }

    #[test]
    fn a_kept_connection_whose_callee_is_gone_is_retried_once_on_a_new_one() {
        let t = callee(Callee::Keep);
        assert_eq!(call(&t), Ok(0));
        for c in t.conns.lock().unwrap().drain(..) {
            c.shutdown(std::net::Shutdown::Both).unwrap();
        }
        assert!(eventually(|| t.eofs.load(Ordering::SeqCst) == 1));
        assert_eq!(call(&t), Ok(0));
        assert_eq!(t.accepts.load(Ordering::SeqCst), 2);
        assert_eq!(t.runs.load(Ordering::SeqCst), 2, "the request reached the callee once");
        drop_cached_connections();
        let _ = std::fs::remove_dir_all(&t.dir);
    }

    #[test]
    fn a_call_whose_callee_dies_after_reading_it_fails_without_a_retry() {
        let t = callee(Callee::DieAfterRead);
        assert!(call(&t).is_err());
        assert_eq!(t.runs.load(Ordering::SeqCst), 1, "the call ran once");
        assert_eq!(t.accepts.load(Ordering::SeqCst), 1, "and was not sent again");
        assert_eq!(cached_connections(), 0);
        let _ = std::fs::remove_dir_all(&t.dir);
    }

    #[test]
    fn a_forked_child_does_not_hold_its_parents_connections_open() {
        let t = callee(Callee::Keep);
        assert_eq!(call(&t), Ok(0));
        let child = unsafe { libc::fork() };
        assert!(child >= 0);
        if child == 0 {
            unsafe {
                libc::sleep(3);
                libc::_exit(0);
            }
        }
        drop_cached_connections();
        let freed = eventually(|| t.eofs.load(Ordering::SeqCst) == 1);
        unsafe {
            crate::signal_test_child(child, libc::SIGKILL);
            libc::waitpid(child, ptr::null_mut(), 0);
        }
        assert!(freed, "the callee saw the connection end while the child lived");
        let _ = std::fs::remove_dir_all(&t.dir);
    }

    #[test]
    fn a_not_run_reply_on_a_kept_connection_is_retried_once() {
        let t = callee(Callee::Revoke);
        assert_eq!(call(&t), Ok(0));
        assert_eq!(call(&t), Ok(0), "the revoked call was not retried");
        assert_eq!(t.accepts.load(Ordering::SeqCst), 2);
        assert_eq!(t.runs.load(Ordering::SeqCst), 2, "the call ran once");
        assert_eq!(cached_connections(), 1);
        drop_cached_connections();
        let _ = std::fs::remove_dir_all(&t.dir);
    }

    // NET-11: a revoke's notice read with the kept reply in front of it,
    // whole or in part, ends the connection, so the next call is not sent
    // on a connection whose callee will never read it.
    #[test]
    fn a_notice_read_behind_a_kept_reply_ends_the_connection() {
        let mut failed = Vec::new();
        for size in [PKT_HEADER_SIZE, 4064, 4065, 4095, 4096, 4097, 9000] {
            let t = callee(Callee::RevokeCoalesced(size));
            let got = (call(&t), call(&t), t.runs.load(Ordering::SeqCst), t.accepts.load(Ordering::SeqCst));
            if got != (Ok(0), Ok(0), 2, 2) {
                failed.push(format!("reply of {size} bytes: (first, second, runs, accepts) = {got:?}"));
            }
            drop_cached_connections();
            let _ = std::fs::remove_dir_all(&t.dir);
        }
        assert!(failed.is_empty(), "the call after a notice read behind a kept reply:\n{}", failed.join("\n"));
    }

    // NET-11: nothing follows a request, so one with bytes behind it is
    // refused, not run.
    #[test]
    fn a_request_with_bytes_behind_it_is_refused() {
        let (ours, theirs) = std::os::unix::net::UnixStream::pair().unwrap();
        let mut two = PacketHeader::ping().to_bytes().to_vec();
        two.extend_from_slice(&PacketHeader::ping().to_bytes());
        (&theirs).write_all(&two).unwrap();
        use std::os::fd::AsRawFd;
        let got = unsafe { read_request(ours.as_raw_fd()) };
        assert!(matches!(got, Err(ReadFailure::Io(_))), "a request with bytes behind it was read");
    }

    // NET-11: bytes queued before the peer's end closes are read before its
    // end of file, even when the peer left bytes of ours unread.
    #[test]
    fn queued_bytes_are_read_before_the_end_of_a_closed_peer() {
        let (ours, theirs) = std::os::unix::net::UnixStream::pair().unwrap();
        let mut notice = PacketHeader::ping().to_bytes();
        notice[PKT_MODE_OFF..PKT_MODE_OFF + 2].copy_from_slice(&MODE_NOT_RUN.to_le_bytes());
        (&theirs).write_all(&notice).unwrap();
        (&ours).write_all(&PacketHeader::ping().to_bytes()).unwrap();
        drop(theirs);
        use std::os::fd::AsRawFd;
        let got = unsafe { read_packet_raw(ours.as_raw_fd(), Wait::Forever, true) };
        let Ok(read) = got else { panic!("the queued notice was not read before the reset") };
        assert!(unsafe { is_not_run(read.packet) });
        unsafe { libc::free(read.packet as *mut c_void) };
    }

    #[test]
    fn a_not_run_reply_on_a_fresh_connection_is_an_error() {
        let t = callee(Callee::NotRun);
        let got = call(&t);
        assert!(matches!(&got, Err(m) if m.contains("not-run")), "{got:?}");
        assert_eq!(t.accepts.load(Ordering::SeqCst), 1, "a fresh connection's notice was retried");
        assert_eq!(cached_connections(), 0);
        let _ = std::fs::remove_dir_all(&t.dir);
    }

    // NET-7: a request's keep bit is recorded and cleared as it is read.
    #[test]
    fn a_request_read_records_and_clears_its_keep_bit() {
        let (ours, theirs) = std::os::unix::net::UnixStream::pair().unwrap();
        let mut req = PacketHeader::ping().to_bytes();
        req[PKT_MODE_OFF..PKT_MODE_OFF + 2].copy_from_slice(&MODE_KEEP.to_le_bytes());
        (&theirs).write_all(&req).unwrap();
        use std::os::fd::AsRawFd;
        let fd = ours.as_raw_fd();
        let got = unsafe { read_request(fd) }.ok().unwrap();
        assert_eq!(mode_of(unsafe { std::slice::from_raw_parts(got, PKT_HEADER_SIZE) }), 0);
        unsafe { libc::free(got as *mut c_void) };
        assert!(request_asked_keep(fd));
        assert!(!take_replied_kept(fd), "nothing was replied");
        (&theirs).write_all(&PacketHeader::ping().to_bytes()).unwrap();
        let got = unsafe { read_request(fd) }.ok().unwrap();
        unsafe { libc::free(got as *mut c_void) };
        assert!(!request_asked_keep(fd), "the last request's ask carried over");
    }

    /// A request that fails to read on a held descriptor is not taken for
    /// the one before it, whose failures would then name its reply.
    #[test]
    fn a_request_that_fails_to_read_forgets_the_one_before() {
        let (ours, theirs) = std::os::unix::net::UnixStream::pair().unwrap();
        use std::os::fd::AsRawFd;
        let fd = ours.as_raw_fd();
        (&theirs).write_all(&PacketHeader::ping().to_bytes()).unwrap();
        let got = unsafe { read_request(fd) }.ok().unwrap();
        unsafe { libc::free(got as *mut c_void) };
        assert_eq!(REQUEST.with(|r| r.get().caller), Caller::Socket(fd));
        (&theirs).write_all(&[0u8; PKT_HEADER_SIZE]).unwrap();
        assert!(unsafe { read_request(fd) }.is_err(), "a header with no magic was read");
        assert_eq!(REQUEST.with(|r| r.get().caller), Caller::Nobody, "the failed read kept the last request's descriptor");
        assert!(failure_since_request(Caller::Socket(fd)).is_none());
    }

    /// The dispatch's own failure says more than the note; a value it made
    /// after user code swallowed the failure is not sent.
    #[test]
    fn a_noted_conversion_failure_replaces_the_reply() {
        use crate::packet_ffi::{get_morloc_data_packet_error_message, make_fail_packet, morloc_packet_is_conversion_failure};
        let (ours, theirs) = std::os::unix::net::UnixStream::pair().unwrap();
        use std::os::fd::AsRawFd;
        let fd = ours.as_raw_fd();
        let request = || {
            (&theirs).write_all(&PacketHeader::ping().to_bytes()).unwrap();
            let got = unsafe { read_request(fd) }.ok().unwrap();
            unsafe { libc::free(got as *mut c_void) };
        };
        let text = |p: *mut u8| unsafe {
            let msg = get_morloc_data_packet_error_message(p, &mut ptr::null_mut());
            let t = CStr::from_ptr(msg).to_str().unwrap().to_string();
            assert!(morloc_packet_is_conversion_failure(p));
            libc::free(msg as *mut c_void);
            libc::free(p as *mut c_void);
            t
        };
        unsafe {
            let failed = make_fail_packet(c"too big\n  at f".as_ptr());
            let mut value = PacketHeader::ping().to_bytes();
            request();
            assert!(conversion_failure_since_request(Caller::Socket(fd), failed).is_none());
            morloc_note_conversion_failure(b"too big");
            assert_eq!(text(conversion_failure_since_request(Caller::Socket(fd), failed).unwrap()), "too big\n  at f");
            morloc_note_conversion_failure(b"too big");
            assert_eq!(text(conversion_failure_since_request(Caller::Socket(fd), value.as_mut_ptr()).unwrap()), "too big");
            morloc_note_conversion_failure(b"too big");
            request();
            assert!(conversion_failure_since_request(Caller::Socket(fd), value.as_mut_ptr()).is_none());
            assert!(!morloc_quiet_conversions(true));
            assert!(morloc_note_conversion_failure(b"too big"));
            assert!(morloc_quiet_conversions(false));
            assert!(conversion_failure_since_request(Caller::Socket(fd), value.as_mut_ptr()).is_none());
            count_conversion_failures().unwrap();
            request();
            assert_eq!(conversion_failed(), None);
            assert!(!conversion_may_have_failed());
            assert!(!std::thread::spawn(|| morloc_note_conversion_failure(b"too big")).join().unwrap());
            assert!(conversion_failed().is_some());
            std::thread::spawn(|| assert!(conversion_failed().is_none() && conversion_may_have_failed())).join().unwrap();
            let elsewhere = text(conversion_failure_since_request(Caller::Socket(fd), value.as_mut_ptr()).unwrap());
            assert_eq!(elsewhere, "a value could not be converted between languages");
            request();
            assert!(conversion_failure_since_request(Caller::Socket(fd), value.as_mut_ptr()).is_none());
            let child = libc::fork();
            if child == 0 {
                libc::_exit(i32::from(morloc_note_conversion_failure(b"too big")));
            }
            let mut status = 0;
            libc::waitpid(child, &mut status, 0);
            assert_eq!(status, 0);
            assert!(conversion_failure_since_request(Caller::Socket(fd), value.as_mut_ptr()).is_some());
            libc::free(failed as *mut c_void);
        }
    }

    #[test]
    fn the_keep_bit_is_cleared_from_a_reply() {
        let mut p = PacketHeader::ping().to_bytes();
        p[PKT_MODE_OFF..PKT_MODE_OFF + 2].copy_from_slice(&MODE_KEEP.to_le_bytes());
        assert!(unsafe { take_keep_bit(p.as_mut_ptr()) });
        assert_eq!(mode_of(&p), 0);
        assert!(!unsafe { take_keep_bit(p.as_mut_ptr()) });
    }
}

#[cfg(test)]
mod endpoint_tests {
    use super::*;
    use std::os::unix::net::UnixListener;

    #[test]
    fn a_pool_removes_only_the_socket_file_it_bound() {
        let dir = crate::test_support::TempDir::new("mlc_endpoint");
        let path = dir.join("pipe");
        let c = std::ffi::CString::new(path.to_str().unwrap()).unwrap();

        let ours = UnixListener::bind(&path).unwrap();
        let (hold, id) = hold_socket_file(c.as_ptr());
        drop(ours);
        std::fs::remove_file(&path).unwrap();
        let theirs = UnixListener::bind(&path).unwrap();
        unsafe { unlink_if_ours(c.as_ptr(), id.unwrap()) };
        assert!(path.exists(), "a file another pool bound at the path stays");
        if hold >= 0 {
            unsafe { libc::close(hold) };
        }

        let (hold, id) = hold_socket_file(c.as_ptr());
        unsafe { unlink_if_ours(c.as_ptr(), id.unwrap()) };
        assert!(!path.exists(), "the file this pool bound is removed");
        if hold >= 0 {
            unsafe { libc::close(hold) };
        }
        drop(theirs);
    }
}

#[cfg(test)]
mod forward_reply_tests {
    use super::*;

    // DAEMON-6, NET-5
    #[test]
    fn a_reply_that_takes_its_time_is_read_and_a_closed_peer_ends_the_wait() {
        use std::io::Write;
        use std::os::fd::AsRawFd;
        let (ours, theirs) = std::os::unix::net::UnixStream::pair().unwrap();
        let writer = std::thread::spawn(move || {
            let mut theirs = theirs;
            std::thread::sleep(std::time::Duration::from_millis(1200));
            theirs.write_all(&[0, 0, 0, 4]).unwrap();
            std::thread::sleep(std::time::Duration::from_millis(100));
            theirs.write_all(b"abcd").unwrap();
            theirs
        });
        let got = unsafe { recv_frame(ours.as_raw_fd()) };
        assert_eq!(got.as_deref(), Ok(&b"abcd"[..]));
        drop(writer.join().unwrap());
        assert!(unsafe { recv_frame(ours.as_raw_fd()) }.is_err());
    }
}

