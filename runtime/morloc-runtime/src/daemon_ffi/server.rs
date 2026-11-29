use super::*;

/// Remote connections that may wait for a worker, per worker.
const REMOTE_QUEUE_PER_WORKER: usize = 4;

// NET-3: answered without reading and without blocking the accept loop.
unsafe fn refuse_busy(job: DaemonJob) {
    if job.conn_type == 2 {
        use morloc_runtime_types::net_limits::BUSY_BODY;
        let mut reply = crate::http_ffi::response_head(503, "application/json", BUSY_BODY.len(), "").into_bytes();
        reply.extend_from_slice(BUSY_BODY);
        morloc_runtime_types::net_limits::refuse_busy(std::os::fd::FromRawFd::from_raw_fd(job.client_fd), &reply);
    } else {
        libc::close(job.client_fd);
    }
}

#[derive(Clone, Copy)]
pub(super) struct DaemonJob {
    pub(super) client_fd: i32,
    pub(super) conn_type: i32, // 0 = unix, 1 = tcp, 2 = http
}

struct JobQueue {
    jobs: VecDeque<DaemonJob>,
}

struct WorkerContext {
    queue: Mutex<JobQueue>,
    cond: Condvar,
    manifest: *mut c_void,
    sockets: *mut MorlocSocket,
    shm_basename: *const c_char,
}

// SAFETY: WorkerContext is shared between threads but all raw pointers
// within it point to read-only or thread-safe C data.
unsafe impl Send for WorkerContext {}
unsafe impl Sync for WorkerContext {}

fn set_socket_timeouts(fd: i32, timeout_sec: i32) {
    unsafe {
        let tv = libc::timeval {
            tv_sec: timeout_sec as _,
            tv_usec: 0,
        };
        libc::setsockopt(
            fd,
            libc::SOL_SOCKET,
            libc::SO_RCVTIMEO,
            &tv as *const libc::timeval as *const c_void,
            std::mem::size_of::<libc::timeval>() as libc::socklen_t,
        );
        libc::setsockopt(
            fd,
            libc::SOL_SOCKET,
            libc::SO_SNDTIMEO,
            &tv as *const libc::timeval as *const c_void,
            std::mem::size_of::<libc::timeval>() as libc::socklen_t,
        );
    }
}

const MAX_LISTENERS: usize = 3;

/// Read the port a TCP socket was bound to. Necessary when the caller
/// passed port 0 (bind ephemeral; OS picks the port). Returns None on
/// any getsockname or socket-family mismatch.
unsafe fn getsockname_port(fd: i32) -> Option<u16> {
    let mut addr: libc::sockaddr_in = std::mem::zeroed();
    let mut len = std::mem::size_of::<libc::sockaddr_in>() as libc::socklen_t;
    if libc::getsockname(
        fd,
        &mut addr as *mut libc::sockaddr_in as *mut libc::sockaddr,
        &mut len,
    ) < 0
    {
        return None;
    }
    if addr.sin_family != libc::AF_INET as libc::sa_family_t {
        return None;
    }
    Some(u16::from_be(addr.sin_port))
}

/// Render the port-file JSON and write it atomically (tmp + rename).
/// Always emits all three keys; missing listeners are null.
fn write_port_file_atomic(
    path: &str,
    http_port: Option<u16>,
    tcp_port: Option<u16>,
    unix_path: Option<&str>,
) -> std::io::Result<()> {
    use std::io::Write;
    let mut body = String::new();
    body.push('{');
    body.push_str("\"http\":");
    match http_port {
        Some(p) => body.push_str(&p.to_string()),
        None => body.push_str("null"),
    }
    body.push_str(",\"tcp\":");
    match tcp_port {
        Some(p) => body.push_str(&p.to_string()),
        None => body.push_str("null"),
    }
    body.push_str(",\"unix\":");
    match unix_path {
        Some(s) => morloc_runtime_types::json_text::push_json_string(&mut body, s),
        None => body.push_str("null"),
    }
    body.push('}');
    body.push('\n');

    let tmp = format!("{}.tmp.{}", path, std::process::id());
    {
        let mut f = std::fs::File::create(&tmp)?;
        f.write_all(body.as_bytes())?;
        f.sync_all()?;
    }
    std::fs::rename(&tmp, path)
}

pub(crate) unsafe fn daemon_run(
    config: *mut DaemonConfig,
    manifest: *mut crate::manifest_ffi::Manifest,
    sockets: *mut MorlocSocket,
    n_pools: usize,
    shm_basename: *const c_char,
) -> bool {
    // Widen the open-file ceiling: this process accepts and fans out to every
    // pool, so it can hold the most fds. poll() tolerates fds >= 1024 but only
    // if the soft limit permits them to exist.
    crate::utility::raise_nofile_limit();

    // Set globals
    *POOL_STATUS.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock()) = ((*config).pool_alive_fn, n_pools);
    let timeout = if (*config).eval_timeout > 0 {
        (*config).eval_timeout
    } else {
        30
    };
    G_EVAL_TIMEOUT.store(timeout, Ordering::Relaxed);
    G_DAEMON_OUTPUT_PACKET.store((*config).output_packet, Ordering::Relaxed);
    G_DAEMON_COMPRESSION.store((*config).compression_level, Ordering::Relaxed);

    // NET-4
    let bindings = match morloc_runtime_types::private_dir::runtime_dir() {
        Ok(dir) => dir.join("bindings"),
        Err(e) => {
            eprintln!("morloc-daemon: no private directory for bindings: {e}");
            return true;
        }
    };
    binding_store().get_or_insert_with(|| BindingStore::new(&bindings.to_string_lossy()));

    // Install signal handlers
    begin_serving();
    let handler: libc::sighandler_t =
        std::mem::transmute::<extern "C" fn(i32), libc::sighandler_t>(daemon_signal_handler_fn);
    libc::signal(libc::SIGTERM, handler);
    libc::signal(libc::SIGINT, handler);

    let mut fds = [libc::pollfd {
        fd: -1,
        events: 0,
        revents: 0,
    }; MAX_LISTENERS];
    let mut fd_types = [0i32; MAX_LISTENERS]; // 0=unix, 1=tcp, 2=http
    let mut nfds: usize = 0;

    // Bound listener metadata collected during bind, used to print one
    // stderr ready line per listener and to render the optional
    // --port-file JSON.
    let mut bound_unix_path: Option<String> = None;
    let mut bound_tcp_port: Option<u16> = None;
    let mut bound_http_port: Option<u16> = None;

    // Unix socket
    if !(*config).unix_socket_path.is_null() {
        let sock_fd = morloc_runtime_types::fd::socket(libc::AF_UNIX, libc::SOCK_STREAM, 0);
        if sock_fd < 0 {
            eprintln!("morloc-daemon: failed to create unix socket");
            return true;
        }
        let addr = match crate::utility::unix_socket_addr(CStr::from_ptr((*config).unix_socket_path).to_bytes()) {
            Ok(a) => a,
            Err(e) => {
                eprintln!("morloc-daemon: {}", e);
                libc::close(sock_fd);
                return true;
            }
        };
        // NET-6
        if let Err(e) = claim_and_bind(sock_fd, CStr::from_ptr((*config).unix_socket_path), &addr) {
            eprintln!("morloc-daemon: {e}");
            libc::close(sock_fd);
            return true;
        }
        libc::listen(sock_fd, libc::SOMAXCONN);
        record_endpoint(SOCKET_ENDPOINT, (*config).unix_socket_path);
        fds[nfds].fd = sock_fd;
        fds[nfds].events = libc::POLLIN as i16;
        fd_types[nfds] = 0;
        nfds += 1;
        let unix_path = CStr::from_ptr((*config).unix_socket_path)
            .to_string_lossy()
            .into_owned();
        eprintln!("morloc-daemon: listening on unix://{}", unix_path);
        bound_unix_path = Some(unix_path);
    }

    // TCP. Configured iff tcp_port >= 0. tcp_port == 0 means "bind
    // ephemeral; OS picks the port"; getsockname() reads it back.
    if (*config).tcp_port >= 0 {
        let requested = (*config).tcp_port as u16;
        let tcp_fd = morloc_runtime_types::fd::socket(libc::AF_INET, libc::SOCK_STREAM, 0);
        if tcp_fd < 0 {
            eprintln!("morloc-daemon: failed to create tcp socket");
            return true;
        }
        let opt: i32 = 1;
        libc::setsockopt(
            tcp_fd,
            libc::SOL_SOCKET,
            libc::SO_REUSEADDR,
            &opt as *const i32 as *const c_void,
            std::mem::size_of::<i32>() as libc::socklen_t,
        );
        let mut addr: libc::sockaddr_in = std::mem::zeroed();
        addr.sin_family = libc::AF_INET as libc::sa_family_t;
        addr.sin_addr.s_addr = u32::from_be(0x7f000001); // INADDR_LOOPBACK
        addr.sin_port = requested.to_be();
        if libc::bind(
            tcp_fd,
            &addr as *const libc::sockaddr_in as *const libc::sockaddr,
            std::mem::size_of::<libc::sockaddr_in>() as libc::socklen_t,
        ) < 0
        {
            eprintln!("morloc-daemon: failed to bind tcp port {}", requested);
            libc::close(tcp_fd);
            return true;
        }
        let actual = getsockname_port(tcp_fd).unwrap_or(requested);
        libc::listen(tcp_fd, libc::SOMAXCONN);
        fds[nfds].fd = tcp_fd;
        fds[nfds].events = libc::POLLIN as i16;
        fd_types[nfds] = 1;
        nfds += 1;
        eprintln!("morloc-daemon: listening on tcp://127.0.0.1:{}", actual);
        bound_tcp_port = Some(actual);
    }

    // HTTP. Same sentinel convention as TCP.
    if (*config).http_port >= 0 {
        let requested = (*config).http_port as u16;
        let http_fd = morloc_runtime_types::fd::socket(libc::AF_INET, libc::SOCK_STREAM, 0);
        if http_fd < 0 {
            eprintln!("morloc-daemon: failed to create http socket");
            return true;
        }
        let opt: i32 = 1;
        libc::setsockopt(
            http_fd,
            libc::SOL_SOCKET,
            libc::SO_REUSEADDR,
            &opt as *const i32 as *const c_void,
            std::mem::size_of::<i32>() as libc::socklen_t,
        );
        let mut addr: libc::sockaddr_in = std::mem::zeroed();
        addr.sin_family = libc::AF_INET as libc::sa_family_t;
        // NET-1
        let address = http_access().address;
        addr.sin_addr.s_addr = address.to_be();
        addr.sin_port = requested.to_be();
        if libc::bind(
            http_fd,
            &addr as *const libc::sockaddr_in as *const libc::sockaddr,
            std::mem::size_of::<libc::sockaddr_in>() as libc::socklen_t,
        ) < 0
        {
            eprintln!("morloc-daemon: failed to bind http port {}", requested);
            libc::close(http_fd);
            return true;
        }
        let actual = getsockname_port(http_fd).unwrap_or(requested);
        libc::listen(http_fd, libc::SOMAXCONN);
        fds[nfds].fd = http_fd;
        fds[nfds].events = libc::POLLIN as i16;
        fd_types[nfds] = 2;
        nfds += 1;
        eprintln!("morloc-daemon: listening on http://{}:{}", std::net::Ipv4Addr::from(address), actual);
        bound_http_port = Some(actual);
    }

    // Optional port-file output. Written atomically via rename so a
    // stat-waiting orchestrator never sees a partial file. Schema is
    // fixed: every key is always present; missing listeners are null.
    if !(*config).port_file_path.is_null() {
        let path = CStr::from_ptr((*config).port_file_path)
            .to_string_lossy()
            .into_owned();
        // NET-6
        match lock_beside(&path) {
            Err(LockRefused::Held(e)) => {
                eprintln!("morloc-daemon: {e}");
                return true;
            }
            Err(LockRefused::Unusable(e)) => eprintln!("morloc-daemon: failed to write port file {}: {}", path, e),
            Ok(lock) => match write_port_file_atomic(&path, bound_http_port, bound_tcp_port, bound_unix_path.as_deref()) {
                Ok(()) => {
                    record_endpoint(PORT_FILE_ENDPOINT, (*config).port_file_path);
                    lock.keep(PORT_FILE_ENDPOINT);
                }
                Err(e) => eprintln!("morloc-daemon: failed to write port file {}: {}", path, e),
            },
        }
    }

    if nfds == 0 {
        eprintln!("morloc-daemon: no listeners configured, exiting");
        return true;
    }

    // Start worker thread pool
    let ctx = Arc::new(WorkerContext {
        queue: Mutex::new(JobQueue {
            jobs: VecDeque::new(),
        }),
        cond: Condvar::new(),
        manifest: manifest as *mut c_void,
        sockets,
        shm_basename,
    });

    // DAEMON-16
    let n_workers = morloc_runtime_types::daemon_socket::daemon_workers(n_pools);
    let mut workers = Vec::with_capacity(n_workers);
    for _ in 0..n_workers {
        let ctx = Arc::clone(&ctx);
        workers.push(std::thread::spawn(move || {
            daemon_worker_fn(ctx);
        }));
    }

    // Main event loop
    while !SHUTDOWN_REQUESTED.load(Ordering::Relaxed) {
        let ready = libc::poll(fds.as_mut_ptr(), nfds as libc::nfds_t, 1000);
        if ready < 0 {
            if crate::utility::errno_val() == libc::EINTR {
                continue;
            }
            eprintln!("morloc-daemon: poll error");
            // DAEMON-6
            SHUTDOWN_REQUESTED.store(true, Ordering::SeqCst);
            break;
        }

        // Check and restart crashed pools
        if let Some(check_fn) = (*config).pool_check_fn {
            check_fn(sockets, n_pools);
        }

        if ready == 0 {
            continue;
        }

        for i in 0..nfds {
            if fds[i].revents & libc::POLLIN as i16 == 0 {
                continue;
            }
            let client_fd = morloc_runtime_types::fd::accept(fds[i].fd, ptr::null_mut(), ptr::null_mut());
            if client_fd < 0 {
                if crate::utility::errno_val() == libc::EINTR
                    || crate::utility::errno_val() == libc::EAGAIN
                {
                    continue;
                }
                if crate::ipc_ffi::out_of_descriptors() {
                    std::thread::sleep(std::time::Duration::from_millis(50));
                } else {
                    eprintln!("morloc-daemon: accept error");
                }
                continue;
            }
            crate::utility::set_nosigpipe(client_fd);
            set_socket_timeouts(client_fd, 30);

            let job = DaemonJob {
                client_fd,
                conn_type: fd_types[i],
            };
            let mut q = ctx.queue.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
            // NET-3
            if job.conn_type != 0 && q.jobs.iter().filter(|j| j.conn_type != 0).count() >= n_workers * REMOTE_QUEUE_PER_WORKER {
                drop(q);
                refuse_busy(job);
                continue;
            }
            q.jobs.push_back(job);
            ctx.cond.notify_one();
        }
    }

    // DAEMON-6: shutdown is bounded even if a worker holds a lock teardown needs.
    let emergency = (*config).emergency_exit_fn;
    let watchdog = std::thread::Builder::new().spawn(move || {
        let until = std::time::Instant::now() + SHUTDOWN_WATCHDOG;
        while std::time::Instant::now() < until && !SHUTDOWN_ESCALATED.load(Ordering::SeqCst) {
            std::thread::sleep(std::time::Duration::from_millis(50));
        }
        if !morloc_claim_exit() {
            return;
        }
        morloc_daemon_remove_endpoints();
        let code = if WORKER_PANICKED.load(Ordering::SeqCst) { morloc_runtime_types::panic::PANIC_EXIT_STATUS } else { 128 + libc::SIGTERM };
        match emergency {
            Some(exit) => exit(code),
            None => libc::_exit(code),
        }
    });
    if watchdog.is_err() {
        say("morloc-daemon: could not start the shutdown watchdog\n");
    }
    for i in 0..nfds {
        libc::close(fds[i].fd);
    }
    morloc_daemon_remove_endpoints();
    // DAEMON-6: a queued request is refused, never started.
    {
        let mut q = ctx.queue.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
        while let Some(job) = q.jobs.pop_front() {
            libc::close(job.client_fd);
        }
    }
    // DAEMON-6: a worker inside a call to a wedged pool returns only once
    // the pools are stopped.
    ctx.cond.notify_all();
    let workers = join_within(workers, SHUTDOWN_GRACE);
    let workers = if workers.is_empty() {
        workers
    } else {
        say(&format!(
            "morloc-daemon: {} request(s) still running {:?} after shutdown was requested; stopping the pools\n",
            workers.len(),
            SHUTDOWN_GRACE
        ));
        // DAEMON-6
        POOLS_STOPPED.store(true, Ordering::SeqCst);
        if let Some(stop) = (*config).stop_pools_fn {
            stop();
        }
        join_within(workers, SHUTDOWN_AFTER_STOP)
    };
    let all_returned = workers.is_empty();
    if !all_returned {
        say(&format!("morloc-daemon: {} worker(s) did not return; exiting without them\n", workers.len()));
    }

    all_returned
}

const SHUTDOWN_GRACE: std::time::Duration = std::time::Duration::from_secs(5);
const SHUTDOWN_AFTER_STOP: std::time::Duration = std::time::Duration::from_secs(2);
const SHUTDOWN_WATCHDOG: std::time::Duration = std::time::Duration::from_secs(30);

// DAEMON-6: no stdio lock, which a running worker may hold.
fn say(line: &str) {
    unsafe { libc::write(2, line.as_ptr() as *const c_void, line.len()) };
}

fn join_within(
    mut workers: Vec<std::thread::JoinHandle<()>>,
    limit: std::time::Duration,
) -> Vec<std::thread::JoinHandle<()>> {
    let began = std::time::Instant::now();
    loop {
        let (done, running): (Vec<_>, Vec<_>) = workers.into_iter().partition(|w| w.is_finished());
        for w in done {
            let _ = w.join();
        }
        if running.is_empty() || began.elapsed() >= limit {
            return running;
        }
        workers = running;
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
}

fn daemon_worker_fn(ctx: Arc<WorkerContext>) {
    loop {
        if SHUTDOWN_REQUESTED.load(Ordering::Relaxed) {
            break;
        }

        let job = {
            let mut q = ctx.queue.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
            loop {
                // DAEMON-6
                if SHUTDOWN_REQUESTED.load(Ordering::Relaxed) {
                    break None;
                }
                if let Some(job) = q.jobs.pop_front() {
                    break Some(job);
                }
                // Wait with timeout so we recheck shutdown
                let (guard, _timeout) = ctx
                    .cond
                    .wait_timeout(q, std::time::Duration::from_millis(100))
                    .unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
                q = guard;
            }
        };

        let job = match job {
            Some(j) => j,
            None => continue,
        };

        let panicked = serve_job(job, |fd| unsafe {
            if job.conn_type == 2 {
                handle_http_connection(fd, ctx.manifest, ctx.sockets, ctx.shm_basename);
            } else {
                handle_lp_connection(fd, job.conn_type == 1, ctx.manifest, ctx.sockets, ctx.shm_basename);
            }
        });
        if panicked {
            return;
        }
    }
}

// DAEMON-7: set once a worker panicked; the daemon then shuts down and
// exits as failed.
pub(super) static WORKER_PANICKED: AtomicBool = AtomicBool::new(false);

thread_local! {
    // DAEMON-7: this thread's request: whether its reply is a packet, and
    // whether any of a reply has been written.
    pub(super) static REPLY_IS_PACKET: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    static REPLY_STARTED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    pub(super) static REPLY_WITHOUT_BODY: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Whether the HTTP reply being written answers a `HEAD`, and so carries
/// headers only.
pub(crate) fn reply_without_body() -> bool {
    REPLY_WITHOUT_BODY.with(|r| r.get())
}

pub(crate) fn note_reply_started() {
    REPLY_STARTED.with(|r| r.set(true));
}

pub(super) fn begin_serving() {
    // DAEMON-7: a failure recorded before serving began still ends it.
    SHUTDOWN_REQUESTED.store(false, Ordering::SeqCst);
    if WORKER_PANICKED.load(Ordering::SeqCst) {
        SHUTDOWN_REQUESTED.store(true, Ordering::SeqCst);
    }
}

// DAEMON-7: a panic the nexus caught while serving the daemon.
pub(crate) fn morloc_daemon_fail() {
    WORKER_PANICKED.store(true, Ordering::SeqCst);
    SHUTDOWN_REQUESTED.store(true, Ordering::SeqCst);
}

pub(crate) fn morloc_daemon_worker_panicked() -> bool {
    WORKER_PANICKED.load(Ordering::SeqCst)
}

// DAEMON-7: the handler gets its own descriptor for the connection, so a
// panic at any point leaves this one open to answer on and close. Returns
// whether the handler panicked.
pub(super) fn serve_job(job: DaemonJob, handle: impl FnOnce(i32)) -> bool {
    let own = unsafe { libc::fcntl(job.client_fd, libc::F_DUPFD_CLOEXEC, 0) };
    if own < 0 {
        // DAEMON-7: no spare descriptor to serve guarded with; the client
        // reads end of file, an error in either protocol.
        say("morloc-daemon: out of file descriptors; closing a connection unserved\n");
        unsafe { libc::close(job.client_fd) };
        return false;
    }
    REPLY_IS_PACKET.with(|r| r.set(false));
    REPLY_STARTED.with(|r| r.set(false));
    // PANIC-2
    let outcome = morloc_runtime_types::panic::catch(|| handle(own));
    if outcome.is_ok() {
        unsafe { libc::close(job.client_fd) };
        return false;
    }
    say("morloc-daemon: a request handler panicked; shutting down\n");
    // DAEMON-7: a reply already begun is not followed by a second.
    if !REPLY_STARTED.with(|r| r.get()) {
        unsafe { answer_panicked_request(job) };
    }
    // DAEMON-7: ends the connection however the handler left its own
    // descriptor, which is never touched here: it may already be closed and
    // its number reused.
    unsafe {
        libc::shutdown(job.client_fd, libc::SHUT_RDWR);
        libc::close(job.client_fd);
    }
    WORKER_PANICKED.store(true, Ordering::SeqCst);
    SHUTDOWN_REQUESTED.store(true, Ordering::SeqCst);
    true
}

unsafe fn answer_panicked_request(job: DaemonJob) {
    let message = "the daemon failed while serving this request and is restarting";
    if job.conn_type != 2 && REPLY_IS_PACKET.with(|r| r.get()) {
        let fail = morloc_runtime_types::packet::make_fail_packet_bytes(message);
        let mut err: *mut c_char = ptr::null_mut();
        write_lp_message(job.client_fd, fail.as_ptr() as *const c_char, fail.len(), &mut err);
        if !err.is_null() {
            libc::free(err as *mut c_void);
        }
    } else if job.conn_type == 2 {
        let body = format!("{{\"status\":\"error\",\"class\":\"panic\",\"error\":\"{}\"}}", message);
        let ct = b"application/json\0";
        crate::http_ffi::write_response(
            job.client_fd,
            500,
            ct.as_ptr() as *const c_char,
            body.as_ptr() as *const c_char,
            body.len(),
        );
    } else {
        write_lp_error(job.client_fd, DAEMON_ERROR_INTERNAL, message);
    }
}

// Signal handler (must be async-signal-safe)
extern "C" fn daemon_signal_handler_fn(_sig: i32) {
    // PANIC-1
    morloc_runtime_types::panic::signal_frame(|| {
        // DAEMON-6: a second signal ends the shutdown at once.
        if SHUTDOWN_REQUESTED.swap(true, Ordering::SeqCst) {
            SHUTDOWN_ESCALATED.store(true, Ordering::SeqCst);
        }
    })
}
