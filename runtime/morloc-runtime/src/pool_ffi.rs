//! Pool server lifecycle: accept connections, dispatch packets, manage workers.
//! Replaces pool.c. Uses std::thread instead of raw pthreads for thread mode.

use std::ffi::{c_char, c_void, CStr};
use std::ptr;

use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, Condvar};

pub type PoolDispatchFn = unsafe extern "C" fn(
    mid: u32, args: *mut *const u8, nargs: usize, ctx: *mut c_void,
) -> *mut u8;

#[repr(C)]
pub struct PoolConfig {
    pub local_dispatch: PoolDispatchFn,
    pub remote_dispatch: PoolDispatchFn,
    pub dispatch_ctx: *mut c_void,
    /// Release what a dispatch still holds. Runs on the worker thread once
    /// the reply holds the caller's own reference to its value and before
    /// the reply is sent (see `send_reply_to_foreign_server`), or after the
    /// dispatch when there is no reply.
    pub release_dispatch: Option<unsafe extern "C" fn()>,
}

// SAFETY: PoolConfig contains function pointers and a *mut c_void dispatch_ctx.
// The function pointers are set once at startup and never mutated.
// dispatch_ctx points to language-runtime state protected by the runtime's
// own synchronization.
// The pool architecture guarantees dispatch_ctx is not concurrently mutated.
unsafe impl Send for PoolConfig {}
unsafe impl Sync for PoolConfig {}

static SHUTTING_DOWN: AtomicBool = AtomicBool::new(false);
// The write end of a pipe the accept loop watches, written by the SIGTERM
// handler so the loop wakes at once; -1 before the loop makes it.
static WAKE_FD: std::sync::atomic::AtomicI32 = std::sync::atomic::AtomicI32::new(-1);

extern "C" fn pool_sigterm_handler(_sig: i32) {
    // PANIC-1
    morloc_runtime_types::panic::signal_frame(|| {
        SHUTTING_DOWN.store(true, Ordering::Relaxed);
        let fd = WAKE_FD.load(Ordering::Relaxed);
        if fd >= 0 {
            let b = 1u8;
            // SAFETY: write is async-signal-safe; the pipe outlives the loop.
            unsafe { libc::write(fd, &b as *const u8 as *const c_void, 1) };
        }
    })
}

pub(crate) unsafe fn pool_dispatch_packet(
    packet: *const u8,
    local_dispatch: PoolDispatchFn,
    remote_dispatch: PoolDispatchFn,
    ctx: *mut c_void,
) -> *mut u8 {
    use crate::packet_ffi::make_fail_packet;
    use crate::packet_ffi::packet_is_ping;
    use crate::packet_ffi::return_ping;
    use crate::packet_ffi::packet_is_local_call;
    use crate::packet_ffi::packet_is_remote_call;
    use crate::packet_ffi::read_morloc_call_packet;
    use crate::packet_ffi::free_morloc_call;

    if packet.is_null() {
        return make_fail_packet(b"NULL packet in pool dispatch\0".as_ptr() as *const c_char);
    }

    let mut errmsg: *mut c_char = ptr::null_mut();

    if packet_is_ping(packet, &mut errmsg) {
        if !errmsg.is_null() { return fail_from_errmsg(errmsg); }
        let pong = return_ping(packet, &mut errmsg);
        if !errmsg.is_null() { return fail_from_errmsg(errmsg); }
        return pong;
    }
    if !errmsg.is_null() { return fail_from_errmsg(errmsg); }

    let is_local = packet_is_local_call(packet, &mut errmsg);
    if !errmsg.is_null() { return fail_from_errmsg(errmsg); }
    let is_remote = packet_is_remote_call(packet, &mut errmsg);
    if !errmsg.is_null() { return fail_from_errmsg(errmsg); }

    if is_local || is_remote {
        let call = read_morloc_call_packet(packet, &mut errmsg);
        if !errmsg.is_null() { return fail_from_errmsg(errmsg); }

        let mid = (*call).midx;
        let args = (*call).args as *const *const u8;
        let nargs = (*call).nargs;

        // Tag the dispatch so @tmpfile's registry can tell this call's files
        // from a concurrent call's. The previous id is restored rather than
        // cleared: pool_dispatch_packet can run under a daemon dispatch.
        let (temp_owner, prev_temp_owner) = crate::intrinsics::begin_dispatch();

        let dispatch_fn = if is_local { local_dispatch } else { remote_dispatch };
        let started = crate::fork_policy::generation();
        let result = dispatch_fn(mid, args.cast_mut(), nargs, ctx);
        // FORK-12: before anything of the worker's is touched.
        crate::ipc_ffi::exit_if_forked_since(started);

        free_morloc_call(call);

        // Remove any whole-form gather temp files this call left registered
        // (e.g. a handler that raised before its @close(path)). Success-path
        // temps are already gone via @close(path).
        crate::intrinsics::end_dispatch(temp_owner, prev_temp_owner);

        // Reclaim any stdio singleton (@stdout/@stderr/@stdin) this dispatch
        // left open -- e.g. an exception unwound past @close on a broken
        // pipe. Without this, the claim persists in the nexus-scoped SHM
        // registry and every later invocation fails "@stdout already open"
        // while the (daemon-mode) pool stays alive.
        crate::stream::pool_reclaim_stdio_after_dispatch();

        if result.is_null() {
            return make_fail_packet(b"dispatch callback returned NULL\0".as_ptr() as *const c_char);
        }
        return result;
    }

    make_fail_packet(b"Unexpected packet type in pool dispatch\0".as_ptr() as *const c_char)
}

unsafe fn fail_from_errmsg(errmsg: *mut c_char) -> *mut u8 {
    use crate::packet_ffi::make_fail_packet;
    let pkt = make_fail_packet(errmsg);
    libc::free(errmsg as *mut c_void);
    pkt
}

unsafe fn try_send_fail(client_fd: i32, msg: *const c_char) {
    use crate::packet_ffi::make_fail_packet;
    use crate::ipc_ffi::send_packet_to_foreign_server;
    let fail = make_fail_packet(if msg.is_null() { b"Unknown error\0".as_ptr() as *const c_char } else { msg });
    if !fail.is_null() {
        let mut err: *mut c_char = ptr::null_mut();
        send_packet_to_foreign_server(client_fd, fail, &mut err);
        libc::free(fail as *mut c_void);
        if !err.is_null() { libc::free(err as *mut c_void); }
    }
}

// Every count that decides whether to start a worker, kept under one mutex so
// that a job, a worker becoming free and a worker retiring are seen in a
// single order. A job that finds no worker able to take it starts one: a
// callback into a pool whose workers all wait on other pools therefore always
// finds a worker, and calls that arrive one after another never start a
// second.
struct QueueState {
    jobs: Vec<i32>,
    total: usize,
    // Waiting for a job.
    idle: usize,
    // Started, not yet waiting.
    starting: usize,
    // Replied, on the way back to wait: counted free from just before the
    // reply is sent, since the caller may send its next call the moment the
    // reply arrives.
    finishing: usize,
}

impl QueueState {
    fn free(&self) -> usize {
        self.idle + self.starting + self.finishing
    }
}

struct JobQueue {
    state: Mutex<QueueState>,
    cond: Condvar,
}

// What a worker was doing before it asks for a job; it stops being counted
// as such once it is counted idle.
#[derive(Clone, Copy)]
enum Arriving {
    Starting,
    Finishing,
    Other,
}

enum PopResult {
    Job(i32),
    Retire,
    Shutdown,
}

impl JobQueue {
    fn new() -> Self {
        JobQueue {
            state: Mutex::new(QueueState {
                jobs: Vec::new(),
                total: 1,
                idle: 0,
                starting: 1,
                finishing: 0,
            }),
            cond: Condvar::new(),
        }
    }

    fn push(&self, fd: i32) {
        let mut st = self.state.lock().unwrap();
        st.jobs.push(fd);
        self.cond.notify_one();
    }

    // When some queued job has no free worker to take it, count a worker as
    // starting and return true: the caller must start it.
    fn reserve_start(&self) -> bool {
        let mut st = self.state.lock().unwrap();
        if st.jobs.len() > st.free() {
            st.total += 1;
            st.starting += 1;
            true
        } else {
            false
        }
    }

    // A worker counted by `reserve_start` could not be started.
    fn start_failed(&self) {
        let mut st = self.state.lock().unwrap();
        st.total -= 1;
        st.starting -= 1;
    }

    // Take a queued job that no free worker can take, to fail it. Which job
    // does not matter: any one leaves the rest covered.
    fn take_uncovered(&self) -> Option<i32> {
        let mut st = self.state.lock().unwrap();
        if st.jobs.len() > st.free() {
            st.jobs.pop()
        } else {
            None
        }
    }

    // The worker is about to send its reply.
    fn finishing(&self) {
        self.state.lock().unwrap().finishing += 1;
    }

    // Wait for a job. A worker other than the last, idle past `retire_after`,
    // retires; the decision is taken under the lock, so no job can arrive
    // unseen between it and the worker leaving.
    fn pop(
        &self,
        arriving: Arriving,
        idle_since: std::time::Instant,
        retire_after: std::time::Duration,
    ) -> PopResult {
        let mut st = self.state.lock().unwrap();
        match arriving {
            Arriving::Starting => st.starting -= 1,
            Arriving::Finishing => st.finishing -= 1,
            Arriving::Other => {}
        }
        loop {
            if SHUTTING_DOWN.load(Ordering::Relaxed) {
                return PopResult::Shutdown;
            }
            if let Some(fd) = st.jobs.pop() {
                return PopResult::Job(fd);
            }
            if st.total > 1 && idle_since.elapsed() >= retire_after {
                st.total -= 1;
                return PopResult::Retire;
            }
            st.idle += 1;
            // Until this worker could retire, and at least once a retirement
            // period, since another worker starting makes this one surplus.
            let wait = retire_after.saturating_sub(idle_since.elapsed()).max(std::time::Duration::from_millis(1));
            st = self.cond.wait_timeout(st, wait).unwrap().0;
            st.idle -= 1;
        }
    }
}

// Consecutive passes of the accept loop (about 10 ms apart) on which a worker
// fails to start before the jobs waiting for one are failed.
const START_ATTEMPTS: u32 = 50;

pub(crate) fn worker_idle_timeout() -> std::time::Duration {
    use morloc_runtime_types::env;
    std::time::Duration::from_millis(env::POOL_IDLE_TIMEOUT_MS.get().unwrap_or_else(|e| env::exit_on(e)))
}

// STATE-7
const WORKER_STACK_SIZE: usize = 8 << 20;

pub(crate) fn worker_stack_size() -> usize {
    let mut lim = libc::rlimit { rlim_cur: 0, rlim_max: 0 };
    // SAFETY: STATE-7: getrlimit only writes the struct it is given.
    let known = unsafe { libc::getrlimit(libc::RLIMIT_STACK, &mut lim) } == 0;
    if known && lim.rlim_cur != libc::RLIM_INFINITY && lim.rlim_cur > 0 {
        usize::try_from(lim.rlim_cur).unwrap_or(WORKER_STACK_SIZE)
    } else {
        WORKER_STACK_SIZE
    }
}

// Alternate signal stack of a worker thread. Without one, a stack overflow in
// the worker cannot run the process's SIGSEGV handler at all: the kernel has
// nowhere to push the signal frame and kills the process silently (Linux) or
// with SIGILL (macOS), hiding the backtrace the handler would have printed.
const WORKER_ALTSTACK_SIZE: usize = 256 << 10;

// A worker's alternate signal stack, released when the worker exits.
pub(crate) struct AltStack { base: *mut c_void }

impl AltStack {
    pub(crate) unsafe fn install() -> Option<AltStack> {
        let base = libc::mmap(
            ptr::null_mut(), WORKER_ALTSTACK_SIZE,
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_PRIVATE | libc::MAP_ANON, -1, 0,
        );
        if base == libc::MAP_FAILED { return None; }
        let ss = libc::stack_t { ss_sp: base, ss_size: WORKER_ALTSTACK_SIZE, ss_flags: 0 };
        if libc::sigaltstack(&ss, ptr::null_mut()) != 0 {
            libc::munmap(base, WORKER_ALTSTACK_SIZE);
            return None;
        }
        Some(AltStack { base })
    }
}

impl Drop for AltStack {
    fn drop(&mut self) {
        unsafe {
            let ss = libc::stack_t { ss_sp: ptr::null_mut(), ss_size: 0, ss_flags: libc::SS_DISABLE };
            libc::sigaltstack(&ss, ptr::null_mut());
            libc::munmap(self.base, WORKER_ALTSTACK_SIZE);
        }
    }
}

unsafe fn spawn_worker(
    queue: &Arc<JobQueue>,
    config: &PoolConfig,
    retire_after: std::time::Duration,
) -> std::io::Result<std::thread::JoinHandle<()>> {
    let q = Arc::clone(queue);
    let cfg = ptr::read(config); // Copy config for thread
    std::thread::Builder::new().stack_size(worker_stack_size()).spawn(move || {
        let _altstack = AltStack::install();
        worker_loop(&q, &cfg, retire_after);
    })
}

unsafe fn worker_loop(queue: &JobQueue, config: &PoolConfig, retire_after: std::time::Duration) {
    use crate::ipc_ffi::close_socket;

    let mut idle_since = std::time::Instant::now();
    let mut arriving = Arriving::Starting;

    while !SHUTTING_DOWN.load(Ordering::Relaxed) {
        let client_fd = match queue.pop(arriving, idle_since, retire_after) {
            PopResult::Job(fd) => fd,
            PopResult::Shutdown => break,
            PopResult::Retire => return,
        };
        // NET-8: a worker waiting on a kept connection is not free, so it
        // comes back to the queue counted as neither finishing nor starting.
        arriving = Arriving::Other;
        let peer = crate::ipc_ffi::Peer::of(client_fd);
        let mut kept = false;
        loop {
            match serve_one(client_fd, queue, config, kept) {
                Served::Closed => break,
                Served::Finishing => {
                    arriving = Arriving::Finishing;
                    break;
                }
                Served::Kept => {
                    if !wait_next_request(client_fd, peer.as_ref()) {
                        break;
                    }
                    kept = true;
                }
            }
        }
        close_socket(client_fd);
        idle_since = std::time::Instant::now();
    }
}

enum Served {
    /// The connection failed; close it.
    Closed,
    /// Replied and counted free; close it.
    Finishing,
    /// Replied; the caller keeps the connection for its next call.
    Kept,
}

// Read one request from `client_fd`, run it and reply. On a kept
// connection, the caller closing it instead of sending is its end.
unsafe fn serve_one(client_fd: i32, queue: &JobQueue, config: &PoolConfig, kept: bool) -> Served {
    use crate::ipc_ffi::{read_request, send_reply_to_foreign_server, ReadFailure, CLOSED_BY_PEER};

    let mut errmsg: *mut c_char = ptr::null_mut();
    let data = match read_request(client_fd) {
        Ok(p) => p,
        Err(ReadFailure::Io(why)) if kept && why == CLOSED_BY_PEER => return Served::Closed,
        Err(ReadFailure::Io(why)) => {
            crate::error::set_errmsg(&mut errmsg, &crate::error::MorlocError::Ipc(why.into()));
            ptr::null_mut()
        }
        Err(ReadFailure::Alloc) => {
            crate::error::set_errmsg(&mut errmsg, &crate::error::MorlocError::Ipc("malloc failure".into()));
            ptr::null_mut()
        }
        Err(ReadFailure::Packet(e)) => {
            errmsg = e;
            ptr::null_mut()
        }
    };
    if data.is_null() || !errmsg.is_null() {
        // Log why the request read failed before closing: otherwise the
        // caller only sees a bare "Connection closed by peer" with no cause.
        // eprintln! writes to Rust's unbuffered stderr (a raw fdopen(2)
        // FILE* would be block-buffered and lost if the pool never flushes).
        if !errmsg.is_null() {
            let m = std::ffi::CStr::from_ptr(errmsg).to_string_lossy();
            eprintln!("morloc pool: request read failed: {}", m);
            try_send_fail(client_fd, errmsg);
            libc::free(errmsg as *mut c_void);
        } else {
            eprintln!("morloc pool: request read returned no data");
        }
        libc::free(data as *mut c_void);
        return Served::Closed;
    }

    let keep = crate::ipc_ffi::request_asked_keep(client_fd);
    crate::heap::dispatch_begin();
    let result = pool_dispatch_packet(data, config.local_dispatch, config.remote_dispatch, config.dispatch_ctx);
    crate::heap::dispatch_end();
    libc::free(data as *mut c_void);
    libc::fflush(ptr::null_mut()); // flush stdout

    // From here a worker that will not keep the connection counts as free,
    // so nothing below may wait on another thread of the program: only the
    // send (which waits on the caller, already reading), the dispatch's
    // release and the close.
    if !keep {
        queue.finishing();
    }

    if result.is_null() {
        // pool_dispatch_packet returned null: no response is sent and the
        // socket is closed, so the caller sees a bare "Connection closed by
        // peer". This should not happen (dispatch always returns at least a
        // fail packet); log it to catch the case if it does.
        eprintln!("morloc pool: dispatch returned null result (no response sent)");
        if let Some(f) = config.release_dispatch { f(); }
        return if keep { Served::Closed } else { Served::Finishing };
    }
    if keep {
        crate::ipc_ffi::set_keep_bit(result);
    }
    send_reply_to_foreign_server(client_fd, result, config.release_dispatch, &mut errmsg);
    libc::free(result as *mut c_void);
    if !errmsg.is_null() {
        // A failed response send was previously freed silently, leaving the
        // caller with an unexplained "Connection closed" -- log the cause.
        let m = std::ffi::CStr::from_ptr(errmsg).to_string_lossy();
        eprintln!("morloc pool: response send failed: {}", m);
        libc::free(errmsg as *mut c_void);
        return if keep { Served::Closed } else { Served::Finishing };
    }
    if keep { Served::Kept } else { Served::Finishing }
}

// SOLO-1: a request whose caller is this process: `serve_one` without a socket.
// The reply is the caller's to free, and any reference it carries is donated
// (SHM-8).
pub(crate) unsafe fn call_in_process(packet: *const u8, config: &PoolConfig) -> *mut u8 {
    use crate::ipc_ffi::{begin_request, end_request, substitute_reply, Caller};
    use crate::packet_ffi::{donate_packet_reference, make_fail_packet};

    begin_request(Caller::ThisProcess, false);
    crate::heap::dispatch_begin();
    let mut reply = pool_dispatch_packet(packet, config.local_dispatch, config.remote_dispatch, config.dispatch_ctx);
    crate::heap::dispatch_end();
    if let Some(p) = substitute_reply(Caller::ThisProcess, reply) {
        libc::free(reply as *mut c_void);
        reply = p;
    }
    let donated = donate_packet_reference(reply);
    if let Some(f) = config.release_dispatch { f(); }
    if let Err(e) = donated {
        libc::free(reply as *mut c_void);
        let mut errmsg: *mut c_char = ptr::null_mut();
        crate::error::set_errmsg(&mut errmsg, &e);
        reply = make_fail_packet(errmsg);
        libc::free(errmsg as *mut c_void);
    }
    end_request();
    reply
}

// SOLO-1: the program's Rust code, once started.
static IN_PROCESS: std::sync::atomic::AtomicPtr<PoolConfig> = std::sync::atomic::AtomicPtr::new(ptr::null_mut());

// SOLO-1: what `pool_main` does before a pool serves, for the pool in this
// process.
pub(crate) unsafe fn start_in_process(config: *const PoolConfig) -> Result<(), crate::error::MorlocError> {
    tune_allocator(STREAMING_POOL_HEAP);
    // WPOOL-8
    crate::par_pool::record_user_mask();
    crate::utility::raise_nofile_limit();
    crate::ipc_ffi::count_conversion_failures()
        .map_err(|e| crate::error::MorlocError::Ipc(format!("cannot map its shared word: {e}")))?;
    IN_PROCESS.store(config as *mut PoolConfig, Ordering::Release);
    Ok(())
}

struct Packet(*mut u8);
// SAFETY: SOLO-1: a packet has one owner, who passes it on whole.
unsafe impl Send for Packet {}

// SOLO-1, SOLO-11: run the call `packet` on a thread of its own, which frees
// it, and give the reply to `then` on that thread.
pub(crate) unsafe fn start_call_in_process<R: Send + 'static>(
    packet: *mut u8,
    then: impl FnOnce(*mut u8) -> R + Send + 'static,
) -> std::io::Result<std::thread::JoinHandle<R>> {
    let config = IN_PROCESS.load(Ordering::Acquire);
    if config.is_null() {
        libc::free(packet as *mut c_void);
        return Err(std::io::Error::other("the program's Rust code was not started"));
    }
    let (packet, config) = (Packet(packet), Packet(config as *mut u8));
    let raw = packet.0;
    let started = std::thread::Builder::new().stack_size(worker_stack_size()).spawn(move || {
        let (packet, config) = ({ packet }, { config });
        let _altstack = AltStack::install();
        let reply = call_in_process(packet.0, &*(config.0 as *const PoolConfig));
        libc::free(packet.0 as *mut c_void);
        libc::fflush(ptr::null_mut());
        then(reply)
    });
    if started.is_err() {
        libc::free(raw as *mut c_void);
    }
    started
}

// NET-8: wait for the next request on a kept connection, or its close. False
// when the caller's process is gone (NET-5) or the pool is shutting down.
unsafe fn wait_next_request(fd: i32, peer: Option<&crate::ipc_ffi::Peer>) -> bool {
    const SLICE_MS: i32 = 100;
    const SLICES_PER_PEER_CHECK: u32 = 10;
    let mut slices = 0u32;
    loop {
        if SHUTTING_DOWN.load(Ordering::Relaxed) {
            return false;
        }
        let mut pfd = libc::pollfd { fd, events: libc::POLLIN, revents: 0 };
        let ready = libc::poll(&mut pfd, 1, SLICE_MS);
        if ready > 0 {
            return true;
        }
        if ready < 0 && crate::utility::errno_val() != libc::EINTR {
            return false;
        }
        slices += 1;
        if slices % SLICES_PER_PEER_CHECK == 0 && peer.is_some_and(|p| !p.alive()) {
            return false;
        }
    }
}

unsafe fn serve(config: &PoolConfig, socket_path: *const c_char, tmpdir: *const c_char, shm_basename: *const c_char) -> i32 {
    use crate::ipc_ffi::{accept_or_watch, close_daemon, start_daemon, Accepted};

    let mut errmsg: *mut c_char = ptr::null_mut();
    let mut daemon = start_daemon(socket_path, tmpdir, shm_basename, 0xffff, &mut errmsg);
    if !errmsg.is_null() {
        eprintln!("Failed to start language server:\n{}", CStr::from_ptr(errmsg).to_string_lossy());
        libc::free(errmsg as *mut c_void);
        return 1;
    }

    let queue = Arc::new(JobQueue::new());
    let retire_after = worker_idle_timeout();
    let trim_after = crate::heap::trim_after();

    let mut handles = vec![spawn_worker(&queue, config, retire_after).expect("failed to spawn pool worker thread")];
    let mut start_failures = 0u32;

    // The nexus's lifeline and the SIGTERM handler's wake pipe are watched
    // beside the socket, so the loop sleeps until there is work.
    let mut wake = [-1 as libc::c_int; 2];
    if morloc_runtime_types::fd::pipe(wake.as_mut_ptr()) == 0 {
        for fd in wake {
            libc::fcntl(fd, libc::F_SETFL, libc::fcntl(fd, libc::F_GETFL) | libc::O_NONBLOCK);
        }
        WAKE_FD.store(wake[1], Ordering::Relaxed);
    }
    let mut lifeline = crate::lifeline::adopt();

    while !SHUTTING_DOWN.load(Ordering::Relaxed) {
        let watch = [wake[0], lifeline];
        let watched = if lifeline >= 0 { &watch[..] } else { &watch[..1] };
        // A worker that failed to start is retried soon; otherwise nothing
        // needs the loop until a connection, the lifeline or SIGTERM.
        let mut timeout_us = if start_failures > 0 { 10_000 } else { 1_000_000 };
        // LIFE-7
        if let Some(wait) = trim_after.and_then(crate::heap::trim_wait) {
            timeout_us = timeout_us.min(i32::try_from(wait.as_micros()).unwrap_or(i32::MAX).max(1_000));
        }
        match accept_or_watch((*daemon).server_fd, timeout_us, watched) {
            Ok(Accepted::Client(fd)) => queue.push(fd),
            Ok(Accepted::Watched(0)) => {
                let mut b = [0u8; 64];
                libc::read(wake[0], b.as_mut_ptr() as *mut c_void, b.len());
            }
            Ok(Accepted::Watched(_)) => {
                let mut b = 0u8;
                let n = libc::read(lifeline, &mut b as *mut u8 as *mut c_void, 1);
                if n == 0 || (n < 0 && crate::utility::errno_val() != libc::EINTR && crate::utility::errno_val() != libc::EAGAIN) {
                    // The nexus is gone: end this pool's group as the
                    // lifeline guard would, and watch it no more.
                    lifeline = -1;
                    crate::lifeline::morloc_lifeline_teardown();
                }
            }
            Ok(Accepted::Nothing) => {}
            // A dropped accept-loop error can leave an accepted client
            // unserved (the caller then sees a bare "Connection closed"); log it.
            Err(e) => eprintln!("morloc pool: accept loop error: {}", e),
        }

        // Start a worker for each queued job that no worker can take. A start
        // that fails is retried on the next pass; once it has failed for
        // START_ATTEMPTS passes in a row, the jobs no worker can take are
        // failed, since left queued they could wait on workers that are
        // themselves waiting on them.
        while queue.reserve_start() {
            match spawn_worker(&queue, config, retire_after) {
                Ok(h) => {
                    handles.push(h);
                    start_failures = 0;
                }
                Err(e) => {
                    queue.start_failed();
                    if start_failures == 0 {
                        eprintln!("morloc pool: failed to spawn worker thread: {}", e);
                    }
                    start_failures += 1;
                    if start_failures >= START_ATTEMPTS {
                        let msg = std::ffi::CString::new(format!(
                            "morloc pool: could not start a worker thread for this call: {}", e
                        ))
                        .unwrap_or_default();
                        while let Some(fd) = queue.take_uncovered() {
                            try_send_fail(fd, msg.as_ptr());
                            crate::ipc_ffi::close_socket(fd);
                        }
                        start_failures = 0;
                    }
                    break;
                }
            }
        }

        // Drop join handles of workers that exited on idle timeout so the Vec
        // does not grow without bound over a long-running, bursty program.
        handles.retain(|h| !h.is_finished());
        if let Some(quiet) = trim_after {
            crate::heap::trim_if_quiet(quiet);
        }
    }

    SHUTTING_DOWN.store(true, Ordering::Relaxed);
    {
        let _st = queue.state.lock().unwrap();
        queue.cond.notify_all();
    }

    for h in handles { let _ = h.join(); }

    close_daemon(&mut daemon);
    0
}

/// Stop a streaming pool from handing its heap back to the kernel between
/// batches.
///
/// A pass over a stream allocates a batch, works on it, and drops it, over and
/// over at the same sizes. glibc answers that pattern badly out of the box: a
/// batch large enough crosses the mmap threshold and is unmapped on free, and
/// what does live on the heap crosses the trim threshold and is released with
/// `MADV_DONTNEED`. Either way the next batch faults every page back in. On a
/// 1.5 GB FASTA pass that was 2.4 million minor faults and about half the wall
/// clock, and it moved run to run, which made real changes unreadable.
///
/// Keeping both thresholds above a batch turns those faults into free-list
/// hits: the same pass drops to 176 thousand faults and stops varying.
///
/// A dispatch runs on a worker thread, and a thread's arena is not trimmed by
/// the threshold above -- glibc shrinks it by the padding it keeps past the
/// top instead. Left at its 128 KiB default that gives back a page or so on
/// nearly every free, which is a syscall each: 143 thousand of them on a
/// 200 MB gather. Keeping a batch's worth of headroom removes them.
///
/// The glibc environment variables still win. They are read before the first
/// allocation, so a value set there is already in force and this leaves it
/// alone.
#[cfg(target_env = "gnu")]
pub(crate) unsafe fn tune_allocator(heap: AllocatorTuning) {
    if !crate::heap::tuned() {
        return;
    }
    let set = |env: &str, param: libc::c_int, value: Option<libc::c_int>| {
        if let Some(v) = value {
            if std::env::var_os(env).is_none() {
                libc::mallopt(param, v);
            }
        }
    };
    set("MALLOC_MMAP_THRESHOLD_", libc::M_MMAP_THRESHOLD, heap.mmap_threshold);
    set("MALLOC_TRIM_THRESHOLD_", libc::M_TRIM_THRESHOLD, Some(heap.trim_threshold));
    set("MALLOC_TOP_PAD_", libc::M_TOP_PAD, Some(heap.top_pad));
}

/// Only glibc exposes these knobs; every other allocator keeps its own policy.
#[cfg(not(target_env = "gnu"))]
pub(crate) unsafe fn tune_allocator(_heap: AllocatorTuning) {}

#[derive(Clone, Copy)]
#[cfg_attr(not(target_env = "gnu"), allow(dead_code))]
pub(crate) struct AllocatorTuning {
    pub mmap_threshold: Option<libc::c_int>,
    pub trim_threshold: libc::c_int,
    pub top_pad: libc::c_int,
}

const STREAMING_POOL_HEAP: AllocatorTuning = AllocatorTuning {
    mmap_threshold: Some(32 * 1024 * 1024),
    trim_threshold: 64 * 1024 * 1024,
    top_pad: 64 * 1024 * 1024,
};

pub(crate) fn fork_pool_heap() -> Option<AllocatorTuning> {
    use morloc_runtime_types::env;
    let pad = env::FORK_HEAP_PAD_BYTES.get().unwrap_or_else(|e| env::exit_on(e));
    let pad = libc::c_int::try_from(pad).ok().filter(|&p| p > 0)?;
    // LIFE-7: setting the pad fixes the mmap threshold too, so it is set here.
    Some(AllocatorTuning { mmap_threshold: STREAMING_POOL_HEAP.mmap_threshold, trim_threshold: pad, top_pad: pad })
}

pub(crate) unsafe fn pool_main(
    argc: i32,
    argv: *mut *mut c_char,
    config: *mut PoolConfig,
) -> i32 {
    crate::panic_ffi::install(None);
    tune_allocator(STREAMING_POOL_HEAP);
    // WPOOL-8: before any worker exists, the mask the workers get.
    crate::par_pool::record_user_mask();
    if argc != 4 {
        let prog = if argc > 0 { CStr::from_ptr(*argv).to_string_lossy() } else { "pool".into() };
        eprintln!("Usage: {} <socket_path> <tmpdir> <shm_basename>", prog);
        return 1;
    }

    SHUTTING_DOWN.store(false, Ordering::Relaxed);

    // SIGTERM handler
    let mut sa: libc::sigaction = std::mem::zeroed();
    sa.sa_sigaction = pool_sigterm_handler as *const () as usize;
    libc::sigemptyset(&mut sa.sa_mask);
    libc::sigaction(libc::SIGTERM, &sa, ptr::null_mut());

    // Ignore SIGPIPE process-wide. A peer closing the socket mid-write must
    // surface as the EPIPE return the IPC code already handles, not kill the
    // pool. Linux masks this via MSG_NOSIGNAL on every send; macOS has no
    // per-call flag (SEND_NOSIGNAL == 0), so without this a broken pipe
    // terminates the pool and the caller sees "Connection closed by peer".
    libc::signal(libc::SIGPIPE, libc::SIG_IGN);

    let socket_path = *argv.add(1);
    let tmpdir = *argv.add(2);
    let shm_basename = *argv.add(3);
    crate::ipc_ffi::mlc_set_self_socket(socket_path);
    if let Err(e) = crate::ipc_ffi::count_conversion_failures() {
        eprintln!("morloc pool: cannot map its shared word: {e}");
        return 1;
    }

    serve(&*config, socket_path, tmpdir, shm_basename)
}

#[cfg(test)]
mod tests {
    use super::*;

    unsafe extern "C" fn forks_and_returns(_: u32, _: *mut *const u8, _: usize, ctx: *mut c_void) -> *mut u8 {
        let child = libc::fork();
        if child > 0 {
            *(ctx as *mut libc::pid_t) = child;
        }
        crate::packet_ffi::make_fail_packet(c"returned".as_ptr())
    }

    #[test]
    fn a_child_forked_by_user_code_never_returns_from_the_dispatch() {
        let _shm = crate::init_test_shm();
        let mut err: *mut c_char = ptr::null_mut();
        let arg = unsafe { crate::packet_ffi::make_fail_packet(c"arg".as_ptr()) };
        let args = [arg as *const u8];
        let call = unsafe { crate::packet_ffi::make_morloc_local_call_packet(0, args.as_ptr(), 1, &mut err) };
        assert!(!call.is_null());
        let mut child: libc::pid_t = 0;
        let ctx = &mut child as *mut libc::pid_t as *mut c_void;
        let watchdog = unsafe { libc::getpid() };
        let reply = unsafe { pool_dispatch_packet(call, forks_and_returns, forks_and_returns, ctx) };
        if unsafe { libc::getpid() } != watchdog {
            unsafe { libc::_exit(0) };
        }
        assert!(!reply.is_null());
        let mut status = 0;
        unsafe { libc::waitpid(child, &mut status, 0) };
        unsafe {
            libc::free(reply as *mut c_void);
            libc::free(call as *mut c_void);
            libc::free(arg as *mut c_void);
        }
        assert!(libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 1, "the child returned from the dispatch: status {status}");
    }

    // What a dispatch below does: note a failure on its own thread, on a thread
    // user code started, or none.
    const HERE: usize = 1;
    const ON_A_USER_THREAD: usize = 2;

    unsafe extern "C" fn swallows_a_failure(_: u32, _: *mut *const u8, _: usize, ctx: *mut c_void) -> *mut u8 {
        let note = || crate::ipc_ffi::morloc_note_conversion_failure(b"too big");
        match ctx as usize {
            HERE => assert!(note()),
            ON_A_USER_THREAD => assert!(!std::thread::spawn(note).join().unwrap()),
            _ => {}
        }
        assert_eq!(crate::ipc_ffi::conversion_may_have_failed(), !ctx.is_null());
        let ping = morloc_runtime_types::packet::PacketHeader::ping().to_bytes();
        let p = libc::malloc(ping.len()) as *mut u8;
        ptr::copy_nonoverlapping(ping.as_ptr(), p, ping.len());
        p
    }

    // SOLO-1, FMT-15: a failure that user code swallowed is the reply of a
    // call made in this process, and no other call's.
    #[test]
    fn a_call_in_process_replies_with_a_swallowed_conversion_failure() {
        use crate::packet_ffi::{make_fail_packet, make_morloc_local_call_packet, morloc_packet_is_conversion_failure};
        let _shm = crate::init_test_shm();
        crate::ipc_ffi::count_conversion_failures().unwrap();
        unsafe {
            let arg = make_fail_packet(c"arg".as_ptr());
            let call = make_morloc_local_call_packet(0, [arg as *const u8].as_ptr(), 1, &mut ptr::null_mut());
            for does in [0, HERE, 0, ON_A_USER_THREAD, 0] {
                let config = PoolConfig {
                    local_dispatch: swallows_a_failure,
                    remote_dispatch: swallows_a_failure,
                    dispatch_ctx: does as *mut c_void,
                    release_dispatch: None,
                };
                let reply = call_in_process(call, &config);
                assert_eq!(morloc_packet_is_conversion_failure(reply), does != 0, "a dispatch doing {does}");
                libc::free(reply as *mut c_void);
            }
            libc::free(call as *mut c_void);
            libc::free(arg as *mut c_void);
        }
    }

    // Every queued job has a free worker counted to take it.
    fn covered(q: &JobQueue) -> bool {
        let st = q.state.lock().unwrap();
        st.jobs.len() <= st.free()
    }

    fn take(q: &JobQueue, arriving: Arriving) -> i32 {
        match q.pop(arriving, std::time::Instant::now(), std::time::Duration::MAX) {
            PopResult::Job(fd) => fd,
            _ => panic!("expected a job"),
        }
    }

    // A worker fails to start for a new job while another worker, finishing,
    // takes that job: the older job left behind must still be covered or
    // be handed back to fail.
    #[test]
    fn failed_start_never_strands_an_older_job() {
        let q = JobQueue::new();
        q.push(10);
        assert!(!q.reserve_start());
        assert_eq!(take(&q, Arriving::Starting), 10);
        q.finishing();
        q.push(11);
        assert!(!q.reserve_start());
        q.push(12);
        assert!(q.reserve_start());
        assert_eq!(take(&q, Arriving::Finishing), 12);
        q.start_failed();
        // Job 11 now has no worker: the next pass starts one, or fails it.
        assert!(q.reserve_start());
        q.start_failed();
        assert_eq!(q.take_uncovered(), Some(11));
        assert!(covered(&q));
        assert_eq!(q.take_uncovered(), None);
    }

    // Calls arriving one at a time, each answered before the next, never
    // need a second worker.
    #[test]
    fn sequential_calls_keep_one_worker() {
        let q = JobQueue::new();
        let mut arriving = Arriving::Starting;
        for fd in 0..100 {
            q.push(fd);
            assert!(!q.reserve_start());
            assert_eq!(take(&q, arriving), fd);
            q.finishing();
            arriving = Arriving::Finishing;
        }
        assert_eq!(q.state.lock().unwrap().total, 1);
    }

    // A worker waiting on another pool leaves a callback with nobody to take
    // it, so the callback starts a worker.
    #[test]
    fn callback_to_a_waiting_pool_starts_a_worker() {
        let q = JobQueue::new();
        q.push(1);
        assert_eq!(take(&q, Arriving::Starting), 1);
        q.push(2);
        assert!(q.reserve_start());
        assert!(!q.reserve_start());
        assert!(covered(&q));
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn pool_main(argc: i32, argv: *mut *mut c_char, config: *mut PoolConfig) -> i32 {
        super::pool_main(argc, argv, config)
    }

    /// Start the Rust code of a program that is one process. `config` lives as
    /// long as the process.
    #[no_mangle]
    pub unsafe extern "C" fn morloc_start_in_process(config: *const PoolConfig, errmsg: *mut *mut c_char) -> bool {
        crate::error::clear_errmsg(errmsg);
        super::start_in_process(config).map_err(|e| crate::error::set_errmsg(errmsg, &e)).is_ok()
    }

    /// Run the call `packet`, which this frees, and return its reply.
    #[no_mangle]
    pub unsafe extern "C" fn morloc_call_in_process(packet: *mut u8, errmsg: *mut *mut c_char) -> *mut u8 {
        crate::error::clear_errmsg(errmsg);
        match super::start_call_in_process(packet, super::Packet) {
            Ok(call) => match call.join() {
                Ok(reply) => reply.0,
                Err(_) => morloc_runtime_types::panic::fatal("a call's thread ended without a reply"),
            },
            Err(e) => {
                let why = format!("cannot start a thread for the call: {e}");
                crate::error::set_errmsg(errmsg, &crate::error::MorlocError::Ipc(why));
                ptr::null_mut()
            }
        }
    }
}
