use super::*;

// Eval sandbox policy for served eval/bind. When G_EVAL_SANDBOX is set, the
// forked `morloc eval` runs with `--eval-sandbox` (+ the allow-list), so it
// refuses directly-written IO intrinsics and imports outside the list. Read
// once in the PARENT before fork (never locked in the async-signal-unsafe
// post-fork child).
pub(super) static G_EVAL_SANDBOX: AtomicBool = AtomicBool::new(false);
pub(super) static G_EVAL_ALLOWED: Mutex<Option<String>> = Mutex::new(None);

// NET-1
pub(super) struct HttpAccess {
    pub(super) address: u32,
    pub(super) token: Option<String>,
}

static HTTP_ACCESS: Mutex<HttpAccess> = Mutex::new(HttpAccess { address: 0x7f00_0001, token: None });

pub(super) fn http_access() -> std::sync::MutexGuard<'static, HttpAccess> {
    // PANIC-4
    HTTP_ACCESS.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock())
}

/// The bearer token every HTTP request must carry, if one was set.
pub(crate) fn http_token() -> Option<String> {
    http_access().token.clone()
}

/// Set true while the daemon is performing pool-crash recovery: SIGTERM/KILL
/// pools, drop SHM, respawn, etc. Workers must bail out of any incoming or
/// in-flight request immediately when this is set, returning a "recovering"
/// error to the client rather than touching pool sockets or SHM. Cleared once
/// the new pools are pingable. See `nexus::process::pool_check_and_recover`.
pub static RECOVERY_IN_PROGRESS: AtomicBool = AtomicBool::new(false);

/// True while the daemon is recovering from a pool crash. Public read-only
/// helper for callers that need a one-line guard at the top of a request
/// handler.
#[inline]
pub fn is_recovering() -> bool {
    RECOVERY_IN_PROGRESS.load(Ordering::Acquire)
}

/// Mark recovery as starting. Returns `false` if recovery was already in
/// progress (caller should treat that as "someone else got here first" and
/// skip the recovery sequence).
pub fn begin_recovery() -> bool {
    let _requests = requests_in_flight();
    let _users = shm_users();
    RECOVERY_IN_PROGRESS
        .compare_exchange(false, true, Ordering::SeqCst, Ordering::SeqCst)
        .is_ok()
}

static REQUESTS_IN_FLIGHT: Mutex<usize> = Mutex::new(0);
static REQUESTS_DRAINED: Condvar = Condvar::new();

fn requests_in_flight() -> std::sync::MutexGuard<'static, usize> {
    REQUESTS_IN_FLIGHT.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock())
}

pub(crate) struct InFlight(());

impl Drop for InFlight {
    fn drop(&mut self) {
        let mut n = requests_in_flight();
        *n -= 1;
        if *n == 0 {
            REQUESTS_DRAINED.notify_all();
        }
    }
}

pub(crate) fn enter_request() -> Option<InFlight> {
    let mut n = requests_in_flight();
    // DAEMON-6
    if RECOVERY_IN_PROGRESS.load(Ordering::SeqCst) || SHUTDOWN_REQUESTED.load(Ordering::SeqCst) {
        return None;
    }
    *n += 1;
    Some(InFlight(()))
}

static SHM_USERS: Mutex<usize> = Mutex::new(0);
static SHM_USERS_DONE: Condvar = Condvar::new();

fn shm_users() -> std::sync::MutexGuard<'static, usize> {
    SHM_USERS.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock())
}

pub(crate) struct ShmUser(());

impl Drop for ShmUser {
    fn drop(&mut self) {
        let mut n = shm_users();
        *n -= 1;
        if *n == 0 {
            SHM_USERS_DONE.notify_all();
        }
    }
}

// DAEMON-1: a nexus thread outside any request that reads shared memory.
// Only recovery refuses it: a request draining at shutdown may still need it.
pub(crate) fn enter_shm_user() -> Option<ShmUser> {
    let mut n = shm_users();
    if RECOVERY_IN_PROGRESS.load(Ordering::SeqCst) {
        return None;
    }
    *n += 1;
    Some(ShmUser(()))
}

// DAEMON-1: every admitted request and shared-memory user has left.
pub fn wait_for_requests(timeout: std::time::Duration) -> bool {
    let deadline = std::time::Instant::now() + timeout;
    let n = requests_in_flight();
    let (n, _) = REQUESTS_DRAINED
        .wait_timeout_while(n, timeout, |n| *n > 0)
        .unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
    if *n != 0 {
        return false;
    }
    drop(n);
    let left = deadline.saturating_duration_since(std::time::Instant::now());
    let u = shm_users();
    let (u, _) = SHM_USERS_DONE
        .wait_timeout_while(u, left, |u| *u > 0)
        .unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
    *u == 0
}

/// Mark recovery as complete. Workers will start accepting requests again.
pub fn end_recovery() {
    RECOVERY_IN_PROGRESS.store(false, Ordering::Release);
}

/// True once the daemon has begun graceful shutdown (SIGTERM received,
/// `daemon_run` main loop is exiting). Recovery should bail in this case
/// rather than fight the shutdown by respawning pools the daemon is
/// trying to tear down.
pub fn is_shutting_down() -> bool {
    SHUTDOWN_REQUESTED.load(Ordering::Acquire)
}

//
// The nexus calls these via `extern "C"` declarations that resolve at
// load time against libmorloc.so (DT_NEEDED). The Rust-side fns
// (is_shutting_down/begin_recovery/end_recovery) cannot be used from
// the nexus because the nexus no longer links morloc-runtime as an
// rlib -- and even when it did, linking the rlib gave the nexus its
// own disjoint copy of RECOVERY_IN_PROGRESS / SHUTDOWN_REQUESTED,
// silently breaking recovery coordination with libmorloc.so's daemon
// loop. Going through the C ABI ensures both ends touch the same
// atomics.

pub(crate) unsafe fn morloc_daemon_is_shutting_down() -> bool {
    is_shutting_down()
}

pub(crate) unsafe fn morloc_daemon_begin_recovery() -> bool {
    begin_recovery()
}

pub(crate) fn morloc_daemon_wait_for_requests(timeout_ms: u64) -> bool {
    wait_for_requests(std::time::Duration::from_millis(timeout_ms))
}

pub(crate) unsafe fn morloc_daemon_end_recovery() {
    end_recovery()
}

/// Set the HTTP listener's IPv4 address (host order) and the bearer token
/// every HTTP request must carry; a null `token` requires none.
///
/// # Safety
///
/// `token` must be null or a NUL-terminated string.
// NET-1
pub(crate) unsafe fn daemon_set_http_access(address: u32, token: *const c_char) {
    let token = (!token.is_null()).then(|| CStr::from_ptr(token).to_string_lossy().into_owned());
    *http_access() = HttpAccess { address, token };
}

static G_EVAL_EXPOSED: AtomicBool = AtomicBool::new(false);
static G_EVAL_ALLOW_NO_AUTH: AtomicBool = AtomicBool::new(false);

pub(crate) fn daemon_set_eval_exposure(exposed: bool, allow_no_auth: bool) {
    G_EVAL_EXPOSED.store(exposed, Ordering::Relaxed);
    G_EVAL_ALLOW_NO_AUTH.store(allow_no_auth, Ordering::Relaxed);
}

#[derive(Clone, Copy, PartialEq)]
pub(super) enum Transport {
    Unix,
    Tcp,
    Http,
}

fn is_eval_family(method: DaemonMethod) -> bool {
    matches!(
        method,
        DaemonMethod::Eval | DaemonMethod::Typecheck | DaemonMethod::Bind | DaemonMethod::Bindings | DaemonMethod::Unbind
    )
}

// NET-1, NET-4
pub(super) fn eval_refusal(method: DaemonMethod, transport: Transport) -> Option<(i32, &'static str)> {
    use morloc_runtime_types::daemon_error::{EVAL_NEEDS_TOKEN, EVAL_NOT_EXPOSED, FORBIDDEN, NOT_FOUND};
    if !is_eval_family(method) {
        return None;
    }
    if !G_EVAL_EXPOSED.load(Ordering::Relaxed) {
        return Some((NOT_FOUND, EVAL_NOT_EXPOSED));
    }
    let uncredentialed = match transport {
        Transport::Unix => false,
        Transport::Tcp => true,
        Transport::Http => http_token().is_none(),
    };
    (uncredentialed && !G_EVAL_ALLOW_NO_AUTH.load(Ordering::Relaxed)).then_some((FORBIDDEN, EVAL_NEEDS_TOKEN))
}

pub(crate) unsafe fn daemon_set_eval_policy(sandbox: bool, allowed: *const c_char) {
    G_EVAL_SANDBOX.store(sandbox, Ordering::Relaxed);
    let list = if allowed.is_null() {
        None
    } else {
        // Safe: `allowed` is a caller-owned C string valid for this call.
        unsafe { CStr::from_ptr(allowed) }
            .to_str()
            .ok()
            .filter(|s| !s.is_empty())
            .map(|s| s.to_string())
    };
    *G_EVAL_ALLOWED.lock().unwrap() = list;
}
