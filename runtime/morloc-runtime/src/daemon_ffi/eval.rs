use super::*;

pub(super) static G_EVAL_TIMEOUT: AtomicI32 = AtomicI32::new(30);

pub(super) unsafe fn two_pipes(a: &mut [i32; 2], b: &mut [i32; 2]) -> bool {
    if morloc_runtime_types::fd::pipe(a.as_mut_ptr()) != 0 {
        return false;
    }
    if morloc_runtime_types::fd::pipe(b.as_mut_ptr()) != 0 {
        libc::close(a[0]);
        libc::close(a[1]);
        return false;
    }
    true
}

// DAEMON-6: the leader stays unreaped until its pin closes, so its group id
// stays its own while the group is signalled; it passes on its child's
// end, by status or by signal.
const EVAL_WRAPPER: &str = "trap : TERM
if [ \"$1\" -gt 0 ]; then ulimit -t $(($1 + 5)) && ulimit -S -t \"$1\" || exit 126; fi
shift
\"$@\" 3<&- </dev/null
s=$?
trap '' TERM
exec 1>&- 2>&-
read _ <&3
if [ \"$s\" -gt 128 ] && [ \"$s\" -le 192 ]; then ulimit -c 0; trap - TERM; kill -$((s - 128)) $$; fi
exit \"$s\"";

static EVAL_CHILDREN: morloc_runtime_types::child_group::ChildGroups =
    morloc_runtime_types::child_group::ChildGroups::new();

pub(crate) fn morloc_stop_child_groups() {
    EVAL_CHILDREN.stop_all();
}

// DAEMON-11
pub(crate) fn morloc_child_group_leader_exited(pid: libc::c_int) {
    EVAL_CHILDREN.leader_exited(pid);
}

pub(super) struct EvalChild {
    pub(super) pid: libc::pid_t,
    since: u64,
    pin: i32,
    group: Option<morloc_runtime_types::child_group::Registered<'static>>,
}

impl EvalChild {
    pub(super) fn signal(&self, sig: libc::c_int) {
        if let Some(g) = &self.group {
            g.signal(sig);
        }
    }

    // DAEMON-6: unregistered before the pin closes, so no signal reaches a reaped leader.
    fn release(&mut self) {
        drop(self.group.take());
        if self.pin >= 0 {
            unsafe { libc::close(self.pin) };
            self.pin = -1;
        }
    }

    pub(super) unsafe fn finish(mut self) -> Option<i32> {
        self.release();
        wait_child(self.pid, self.since)
    }
}

impl Drop for EvalChild {
    fn drop(&mut self) {
        self.release();
    }
}

// DAEMON-6: a source must not be overwritten by an earlier dup2 onto 1, 2 or 3.
unsafe fn above_stdio(fd: i32) -> std::io::Result<i32> {
    let moved = libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, 10);
    if moved < 0 {
        Err(std::io::Error::last_os_error())
    } else {
        Ok(moved)
    }
}

pub(super) unsafe fn spawn_morloc(
    argv: &[*const c_char],
    stdout_pipe: &[i32; 2],
    stderr_pipe: &[i32; 2],
    cpu_seconds: i32,
) -> std::io::Result<EvalChild> {
    let mut pin = [0i32; 2];
    if morloc_runtime_types::fd::pipe(pin.as_mut_ptr()) != 0 {
        return Err(std::io::Error::last_os_error());
    }
    let (_env, envp) = morloc_runtime_types::spawn::current_environment();
    let since = morloc_reaped_sequence();
    let fixed: Vec<CString> = ["sh", "-c", EVAL_WRAPPER, "sh", &cpu_seconds.max(0).to_string()]
        .iter()
        .map(|a| CString::new(*a).unwrap())
        .collect();
    let sh_argv: Vec<*const c_char> = fixed.iter().map(|a| a.as_ptr()).chain(argv.iter().copied()).collect();
    let mut moved: Vec<i32> = Vec::new();
    let started = (|| {
        for fd in [stdout_pipe[1], stderr_pipe[1], pin[0]] {
            moved.push(above_stdio(fd)?);
        }
        let mut spawn = morloc_runtime_types::spawn::Spawn::new()?;
        spawn.new_process_group()?;
        spawn.dup2(moved[0], libc::STDOUT_FILENO)?;
        spawn.dup2(moved[1], libc::STDERR_FILENO)?;
        spawn.dup2(moved[2], 3)?;
        spawn.run(&CString::new("/bin/sh").unwrap(), &sh_argv, &envp, false)
    })();
    for fd in moved {
        libc::close(fd);
    }
    libc::close(pin[0]);
    let pid = match started {
        Ok(pid) => pid,
        Err(e) => {
            libc::close(pin[1]);
            return Err(e);
        }
    };
    match EVAL_CHILDREN.add(pid) {
        Some(group) => Ok(EvalChild { pid, since, pin: pin[1], group: Some(group) }),
        None => {
            // DAEMON-6: the leader is pinned, so the group is still its own.
            libc::kill(-pid, libc::SIGKILL);
            libc::close(pin[1]);
            let _ = wait_child(pid, since);
            Err(std::io::Error::other("too many forked morloc processes at once"))
        }
    }
}

pub(super) fn compile_binding(base_dir: &str, hv: u64, expr: &str, eval_timeout: i32) -> Option<String> {
    let hash_hex = format!("{:016x}", hv);
    let artifact_dir = format!("{}/{}", base_dir, hash_hex);
    // Fork morloc eval --save
    unsafe {
        let mut stdout_pipe = [0i32; 2];
        let mut stderr_pipe = [0i32; 2];
        if !two_pipes(&mut stdout_pipe, &mut stderr_pipe) {
            return None;
        }

        // Build argv in the PARENT (the policy read locks a mutex, which
        // is unsafe in the post-fork child). These outlive the fork.
        let cmd = CString::new("morloc").unwrap();
        let arg_eval = CString::new("eval").unwrap();
        let arg_save = CString::new("--save").unwrap();
        let arg_hex = CString::new(hash_hex.as_str()).unwrap();
        // `morloc eval` takes a script file by default; the binding store
        // supplies an inline expression.
        let arg_dash_e = CString::new("-e").unwrap();
        // `expr` is client-supplied; an interior NUL cannot be exec'd.
        // Fail this bind cleanly rather than panicking the worker thread.
        let arg_expr = match CString::new(expr) {
            Ok(c) => c,
            Err(_) => {
                libc::close(stdout_pipe[0]);
                libc::close(stdout_pipe[1]);
                libc::close(stderr_pipe[0]);
                libc::close(stderr_pipe[1]);
                return None;
            }
        };
        let policy = eval_policy_args();
        let rts = eval_rts_args();
        // argv: morloc +RTS <heap> -RTS eval --save <hex> -e <policy...> <expr> NULL.
        let mut argv: Vec<*const c_char> =
            Vec::with_capacity(7 + rts.len() + policy.len());
        argv.push(cmd.as_ptr());
        for p in &rts {
            argv.push(p.as_ptr());
        }
        argv.push(arg_eval.as_ptr());
        argv.push(arg_save.as_ptr());
        argv.push(arg_hex.as_ptr());
        argv.push(arg_dash_e.as_ptr());
        for p in &policy {
            argv.push(p.as_ptr());
        }
        argv.push(arg_expr.as_ptr());
        argv.push(ptr::null());

        let child = match spawn_morloc(&argv, &stdout_pipe, &stderr_pipe, eval_timeout) {
            Ok(child) => child,
            Err(_) => {
                libc::close(stdout_pipe[0]);
                libc::close(stdout_pipe[1]);
                libc::close(stderr_pipe[0]);
                libc::close(stderr_pipe[1]);
                return None;
            }
        };

        // Parent
        libc::close(stdout_pipe[1]);
        libc::close(stderr_pipe[1]);

        let (_, stderr_buf, in_time) = drain_child(&child, stdout_pipe[0], stderr_pipe[0], eval_timeout);
        libc::close(stdout_pipe[0]);
        libc::close(stderr_pipe[0]);

        let ok = child
            .finish()
            .is_some_and(|st| libc::WIFEXITED(st) && libc::WEXITSTATUS(st) == 0);
        if !in_time {
            eprintln!(
                "binding_store_bind: morloc eval --save ran past its time limit ({} s of wall time) and was stopped",
                eval_timeout as u64 * EVAL_WALL_PER_CPU
            );
            return None;
        }
        if !ok {
            let msg = String::from_utf8_lossy(&stderr_buf);
            eprintln!("binding_store_bind: morloc eval --save failed: {}", msg);
            return None;
        }
    }
    Some(artifact_dir)
}

/// 1 ms polls spent waiting for the SIGCHLD handler to publish a status it
/// has already reaped. The gap is a handful of instructions; the bound only
/// has to outlast a descheduled handler thread.
const NOTED_EXIT_POLLS: usize = 100;

/// The RTS block bounding a forked `morloc`'s heap, as argv entries. The child
/// runtime consumes and strips `+RTS ... -RTS` before the program sees argv, so
/// it can sit anywhere; it goes first, keeping it clear of the expression.
/// Built in the PARENT (it allocates) like the policy args below.
fn eval_rts_args() -> [CString; 3] {
    [
        CString::new("+RTS").unwrap(),
        CString::new(EVAL_HEAP_LIMIT).unwrap(),
        CString::new("-RTS").unwrap(),
    ]
}

/// Build the sandbox policy argv tail (`--eval-sandbox [--eval-allowed-modules
/// <list>]`) for a forked `morloc eval`. MUST be called in the PARENT before
/// fork: it locks G_EVAL_ALLOWED, which is not async-signal-safe to touch in
/// the post-fork child. The returned CStrings outlive the fork (the child
/// shares the parent's address space until exec).
fn eval_policy_args() -> Vec<CString> {
    let mut out = Vec::new();
    if G_EVAL_SANDBOX.load(Ordering::Relaxed) {
        out.push(CString::new("--eval-sandbox").unwrap());
        if let Some(list) = G_EVAL_ALLOWED.lock().unwrap().as_deref() {
            out.push(CString::new("--eval-allowed-modules").unwrap());
            out.push(CString::new(list).unwrap());
        }
    }
    out
}

//
// The nexus reaps EVERY child from its SIGCHLD handler (`waitpid(-1)`), so a
// thread that forks its own child and waits for it usually finds the child
// already gone: `waitpid` fails with ECHILD and the exit status is lost.
// Reading an untouched status word then says "exited 0", which turns a
// compiler that refused the caller's expression into a successful run.
//
// The handler deposits every status it reaps here, and the waiter collects
// the one it is owed. A ring rather than a registry because the waiter cannot
// register before the fork (it has no pid yet) and cannot register after
// (the child may already be reaped): depositing unconditionally has no such
// window. Entries for children nobody is waiting on simply age out.

const REAPED_SLOTS: usize = 32;

static REAPED_PID: [AtomicI32; REAPED_SLOTS] = {
    const INIT: AtomicI32 = AtomicI32::new(0);
    [INIT; REAPED_SLOTS]
};
static REAPED_STATUS: [AtomicI32; REAPED_SLOTS] = {
    const INIT: AtomicI32 = AtomicI32::new(0);
    [INIT; REAPED_SLOTS]
};
static REAPED_SEQ: [AtomicU64; REAPED_SLOTS] = {
    const INIT: AtomicU64 = AtomicU64::new(0);
    [INIT; REAPED_SLOTS]
};
static REAPED_NEXT: AtomicU64 = AtomicU64::new(1);

/// Record a child the caller has already reaped, so whoever forked it can
/// still learn how it ended.
///
/// Called from the nexus's SIGCHLD handler and so must stay
/// async-signal-safe: atomics only, no allocation, no locks. The nexus warms
/// the PLT entry for this symbol before installing the handler, so the
/// in-handler call never triggers lazy symbol resolution.
pub(crate) fn morloc_note_child_exit(pid: i32, status: i32) {
    if pid <= 0 {
        return; // PLT warm-up call, or nothing to record
    }
    let seq = REAPED_NEXT.fetch_add(1, Ordering::SeqCst);
    let slot = (seq % REAPED_SLOTS as u64) as usize;
    REAPED_STATUS[slot].store(status, Ordering::Relaxed);
    REAPED_SEQ[slot].store(seq, Ordering::Relaxed);
    REAPED_PID[slot].store(pid, Ordering::SeqCst);
}

pub(crate) fn morloc_reaped_sequence() -> u64 {
    REAPED_NEXT.load(Ordering::SeqCst)
}

pub(crate) unsafe fn morloc_take_noted_child_exit(pid: i32, since: u64, status: *mut i32) -> i32 {
    match take_noted_child_exit(pid, since) {
        Some(s) => {
            if !status.is_null() {
                *status = s;
            }
            1
        }
        None => 0,
    }
}

/// Collect the exit status of `pid` if the SIGCHLD handler reaped it.
/// Consumes the entry so a recycled pid cannot be answered twice.
pub(super) fn take_noted_child_exit(pid: i32, since: u64) -> Option<i32> {
    for i in 0..REAPED_SLOTS {
        if REAPED_PID[i].load(Ordering::SeqCst) == pid && REAPED_SEQ[i].load(Ordering::Relaxed) >= since {
            let status = REAPED_STATUS[i].load(Ordering::Relaxed);
            REAPED_PID[i].store(0, Ordering::Release);
            return Some(status);
        }
    }
    None
}

/// The exit status of child `pid`, whether this thread reaps it or the
/// SIGCHLD handler already has; `None` if neither yields one.
pub(super) fn wait_child(pid: i32, since: u64) -> Option<i32> {
    let mut status: i32 = 0;
    loop {
        // SAFETY: waitpid writes only `status`.
        let rc = unsafe { libc::waitpid(pid, &mut status, 0) };
        if rc == pid {
            return Some(status);
        }
        if rc < 0 && std::io::Error::last_os_error().kind() == std::io::ErrorKind::Interrupted {
            continue;
        }
        break;
    }
    // The pipes the caller drained only reach EOF when the child exits, so
    // the handler has usually reaped it already; give it a moment to record
    // the status if the reap and the deposit straddle this point.
    for _ in 0..NOTED_EXIT_POLLS {
        if let Some(s) = take_noted_child_exit(pid, since) {
            return Some(s);
        }
        std::thread::sleep(std::time::Duration::from_millis(1));
    }
    None
}

/// Fork `morloc <subcmd> <expr>`, capture stdout/stderr, return a DaemonResponse.
pub(super) unsafe fn fork_morloc_command(subcmd: &str, expr: *const c_char) -> *mut DaemonResponse {
    let resp = libc::calloc(1, std::mem::size_of::<DaemonResponse>()) as *mut DaemonResponse;

    let mut stdout_pipe = [0i32; 2];
    let mut stderr_pipe = [0i32; 2];
    if !two_pipes(&mut stdout_pipe, &mut stderr_pipe) {
        return fail(resp, DAEMON_ERROR_INTERNAL, &format!("Failed to create pipes for {}", subcmd));
    }

    // Build the exec argv in the PARENT (before fork): the sandbox policy
    // read locks a mutex, which is not async-signal-safe in the child. The
    // child shares this address space until exec, so these outlive the fork.
    let cmd = CString::new("morloc").unwrap();
    let arg_subcmd = CString::new(subcmd).unwrap();
    // `morloc eval`/`typecheck` take a script file by default; the daemon
    // always supplies an inline expression, so pass `-e`.
    let dash_e = CString::new("-e").unwrap();
    // The sandbox policy belongs to `eval`, which compiles AND RUNS the
    // caller's expression. `typecheck` infers a type and stops -- it
    // executes nothing and reads no sourced files -- and its parser
    // rejects these flags outright, so handing them over turned every
    // typecheck into an argument error before it ever saw the expression.
    let policy = if subcmd == "eval" { eval_policy_args() } else { Vec::new() };
    let rts = eval_rts_args();
    // argv: morloc +RTS <heap> -RTS <subcmd> -e <policy...> <expr> NULL. Policy
    // flags precede the expr positional so the positional is never read as a
    // flag value.
    let mut argv: Vec<*const c_char> = Vec::with_capacity(5 + rts.len() + policy.len());
    argv.push(cmd.as_ptr());
    for p in &rts {
        argv.push(p.as_ptr());
    }
    argv.push(arg_subcmd.as_ptr());
    argv.push(dash_e.as_ptr());
    for p in &policy {
        argv.push(p.as_ptr());
    }
    argv.push(expr);
    argv.push(ptr::null());

    let child = match spawn_morloc(&argv, &stdout_pipe, &stderr_pipe, G_EVAL_TIMEOUT.load(Ordering::Relaxed)) {
        Ok(child) => child,
        Err(e) => {
            fail(resp, DAEMON_ERROR_INTERNAL, &format!("Failed to start morloc {}: {}", subcmd, e));
            libc::close(stdout_pipe[0]);
            libc::close(stdout_pipe[1]);
            libc::close(stderr_pipe[0]);
            libc::close(stderr_pipe[1]);
            return resp;
        }
    };

    // Parent
    libc::close(stdout_pipe[1]);
    libc::close(stderr_pipe[1]);

    let eval_timeout = G_EVAL_TIMEOUT.load(Ordering::Relaxed);
    let (stdout_buf, stderr_buf, in_time) = drain_child(&child, stdout_pipe[0], stderr_pipe[0], eval_timeout);
    libc::close(stdout_pipe[0]);
    libc::close(stderr_pipe[0]);
    let status = child.finish();
    if !in_time {
        return fail(resp, DAEMON_ERROR_TIMEOUT, &format!(
            "morloc {} ran past its time limit ({} s of wall time) and was stopped",
            subcmd,
            eval_timeout as u64 * EVAL_WALL_PER_CPU,
        ));
    }

    let status = match status {
        Some(st) => st,
        None => {
            return fail(resp, DAEMON_ERROR_INTERNAL, &format!(
                "lost the exit status of the forked `morloc {}`; \
                 its result cannot be trusted",
                subcmd,
            ));
        }
    };

    if libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 0 {
        set_command_output(resp, subcmd, &stdout_buf);
    } else {
        // Classify by exit cause. SIGXCPU means the child blew the
        // RLIMIT_CPU budget (the --eval-timeout guard) -> TIMEOUT (408).
        // Other fatal signals (SIGKILL, SIGSEGV, ...) are server-side
        // failures -> INTERNAL (500). EXIT_HEAPOVERFLOW means the child hit
        // the heap ceiling this server imposed, which is a server-side
        // resource decision and NOT a malformed expression -> INTERNAL (500);
        // reporting it as BAD_REQUEST would tell the caller their expression
        // did not compile when it merely needed more memory than we allow.
        // Anything else (non-zero exit, no signal) is "your expression didn't
        // compile / had a runtime error" -> BAD_REQUEST (400). Note: these
        // guards bound /eval and /typecheck (this fork_morloc_command path);
        // /call/<command> dispatches into a pre-compiled pool worker
        // and is subject to neither.
        let (errmsg, kind) = classify_failed_command(status, subcmd, &stdout_buf, &stderr_buf);
        fail(resp, kind, &errmsg);
    }

    resp
}

pub(super) unsafe fn set_command_output(resp: *mut DaemonResponse, subcmd: &str, stdout_buf: &[u8]) {
    let mut end = stdout_buf.len();
    while end > 0 && matches!(stdout_buf[end - 1], b'\n' | b'\r') {
        end -= 1;
    }
    match command_result(subcmd, &stdout_buf[..end]) {
        Ok(json) => {
            (*resp).success = true;
            (*resp).result_json = strdup_bytes(json.as_bytes());
        }
        Err(why) => {
            fail(resp, DAEMON_ERROR_FAILED, &why);
        }
    }
}

fn command_result(subcmd: &str, out: &[u8]) -> Result<String, String> {
    let text = std::str::from_utf8(out).map_err(|e| {
        format!(
            "`morloc {subcmd}` printed {} bytes that are not UTF-8 (byte {} is not), \
             so its result cannot be sent as JSON",
            out.len(),
            e.valid_up_to()
        )
    })?;
    if let Some(at) = text.find('\0') {
        return Err(format!(
            "`morloc {subcmd}` printed a NUL byte (byte {at} of {}), so its result cannot be sent as JSON",
            out.len()
        ));
    }
    Ok(match serde_json::from_str::<&serde_json::value::RawValue>(text) {
        Ok(raw) => raw.get().to_string(),
        Err(_) => serde_json::to_string(text).map_err(|e| e.to_string())?,
    })
}

pub(super) unsafe fn strdup_bytes(b: &[u8]) -> *mut c_char {
    let p = libc::malloc(b.len() + 1) as *mut u8;
    if p.is_null() {
        std::alloc::handle_alloc_error(std::alloc::Layout::array::<u8>(b.len() + 1).unwrap_or(std::alloc::Layout::new::<u8>()));
    }
    ptr::copy_nonoverlapping(b.as_ptr(), p, b.len());
    *p.add(b.len()) = 0;
    p as *mut c_char
}

pub(super) fn classify_failed_command(status: libc::c_int, subcmd: &str, stdout_buf: &[u8], stderr_buf: &[u8]) -> (String, i32) {
    use morloc_runtime_types::eval_status::{eval_failure, EvalFailure};
    let stderr = String::from_utf8_lossy(stderr_buf);
    match eval_failure(status) {
        EvalFailure::Timeout => (
            format!("morloc {} exceeded CPU budget ({}s); see --eval-timeout", subcmd, G_EVAL_TIMEOUT.load(Ordering::Relaxed)),
            DAEMON_ERROR_TIMEOUT,
        ),
        // The child's own advice ("use +RTS -M<size>") is useless to an
        // HTTP caller, who cannot set it; say who imposed the ceiling.
        EvalFailure::HeapCeiling => (
            format!("morloc {} exceeded the server's heap ceiling ({})", subcmd, EVAL_HEAP_LIMIT.trim_start_matches("-M")),
            DAEMON_ERROR_INTERNAL,
        ),
        EvalFailure::Internal if libc::WIFSIGNALED(status) => {
            if stderr.is_empty() {
                (format!("morloc {} killed by signal {}", subcmd, libc::WTERMSIG(status)), DAEMON_ERROR_INTERNAL)
            } else {
                (stderr.into_owned(), DAEMON_ERROR_INTERNAL)
            }
        }
        // PANIC-1
        EvalFailure::Internal => (
            format!("morloc {} failed with an internal error: {}", subcmd, stderr.trim()),
            DAEMON_ERROR_INTERNAL,
        ),
        // DAEMON-6: the wrapper could not start `morloc`.
        EvalFailure::CouldNotStart => (format!("Failed to start morloc {}: {}", subcmd, stderr.trim()), DAEMON_ERROR_INTERNAL),
        EvalFailure::Rejected if !stderr.is_empty() => (stderr.into_owned(), DAEMON_ERROR_BAD_REQUEST),
        // A rejected expression is a diagnostic, and the compiler prints
        // its diagnostics on stdout. Handing back the exit code alone
        // would tell the caller their expression failed while withholding
        // the sentence saying why.
        EvalFailure::Rejected if !stdout_buf.is_empty() => {
            (String::from_utf8_lossy(stdout_buf).into_owned(), DAEMON_ERROR_BAD_REQUEST)
        }
        EvalFailure::Rejected => {
            let code = if libc::WIFEXITED(status) { libc::WEXITSTATUS(status) } else { -1 };
            (format!("morloc {} exited with code {}", subcmd, code), DAEMON_ERROR_BAD_REQUEST)
        }
    }
}

/// Read two pipes to end of file at once, so a child that fills one while
/// the other is being read cannot block forever. Returns both contents.
pub(super) unsafe fn drain_pair(a: i32, b: i32, deadline: Option<std::time::Instant>) -> (Vec<u8>, Vec<u8>, bool) {
    let mut out = (Vec::new(), Vec::new());
    let mut open = [a >= 0, b >= 0];
    let mut tmp = [0u8; 8192];
    while open[0] || open[1] {
        let mut fds = [
            libc::pollfd { fd: if open[0] { a } else { -1 }, events: libc::POLLIN, revents: 0 },
            libc::pollfd { fd: if open[1] { b } else { -1 }, events: libc::POLLIN, revents: 0 },
        ];
        let wait_ms = match deadline {
            None => -1,
            Some(d) => {
                let left = d.saturating_duration_since(std::time::Instant::now());
                if left.is_zero() {
                    return (out.0, out.1, false);
                }
                left.as_millis().clamp(1, i32::MAX as u128) as i32
            }
        };
        if libc::poll(fds.as_mut_ptr(), 2, wait_ms) < 0 {
            if std::io::Error::last_os_error().kind() == std::io::ErrorKind::Interrupted {
                continue;
            }
            break;
        }
        for k in 0..2 {
            if !open[k] || fds[k].revents == 0 {
                continue;
            }
            let n = libc::read(fds[k].fd, tmp.as_mut_ptr() as *mut c_void, tmp.len());
            if n > 0 {
                let dst = if k == 0 { &mut out.0 } else { &mut out.1 };
                dst.extend_from_slice(&tmp[..n as usize]);
            } else if n == 0
                || std::io::Error::last_os_error().kind() != std::io::ErrorKind::Interrupted
            {
                open[k] = false;
            }
        }
    }
    (out.0, out.1, true)
}

// DAEMON-6: a forked `morloc` is limited in CPU time by ulimit, and in wall
// time here, since a child blocked on I/O spends no CPU.
pub(super) unsafe fn drain_child(child: &EvalChild, a: i32, b: i32, cpu_seconds: i32) -> (Vec<u8>, Vec<u8>, bool) {
    if cpu_seconds <= 0 {
        return drain_pair(a, b, None);
    }
    let limit = std::time::Duration::from_secs(cpu_seconds as u64 * EVAL_WALL_PER_CPU);
    let (mut out, mut err, finished) = drain_pair(a, b, Some(std::time::Instant::now() + limit));
    if finished {
        return (out, err, true);
    }
    for sig in [libc::SIGTERM, libc::SIGKILL] {
        child.signal(sig);
        let (o, e, done) = drain_pair(a, b, Some(std::time::Instant::now() + EVAL_DRAIN_AFTER_KILL));
        out.extend(o);
        err.extend(e);
        if done {
            break;
        }
    }
    (out, err, false)
}

const EVAL_DRAIN_AFTER_KILL: std::time::Duration = std::time::Duration::from_secs(1);
