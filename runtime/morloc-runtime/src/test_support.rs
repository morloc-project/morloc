use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};

/// Serializes tests against the process-global SHM arena. There is one arena
/// per process, so a test that tears it down cannot run beside a test that is
/// allocating in it: readers share the arena built by `init_test_shm`, while
/// a test that drives `shinit`/`shclose` itself takes the exclusive guard.
///
/// How readers and writers wait for each other is set by
/// `test_arena_lock_tests`.
pub(crate) struct TestArenaLock {
    state: std::sync::Mutex<TestArenaState>,
    turn: std::sync::Condvar,
}

#[derive(Default)]
struct TestArenaState {
    readers: usize,
    writer: bool,
    writers_waiting: usize,
}

const READER_PATIENCE: std::time::Duration = std::time::Duration::from_millis(500);

thread_local! {
    static READS_HELD: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

static SHM_TEST_ARENA: TestArenaLock = TestArenaLock {
    state: std::sync::Mutex::new(TestArenaState { readers: 0, writer: false, writers_waiting: 0 }),
    turn: std::sync::Condvar::new(),
};

impl TestArenaLock {
    fn state(&self) -> std::sync::MutexGuard<'_, TestArenaState> {
        self.state.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    fn read(&self) {
        let nested = READS_HELD.with(|n| n.get()) > 0;
        let deadline = std::time::Instant::now() + READER_PATIENCE;
        let mut st = self.state();
        loop {
            let now = std::time::Instant::now();
            let defer = !nested && st.writers_waiting > 0 && now < deadline;
            if !st.writer && !defer {
                break;
            }
            st = if st.writer {
                self.turn.wait(st).unwrap_or_else(|poisoned| poisoned.into_inner())
            } else {
                self.turn.wait_timeout(st, deadline - now).unwrap_or_else(|poisoned| poisoned.into_inner()).0
            };
        }
        st.readers += 1;
        drop(st);
        READS_HELD.with(|n| n.set(n.get() + 1));
    }

    fn write(&self) {
        let mut st = self.state();
        st.writers_waiting += 1;
        while st.writer || st.readers > 0 {
            st = self.turn.wait(st).unwrap_or_else(|poisoned| poisoned.into_inner());
        }
        st.writers_waiting -= 1;
        st.writer = true;
    }
}

/// Shared hold on the test arena; see `TestArenaLock`.
pub(crate) struct ArenaShared(std::thread::ThreadId);

/// Exclusive hold on the test arena; see `TestArenaLock`.
pub(crate) struct ArenaOwned(());

impl Drop for ArenaShared {
    fn drop(&mut self) {
        if self.0 == std::thread::current().id() {
            READS_HELD.with(|n| n.set(n.get().saturating_sub(1)));
        }
        SHM_TEST_ARENA.state().readers -= 1;
        SHM_TEST_ARENA.turn.notify_all();
    }
}

impl Drop for ArenaOwned {
    fn drop(&mut self) {
        // SLOT-32: a writer left running takes a share of every later test's
        // queue bytes.
        if !std::thread::panicking() {
            let left = stray_stream_writers();
            if !left.is_empty() {
                SHM_TEST_ARENA.state().writer = false;
                SHM_TEST_ARENA.turn.notify_all();
                panic!("a test left streams written: {left:?}");
            }
        }
        SHM_TEST_ARENA.state().writer = false;
        SHM_TEST_ARENA.turn.notify_all();
    }
}


mod test_arena_lock_tests {
    // A reader that joins a thread taking its own read guard must finish
    // even with a writer queued in between. The bound runs from the outer
    // read: taking it may wait on a writer elsewhere in the run.
    #[test]
    fn a_nested_reader_is_not_blocked_by_a_queued_writer() {
        let (held_tx, held_rx) = std::sync::mpsc::channel();
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            let outer = crate::init_test_shm();
            held_tx.send(()).unwrap();
            let (queued_tx, queued_rx) = std::sync::mpsc::channel();
            let writer = std::thread::spawn(move || {
                queued_tx.send(()).unwrap();
                drop(crate::own_test_shm());
            });
            queued_rx.recv().unwrap();
            std::thread::sleep(std::time::Duration::from_millis(100));
            std::thread::spawn(|| drop(crate::init_test_shm())).join().unwrap();
            done_tx.send(()).unwrap();
            drop(outer);
            writer.join().unwrap();
        });
        held_rx.recv().unwrap();
        done_rx
            .recv_timeout(std::time::Duration::from_secs(10))
            .expect("nested readers deadlocked behind a queued writer");
    }

    // A reader whose thread already holds a read guard takes another at once,
    // ahead of a queued writer.
    #[test]
    fn a_reader_nested_on_its_own_thread_does_not_wait_for_a_queued_writer() {
        let outer = crate::init_test_shm();
        let (queued_tx, queued_rx) = std::sync::mpsc::channel();
        let writer = std::thread::spawn(move || {
            queued_tx.send(()).unwrap();
            drop(crate::own_test_shm());
        });
        queued_rx.recv().unwrap();
        std::thread::sleep(std::time::Duration::from_millis(100));
        let began = std::time::Instant::now();
        drop(crate::init_test_shm());
        let took = began.elapsed();
        drop(outer);
        writer.join().unwrap();
        assert!(took < super::READER_PATIENCE / 2, "a nested read on its own thread waited {took:?}");
    }
}

/// The paths of the streams this process still writes, waiting a moment for
/// writers that are finishing; any left are stopped.
fn stray_stream_writers() -> Vec<String> {
    if crate::shm::get_common_basename().is_empty() {
        return Vec::new();
    }
    let began = std::time::Instant::now();
    let mut left = crate::custody::hosted_slots();
    while !left.is_empty() && began.elapsed() < std::time::Duration::from_secs(2) {
        std::thread::sleep(std::time::Duration::from_millis(10));
        left = crate::custody::hosted_slots();
    }
    let paths: Vec<String> = left
        .iter()
        .map(|&(slot, gen)| crate::stream::handle_path(crate::stream::pack_handle(gen, slot)).unwrap_or_else(|e| e.to_string()))
        .collect();
    if !paths.is_empty() {
        crate::custody::stop_before_unmap();
    }
    paths
}

/// Shared test SHM initialization. Call from all test modules and hold the
/// returned guard for the body of the test.
#[must_use]
pub(crate) fn init_test_shm() -> ArenaShared {
    SHM_TEST_ARENA.read();
    let guard = ArenaShared(std::thread::current().id());
    ensure_test_arena();
    guard
}

pub(crate) fn signal_test_child(pid: libc::pid_t, sig: libc::c_int) {
    // A pid of 0 or -1 names a process group or every process, which on a CI
    // runner includes the runner itself.
    assert!(pid > 0 && pid != unsafe { libc::getpid() }, "refusing to signal pid {pid}");
    unsafe { libc::kill(pid, sig) };
}

/// Exclusive access for tests that build and tear down their own arena.
#[must_use]
pub(crate) fn own_test_shm() -> ArenaOwned {
    SHM_TEST_ARENA.write();
    let left = stray_stream_writers();
    if !left.is_empty() {
        eprintln!("streams written by an earlier test were still open: {left:?}");
    }
    ArenaOwned(())
}

/// Write an executable script from another process. A file this process
/// opened for writing can be inherited by a test's forked child, and exec'ing
/// it fails with ETXTBSY until that child exits.
pub(crate) fn write_test_executable(path: &std::path::Path, script: &str) {
    let status = std::process::Command::new("sh")
        .args(["-c", "printf '%s' \"$1\" > \"$2\" && chmod 755 \"$2\"", "sh", script])
        .arg(path)
        .status()
        .unwrap();
    assert!(status.success(), "writing {} failed", path.display());
}

/// Exclusive access with the shared arena guaranteed live. For tests that
/// drive process-global companion state -- the stream and stdio registries --
/// which, like the arena, exist once per process and cannot be shared.
#[must_use]
pub(crate) fn own_test_registry() -> ArenaOwned {
    let guard = own_test_shm();
    ensure_test_arena();
    guard
}

fn ensure_test_arena() {
    static INIT: std::sync::Mutex<()> = std::sync::Mutex::new(());
    let _init = INIT.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
    // Deliberately not one-shot: an arena-owning test may have called shclose
    // since the last caller, resetting the allocator to its pre-shinit state.
    static SWEPT: std::sync::Once = std::sync::Once::new();
    SWEPT.call_once(sweep_dead_test_arenas);
    if crate::shm::get_common_basename().is_empty() {
        let tmpdir = std::env::temp_dir();
        let test_dir = tmpdir.join(format!("morloc_test_{}", std::process::id()));
        let _ = std::fs::create_dir_all(&test_dir);
        crate::shm::shm_set_fallback_dir(test_dir.to_str().unwrap());
        let basename = format!("/morloc-{}-test-arena", std::process::id());
        crate::shm::shinit(&basename, 0x100000).unwrap(); // 1MB
        static AT_EXIT: std::sync::Once = std::sync::Once::new();
        AT_EXIT.call_once(|| unsafe {
            libc::atexit(remove_test_arena);
        });
    }
    crate::custody::test_host();
}

/// Remove this process's test arena at exit: statics are never dropped, so
/// without this every test run leaves its arena behind. Only names are
/// removed, taking no lock a stuck test thread might hold; the kernel
/// releases the mappings. Volumes are found by their markers, since growth
/// volumes take random indices.
extern "C" fn remove_test_arena() {
    remove_marked_dir(&std::env::temp_dir().join(format!("morloc_test_{}", std::process::id())));
    let _ = std::fs::remove_file(custody_socket(std::process::id()));
}

pub(crate) fn custody_socket(pid: u32) -> std::path::PathBuf {
    std::env::temp_dir().join(format!("morloc-test-custody-{pid}.sock"))
}

/// Remove what earlier test processes that were killed (a timeout, an
/// interrupted run) left behind: they never reach their exit cleanup, and
/// their shared memory would otherwise stay until reboot, filling /dev/shm
/// run after run. Their directories end in the dead process's pid.
fn sweep_dead_test_arenas() {
    remove_left_by(|pid| !morloc_runtime_types::process::alive(pid, 0));
}

/// Remove the test directories and custody sockets of the processes whose
/// pid `gone` holds for.
fn remove_left_by(gone: impl Fn(u32) -> bool) {
    let Ok(entries) = std::fs::read_dir(std::env::temp_dir()) else { return };
    for e in entries.flatten() {
        let name = e.file_name().to_string_lossy().into_owned();
        if let Some(pid) = name.strip_prefix("morloc-test-custody-").and_then(|s| s.strip_suffix(".sock")) {
            if pid.parse::<u32>().is_ok_and(&gone) {
                let _ = std::fs::remove_file(e.path());
            }
            continue;
        }
        if !name.starts_with("morloc_test_") {
            continue;
        }
        if name.rsplit('_').next().and_then(|p| p.parse::<u32>().ok()).is_some_and(&gone) {
            remove_marked_dir(&e.path());
        }
    }
}

/// The shared-memory objects recorded by markers in `dir` (see
/// `shm::marker_path`), by name with its leading `/`.
pub(crate) fn marked_segments(dir: &std::path::Path) -> Vec<String> {
    std::fs::read_dir(dir)
        .map(|d| {
            d.flatten()
                .filter_map(|e| e.file_name().into_string().ok())
                .filter_map(|n| n.strip_suffix(morloc_runtime_types::shm_names::MARKER_SUFFIX).map(|s| format!("/{s}")))
                .collect()
        })
        .unwrap_or_default()
}

/// A fallback directory of a test's own, set for the process while the
/// value lives. Dropping it restores the previous one and removes the
/// directory with every shared-memory object it records, so no later test
/// is left pointing at a directory that is gone.
pub(crate) struct ScopedFallback {
    dir: std::path::PathBuf,
    prev: Option<String>,
}

impl ScopedFallback {
    pub(crate) fn new(tag: &str) -> Self {
        let dir = std::env::temp_dir().join(format!("morloc_test_{tag}_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let prev = crate::shm::get_fallback_dir();
        crate::shm::shm_set_fallback_dir(dir.to_str().unwrap());
        ScopedFallback { dir, prev }
    }

    pub(crate) fn path(&self) -> &std::path::Path {
        &self.dir
    }
}

impl Drop for ScopedFallback {
    fn drop(&mut self) {
        crate::shm::shm_set_fallback_dir(self.prev.as_deref().unwrap_or(""));
        remove_marked_dir(&self.dir);
    }
}

/// Remove every shared-memory object recorded in `dir`, then `dir`.
pub(crate) fn remove_marked_dir(dir: &std::path::Path) {
    for name in marked_segments(dir) {
        if let Ok(c) = std::ffi::CString::new(name) {
            unsafe { libc::shm_unlink(c.as_ptr()) };
        }
    }
    let _ = std::fs::remove_dir_all(dir);
}

/// A directory of a test's own. Named
/// `morloc_test_..._<pid>`, so `sweep_dead_test_arenas` removes one a killed
/// run left.
pub(crate) struct TempDir(PathBuf);

impl TempDir {
    #[must_use]
    pub(crate) fn new(tag: &str) -> Self {
        static SEQ: AtomicU64 = AtomicU64::new(0);
        let n = SEQ.fetch_add(1, Ordering::Relaxed);
        let dir = std::env::temp_dir().join(format!("morloc_test_{tag}_{n}_{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        TempDir(dir)
    }
}

impl std::ops::Deref for TempDir {
    type Target = Path;
    fn deref(&self) -> &Path {
        &self.0
    }
}

impl AsRef<Path> for TempDir {
    fn as_ref(&self) -> &Path {
        &self.0
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

/// A value a test sets in place of the runtime's own.
pub(crate) struct Knob(AtomicU64);

const UNSET: u64 = u64::MAX;

impl Knob {
    const fn new() -> Self {
        Knob(AtomicU64::new(UNSET))
    }

    pub(crate) fn get(&self) -> Option<u64> {
        Some(self.0.load(Ordering::SeqCst)).filter(|&v| v != UNSET)
    }

    #[must_use]
    pub(crate) fn set(&'static self, v: u64) -> KnobGuard {
        assert_ne!(v, UNSET);
        KnobGuard { knob: self, prev: self.0.swap(v, Ordering::SeqCst) }
    }
}

pub(crate) struct KnobGuard {
    knob: &'static Knob,
    prev: u64,
}

impl Drop for KnobGuard {
    fn drop(&mut self) {
        self.knob.0.store(self.prev, Ordering::SeqCst);
    }
}

pub(crate) static WRITE_BUFFER_BYTES: Knob = Knob::new();
pub(crate) static IFILE_CACHE_BYTES: Knob = Knob::new();
pub(crate) static QUEUE_BYTES: Knob = Knob::new();
pub(crate) static WRITE_BEHIND_DEPTH: Knob = Knob::new();

/// A test hook a test arms.
pub(crate) struct Armed<T: 'static>(&'static std::sync::Mutex<Option<T>>);

#[must_use]
pub(crate) fn arm<T>(hook: &'static std::sync::Mutex<Option<T>>, value: T) -> Armed<T> {
    *hook.lock().unwrap_or_else(|poisoned| poisoned.into_inner()) = Some(value);
    Armed(hook)
}

impl<T> Drop for Armed<T> {
    fn drop(&mut self) {
        *self.0.lock().unwrap_or_else(|poisoned| poisoned.into_inner()) = None;
    }
}

// Written directly: a forked test process's captured output dies with it.
fn report_status(what: &str, status: i32) {
    let line = format!("{what} ended with status {status}\n");
    unsafe { libc::write(2, line.as_ptr() as *const libc::c_void, line.len()) };
}

pub(crate) fn exits_cleanly_in_a_forked_child(work: impl FnOnce() -> bool) -> bool {
    let status = fork_child(60, work).wait();
    if status != 0 {
        report_status("a forked test process", status);
    }
    status == 0
}

/// A forked child, reaped by `wait`.
pub(crate) struct Child(libc::pid_t);

/// Fork a child that runs `work` and exits 0 if it returns true, 1 if it
/// returns false or panics, and 114 if it is still running after `seconds`.
pub(crate) fn fork_child(seconds: u32, work: impl FnOnce() -> bool) -> Child {
    let pid = unsafe { libc::fork() };
    assert!(pid >= 0, "fork failed");
    if pid == 0 {
        run_in_child(seconds, work);
    }
    Child(pid)
}

impl Child {
    pub(crate) fn pid(&self) -> libc::pid_t {
        self.0
    }

    /// See `wait_status`.
    pub(crate) fn wait(self) -> i32 {
        wait_status(self.0)
    }
}

const REAP_PATIENCE: std::time::Duration = std::time::Duration::from_secs(90);

/// The exit status of child `pid`, or 100 plus the signal that ended it; 2
/// if it cannot be waited for, and 115 if it outlives `REAP_PATIENCE` and
/// is killed.
pub(crate) fn wait_status(pid: libc::pid_t) -> i32 {
    if pid < 0 {
        return 2;
    }
    let deadline = std::time::Instant::now() + REAP_PATIENCE;
    let mut nap = std::time::Duration::from_micros(50);
    let mut st = 0;
    loop {
        let r = unsafe { libc::waitpid(pid, &mut st, libc::WNOHANG) };
        if r == pid {
            break;
        }
        if r < 0 && std::io::Error::last_os_error().raw_os_error() != Some(libc::EINTR) {
            return 2;
        }
        if std::time::Instant::now() > deadline {
            unsafe { libc::kill(pid, libc::SIGKILL) };
            unsafe { libc::waitpid(pid, &mut st, 0) };
            let line = format!("forked test process {pid} still ran after {REAP_PATIENCE:?} and was killed\n");
            unsafe { libc::write(2, line.as_ptr() as *const libc::c_void, line.len()) };
            return 115;
        }
        std::thread::sleep(nap);
        nap = (nap * 2).min(std::time::Duration::from_millis(10));
    }
    if libc::WIFEXITED(st) { libc::WEXITSTATUS(st) } else { 100 + libc::WTERMSIG(st) }
}

extern "C" fn exit_on_alarm(_: libc::c_int) {
    unsafe { libc::_exit(114) };
}

pub(crate) fn run_in_child(seconds: u32, work: impl FnOnce() -> bool) -> ! {
    unsafe { libc::signal(libc::SIGALRM, exit_on_alarm as *const () as libc::sighandler_t) };
    unsafe { libc::alarm(seconds) };
    let ok = match std::panic::catch_unwind(std::panic::AssertUnwindSafe(work)) {
        Ok(ok) => ok,
        Err(panic) => {
            let what = panic
                .downcast_ref::<String>()
                .map(String::as_str)
                .or_else(|| panic.downcast_ref::<&str>().copied())
                .unwrap_or("a panic");
            let line = format!("a forked test process panicked: {what}\n");
            unsafe { libc::write(2, line.as_ptr() as *const libc::c_void, line.len()) };
            false
        }
    };
    unsafe { libc::_exit(if ok { 0 } else { 1 }) }
}

// FORK-14: runs `body` as pid 1 of new user and pid namespaces; None where unavailable.
#[cfg(target_os = "linux")]
pub(crate) fn as_pid_one(body: impl FnOnce() -> bool) -> Option<bool> {
    let uid = unsafe { libc::getuid() };
    let gid = unsafe { libc::getgid() };
    let child = unsafe { libc::fork() };
    assert!(child >= 0);
    if child == 0 {
        if unsafe { libc::unshare(libc::CLONE_NEWUSER | libc::CLONE_NEWPID) } != 0 {
            unsafe { libc::_exit(77) };
        }
        let mapped = std::fs::write("/proc/self/setgroups", "deny").is_ok()
            && std::fs::write("/proc/self/uid_map", format!("0 {uid} 1")).is_ok()
            && std::fs::write("/proc/self/gid_map", format!("0 {gid} 1")).is_ok();
        if !mapped {
            unsafe { libc::_exit(77) };
        }
        let one = unsafe { libc::fork() };
        if one == 0 {
            run_in_child(60, || {
                let one = std::process::id() == 1;
                if !one {
                    report_status("a process meant to be pid one is not; its pid", std::process::id() as i32);
                }
                one && body()
            });
        }
        unsafe { libc::_exit(wait_status(one)) };
    }
    match wait_status(child) {
        77 if !morloc_runtime_types::env::TEST_REQUIRE_NAMESPACES.get().unwrap() => {
            eprintln!("skipped: unprivileged user and pid namespaces are unavailable");
            None
        }
        code => {
            if code != 0 {
                report_status("the pid-one process", code);
            }
            Some(code == 0)
        }
    }
}

// FORK-14: runs `work` in a descendant that is pid 1 of its own namespace.
#[cfg(target_os = "linux")]
pub(crate) fn in_a_descendant_with_the_same_pid(work: impl FnOnce() -> bool) -> bool {
    let me = std::process::id();
    let child = unsafe { libc::fork() };
    assert!(child >= 0);
    if child == 0 {
        if unsafe { libc::unshare(libc::CLONE_NEWPID) } != 0 {
            unsafe { libc::_exit(78) };
        }
        let descendant = unsafe { libc::fork() };
        if descendant == 0 {
            run_in_child(60, || std::process::id() == me && work());
        }
        unsafe { libc::_exit(wait_status(descendant)) };
    }
    // 78: no new pid namespace; 1: the work returned false; 114: timed out;
    // over 100: killed by signal (status - 100).
    let status = wait_status(child);
    if status != 0 {
        report_status("the same-pid descendant", status);
    }
    status == 0
}

/// The libtest path of test `$name`, defined in the calling module, for
/// `child_command`.
macro_rules! child_test {
    ($name:ident) => {{
        let _: fn() = $name;
        concat!(module_path!(), "::", stringify!($name))
    }};
}
pub(crate) use child_test;

/// Whether this process is a test binary rerun by `child_command`.
pub(crate) fn is_test_child() -> bool {
    std::env::var_os(morloc_runtime_types::env::TEST_CHILD.name).is_some()
}

/// A command that reruns this test binary to run only `test`, a path from
/// `child_test!`, without the text checks a developer may have set.
pub(crate) fn child_command(test: &str) -> std::process::Command {
    use morloc_runtime_types::env;
    let test = test.split_once("::").map_or(test, |(_, path)| path);
    let mut cmd = std::process::Command::new(std::env::current_exe().unwrap());
    cmd.args([test, "--exact", "--include-ignored", "--test-threads=1", "--nocapture"])
        .env(env::TEST_CHILD.name, test)
        .stdin(std::process::Stdio::null());
    let limit = CHILD_PATIENCE.as_secs() as libc::c_uint + 30;
    // SAFETY: alarm is async-signal-safe.
    unsafe {
        std::os::unix::process::CommandExt::pre_exec(&mut cmd, move || {
            libc::alarm(limit);
            Ok(())
        });
    }
    for v in [env::UTF8_CHECK.name, env::PROGRAM_UTF8_CHECK.name, env::CODE_CHECKS.name] {
        cmd.env_remove(v);
    }
    cmd
}

const CHILD_PATIENCE: std::time::Duration = std::time::Duration::from_secs(300);

/// Run `cmd` from `child_command`, failing unless it ran its one test and
/// ended within `CHILD_PATIENCE`, and remove what the child left. Its output
/// goes to this test's own captured output.
pub(crate) fn run_child(cmd: std::process::Command) -> std::process::Output {
    run_child_with(cmd, std::process::Stdio::piped())
}

fn run_child_with(mut cmd: std::process::Command, stderr: std::process::Stdio) -> std::process::Output {
    use std::io::Read;
    use std::os::unix::process::CommandExt;
    let mut child = cmd.stdout(std::process::Stdio::piped()).stderr(stderr).process_group(0).spawn().unwrap();
    let pid = child.id();
    let drain = |r: Option<Box<dyn Read + Send>>| {
        std::thread::spawn(move || {
            let mut buf = Vec::new();
            if let Some(mut r) = r {
                let _ = r.read_to_end(&mut buf);
            }
            buf
        })
    };
    let out = drain(child.stdout.take().map(|r| Box::new(r) as Box<dyn Read + Send>));
    let err = drain(child.stderr.take().map(|r| Box::new(r) as Box<dyn Read + Send>));
    let deadline = std::time::Instant::now() + CHILD_PATIENCE;
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break Some(status);
        }
        if std::time::Instant::now() > deadline {
            unsafe { libc::kill(-(pid as libc::pid_t), libc::SIGKILL) };
            let _ = child.wait();
            break None;
        }
        std::thread::sleep(std::time::Duration::from_millis(5));
    };
    unsafe { libc::kill(-(pid as libc::pid_t), libc::SIGKILL) };
    let out = std::process::Output {
        status: status.unwrap_or_else(|| std::os::unix::process::ExitStatusExt::from_raw(libc::SIGKILL)),
        stdout: out.join().unwrap(),
        stderr: err.join().unwrap(),
    };
    remove_left_by(|p| p == pid);
    let stdout = String::from_utf8_lossy(&out.stdout);
    print!("{stdout}");
    eprint!("{}", String::from_utf8_lossy(&out.stderr));
    assert!(status.is_some(), "{cmd:?} ran past {CHILD_PATIENCE:?} and was killed");
    assert!(stdout.contains("running 1 test\n"), "{cmd:?} ran no test");
    out
}

/// The exit code of `test` rerun as a child with `env` set, or -1 if a
/// signal ended it. Its stderr goes to /dev/null.
/// As `rerun`, with the child's output.
pub(crate) fn rerun_output(test: &str, env: &[(&str, &str)]) -> std::process::Output {
    let mut cmd = child_command(test);
    cmd.envs(env.iter().copied());
    run_child_with(cmd, std::process::Stdio::piped())
}

pub(crate) fn rerun(test: &str, env: &[(&str, &str)]) -> i32 {
    let mut cmd = child_command(test);
    cmd.envs(env.iter().copied());
    run_child_with(cmd, std::process::Stdio::piped()).status.code().unwrap_or(-1)
}

/// Write the batch `json`, of list type `list`, to stream `h`.
pub(crate) fn write_json_batch(h: i64, list: &crate::schema::Schema, json: &str, level: crate::compression::CompressionLevel) {
    let v = crate::json::read_json_with_schema(json, list).unwrap();
    crate::stream::write_subpacket(h, level, v).unwrap();
    crate::shm::shfree(v).unwrap();
}

/// Write a stream file at `path` of list type `list`, one flushed
/// sub-packet per batch.
pub(crate) fn write_stream<S: AsRef<str>>(path: &Path, list: &str, level: u8, batches: &[S]) {
    let schema = crate::schema::parse_schema(list).unwrap();
    let level = crate::compression::CompressionLevel::from_u8(level).unwrap();
    let w = crate::stream::open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root(list)).unwrap();
    for b in batches {
        write_json_batch(w, &schema, b.as_ref(), level);
        crate::stream::shared_flush_buffer(w).unwrap();
    }
    crate::stream::close_handle(w).unwrap();
}

/// A xorshift64 generator.
pub(crate) struct Rng(pub(crate) u64);

impl Rng {
    /// A generator whose state is spread from `seed`, never zero.
    pub(crate) fn scrambled(seed: u64) -> Self {
        Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1)
    }

    pub(crate) fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }

    pub(crate) fn below(&mut self, n: u64) -> u64 {
        self.next() % n
    }

    pub(crate) fn index(&mut self, n: usize) -> usize {
        self.below(n as u64) as usize
    }

    pub(crate) fn chance(&mut self, num: u64, den: u64) -> bool {
        self.below(den) < num
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    #[should_panic(expected = "ran no test")]
    fn a_rerun_of_a_test_that_does_not_exist_fails() {
        rerun("morloc_runtime::test_support::tests::no_such_test", &[]);
    }

    #[test]
    fn a_knob_guard_restores_what_it_replaced() {
        static K: Knob = Knob::new();
        let outer = K.set(1);
        let inner = K.set(2);
        assert_eq!(K.get(), Some(2));
        drop(inner);
        assert_eq!(K.get(), Some(1));
        drop(outer);
        assert_eq!(K.get(), None);
    }

    #[test]
    fn a_temp_dir_is_removed_when_it_drops() {
        let dir = TempDir::new("removed");
        let path = dir.to_path_buf();
        std::fs::write(dir.join("f"), b"x").unwrap();
        drop(dir);
        assert!(!path.exists());
    }
}

/// A schema root parsed from `text`, as a header or a pool's table gives one.
pub(crate) fn root(text: &str) -> std::sync::Arc<morloc_runtime_types::schema::SchemaRoot> {
    morloc_runtime_types::schema::SchemaRoot::parse(text).unwrap_or_else(|e| panic!("{text:?}: {e}"))
}

/// The root of a tree built in a test, written as the runtime renders it.
pub(crate) fn root_of(tree: &morloc_runtime_types::schema::Schema) -> std::sync::Arc<morloc_runtime_types::schema::SchemaRoot> {
    root(&morloc_runtime_types::schema::schema_to_string(tree).unwrap())
}
