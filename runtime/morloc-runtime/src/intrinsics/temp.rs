use super::*;

//
// @tmpfile creates a fresh empty file in the morloc tmpdir and registers it
// against the call that is running. The whole-form handler synthesis gathers a
// stream into this file, applies the handler, then removes it with @close(path)
// (mlc_unlink_tmp). Any temp still registered when the call ends is swept by
// end_dispatch (from pool_dispatch_packet), so a handler that raises mid-call
// cannot leak the file.
//
// The registry is process-wide and keyed by call id, not thread. A manifold may
// spawn threads -- that is how a native parallel map is written -- and a temp
// created on one of them belongs to the call, so the call can close it and the
// sweep can reclaim it. Keying on the thread instead strands such a file: it is
// invisible to @close from the manifold's own thread and to the sweep, which
// also runs there.
//
// A thread the runtime did not start carries no call id (TEMP_OWNER_NONE),
// so its temps are recorded unowned, with the dispatch id current when they
// were made (FORK-16). They belong to every dispatch then running, and are
// reclaimed at the first dispatch end after which none of those is still
// running, however busy the process stays. A detached thread that outlives
// those dispatches is outside this contract -- it is already using
// call-scoped state after the call is gone.

struct TempEntry {
    /// Call that owns the file, or TEMP_OWNER_NONE when it was created on a
    /// thread the runtime did not start.
    owner: u64,
    /// The next dispatch id when the file was made: every dispatch with a
    /// smaller id was running or done then.
    born: u64,
    path: std::path::PathBuf,
}

struct TempRegistry {
    entries: Vec<TempEntry>,
    /// Dispatches running in this process (FORK-16). Kept under the
    /// registry's lock so that reading the oldest and collecting against it
    /// are one step. A forked child whose parent had dispatches running
    /// starts with dispatch 0, which never ends.
    inflight: std::collections::BTreeSet<u64>,
}

static TEMP_REGISTRY: crate::fork_policy::Reset<TempRegistry> = crate::fork_policy::Reset::new(|| TempRegistry {
    entries: Vec::new(),
    inflight: if crate::fork_policy::inherited_dispatches() > 0 {
        std::collections::BTreeSet::from([PHANTOM_DISPATCH])
    } else {
        std::collections::BTreeSet::new()
    },
});

fn temp_registry() -> crate::fork_policy::ResetGuard<'static, TempRegistry> {
    // PANIC-4
    TEMP_REGISTRY.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock())
}

// FORK-16: the dispatches a forked child did not inherit, which never end.
const PHANTOM_DISPATCH: u64 = 0;

// FORK-16: dispatches running across the process, read by a fork's child.
static IN_FLIGHT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

pub(crate) fn dispatches_in_flight() -> usize {
    IN_FLIGHT.load(std::sync::atomic::Ordering::Relaxed)
}

/// The oldest dispatch running, if any; an unowned temp or cell born at or
/// before it is garbage.
pub(crate) fn oldest_dispatch(inflight: &std::collections::BTreeSet<u64>) -> Option<u64> {
    inflight.first().copied()
}

pub(crate) fn unowned_collectable(born: u64, oldest: Option<u64>) -> bool {
    oldest.is_none_or(|m| m >= born)
}

/// The id the next dispatch will take.
pub(crate) fn next_dispatch_id() -> u64 {
    TEMP_OWNER_COUNTER.load(std::sync::atomic::Ordering::Relaxed)
}

#[cfg(test)]
pub(super) fn forget_dispatches_for_test() {
    temp_registry().inflight.clear();
}

/// Source of dispatch identities for the temp registry.
///
/// Deliberately NOT the stream registry's `call_id`. That one is random and
/// unique across processes because it tags SHM slots a call sweep
/// reads; this registry lives in one process, so a plain counter suffices --
/// and it costs an atomic increment rather than a read from /dev/urandom on
/// every manifold dispatch. Borrowing the stream id would also start tagging
/// every `@open` in a pool as belonging to a call, changing which slots the
/// call sweep considers its own.
static TEMP_OWNER_COUNTER: std::sync::atomic::AtomicU64 =
    std::sync::atomic::AtomicU64::new(1);

/// The dispatch this thread is running, or 0 on a thread the runtime did not
/// start (a thread a manifold spawned).
pub(crate) const TEMP_OWNER_NONE: u64 = 0;

thread_local! {
    static CURRENT_TEMP_OWNER: std::cell::Cell<u64> =
        const { std::cell::Cell::new(TEMP_OWNER_NONE) };
}

/// The dispatch this thread is running. Shared with the cell registry,
/// which scopes its entries to a call the same way.
pub(crate) fn current_temp_owner() -> u64 {
    CURRENT_TEMP_OWNER.with(|c| c.get())
}

/// The run directory this process belongs to, if any.
pub(crate) fn run_dir() -> Option<std::path::PathBuf> {
    crate::shm::get_fallback_dir().filter(|d| !d.is_empty()).map(std::path::PathBuf::from)
}

/// A run's temp root (FORK-16): `temps` in the run directory, or a directory
/// named after the run under the user's `--tmpdir`. The nexus makes it and
/// removes it with the run.
pub fn run_temp_root(run_dir: &std::path::Path, user_tmpdir: Option<&str>) -> std::path::PathBuf {
    match user_tmpdir.filter(|d| !d.is_empty()) {
        Some(base) => {
            let run = run_dir.file_name().map(|n| n.to_string_lossy().into_owned()).unwrap_or_default();
            std::path::Path::new(base).join(format!("morloc-temps-{}", run))
        }
        None => run_dir.join("temps"),
    }
}

/// The run temp root for `run_dir`, as a malloc'd string the caller frees.
///
/// # Safety
/// `run_dir` must be a C string; `user_tmpdir` a C string or null.
pub(crate) unsafe fn morloc_run_temp_root(run_dir: *const c_char, user_tmpdir: *const c_char) -> *mut c_char {
    if run_dir.is_null() {
        return ptr::null_mut();
    }
    let run = CStr::from_ptr(run_dir).to_string_lossy().into_owned();
    let user = (!user_tmpdir.is_null()).then(|| CStr::from_ptr(user_tmpdir).to_string_lossy().into_owned());
    let root = run_temp_root(std::path::Path::new(&run), user.as_deref());
    match CString::new(root.to_string_lossy().into_owned()) {
        Ok(c) => libc::strdup(c.as_ptr()),
        Err(_) => ptr::null_mut(),
    }
}

/// Where this process's temp files go: its run's temp root, or outside a
/// run a private directory of its own.
pub(crate) fn temp_root() -> std::path::PathBuf {
    if let Some(run) = run_dir() {
        return run_temp_root(&run, crate::packet::file_packet_tmpdir().as_deref());
    }
    static PRIVATE: morloc_runtime_types::publish_once::PublishOnce<std::path::PathBuf> =
        morloc_runtime_types::publish_once::PublishOnce::new();
    PRIVATE
        .get_or_init(|| {
            let template = std::env::temp_dir().join("morloc-temps.XXXXXX");
            let mut buf = template.to_string_lossy().into_owned().into_bytes();
            buf.push(0);
            if unsafe { libc::mkdtemp(buf.as_mut_ptr() as *mut c_char) }.is_null() {
                return std::env::temp_dir();
            }
            buf.pop();
            std::path::PathBuf::from(String::from_utf8_lossy(&buf).into_owned())
        })
        .clone()
}

// FORK-16: each process's temps in a directory named by its token and pid
// namespace, removed once that process is gone.
pub(crate) fn process_temp_dir() -> std::path::PathBuf {
    temp_root().join(format!(
        "tmp-{:016x}-{}",
        morloc_runtime_types::process::token(),
        pid_namespace_tag()
    ))
}

// FORK-16: a pid is judged only in the namespace it was recorded in.
pub(crate) fn pid_namespace_tag() -> String {
    morloc_runtime_types::process::pid_namespace()
        .map(|ns| ns.chars().filter(|c| c.is_ascii_digit()).collect::<String>())
        .filter(|t| !t.is_empty())
        .unwrap_or_else(|| "host".to_string())
}

/// Remove this process's temp directory, as a worker does when it retires.
pub(crate) fn morloc_remove_own_temps() {
    let _ = std::fs::remove_dir_all(process_temp_dir());
}

/// Mark the start of a dispatch. Returns `(this dispatch's id, the id to
/// restore)`; the restore value matters because a pool dispatch can run
/// underneath a daemon dispatch on the same thread.
pub fn begin_dispatch() -> (u64, u64) {
    // FORK-16: the id is taken and entered as running in one step.
    let mut reg = temp_registry();
    let id = TEMP_OWNER_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    reg.inflight.insert(id);
    drop(reg);
    let prev = CURRENT_TEMP_OWNER.with(|c| {
        let old = c.get();
        c.set(id);
        old
    });
    IN_FLIGHT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    (id, prev)
}

/// @tmpfile :: <IO, Err> Str. Create a fresh empty file in the morloc tmpdir,
/// register it for removal at end-of-call, and return its path.
pub(crate) unsafe fn mlc_tmpfile(errmsg: *mut *mut c_char) -> *mut c_char {
    wrap_c_call(errmsg, ptr::null_mut(), || {
        let path = make_temp(current_temp_owner(), next_dispatch_id())?;
        let cs = CString::new(path).map_err(|_| MorlocError::Other("mlc_tmpfile: path contained NUL".into()))?;
        Ok(crate::error::malloc_cstr(&cs))
    })
}

/// A fresh empty file in the morloc tmpdir, registered for removal with the
/// call `owner` (born at dispatch id `born`) as @tmpfile registers its own.
pub(crate) fn make_temp(owner: u64, born: u64) -> Result<String, MorlocError> {
    let dir = process_temp_dir();
    let _ = std::fs::create_dir_all(&dir);
    let template = format!("{}/morloc-gather-XXXXXX\0", dir.display());
    let mut buf: Vec<u8> = template.into_bytes();
    let fd = unsafe { morloc_runtime_types::fd::mkstemp(buf.as_mut_ptr() as *mut c_char) };
    if fd < 0 {
        return Err(MorlocError::Io(std::io::Error::last_os_error()));
    }
    unsafe { libc::close(fd) };
    buf.pop(); // drop the NUL mkstemp left in place
    let path = String::from_utf8_lossy(&buf).into_owned();
    temp_registry().entries.push(TempEntry {
        owner,
        born,
        path: std::path::PathBuf::from(&path),
    });
    Ok(path)
}

/// Remove a file `make_temp` made, dropping its registration.
pub(crate) fn unlink_temp(path: &str) {
    let pb = std::path::PathBuf::from(path);
    temp_registry().entries.retain(|e| e.path != pb);
    let _ = std::fs::remove_file(&pb);
}

/// SLOT-15: whether `path` is a file @tmpfile made in this process and not
/// yet removed.
pub(crate) fn is_registered_temp(path: &str) -> bool {
    temp_registry().entries.iter().any(|e| e.path.as_os_str() == path)
}

/// SLOT-15: whether `path` lies under this run's temp root, which the run
/// removes, whichever of its processes made the file.
pub(crate) fn is_run_temp(path: &str) -> bool {
    if run_dir().is_none() {
        return false;
    }
    let p = std::path::Path::new(path);
    if p.components().any(|c| matches!(c, std::path::Component::ParentDir)) {
        return false;
    }
    let (Some(dir), Ok(root)) = (p.parent(), std::fs::canonicalize(temp_root())) else {
        return false;
    };
    std::fs::canonicalize(dir).is_ok_and(|d| d.starts_with(root))
}

/// @close on a Str path: unlink a registered temp file and drop it from the
/// call list. Errors if the path was not created by @tmpfile in this call --
/// @close is not a general file-removal tool.
pub(crate) unsafe fn mlc_unlink_tmp(
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> i32 {
    wrap_c_call(errmsg, 1, || {
        let path_str = utf8_arg(path, "mlc_unlink_tmp", "path")?;
        let pb = std::path::PathBuf::from(path_str);
        // Refused only when the file demonstrably belongs to a DIFFERENT call.
        // An unowned id on either side is a thread the runtime did not start, which
        // is evidence of nothing, so it is allowed: a spawned thread closing its
        // own call's file and a call closing a file its thread made are both the
        // ordinary case. Nothing wider is opened up by this -- paths come from
        // mkstemp, so the only way to name one is to have been handed it.
        let me = current_temp_owner();
        let unowned = TEMP_OWNER_NONE;
        let mut reg = temp_registry();
        let registered = match reg.entries.iter().position(|e| {
            e.path == pb && (me == unowned || e.owner == unowned || e.owner == me)
        }) {
            Some(i) => {
                reg.entries.remove(i);
                true
            }
            None => false,
        };
        let owned_here = reg.entries.iter().any(|e| e.path == pb);
        drop(reg);
        let gather_of_run = !owned_here
            && is_run_temp(path_str)
            && pb.file_name().is_some_and(|n| n.to_string_lossy().starts_with("morloc-gather-"));
        if !registered && !gather_of_run {
            return Err(MorlocError::Other(format!(
                "@close: '{}' is not a registered temp file; @close only removes \
                 files created by the whole-list with:/render: gather",
                path_str
            )));
        }
        if let Err(e) = std::fs::remove_file(&pb) {
            if e.kind() != std::io::ErrorKind::NotFound {
                return Err(MorlocError::Io(e));
            }
        }
        Ok(0)
    })
}

/// Mark the end of the dispatch `call_id`, restore the enclosing dispatch's id
/// `prev`, and remove any temp files still registered for `call_id`. Called from
/// pool_dispatch_packet after each dispatch returns, so a raising handler that
/// skipped its @close(path) cannot leak the gather file.
///
/// The dispatch's retirement and the sweep share one critical section, so
/// the oldest running dispatch read is the one collected against (FORK-16).
pub fn end_dispatch(call_id: u64, prev: u64) {
    CURRENT_TEMP_OWNER.with(|c| c.set(prev));
    IN_FLIGHT.fetch_sub(1, std::sync::atomic::Ordering::Relaxed);
    let oldest;
    let doomed: Vec<std::path::PathBuf> = {
        let mut reg = temp_registry();
        reg.inflight.remove(&call_id);
        oldest = oldest_dispatch(&reg.inflight);
        let mut out = Vec::new();
        reg.entries.retain(|e| {
            let collect = e.owner == call_id
                || (e.owner == TEMP_OWNER_NONE && unowned_collectable(e.born, oldest));
            if collect {
                out.push(e.path.clone());
            }
            !collect
        });
        out
    };
    for p in doomed {
        let _ = std::fs::remove_file(&p);
    }
    crate::lease::reclaim_if_due();
    crate::stream::release_ended_if_rung();
}
