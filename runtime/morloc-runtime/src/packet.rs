//! Packet protocol: header layout (stateless, in types crate) plus the
//! runtime-tunable config statics (defined here so the nexus does not
//! duplicate them via the rlib).

pub use morloc_runtime_types::packet::*;

// ── Inline threshold (runtime-tunable; stays in libmorloc.so) ──────────────

// Runtime-tunable copy of the inline threshold, in bytes. Data with a
// flat size <= this value is embedded directly in the packet (MESG);
// larger payloads are routed via SHM (RPTR) or, when SHM is disabled,
// via a temp file (FILE).
pub static INLINE_THRESHOLD: std::sync::atomic::AtomicUsize =
    std::sync::atomic::AtomicUsize::new(MORLOC_INLINE_THRESHOLD);

const _: () = assert!(morloc_runtime_types::env::INLINE_BYTES.kind.default == MORLOC_INLINE_THRESHOLD as u64);

// Runtime-tunable SHM enable flag. False = data over the inline
// threshold is written to a temp file instead of shared memory.
pub static SHM_ENABLED: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(true);

/// Process-wide serialization gate for any test that mutates or
/// observes [`INLINE_THRESHOLD`] / [`SHM_ENABLED`] / the file-packet
/// tmpdir. Without it, `cargo test`'s default multi-threaded
/// runner interleaves a test's writes with another's reads, producing
/// nondeterministic failures.
///
/// Each test acquires the lock at entry; the guard is dropped at
/// the end of the test. Lock contention is irrelevant -- the
/// shared atomics need exclusive access for the duration of any
/// observation that depends on a specific value.
#[cfg(test)]
pub static TEST_CONFIG_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

// Read the live inline threshold. Cheap and lock-free.
#[inline]
pub fn inline_threshold() -> usize {
    ensure_config_loaded();
    INLINE_THRESHOLD.load(std::sync::atomic::Ordering::Relaxed)
}

static CODE_CHECKS: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Whether this is a debug build, whose values the program builds are
/// checked against their types (`origin`). Cheap and lock-free.
#[inline]
pub fn code_checks() -> bool {
    ensure_config_loaded();
    CODE_CHECKS.load(std::sync::atomic::Ordering::Relaxed)
}

static VERIFY_INDEX: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Whether `@open` as an IFile checks a final footer's index against the
/// file's sub-packets (SLOT-30): in a debug build, or when asked for.
pub fn verify_index_on_open() -> bool {
    ensure_config_loaded();
    VERIFY_INDEX.load(std::sync::atomic::Ordering::Relaxed) || code_checks() || cfg!(debug_assertions)
}

// Read the live SHM-enabled flag. Cheap and lock-free.
#[inline]
pub fn shm_enabled() -> bool {
    ensure_config_loaded();
    SHM_ENABLED.load(std::sync::atomic::Ordering::Relaxed)
}

pub(crate) struct Config {
    loaded: bool,
    tmpdir: Option<String>,
    keep_files: bool,
}

pub(crate) static TMPDIR: crate::fork_policy::Held<Config> =
    crate::fork_policy::Held::new(12, Config { loaded: false, tmpdir: None, keep_files: false });

static CONFIG_LOADED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// The configured temp directory; None for the default temp base.
pub fn file_packet_tmpdir() -> Option<String> {
    ensure_config_loaded();
    TMPDIR.lock().tmpdir.clone()
}

/// Whether a packet file sent without shared memory outlives its read.
pub fn keep_file_packets() -> bool {
    ensure_config_loaded();
    TMPDIR.lock().keep_files
}

/// Override the file-packet tmpdir; empty is unset.
pub fn set_file_packet_tmpdir(path: Option<String>) {
    TMPDIR.lock().tmpdir = path.filter(|p| !p.is_empty());
}

// INIT-2: the environment is read before the TMPDIR lock is taken; a
// thread forking through std holds the environment lock across prepare.
fn ensure_config_loaded() {
    use std::sync::atomic::Ordering;
    if CONFIG_LOADED.load(Ordering::Acquire) {
        return;
    }
    use morloc_runtime_types::env;
    let or_exit = |r: Result<bool, env::EnvError>| r.unwrap_or_else(|e| env::exit_on(e));
    let inline = env::INLINE_BYTES.is_set().then(|| env::INLINE_BYTES.get().unwrap_or_else(|e| env::exit_on(e)));
    let no_shm = !or_exit(env::SHM.get());
    let tmpdir = env::TMPDIR.get().map(|p| p.to_string_lossy().into_owned());
    let code_checks = or_exit(env::CODE_CHECKS.get());
    let verify_index = or_exit(env::VERIFY_INDEX.get());
    let keep_files = or_exit(env::KEEP_FILE_PACKETS.get());
    let mut config = TMPDIR.lock();
    if config.loaded {
        return;
    }
    if let Some(n) = inline {
        INLINE_THRESHOLD.store(n as usize, Ordering::Relaxed);
    }
    if no_shm {
        SHM_ENABLED.store(false, Ordering::Relaxed);
    }
    if code_checks {
        CODE_CHECKS.store(true, Ordering::Relaxed);
    }
    if verify_index {
        VERIFY_INDEX.store(true, Ordering::Relaxed);
    }
    if tmpdir.is_some() {
        config.tmpdir = tmpdir;
    }
    config.keep_files = keep_files;
    config.loaded = true;
    CONFIG_LOADED.store(true, Ordering::Release);
}

#[cfg(test)]
mod fork_tests {
    use super::*;
    use std::sync::{Arc, Barrier};

    #[test]
    fn a_child_forked_while_a_thread_holds_the_temp_dir_lock_can_read_it() {
        let _ = file_packet_tmpdir();
        let held = Arc::new(Barrier::new(2));
        let holder = {
            let held = Arc::clone(&held);
            std::thread::spawn(move || {
                let guard = TMPDIR.lock();
                held.wait();
                std::thread::sleep(std::time::Duration::from_millis(100));
                drop(guard);
            })
        };
        held.wait();
        let ok = crate::fork_policy::exits_cleanly_in_a_forked_child(|| {
            let _ = file_packet_tmpdir();
            true
        });
        holder.join().unwrap();
        assert!(ok, "a forked child blocked on a lock its parent's thread held at fork");
    }
}
