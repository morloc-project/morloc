//! LIFE-7: a pool's heap policy.

use std::sync::atomic::{AtomicBool, AtomicU64, AtomicU8, AtomicUsize, Ordering};
use std::time::Duration;

static TUNED: AtomicU8 = AtomicU8::new(0);
static RUNNING: AtomicUsize = AtomicUsize::new(0);
static DIRTY: AtomicBool = AtomicBool::new(false);
static LAST_END_NS: AtomicU64 = AtomicU64::new(0);

/// LIFE-7: whether pools tune glibc malloc at all.
pub(crate) fn tuned() -> bool {
    match TUNED.load(Ordering::Relaxed) {
        1 => true,
        2 => false,
        _ => {
            use morloc_runtime_types::env;
            let on = env::MALLOC_TUNING.get().unwrap_or_else(|e| env::exit_on(e));
            TUNED.store(if on { 1 } else { 2 }, Ordering::Relaxed);
            on
        }
    }
}

/// LIFE-7: the quiet time after which a pool trims, if it does.
pub(crate) fn trim_after() -> Option<Duration> {
    use morloc_runtime_types::env;
    if !tuned() {
        return None;
    }
    let ms = env::HEAP_TRIM_IDLE_MS.get().unwrap_or_else(|e| env::exit_on(e));
    (ms > 0).then(|| Duration::from_millis(ms))
}

fn now_ns() -> u64 {
    let mut ts = libc::timespec { tv_sec: 0, tv_nsec: 0 };
    // SAFETY: LIFE-7: clock_gettime only writes the struct it is given.
    unsafe { libc::clock_gettime(libc::CLOCK_MONOTONIC, &mut ts) };
    ts.tv_sec as u64 * 1_000_000_000 + ts.tv_nsec as u64
}

pub(crate) fn dispatch_begin() {
    RUNNING.fetch_add(1, Ordering::AcqRel);
}

pub(crate) fn dispatch_end() {
    LAST_END_NS.store(now_ns(), Ordering::Release);
    DIRTY.store(true, Ordering::Release);
    RUNNING.fetch_sub(1, Ordering::AcqRel);
}

/// LIFE-7: how long until a trim is due, when one is pending.
pub(crate) fn trim_wait(quiet: Duration) -> Option<Duration> {
    if !DIRTY.load(Ordering::Acquire) {
        return None;
    }
    let since = Duration::from_nanos(now_ns().saturating_sub(LAST_END_NS.load(Ordering::Acquire)));
    Some(quiet.saturating_sub(since))
}

/// LIFE-7: trim when no dispatch has run for `quiet`, once per busy spell.
pub(crate) fn trim_if_quiet(quiet: Duration) {
    if RUNNING.load(Ordering::Acquire) != 0 || trim_wait(quiet) != Some(Duration::ZERO) {
        return;
    }
    if DIRTY.swap(false, Ordering::AcqRel) {
        trim();
    }
}

/// LIFE-7: return free heap pages to the kernel.
pub(crate) fn trim() {
    #[cfg(target_env = "gnu")]
    // SAFETY: LIFE-7: malloc_trim takes the allocator's own locks.
    unsafe {
        libc::malloc_trim(0);
    }
}
