//! What kind of process this is (SOLO-14), and how one that must end does.

use std::sync::atomic::{AtomicU8, AtomicUsize, Ordering};

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Role {
    /// A nexus, a daemon, or a program that only links the runtime.
    Nexus,
    /// Serves one language's calls and may end alone.
    Pool,
    /// The whole run in one process.
    Standalone,
}

static ROLE: AtomicU8 = AtomicU8::new(0);
static RUN_EXIT: AtomicUsize = AtomicUsize::new(0);
static RUN_CLEAN: AtomicUsize = AtomicUsize::new(0);

pub(crate) fn role() -> Role {
    match ROLE.load(Ordering::Acquire) {
        1 => Role::Pool,
        2 => Role::Standalone,
        _ => Role::Nexus,
    }
}

pub(crate) fn set_pool() {
    ROLE.store(1, Ordering::Release);
}

/// `exit` ends the run with a status, cleaning up as an interrupt does. It is
/// called on any thread, whatever locks the thread holds. `clean` removes what
/// the run made, and is called in a signal handler.
pub(crate) fn set_standalone(exit: extern "C" fn(i32) -> !, clean: extern "C" fn()) {
    RUN_CLEAN.store(clean as usize, Ordering::Release);
    RUN_EXIT.store(exit as usize, Ordering::Release);
    ROLE.store(2, Ordering::Release);
}

/// End this process, and with it the run when they are the same.
pub(crate) fn end_process(status: i32) -> ! {
    let f = RUN_EXIT.load(Ordering::Acquire);
    if f != 0 {
        // SAFETY: SOLO-14: only `set_standalone` stores here.
        let exit: extern "C" fn(i32) -> ! = unsafe { std::mem::transmute::<usize, extern "C" fn(i32) -> !>(f) };
        exit(status)
    }
    unsafe { libc::_exit(status) }
}

/// Remove what the run made, in a process that a signal is ending; nothing
/// when the run is not this process. Async-signal-safe.
pub(crate) fn clean_up() {
    let f = RUN_CLEAN.load(Ordering::Acquire);
    if f != 0 {
        // SAFETY: SOLO-6: only `set_standalone` stores here.
        let clean: extern "C" fn() = unsafe { std::mem::transmute::<usize, extern "C" fn()>(f) };
        clean()
    }
}

mod c_abi {
    #[no_mangle]
    pub extern "C" fn morloc_set_standalone(exit: extern "C" fn(i32) -> !, clean: extern "C" fn()) {
        super::set_standalone(exit, clean)
    }

    #[no_mangle]
    pub extern "C" fn morloc_end_process(status: i32) -> ! {
        super::end_process(status)
    }
}
