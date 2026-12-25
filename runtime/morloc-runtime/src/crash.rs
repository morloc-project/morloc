//! Reporting a pool's death by signal.
//!
//! A pool that dies by a signal leaves its caller a closed socket and an
//! exit status that names the signal but not what the pool was doing.
//! Every pool installs this handler at start. On a fatal signal it writes
//! one line naming the pool, the signal and, when the pool supplies one,
//! the manifold the faulting thread was executing, then a native
//! backtrace; then it lets the process die of the signal so the parent
//! still sees it. Inside the handler only calls that are safe there are
//! used: `write`, `backtrace_symbols_fd` (warmed at install), `sigaction`,
//! `alarm`, `pthread_sigmask` and `raise`.

use std::ffi::{c_char, c_int, c_void, CStr};
use std::sync::atomic::{AtomicPtr, AtomicUsize, Ordering};

/// The innermost manifold the calling thread is executing, as a pointer
/// and byte length (not NUL-terminated), or null when the thread is not
/// running one. Supplied by the pool, which keeps the slot in its own
/// binary where a handler can read it without allocating.
pub type FrameFn = Option<unsafe extern "C" fn(*mut usize) -> *const c_char>;

static LANG: AtomicPtr<c_char> = AtomicPtr::new(std::ptr::null_mut());
static FRAME_FN: AtomicUsize = AtomicUsize::new(0);
/// The signal whose handler is running, for the alarm that ends a wedged
/// handler.
static PENDING: AtomicUsize = AtomicUsize::new(0);
static CLEANING: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

const FATAL: [c_int; 5] = [libc::SIGSEGV, libc::SIGBUS, libc::SIGILL, libc::SIGFPE, libc::SIGABRT];

/// Seconds a handler may spend on its backtrace before the process is
/// killed by the signal it was reporting.
const HANDLER_ALARM_SECS: u32 = 5;

/// Install the fatal-signal handler for a pool of language `lang`.
/// `current_frame` may be null.
///
/// # Safety
/// `lang` is a NUL-terminated string; `current_frame`, when given, is safe
/// to call from a signal handler on any thread.
pub(crate) unsafe fn morloc_install_crash_handler(lang: *const c_char, current_frame: FrameFn) {
    let name = if lang.is_null() { "" } else { CStr::from_ptr(lang).to_str().unwrap_or("") };
    let owned = std::ffi::CString::new(name).unwrap_or_default();
    LANG.store(owned.into_raw(), Ordering::Release);
    FRAME_FN.store(current_frame.map_or(0, |f| f as *const () as usize), Ordering::Release);

    // The first call of backtrace() loads the unwinder and may allocate;
    // done now, while the process is healthy, so the handler's call does
    // not take the malloc lock a corrupted heap may hold.
    #[cfg(not(target_env = "musl"))]
    {
        let mut warm = [std::ptr::null_mut::<c_void>(); 4];
        libc::backtrace(warm.as_mut_ptr(), warm.len() as c_int);
    }

    // SA_ONSTACK: runs on the thread's alternate stack, so a stack
    // overflow is still reported. SA_RESETHAND: the disposition is back
    // to the default before the handler runs, so a fault inside the
    // handler ends the process with the real signal rather than
    // re-entering. The signal stays masked meanwhile.
    let mut sa: libc::sigaction = std::mem::zeroed();
    sa.sa_sigaction = fatal as *const () as usize;
    sa.sa_flags = libc::SA_ONSTACK | libc::SA_RESETHAND | libc::SA_SIGINFO;
    libc::sigemptyset(&mut sa.sa_mask);
    for sig in FATAL {
        libc::sigaction(sig, &sa, std::ptr::null_mut());
    }
}

// SOLO-6: a cleanup that hung is not begun again.
fn clean_up_once() {
    if !CLEANING.swap(true, Ordering::Relaxed) {
        crate::role::clean_up();
    }
}

/// A handler that has taken too long: end the process with the signal it
/// was reporting. That signal is masked while its handler runs, so it is
/// unblocked first; a raise alone would leave it pending behind the
/// wedged handler.
extern "C" fn wedged(_sig: c_int) {
    // PANIC-1
    morloc_runtime_types::panic::signal_frame(|| {
        let sig = PENDING.load(Ordering::Relaxed) as c_int;
        // SOLO-6: if this hangs too, the second alarm ends the process.
        unsafe {
            libc::signal(libc::SIGALRM, libc::SIG_DFL);
            let mut set: libc::sigset_t = std::mem::zeroed();
            libc::sigemptyset(&mut set);
            libc::sigaddset(&mut set, libc::SIGALRM);
            libc::pthread_sigmask(libc::SIG_UNBLOCK, &set, std::ptr::null_mut());
            libc::alarm(HANDLER_ALARM_SECS);
        }
        clean_up_once();
        unsafe {
            libc::signal(sig, libc::SIG_DFL);
            let mut set: libc::sigset_t = std::mem::zeroed();
            libc::sigemptyset(&mut set);
            libc::sigaddset(&mut set, sig);
            libc::pthread_sigmask(libc::SIG_UNBLOCK, &set, std::ptr::null_mut());
            libc::raise(sig);
        }
    })
}

fn signal_name(sig: c_int) -> &'static str {
    match sig {
        libc::SIGSEGV => "SIGSEGV",
        libc::SIGBUS => "SIGBUS",
        libc::SIGILL => "SIGILL",
        libc::SIGFPE => "SIGFPE",
        libc::SIGABRT => "SIGABRT",
        _ => "",
    }
}

/// A fixed buffer written with `write(2)`: no allocation, no locale.
struct Line {
    buf: [u8; 1024],
    len: usize,
}

impl Line {
    fn new() -> Line {
        Line { buf: [0; 1024], len: 0 }
    }
    fn bytes(&mut self, s: &[u8]) {
        let n = s.len().min(self.buf.len() - self.len);
        self.buf[self.len..self.len + n].copy_from_slice(&s[..n]);
        self.len += n;
    }
    fn str(&mut self, s: &str) {
        self.bytes(s.as_bytes());
    }
    #[cfg(target_env = "musl")]
    fn hex(&mut self, n: usize) {
        self.str("0x");
        let digits = (usize::BITS - n.leading_zeros()).div_ceil(4).max(1);
        for d in (0..digits).rev() {
            self.bytes(&[b"0123456789abcdef"[(n >> (4 * d)) & 15]]);
        }
    }
    fn num(&mut self, mut v: u64) {
        let mut digits = [0u8; 20];
        let mut i = digits.len();
        loop {
            i -= 1;
            digits[i] = b'0' + (v % 10) as u8;
            v /= 10;
            if v == 0 {
                break;
            }
        }
        self.bytes(&digits[i..]);
    }
    fn flush(&mut self) {
        unsafe { libc::write(2, self.buf.as_ptr() as *const c_void, self.len) };
        self.len = 0;
    }
}

extern "C" fn fatal(sig: c_int, _info: *mut libc::siginfo_t, #[cfg_attr(not(target_env = "musl"), allow(unused))] context: *mut c_void) {
    // PANIC-1
    morloc_runtime_types::panic::signal_frame(|| {
        PENDING.store(sig as usize, Ordering::Relaxed);
        unsafe {
            let mut alarm: libc::sigaction = std::mem::zeroed();
            alarm.sa_sigaction = wedged as *const () as usize;
            alarm.sa_flags = libc::SA_ONSTACK;
            libc::sigemptyset(&mut alarm.sa_mask);
            libc::sigaction(libc::SIGALRM, &alarm, std::ptr::null_mut());
            libc::alarm(HANDLER_ALARM_SECS);
        }

        // The signal line first: everything after it may fault.
        let mut line = Line::new();
        line.str("\nmorloc ");
        let standalone = crate::role::role() == crate::role::Role::Standalone;
        let lang = LANG.load(Ordering::Acquire);
        if standalone {
            line.str("program (pid ");
        } else {
            if !lang.is_null() {
                line.bytes(unsafe { CStr::from_ptr(lang) }.to_bytes());
                line.str(" ");
            }
            line.str("pool (pid ");
        }
        line.num(unsafe { libc::getpid() } as u64);
        line.str("): fatal signal ");
        line.num(sig as u64);
        let name = signal_name(sig);
        if !name.is_empty() {
            line.str(" (");
            line.str(name);
            line.str(")");
        }
        line.flush();

        let frame_fn = FRAME_FN.load(Ordering::Acquire);
        if frame_fn != 0 {
            let f: unsafe extern "C" fn(*mut usize) -> *const c_char = unsafe { std::mem::transmute(frame_fn) };
            let mut len = 0usize;
            let p = unsafe { f(&mut len) };
            if !p.is_null() && len > 0 {
                line.str(" while executing ");
                line.bytes(unsafe { std::slice::from_raw_parts(p as *const u8, len) });
            } else {
                line.str(" on a thread running no manifold");
            }
            line.flush();
        }
        line.str("\n");
        if sig == libc::SIGBUS {
            line.str("  (SIGBUS often means memory mapped from shared memory or a file could not be backed: a full /dev/shm or disk)\n");
        }
        line.flush();

        #[cfg(not(target_env = "musl"))]
        {
            let mut frames = [std::ptr::null_mut::<c_void>(); 64];
            let n = unsafe { libc::backtrace(frames.as_mut_ptr(), frames.len() as c_int) };
            unsafe { libc::backtrace_symbols_fd(frames.as_ptr(), n, 2) };
        }
        #[cfg(target_env = "musl")]
        // SAFETY: SOLO-7: the context is the kernel's, of this signal.
        unsafe {
            fault_trace::write(context as *const libc::ucontext_t, &mut line)
        };

        // SOLO-6
        clean_up_once();
        if sig == libc::SIGABRT && morloc_runtime_types::panic::unwinding() {
            morloc_runtime_types::panic::exit_nested_in_signal_frame();
        }

        // The signal is masked while this handler runs and its disposition is
        // already the default, so the copy raised here is delivered on return
        // and ends the process, whether the original was a fault the kernel
        // raised or a signal a process sent (raise, kill). The two cannot be
        // told apart portably: Linux marks a sent signal with si_code <= 0,
        // while macOS stamps a SIGSEGV SEGV_ACCERR however it arrived, and a
        // handler that returned from a sent signal would resume the pool as
        // if nothing had happened.
        unsafe { libc::raise(sig) };
    })
}

// SOLO-7
#[cfg(target_env = "musl")]
mod fault_trace {
    use super::Line;

    /// More than the state of any LLVM unwind cursor.
    const CURSOR_WORDS: usize = 256;
    const MOST_FRAMES: usize = 64;
    const UNW_REG_IP: i32 = -1;
    /// Where the unwinder's register block, which begins rax, rbx, rcx, rdx,
    /// rdi, rsi, rbp, rsp, r8 to r15, rip, finds each in the kernel's.
    #[cfg(target_arch = "x86_64")]
    const FROM_KERNEL: [i32; 17] = [
        libc::REG_RAX, libc::REG_RBX, libc::REG_RCX, libc::REG_RDX, libc::REG_RDI, libc::REG_RSI,
        libc::REG_RBP, libc::REG_RSP, libc::REG_R8, libc::REG_R9, libc::REG_R10, libc::REG_R11,
        libc::REG_R12, libc::REG_R13, libc::REG_R14, libc::REG_R15, libc::REG_RIP,
    ];

    extern "C" {
        static __ehdr_start: u8;
        fn unw_init_local(cursor: *mut u64, registers: *mut u64) -> i32;
        fn unw_step(cursor: *mut u64) -> i32;
        fn unw_get_reg(cursor: *mut u64, register: i32, value: *mut usize) -> i32;
    }

    /// One line per frame, each the offset in the executable that
    /// `addr2line -e` takes.
    pub(super) unsafe fn write(context: *const libc::ucontext_t, line: &mut Line) {
        if context.is_null() {
            return;
        }
        let start = std::ptr::addr_of!(__ehdr_start) as usize;
        let mut registers = [0u64; CURSOR_WORDS];
        for (to, from) in registers.iter_mut().zip(FROM_KERNEL) {
            *to = (*context).uc_mcontext.gregs[from as usize] as u64;
        }
        let mut cursor = [0u64; CURSOR_WORDS];
        if unw_init_local(cursor.as_mut_ptr(), registers.as_mut_ptr()) != 0 {
            return;
        }
        for _ in 0..MOST_FRAMES {
            let mut ip = 0usize;
            if unw_get_reg(cursor.as_mut_ptr(), UNW_REG_IP, &mut ip) != 0 || ip == 0 {
                return;
            }
            line.str("  at +");
            line.hex(ip.wrapping_sub(start));
            line.str("\n");
            line.flush();
            if unw_step(cursor.as_mut_ptr()) <= 0 {
                return;
            }
        }
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn morloc_install_crash_handler(lang: *const c_char, current_frame: FrameFn) {
        super::morloc_install_crash_handler(lang, current_frame)
    }
}
