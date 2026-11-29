//! What a failed `morloc eval` or `morloc typecheck` child's wait status
//! means to whoever asked for it.

/// The status a GHC program exits with when it runs out of heap.
pub const EXIT_HEAPOVERFLOW: i32 = 251;

/// Heap ceiling for a forked `morloc`, written as a GHC RTS argument.
///
/// The child is a GHC-compiled binary, and `RLIMIT_AS` is the wrong instrument
/// for one. Its runtime reserves roughly a terabyte of address space at startup
/// -- untouched, so it costs no memory -- and under an `RLIMIT_AS` it shrinks
/// that reservation until it fits, which lands it just under the cap. There is
/// then no address space left for the per-capability OS thread stacks it
/// creates next, so the process dies before running any code with "failed to
/// create OS thread" on any host with enough cores. `-M` bounds the live heap
/// instead, which is the quantity actually worth bounding, and overflows
/// cleanly and diagnosably.
pub const EVAL_HEAP_LIMIT: &str = "-M2G";

/// A blocked eval spends no CPU, so its CPU limit is backed by a wall limit
/// of this many times as long (model/runtime/daemon.md DAEMON-6).
pub const EVAL_WALL_PER_CPU: u64 = 4;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum EvalFailure {
    /// It ran out of its CPU budget.
    Timeout,
    /// It ran out of the heap the server gave it.
    HeapCeiling,
    /// Something other than the expression failed: a signal, an internal
    /// error (PANIC-1).
    Internal,
    /// The wrapper could not start `morloc` (DAEMON-6).
    CouldNotStart,
    /// The expression was rejected or raised an error.
    Rejected,
}

/// The meaning of `status`, a wait status of a child that did not succeed.
pub fn eval_failure(status: libc::c_int) -> EvalFailure {
    if libc::WIFSIGNALED(status) {
        return if libc::WTERMSIG(status) == libc::SIGXCPU { EvalFailure::Timeout } else { EvalFailure::Internal };
    }
    match libc::WIFEXITED(status).then(|| libc::WEXITSTATUS(status)) {
        Some(EXIT_HEAPOVERFLOW) => EvalFailure::HeapCeiling,
        Some(crate::panic::PANIC_EXIT_STATUS) => EvalFailure::Internal,
        Some(126 | 127) => EvalFailure::CouldNotStart,
        _ => EvalFailure::Rejected,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn exited(code: i32) -> libc::c_int {
        (code & 0xff) << 8
    }

    #[test]
    fn a_failed_eval_is_the_expressions_fault_only_when_it_exits_on_its_own() {
        assert_eq!(eval_failure(exited(1)), EvalFailure::Rejected);
        assert_eq!(eval_failure(exited(EXIT_HEAPOVERFLOW)), EvalFailure::HeapCeiling);
        assert_eq!(eval_failure(exited(70)), EvalFailure::Internal);
        assert_eq!(eval_failure(exited(127)), EvalFailure::CouldNotStart);
        assert_eq!(eval_failure(libc::SIGXCPU), EvalFailure::Timeout);
        assert_eq!(eval_failure(libc::SIGSEGV), EvalFailure::Internal);
    }
}
