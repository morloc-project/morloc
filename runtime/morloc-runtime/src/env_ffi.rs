//! The settings the language bindings read, through libmorloc (ENV-2).

use morloc_runtime_types::env;
use std::ffi::{c_char, CStr};

/// Whether `MORLOC_TRACE` names `topic`.
pub(crate) unsafe fn morloc_trace_enabled(topic: *const c_char) -> i32 {
    if topic.is_null() {
        return 0;
    }
    CStr::from_ptr(topic).to_str().is_ok_and(crate::log::trace) as i32
}

/// `MORLOC_R_GC_BUDGET_BYTES` (SHM-16).
pub(crate) fn morloc_r_gc_budget_bytes() -> u64 {
    env::R_GC_BUDGET_BYTES.get().unwrap_or_else(|e| env::exit_on(e))
}

mod c_abi {
    use std::ffi::c_char;

    #[no_mangle]
    pub unsafe extern "C" fn morloc_trace_enabled(topic: *const c_char) -> i32 {
        super::morloc_trace_enabled(topic)
    }

    #[no_mangle]
    pub extern "C" fn morloc_r_gc_budget_bytes() -> u64 {
        super::morloc_r_gc_budget_bytes()
    }
}
