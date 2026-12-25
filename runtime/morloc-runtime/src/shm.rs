//! Shared memory management with multi-volume support.
//!
//! Every volume carries a cross-process lock (`ShmLock`) over its block list.

use crate::error::MorlocError;
use std::sync::atomic::{AtomicBool, Ordering};
use crate::fork_policy::Held;
use std::os::fd::{AsRawFd, FromRawFd, OwnedFd};
use morloc_runtime_types::shm_lock::{ShmGuard, ShmLock};

// Wire-format types and constants live in `morloc-runtime-types::shm_types`
// so they can be shared with the nexus without duplicating process state.
// Re-exported here so existing call sites (`crate::shm::RelPtr`,
// `crate::shm::Array`, etc.) keep working unchanged.
pub use morloc_runtime_types::shm_types::{
    align_up, encode_relptr, relptr_is_sentinel, relptr_offset, relptr_volume_index,
    AbsPtr, Array, BlockHeader, MorlocVolEntry, RelPtr, ShmHeader, VolPtr,
    BLK_MAGIC, BLOCK_ALIGN, MAX_FILENAME_SIZE, MAX_PATH_SIZE, MAX_VOLUME_NUMBER, PRIMARY_VOLUME,
    OFFSET_MASK, RELNULL, SHM_MAGIC, TEARING_DOWN, VOLNULL, VOLUME_GENERAL, VOLUME_LARGE,
};
use morloc_runtime_types::shm_names::{fallback_file, split_volume_name, volume_name, MARKER_SUFFIX};

mod alloc;
mod large;
mod populate;
mod private;
mod refs;
mod resolve;
mod segment;
mod table;
mod volume;

pub use alloc::*;
pub(crate) use large::*;
pub(crate) use populate::*;
pub(crate) use private::*;
pub use refs::*;
pub use resolve::*;
pub use segment::*;
pub use table::*;
pub use volume::*;

#[cfg(test)]
mod poison_tests;
#[cfg(test)]
pub(crate) mod tests;
#[cfg(test)]
mod out_of_shared_memory_tests;

#[cfg(test)]
mod calloc_tests {
    #[test]
    fn a_size_that_overflows_is_refused() {
        let _shm = crate::init_test_shm();
        assert!(super::shcalloc(usize::MAX / 2 + 1, 2).is_err());
    }
}

mod c_abi {

    #[no_mangle]
    pub extern "C" fn morloc_refuse_new_segments() {
        super::morloc_refuse_new_segments()
    }
}
