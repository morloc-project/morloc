//! Stream registry, IFile mmap management, and file-targeting pattern
//! walker support for the streaming I/O system.
//!
//! ## Scope
//!
//! - **Shared SHM registry**: one slot table per nexus invocation in a
//!   reserved SHM volume; all pools attach to the same table. Cross-pool
//!   sharing of compressed bytes is handled by the kernel pagecache (every
//!   pool mmaps the same file); the SHM cache holds decompressed
//!   sub-packets per handle to avoid redundant zstd work.
//! - **Handle layout**: `(generation << 16) | slot`. Generation occupies
//!   47 bits (bit 63 stays clear so negative i64 is reserved for the FFI
//!   error sentinel) and changes on each close;
//!   double-close, foreign-int collision, and ABA reuse all return a
//!   clean error.
//! - **IFile / IStream / OStream** all implemented against the shared
//!   registry; cross-pool writers/readers share the SHM-resident
//!   sub-packet index under each slot's lock.
//! - **Voidstar-only sub-packets**: open paths reject a stream whose
//!   first sub-packet's format byte is not `PACKET_FORMAT_VOIDSTAR`.
//!
//! ## Per-handle caches
//!
//! - `ProcessLocalSlot::cache` is the per-handle decompressed-sub-packet
//!   LRU; consulted by `cache_get_or_materialize` and survives across
//!   bracket accesses (refcount-shared with caller via `shincref`).
//! - `subpacket_entries_local` is built greedily at open time (cheap for
//!   small N, acceptable for the million-sub-packet case at ~8 MiB).

use std::os::unix::io::AsRawFd;
#[cfg(test)]
use std::sync::Mutex;
use crate::fork_policy::Held;

use morloc_runtime_types::packet::{
    read_schema_from_meta,
    PacketHeader, PKT_HEADER_SIZE,
    MLC_KIND_CHANNEL, MLC_KIND_IFILE, MLC_KIND_ISTREAM, MLC_KIND_OSTREAM,
    PACKET_COMPRESSION_NONE, PACKET_COMPRESSION_ZSTD,
    PACKET_FORMAT_VOIDSTAR,
    StreamDiag,
    handle_kind_name,
    packet_format_name,
};
use morloc_runtime_types::recoverable_lock::RecoverableLock;
use morloc_runtime_types::schema::{reads_as, schemas_compatible, schemas_equivalent, Schema, SchemaRoot, SerialType};
#[cfg(test)]
use morloc_runtime_types::schema::parse_schema;
use std::sync::Arc;
use morloc_runtime_types::shm_types::{
    self as shm_types_crate, RelPtr,
};

use crate::error::MorlocError;
use crate::shm::{self, AbsPtr};
use crate::voidstar::{self, Space};
use crate::stream_walk::*;
use crate::stream_format::*;
use crate::buf_layout::{max_records, record_at, BufLayout, HDR};
use morloc_runtime_types::{slice, width};

mod ahead;
mod cache;
mod channel;
mod close;
mod file_lock;
mod files;
mod ifile;
mod ifile_slice;
mod info;
mod load;
mod local;
mod open;
mod read;
mod registry;
mod slot;
mod slot_lock;
mod stdio;
mod stdio_rpc;
mod txn;
mod write;

use ahead::*;
pub use cache::*;
pub use channel::*;
pub use close::*;
pub(crate) use file_lock::*;
pub use files::*;
pub use ifile::*;
pub use ifile_slice::*;
pub use info::*;
pub use load::*;
pub use local::*;
pub use open::*;
pub use read::*;
pub use registry::*;
pub use slot::*;
pub use slot_lock::BlockField;
pub(crate) use slot_lock::{Block, SlotGuard};
pub use stdio::*;
pub use stdio_rpc::*;
pub use txn::*;
pub use write::*;

#[cfg(test)]
mod tests;
#[cfg(test)]
mod channel_tests;
#[cfg(test)]
mod write_behind_tests;

#[cfg(test)]
mod process_identity_tests {
    #[test]
    fn a_recorded_pid_is_this_process_only_with_its_start_stamp() {
        let me = std::process::id();
        let start = super::read_pid_start_time();
        assert!(super::is_this_process(me, start));
        assert!(super::is_this_process(me, 0));
        assert!(!super::is_this_process(me, start + 1));
        assert!(!super::is_this_process(me.wrapping_add(1), start));
    }
}

#[cfg(test)]
mod teardown_tests {
    #[test]
    fn a_registry_torn_down_is_not_created_again() {
        let _shm = crate::own_test_registry();
        assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
            if super::registry_bootstrap().is_err() {
                return false;
            }
            super::registry_teardown();
            super::registry_bootstrap().is_err()
        }));
    }
}

#[cfg(test)]
mod registry_count_tests {
    use super::*;

    #[test]
    fn every_process_takes_the_slot_count_the_registry_was_published_with() {
        let n = 64usize;
        let size = registry_volume_size(n);
        let layout = std::alloc::Layout::from_size_align(size, 64).unwrap();
        let base = unsafe { std::alloc::alloc_zeroed(layout) } as *mut RegistryHeader;
        publish_registry_header(base, n).unwrap();
        // A process whose own setting differs attaches to the same header.
        publish_registry_header(base, 16).unwrap();
        assert_eq!(published_slot_count(base, size).unwrap(), n);
        assert!(published_slot_count(base, registry_volume_size(16)).is_err(), "a mapping too small for the published count is refused");
        unsafe { std::alloc::dealloc(base as *mut u8, layout) };
    }
}
