#[cfg(not(panic = "unwind"))]
compile_error!("morloc needs panic = \"unwind\" (model/runtime/panic.md PANIC-8)");
pub(crate) mod error;
pub use morloc_runtime_types::{cschema, schema};
pub(crate) mod recur;
pub(crate) mod walk;
pub(crate) mod compare;
pub(crate) mod convert;
#[cfg(test)]
pub(crate) mod deep_tests;
#[cfg(test)]
mod arena_ref_tests;
#[cfg(test)]
mod alloc_bench;
#[cfg(test)]
mod stream_bench;
#[cfg(test)]
mod layout_bench;
#[cfg(test)]
mod layout_props;
#[cfg(test)]
mod leaf_props;
#[cfg(test)]
mod pins;
#[cfg(test)]
mod schema_meaning_tests;
#[cfg(test)]
mod json_text_paths;
pub(crate) mod packet;
pub(crate) mod buf_layout;
pub mod shm;
pub mod shm_companion;
pub mod shm_stats;
// Re-export the daemon_socket and shm_types modules from the types
// crate at the same path so existing C-ABI signatures referencing
// `crate::shm` constants keep working; daemon_socket gives daemon_ffi
// the `MorlocSocket` struct without re-defining it.
pub use morloc_runtime_types::shm_types;
pub use morloc_runtime_types::daemon_socket;
pub use morloc_runtime_types::compression;
pub(crate) mod json;
pub(crate) mod json_locate;
// FFI modules export #[no_mangle] extern "C" symbols that constitute
// libmorloc.so's public surface. The nexus reaches these via DT_NEEDED;
// it does not link this crate as an rlib (see Cargo.toml's crate-type
// comment for why).
pub mod ffi;
pub mod utility;
pub mod cache;
mod key_files;
pub mod fork_side;
pub mod fold;
pub mod intrinsics;
pub(crate) mod voidstar;
pub mod origin;
pub mod json_ffi;
pub mod packet_ffi;
pub mod ipc_ffi;
pub(crate) mod role;
pub(crate) mod http_ffi;
pub mod slurm_ffi;
pub(crate) mod slurm_bridge;
pub mod manifest_ffi;
mod c_abi_layout;
mod c_abi_prototypes;
pub mod eval_arena;
pub mod eval_ffi;
pub(crate) mod stream;
mod leaf_copy;
mod stream_walk;
mod stream_format;
mod write_behind;
pub mod custody;
pub mod handle_scan;
pub mod arrow_shm;
pub mod lease;
pub mod arrow_ffi;
pub mod arrow_ipc_reader;
pub(crate) mod delimited;
pub mod pool_ffi;
pub(crate) mod heap;
pub mod par_pool;
pub mod cpus;
pub mod fork_pool;
pub mod crash;
pub mod daemon_ffi;
pub mod panic_ffi;
pub mod router_ffi;
pub mod null_check;
pub mod record_names;
pub mod cli;
pub mod log;
pub mod env_ffi;
pub mod run;
pub mod lifeline;
mod fork_policy;
pub mod debug;

#[cfg(test)]
mod source_rules;
#[cfg(test)]
mod test_support;
#[cfg(test)]
pub(crate) use test_support::{
    init_test_shm, marked_segments, own_test_registry, own_test_shm, signal_test_child,
    write_test_executable, ArenaOwned, ArenaShared, ScopedFallback,
};

// Re-export core types at crate root
pub use error::MorlocError;
pub use schema::{Schema, SerialType};
pub use packet::{PacketHeader, PACKET_MAGIC};
pub use shm::{RelPtr, VolPtr, AbsPtr, Array};
