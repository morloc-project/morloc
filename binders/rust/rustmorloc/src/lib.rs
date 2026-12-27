//! rustmorloc: direct voidstar <-> native-Rust marshaller for the morloc Rust
//! pool member. This is the Rust analog of `cppmorloc.hpp`: a generic
//! `ToVoidstar`/`FromVoidstar` pair whose per-record impls are emitted by the
//! translator (`Members/Rust.hs`), while the substrate impls (scalars, String,
//! Vec, tuples, Option, Box) live here.
//!
//! The wire form is byte-identical to what cppmorloc/pymorloc/rmorloc produce:
//! a fixed-width inline region (`schema.width`) followed by a cursor-advanced
//! variable region, with `Array{size, data:RelPtr}` slots for String/Array and
//! a single relptr slot for Optional. Schema parsing, relptr math, and the
//! `Array` layout are reused from `morloc-runtime-types`; SHM allocation,
//! relptr resolution, and packet framing go through the `libmorloc.so` C ABI.
//!
//! Invariants (mirrored from the C++ member; see the plan I1..I8):
//!  * I1  Every packet returned to the pool host is C-allocated via a C-ABI
//!        `make_*` call (the host frees it with `libc::free`). The
//!        `morloc-runtime-types::packet` Vec builders are never used for a
//!        returned value.
//!  * I3  SHM allocated for a result is released by `dispatch_flush` (the
//!        pool's `release_dispatch`) only once the reply holds the caller's
//!        own reference to it. A per-alloc
//!        `ShmGuard` reclaims a half-built block if serialization panics.
//!  * I4  The recur env is thread-local (THREAD concurrency runs manifolds in
//!        one address space).
//!  * I5  `Str` is UTF-8 text by contract; invalid UTF-8 is a catchable throw.
//!  * I6  Multi-limb `Int` is rejected on consume (i64 cap).
//!  * I8  All scalar pokes through the byte cursor use unaligned access.

#[cfg(not(panic = "unwind"))]
compile_error!("morloc needs panic = \"unwind\" (model/runtime/panic.md PANIC-8)");
use std::cell::{Cell, RefCell};
use std::collections::VecDeque;
use std::ffi::{c_char, c_int, c_void, CString};
pub use morloc_runtime_types::cschema::CSchema;
use arrow_array::ffi::{from_ffi, to_ffi, FFI_ArrowArray, FFI_ArrowSchema};
use arrow_array::{Array as _, RecordBatch, StructArray};
use morloc_runtime_types::packet::{
    PACKET_COMPRESSION_NONE as PKT_COMPRESSION_NONE,
    PACKET_ENCRYPTION_NONE as PKT_ENCRYPTION_NONE,
    PACKET_FORMAT_VOIDSTAR as PKT_FORMAT_VOIDSTAR,
    PACKET_FORMAT_ARROW as PKT_FORMAT_ARROW,
    PACKET_SOURCE_MESG as PKT_SOURCE_MESG,
    PACKET_SOURCE_RPTR as PKT_SOURCE_RPTR,
    PKT_COMPRESSION_OFF, PKT_ENCRYPTION_OFF, PKT_FORMAT_OFF, PKT_HEADER_SIZE,
    PKT_LENGTH_OFF, PKT_OFFSET_OFF, PKT_SOURCE_OFF,
};
use morloc_runtime_types::shm_types::{align_up, encode_relptr, relptr_offset, Array, RelPtr, RELNULL};
use morloc_runtime_types::slots::{INT_WORD_OFFSET, VARIANT_PAYLOAD_OFFSET};

// Re-export the schema surface a generated pool needs (also brings Schema/
// SerialType into scope here), so a pool depends on rustmorloc alone.
pub use morloc_runtime_types::schema::{parse_schema, Schema, SchemaRoot, SerialType};
// The Arrow crates a table-typed pool needs, so a module can map `Table` to
// `rustmorloc::arrow_array::RecordBatch` without declaring the crates itself.
pub use arrow_array;
pub use arrow_schema;


// ---------------------------------------------------------------------------
// C ABI (resolved at final link of the pool binary against libmorloc.so).
// NOT linked into this rlib; an rlib may carry undefined references.
// ---------------------------------------------------------------------------
extern "C" {
    fn morloc_catch_scope(kind: u8) -> u8;
    fn morloc_panic_decide(file: *const u8, file_len: usize, line: *const u8, line_len: usize, fatal: bool) -> bool;
    fn morloc_panic_caught();
    fn morloc_log_next_id() -> u64;
    fn morloc_log_emit(tmpl: *const c_char, group: *const c_char,
                       runtime_seconds: f64, call_id: u64);
    fn morloc_bench_record(key: *const c_char, seconds: f64);
    fn shmalloc(size: usize, errmsg: *mut *mut c_char) -> *mut c_void;
    fn shfree(ptr: *mut c_void, errmsg: *mut *mut c_char) -> bool;
    fn shincref(ptr: *mut c_void, errmsg: *mut *mut c_char) -> bool;
    fn morloc_fork_generation() -> u64;
    fn morloc_dup_packet(packet: *const u8, block_out: *mut *mut c_void,
                         errmsg: *mut *mut c_char) -> *mut u8;
    fn abs2rel(ptr: *mut c_void, errmsg: *mut *mut c_char) -> isize;
    fn rel2abs(ptr: isize, errmsg: *mut *mut c_char) -> *mut c_void;
    fn rel2abs_extent(ptr: isize, extent: usize, errmsg: *mut *mut c_char) -> *mut c_void;
    fn make_data_packet_auto(voidstar: *mut c_void, relptr: isize,
                             schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut u8;
    fn get_morloc_data_packet_value(data: *const u8, schema: *const CSchema,
                                    errmsg: *mut *mut c_char) -> *mut u8;
    // Tables: Arrow C Data Interface <-> SHM table block (see arrow_ffi.rs).
    fn arrow_to_shm_typed(array: *mut FFI_ArrowArray, schema: *const FFI_ArrowSchema,
                          declared: *const CSchema, errmsg: *mut *mut c_char) -> isize;
    fn arrow_from_shm_owned(header: *const c_void, acquire: i32,
                            out_schema: *mut FFI_ArrowSchema,
                            out_array: *mut FFI_ArrowArray,
                            errmsg: *mut *mut c_char) -> i32;
    fn arrow_validate(header: *const c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> i32;
    fn make_arrow_data_packet(relptr: isize, schema: *const CSchema) -> *mut u8;
    fn mlc_packet_block(packet: *const u8, errmsg: *mut *mut c_char) -> *mut c_void;
    fn mlc_tracked_block(packet: *const u8) -> *mut c_void;
    fn make_inline_data_packet(voidstar: *mut c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut u8;
    fn make_fail_packet(msg: *const c_char) -> *mut u8;
    fn make_pipe_closed_packet(msg: *const c_char) -> *mut u8;
    fn morloc_packet_is_conversion_failure(packet: *const u8) -> bool;
    fn morloc_note_conversion_failure(message: *const c_char) -> bool;
    fn morloc_packet_is_pipe_closed(packet: *const u8) -> bool;
    // Cross-pool foreign call primitives (see `foreign_call`).
    fn make_morloc_local_call_packet(midx: u32, arg_packets: *const *const u8,
                                     nargs: usize, errmsg: *mut *mut c_char) -> *mut u8;
    fn send_and_receive_over_socket(socket_path: *const c_char, packet: *const u8,
                                    errmsg: *mut *mut c_char) -> *mut u8;
    fn get_morloc_data_packet_error_message(data: *const u8, errmsg: *mut *mut c_char) -> *mut c_char;
    // @show / @read : voidstar <-> JSON text.
    fn mlc_show(data: *const c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_char;
    fn mlc_read(json_str: *const c_char, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void;
    // File / stream / IO intrinsics. Signatures mirror the authoritative
    // #[no_mangle] defs in morloc-runtime::intrinsics; every heavy operation
    // (SHM, file handles, buffers, the shared slot registry, tmpfile, stdio
    // RPC to the nexus) lives behind these symbols in libmorloc, so each Rust
    // shim below is a thin wrapper, mirroring the C++ pool's `_mlc_*` helpers.
    fn mlc_hash(data: *const c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_char;
    fn mlc_narrow_check(data: *const c_void, src: *const CSchema, dst: *const CSchema, errmsg: *mut *mut c_char) -> c_int;
    fn mlc_compare(a: *const c_void, b: *const c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> i32;
    fn mlc_save_json(data: *const c_void, schema: *const CSchema, level: i64, path: *const c_char, errmsg: *mut *mut c_char) -> i32;
    fn mlc_save_voidstar(data: *const c_void, schema: *const CSchema, level: i64, path: *const c_char, errmsg: *mut *mut c_char) -> i32;
    fn mlc_load(path: *const c_char, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_void;
    fn mlc_open_ifile(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64;
    fn morloc_exit_if_shared_memory_lost(msg: *const c_char);
    fn morloc_end_process(status: i32) -> !;
    fn mlc_close(handle: i64, errmsg: *mut *mut c_char) -> i32;
    fn mlc_unlink_tmp(path: *const c_char, errmsg: *mut *mut c_char) -> i32;
    fn mlc_fschema(path: *const c_char, errmsg: *mut *mut c_char) -> *mut c_char;
    fn mlc_ifile_length(handle: i64, errmsg: *mut *mut c_char) -> i64;
    fn mlc_next_with(
        handle: i64,
        decode: unsafe extern "C" fn(*mut c_void, *const c_void, MorlocSpace) -> i32,
        ctx: *mut c_void,
        errmsg: *mut *mut c_char,
    ) -> i32;
    fn mlc_ifile_slice_with(
        handle: i64,
        bounds: *const IFileWalkArg,
        on_begin: unsafe extern "C" fn(*mut c_void, u64) -> i32,
        decode: unsafe extern "C" fn(*mut c_void, *const c_void, MorlocSpace) -> i32,
        ctx: *mut c_void,
        errmsg: *mut *mut c_char,
    ) -> i32;
    fn mlc_next_frame(handle: i64, eof: *mut i32, errmsg: *mut *mut c_char) -> *mut c_void;
    fn mlc_stream_layout(handle: i64, errmsg: *mut *mut c_char) -> *mut c_void;
    fn mlc_stream(ifile_handle: i64, errmsg: *mut *mut c_char) -> i64;
    fn mlc_ifile_walk(handle: i64, path: *const c_char, args_ptr: *const IFileWalkArg, n_args: u64, errmsg: *mut *mut c_char) -> *mut c_void;
    fn mlc_write(level: i64, handle: i64, payload_voidstar: *const c_void, errmsg: *mut *mut c_char) -> i32;
    fn mlc_write_begin(level: i64, handle: i64, flags: i32, errmsg: *mut *mut c_char) -> i32;
    fn mlc_write_place(size: u64, reached: *const u8, room: *mut MlcRoom, errmsg: *mut *mut c_char) -> i32;
    fn mlc_write_place_run(k: u64, reached: *const u8, slots: *mut *mut u8, placed: *mut u64, errmsg: *mut *mut c_char) -> i32;
    fn mlc_write_commit(reached: *const u8, errmsg: *mut *mut c_char) -> i32;
    fn mlc_write_abort();
    fn mlc_append(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64;
    fn mlc_concat(paths: *const *const c_char, n_paths: usize, dest: *const c_char, errmsg: *mut *mut c_char) -> i32;
    fn mlc_flush(handle: i64, errmsg: *mut *mut c_char) -> i32;
    fn mlc_put_batch(handle: i64, batch: *const c_void, errmsg: *mut *mut c_char) -> i32;
    fn mlc_open_channel(schema: *const CSchema, errmsg: *mut *mut c_char) -> i64;
    fn mlc_settle(handle: i64, errmsg: *mut *mut c_char) -> bool;
    fn mlc_spawn(socket_path: *const c_char, mid: u32, args: *const *const u8, nargs: usize, handle: i64, errmsg: *mut *mut c_char) -> bool;
    fn mlc_tell(errmsg: *mut *mut c_char) -> u64;
    fn mlc_tmpfile(errmsg: *mut *mut c_char) -> *mut c_char;
    fn mlc_side_new(native: *mut c_void, errmsg: *mut *mut c_char) -> i64;
    fn mlc_side_with_native(id: i64, is_fold: i32, f: unsafe extern "C" fn(*mut c_void, *mut c_void), arg: *mut c_void, errmsg: *mut *mut c_char) -> i32;
    fn mlc_side_put(id: i64, schema: *const CSchema, value: *const c_void, errmsg: *mut *mut c_char) -> i32;
    fn mlc_sink_failed(h: i64);
    fn mlc_exit_forked();
    fn mlc_side_take(id: i64, errmsg: *mut *mut c_char) -> *mut c_void;
    fn mlc_fold_new(ctx: *mut c_void, fresh: unsafe extern "C" fn(*mut c_void) -> *mut c_void, errmsg: *mut *mut c_char) -> i64;
    fn mlc_fold_checkout(id: i64, value: *mut *mut c_void, fresh: *mut i32, errmsg: *mut *mut c_char) -> i32;
    fn mlc_fold_store(id: i64, value: *mut c_void, errmsg: *mut *mut c_char) -> i32;
    fn mlc_fold_failed(id: i64);
    fn mlc_fold_take(id: i64, values: *mut *mut *mut c_void, n: *mut usize, errmsg: *mut *mut c_char) -> *mut c_void;
    fn mlc_fold_drop(id: i64, values: *mut *mut *mut c_void, n: *mut usize);
    fn mlc_side_next(reader: *mut c_void, schema: *const CSchema, eof: *mut i32, errmsg: *mut *mut c_char) -> *mut c_void;
    fn mlc_side_reader_free(reader: *mut c_void);
    fn mlc_side_drop(id: i64);
    fn mlc_open_ostream(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64;
    fn mlc_open_istream(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64;
    fn mlc_open_stdin(schema: *const CSchema, errmsg: *mut *mut c_char) -> i64;
    fn mlc_open_stdout(schema: *const CSchema, errmsg: *mut *mut c_char) -> i64;
    fn mlc_open_stderr(schema: *const CSchema, errmsg: *mut *mut c_char) -> i64;
    // Cross-pool stream-handle wire codec. A handle (IFile/IStream/OStream) is a
    // bare u64 slot id in-pool, but crosses a boundary as a 16-byte tagged field
    // (TAG_HANDLE inline, or TAG_PATH + a path suballoc) so the receiving pool
    // can re-resolve the slot. These marshal that field; `cursor` advances past
    // any path suballoc; `space` is where a read's relptrs lead.
    fn mlc_write_handle_voidstar(handle: i64, dest: *mut c_void, cursor: *mut *mut c_void, errmsg: *mut *mut c_char) -> i32;
    fn mlc_read_handle_root(field: *const c_void, space: MorlocSpace, kind: u8, storage: *const c_void, errmsg: *mut *mut c_char) -> i64;
    // Remote (SLURM/nexus-dispatched) call. Builds the remote packet, resolves
    // the `_remote` cache dir, rewrites args to self-contained form, and
    // dispatches to the nexus. Renamed via link_name so the wrapper below can
    // own the plain `remote_call` name.
    #[link_name = "remote_call"]
    fn remote_call_ffi(midx: i32, socket_basename: *const c_char, cache_path: *const c_char,
                       resources: *const Resources, arg_packets: *const *const u8, nargs: usize,
                       errmsg: *mut *mut c_char) -> *mut u8;
    // On-disk content-addressed result cache (the `a@fn` / @cache path).
    fn morloc_cache_key_compute(midx: u32, arg_packets: *const *const u8,
                                arg_schemas: *const *const CSchema, n_args: usize,
                                errmsg: *mut *mut c_char) -> u64;
    fn morloc_cache_lookup(key: u64, label: *const c_char, size_out: *mut usize,
                           errmsg: *mut *mut c_char) -> *mut u8;
    fn morloc_cache_store(key: u64, label: *const c_char, data: *const u8, size: usize,
                          schema: *const CSchema, errmsg: *mut *mut c_char) -> bool;
    fn morloc_cache_record_hit();
    fn morloc_cache_record_miss();
    fn morloc_cache_record_store();
    fn morloc_packet_size(packet: *const u8, errmsg: *mut *mut c_char) -> usize;
}

use morloc_runtime_types::abi::{IFileWalkArg, Resources};

/// A pool's schema table: one root per compiled entry.
pub struct SchemaTable(Vec<&'static CSchema>);

// SAFETY: INIT-3: every node's runtime form is published before the table is.
unsafe impl Sync for SchemaTable {}
// SAFETY: INIT-3, as for Sync.
unsafe impl Send for SchemaTable {}

impl SchemaTable {
    #[inline]
    pub fn get(&self, id: usize) -> Option<&'static CSchema> {
        self.0.get(id).copied()
    }
}

/// A compiled schema table entry: the hinted text, and the hint-free text
/// when it differs.
pub type SchemaEntry = (&'static str, Option<&'static str>);

/// Parse a pool's schema table; a refused entry is a compiler and runtime
/// mismatch, so the pool aborts.
pub fn schema_table(entries: &[SchemaEntry]) -> SchemaTable {
    match morloc_runtime_types::cschema::schema_table(entries) {
        // SAFETY: each mirror is a `Box` that `from_root` made.
        Ok(t) => SchemaTable(t.into_iter().map(|cs| &*Box::leak(unsafe { Box::from_raw(cs) })).collect()),
        Err(e) => morloc_infra_abort(format!("the pool's schema table was refused: {e}")),
    }
}

/// A schema parsed from hint-free text, with its C mirror.
pub struct ParsedSchema(*mut CSchema);

impl ParsedSchema {
    pub fn parse(text: &str) -> Result<ParsedSchema, morloc_runtime_types::error::MorlocError> {
        Ok(ParsedSchema(CSchema::from_root(&SchemaRoot::parse(text)?)))
    }
}

impl std::ops::Deref for ParsedSchema {
    type Target = CSchema;
    fn deref(&self) -> &CSchema {
        // SAFETY: the private pointer is made by `from_root`.
        unsafe { &*self.0 }
    }
}

impl Drop for ParsedSchema {
    fn drop(&mut self) {
        // SAFETY: built by `from_root`.
        unsafe { CSchema::free(self.0) }
    }
}

// ---------------------------------------------------------------------------
// Error carrier for @throw (I2 typed panic payload). The pool host's dispatch
// wrapper (generated) downcasts this to a fail packet; any other panic payload
// is a genuine bug and aborts.
// ---------------------------------------------------------------------------
pub struct MorlocThrow(pub String);

use morloc_runtime_types::panic::SCOPE_HOST as MORLOC_SCOPE_HOST;

struct Registered {
    pool_files: &'static [&'static str],
    user_files: &'static [&'static str],
    /// The line and column of each call of a sourced function in the
    /// generated source (PANIC-15).
    user_calls: &'static [(u32, u32)],
}

static REGISTERED: std::sync::OnceLock<Registered> = std::sync::OnceLock::new();

/// Record the pool's generated source file (each spelling: as panic
/// locations and as backtraces name it), the user sources it includes
/// (PANIC-9), and where it calls a sourced function (PANIC-15).
pub fn register_pool_files(
    pool_files: &'static [&'static str],
    user_files: &'static [&'static str],
    user_calls: &'static [(u32, u32)],
) {
    let _ = REGISTERED.set(Registered { pool_files, user_files, user_calls });
}

fn this_crate_dirs() -> [&'static str; 2] {
    let f = file!();
    [&f[..f.len() - "lib.rs".len()], concat!(env!("CARGO_MANIFEST_DIR"), "/src/")]
}

fn trim_dot(path: &str) -> &str {
    path.strip_prefix("./").unwrap_or(path)
}

/// `path` with its `.` and `..` components resolved, as written.
fn normalize(path: &str) -> String {
    let mut parts: Vec<&str> = Vec::new();
    for c in path.split('/') {
        match c {
            "." => {}
            ".." if parts.last().is_some_and(|p| !p.is_empty() && *p != "..") => {
                parts.pop();
            }
            _ => parts.push(c),
        }
    }
    let joined = parts.join("/");
    if path.ends_with('/') && !joined.ends_with('/') { joined + "/" } else { joined }
}

/// Code no user directory claims: the standard library and crates cargo
/// fetched.
fn fetched_code(path: &str) -> bool {
    path.starts_with("/rustc/") || path.contains("/registry/src/") || path.contains("/git/checkouts/")
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Side {
    User,
    Runtime,
    Neither,
}

/// Which side a source file belongs to: a user source, this runtime (its
/// crates or the pool's generated code), or neither (std, third-party).
/// `user_files` names files, and directories as entries ending in `/`: a
/// file below one is the user's unless a runtime rule claims it first, it
/// is the standard library or a fetched crate, or the path below the
/// directory passes through a hidden one (a toolchain, an install under
/// the user's home).
fn side_of(file: &str, pool_files: &[&str], user_files: &[&str]) -> Side {
    let f = normalize(trim_dot(file));
    let f = f.as_str();
    let under = |d: &str| f.starts_with(normalize(trim_dot(d)).as_str());
    let in_user_dir = |d: &str| {
        let d = normalize(trim_dot(d));
        d.ends_with('/') && f.starts_with(d.as_str()) && !f[d.len()..].split('/').any(|c| c.starts_with('.'))
    };
    if user_files.iter().any(|u| normalize(trim_dot(u)) == f) {
        Side::User
    } else if pool_files.iter().any(|p| normalize(trim_dot(p)) == f)
        || this_crate_dirs().iter().any(|d| under(d))
        || morloc_runtime_types::panic::source_dirs().iter().any(|d| under(d))
    {
        Side::Runtime
    } else if !fetched_code(f) && user_files.iter().any(|u| in_user_dir(u)) {
        Side::User
    } else {
        Side::Neither
    }
}

/// One frame of a backtrace in std's full format: its symbol and, when line
/// tables name it, its file.
struct Frame<'a> {
    symbol: &'a str,
    file: Option<&'a str>,
    line: Option<u32>,
    col: Option<u32>,
}

/// A backtrace location's file and line: `file:line:col`, or `file:line`
/// when the column is unknown; the file may itself contain `:`.
fn all_digits(t: &str) -> bool {
    !t.is_empty() && t.bytes().all(|b| b.is_ascii_digit())
}

fn split_location(at: &str) -> (&str, Option<u32>, Option<u32>) {
    match at.rsplit_once(':') {
        Some((rest, last)) if all_digits(last) => match rest.rsplit_once(':') {
            Some((file, line)) if all_digits(line) => (file, line.parse().ok(), last.parse().ok()),
            _ => (rest, last.parse().ok(), None),
        },
        _ => (at, None, None),
    }
}

/// Frames of `format!("{:#}", backtrace)`: "N: 0xADDR - symbol" lines, each
/// followed by "at file:line:col" lines when the frame is resolved (an
/// inlined callee gets its own numbered line). Full format never rewrites
/// paths relative to the working directory.
fn frames(trace: &str) -> Vec<Frame<'_>> {
    let mut out: Vec<Frame<'_>> = Vec::new();
    for line in trace.lines() {
        let t = line.trim_start();
        if let Some(at) = t.strip_prefix("at ") {
            let (file, line, col) = split_location(at);
            if let Some(f) = out.last_mut() {
                if f.file.is_none() {
                    f.file = Some(file);
                    f.line = line;
                    f.col = col;
                }
            }
        } else if let Some((num, rest)) = t.split_once(':') {
            if all_digits(num) {
                let symbol = rest.split_once(" - ").map(|(_, s)| s).unwrap_or(rest).trim();
                out.push(Frame { symbol, file: None, line: None, col: None });
            }
        }
    }
    out
}

fn std_symbol(symbol: &str) -> bool {
    let s = symbol.trim_start_matches('<');
    ["std", "core", "alloc", "__rustc"].iter().any(|c| {
        s.strip_prefix(c).is_some_and(|r| r.starts_with("::") || r.starts_with('['))
    })
}

fn panic_machinery(f: &Frame<'_>) -> bool {
    f.file.is_some_and(|p| p.ends_with("/panicking.rs"))
        || (std_symbol(f.symbol) && f.symbol.contains("::panicking::"))
        || f.symbol.contains("rust_begin_unwind")
}

fn std_frame(f: &Frame<'_>) -> bool {
    std_symbol(f.symbol) || f.file.is_some_and(|p| p.starts_with("/rustc/")) || panic_machinery(f)
}

/// The last frame of the panic machinery that raised this panic: from its
/// first frame, through the standard library frames that follow. Later
/// machinery, such as the catch the panic will unwind to, lies below the
/// panicking code and does not count.
fn panic_gate(frames: &[Frame<'_>]) -> Option<usize> {
    let first = frames.iter().position(panic_machinery)?;
    let mut gate = first;
    for (i, f) in frames.iter().enumerate().skip(first) {
        if !std_frame(f) {
            break;
        }
        if panic_machinery(f) {
            gate = i;
        }
    }
    Some(gate)
}

/// Walk a backtrace from the frame below the panic machinery: standard
/// library and third-party frames are skipped, and the first user or
/// runtime frame decides. Unless the pool's classifier frame and this
/// runtime's own frames, above the panic machinery, are recognised, the
/// paths cannot be trusted and the panic is the runtime's; so is one with no deciding frame, and one whose deciding
/// frame has no file.
/// `file` is one the user's files name, rather than one below a directory.
fn is_user_file(file: &str, user_files: &[&str]) -> bool {
    let f = normalize(trim_dot(file));
    user_files.iter().any(|u| !u.ends_with('/') && normalize(trim_dot(u)) == f)
}

/// A symbol of one of the runtime's crates, whatever file it was built from.
fn runtime_symbol(symbol: &str) -> bool {
    let s = symbol.trim_start_matches('<');
    ["rustmorloc", "morloc_runtime", "morloc_runtime_types", "morloc_nexus"].iter().any(|c| {
        s.strip_prefix(c).is_some_and(|rest| rest.starts_with("::") || rest.starts_with('['))
    })
}

/// A frame of a closure this crate builds for a function value (fv.rs), which
/// only calls the function it was given; the registry code beside it is the
/// runtime's.
fn applies_a_function_value(f: &Frame<'_>) -> bool {
    // The path without generic arguments: its last segment is the closure,
    // and the one before it, when the frame is not inlined, the function
    // that built it.
    let mut path = String::new();
    let mut depth = 0;
    let mut prev = ' ';
    for c in f.symbol.chars() {
        match c {
            '<' => depth += 1,
            '>' if depth > 0 && prev != '-' => depth -= 1,
            _ if depth == 0 => path.push(c),
            _ => {}
        }
        prev = c;
    }
    let is_closure = |s: &str| s == "{{closure}}" || s.starts_with("{closure#");
    let mut segs = path.rsplit("::");
    let closure = segs.next().is_some_and(is_closure);
    let builder = segs.find(|s| !s.is_empty() && !is_closure(s)).map_or(true, |p| {
        let stem = p.trim_end_matches(|c: char| c.is_ascii_digit());
        ["local", "crossing", "proxy", "pap", "staged", "into_callback"].contains(&stem)
    });
    closure && builder && f.file.is_some_and(|p| {
        let p = normalize(trim_dot(p));
        this_crate_dirs().iter().any(|d| {
            let d = normalize(trim_dot(d));
            p.strip_prefix(d.as_str()).is_some_and(|rest| rest == "fv.rs")
        })
    })
}

fn walk_is_runtime(trace: &str, pool_files: &[&str], user_files: &[&str], user_calls: &[(u32, u32)]) -> bool {
    let frames = frames(trace);
    let Some(gate) = panic_gate(&frames) else { return true };
    let above = &frames[..gate];
    let in_pool = |p: &str| pool_files.iter().any(|q| trim_dot(q) == trim_dot(p));
    let trusted = above.iter().any(|f| f.file.is_some_and(|p| in_pool(p)))
        && above.iter().any(|f| f.file.is_some_and(|p| !in_pool(p) && side_of(p, pool_files, user_files) == Side::Runtime));
    if !trusted {
        return true;
    }
    for f in &frames[gate + 1..] {
        match f.file {
            Some(p) if in_pool(p) && f.line.zip(f.col).is_some_and(|at| user_calls.contains(&at)) => return false,
            _ if applies_a_function_value(f) => {}
            Some(p) if runtime_symbol(f.symbol) && !is_user_file(p, user_files) => return true,
            None if runtime_symbol(f.symbol) => return true,
            Some(p) => match side_of(p, pool_files, user_files) {
                Side::User => return false,
                Side::Runtime => return true,
                Side::Neither => {}
            },
            None if std_symbol(f.symbol) => {}
            None => return true,
        }
    }
    true
}

/// The classifier the pool registers with libmorloc's hook (PANIC-9):
/// whether a panic at `file` is a fault of this runtime rather than of the
/// user's code. A user or runtime location decides at once; a location in
/// the generated code, std or a third-party crate needs the caller, found by
/// walking a backtrace captured now, while the panic has not unwound.
pub extern "C" fn panic_is_runtime(file: *const u8, len: usize) -> bool {
    let Some(&Registered { pool_files, user_files, user_calls }) = REGISTERED.get() else { return true };
    // SAFETY: PANIC-9: the hook passes the panic location's string.
    let file = unsafe { std::str::from_utf8(std::slice::from_raw_parts(file, len)) }.unwrap_or("");
    let in_pool_file = pool_files.iter().any(|p| trim_dot(p) == trim_dot(file));
    match side_of(file, pool_files, user_files) {
        Side::User if is_user_file(file, user_files) => false,
        Side::Runtime if !in_pool_file => true,
        _ => walk_is_runtime(&format!("{:#}", std::backtrace::Backtrace::force_capture()), pool_files, user_files, user_calls),
    }
}

/// A caught unwind's message: a throw's own, or the panic's.
fn panic_message(payload: &(dyn std::any::Any + Send)) -> String {
    if let Some(MorlocThrow(msg)) = payload.downcast_ref::<MorlocThrow>() {
        msg.clone()
    } else if let Some(MorlocConversionFailure(msg)) = payload.downcast_ref::<MorlocConversionFailure>() {
        msg.clone()
    } else if let Some(s) = payload.downcast_ref::<&str>() {
        format!("Rust code panicked: {s}")
    } else if let Some(s) = payload.downcast_ref::<String>() {
        format!("Rust code panicked: {s}")
    } else {
        "Rust code panicked".to_string()
    }
}

/// Raise a catchable morloc error (`@throw`) from sourced Rust. It unwinds
/// without the panic hook, which ends the process on a panic (PANIC-1); a
/// throw is a result, not a panic.
pub fn morloc_throw(msg: impl Into<String>) -> ! {
    std::panic::resume_unwind(Box::new(MorlocThrow(msg.into())));
}

/// `@throw` in a value position of generated code, typed as the value it
/// stands in for. Generated code binds every sub-expression to a typed name
/// and serializes the last one, so the raise must carry that type: a `!`
/// there leaves the next statement unreachable and gives `put_value` no
/// `ToVoidstar` to resolve.
pub fn morloc_throw_as<T>(msg: impl Into<String>) -> T {
    morloc_throw(msg)
}

/// Terminate on a failure of the machinery that carries values between pools:
/// IPC, packet construction and decode. None of these are attributable to user
/// data or foreign-function behavior, and none leave the pool able to continue,
/// so they must not reach `mlc_try`. Aborting rather than returning a fail
/// packet is what keeps them fatal across pools: a caller's socket read fails,
/// which it classifies as infrastructure in turn.
pub fn morloc_infra_abort(msg: impl AsRef<str>) -> ! {
    if let Ok(c) = std::ffi::CString::new(msg.as_ref().replace('\0', " ")) {
        unsafe { morloc_exit_if_shared_memory_lost(c.as_ptr()) };
    }
    eprintln!("morloc internal error (Rust pool): {}", msg.as_ref());
    // PANIC-5
    unsafe { morloc_end_process(morloc_runtime_types::panic::PANIC_EXIT_STATUS) }
}

/// The reason libmorloc gave for a failure. It gives one for every failure
/// outside input can cause, so a failure without one is this runtime's
/// defect and ends the pool (PANIC-13).
unsafe fn reason_or_abort(err: *mut c_char, what: &str) -> String {
    if err.is_null() {
        failed_without_reason(what)
    }
    cstr_take(err)
}

fn failed_without_reason(what: &str) -> ! {
    morloc_infra_abort(format!("{what}: the runtime failed without giving a reason"))
}

/// The downstream reader of a stream closed it. The call ends, as an
/// unrecoverable IO condition: `@try` does not catch it, and the nexus
/// decides the exit status.
pub struct MorlocPipeClosed;

fn pipe_closed() -> ! {
    std::panic::resume_unwind(Box::new(MorlocPipeClosed))
}

const PIPE_CLOSED_MESSAGE: &str = "@stdout: downstream pipe closed";

/// `@try body`: run `body` and convert the outcome to data. `ok` wraps the
/// value, `err` the caught message; codegen supplies both because only it
/// knows how this `Try` is represented in Rust.
///
/// A throw or a panic in user code becomes an `Err` arm (PANIC-6), as a C++
/// exception does; a panic in this runtime's own code ends the pool before
/// it unwinds here (PANIC-5).
pub fn mlc_try<T, R, F, OK, ERR>(body: F, ok: OK, err: ERR) -> R
where
    F: Invoke0<T>,
    OK: FnOnce(T) -> R,
    ERR: FnOnce(String) -> R,
{
    // The body is a SUSPENSION, so it is taken as one: that accepts an inline
    // thunk and a suspension held in a variable alike.
    // STATE-6
    let saved = frame_depth();
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| body.invoke())) {
        Ok(v) => ok(v),
        Err(payload) if payload.is::<MorlocPipeClosed>() => {
            frame_restore(saved);
            std::panic::resume_unwind(payload)
        }
        Err(payload) if payload.is::<MorlocConversionFailure>() => {
            conversion_failure(format!("{}{}", panic_message(payload.as_ref()), frame_take(saved)))
        }
        Err(payload) => {
            // PANIC-6: a runtime panic ended the pool before it reached here.
            unsafe { morloc_panic_caught() };
            let trace = frame_take(saved);
            err(format!("{}{}", panic_message(payload.as_ref()), trace))
        }
    }
}

/// A value could not be converted between languages. The run ends: `@try`
/// does not catch it (FAIL-7).
pub struct MorlocConversionFailure(pub(crate) String);

#[cold]
#[inline(never)]
pub(crate) fn conversion_failure(message: String) -> ! {
    note_conversion_failure(&message);
    std::panic::resume_unwind(Box::new(MorlocConversionFailure(message)))
}

fn note_conversion_failure(message: &str) {
    let text = CString::new(message.replace('\0', "\\0")).unwrap_or_default();
    unsafe { morloc_note_conversion_failure(text.as_ptr()) };
}

/// Runs a conversion of a value between languages (FAIL-7).
fn crossing<T>(convert: impl FnOnce() -> T) -> T {
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(convert)) {
        Ok(v) => v,
        Err(payload) if payload.is::<MorlocPipeClosed>() || payload.is::<MorlocConversionFailure>() => {
            std::panic::resume_unwind(payload)
        }
        Err(payload) => {
            unsafe { morloc_panic_caught() };
            conversion_failure(panic_message(payload.as_ref()))
        }
    }
}

/// Calls a packer on a value that crosses between languages. The value is
/// evaluated by the caller: its own failure is not the conversion's.
pub fn cross<T, R>(pack: impl FnOnce(T) -> R, value: T) -> R {
    crossing(|| {
        let _fork = ForkGuard::new();
        pack(value)
    })
}

// ---------------------------------------------------------------------------
// relptr resolution. Writes compute Array.data / optional slots via `to_rel`;
// reads resolve via `resolve`. A thread-local TEST_BASE lets #[test]s run the
// identical walk against a local buffer (buffer-relative relptrs) with no SHM.
// ---------------------------------------------------------------------------
thread_local! {
    static TEST_BASE: Cell<Option<usize>> = const { Cell::new(None) };
}

#[inline]
unsafe fn to_rel(ptr: *mut u8) -> RelPtr {
    if let Some(base) = TEST_BASE.with(|b| b.get()) {
        encode_relptr(0, (ptr as usize) - base)
    } else {
        let mut err: *mut c_char = std::ptr::null_mut();
        let rel = abs2rel(ptr as *mut c_void, &mut err);
        if !err.is_null() {
            // PANIC-13: the write walk resolves only cursors into a block
            // this pool allocated.
            morloc_infra_abort(cstr_take(err));
        }
        rel
    }
}

pub use morloc_runtime_types::abi::MorlocSpace;

thread_local! {
    static READING_RUNTIME_VALUE: Cell<bool> = const { Cell::new(false) };
}

/// A read of a value libmorloc or this pool built from its own schema: a
/// structural failure in it is this runtime's defect (PANIC-14).
struct RuntimeValueRead(bool);

impl RuntimeValueRead {
    fn enter() -> RuntimeValueRead {
        RuntimeValueRead(READING_RUNTIME_VALUE.with(|r| r.replace(true)))
    }
}

impl Drop for RuntimeValueRead {
    fn drop(&mut self) {
        READING_RUNTIME_VALUE.with(|r| r.set(self.0));
    }
}

fn malformed_value(msg: String) -> ! {
    if READING_RUNTIME_VALUE.with(|r| r.get()) {
        morloc_infra_abort(msg)
    }
    morloc_throw(msg)
}

/// Resolve `rel` to `extent` readable bytes in `space`, or throw.
#[inline]
unsafe fn resolve(rel: RelPtr, extent: usize, space: MorlocSpace) -> *const u8 {
    if !space.base.is_null() {
        let off = relptr_offset(rel);
        if rel >= 0 && off <= space.len && extent <= space.len - off {
            return space.base.add(off);
        }
        malformed_value(format!(
            "a {extent}-byte region at offset {off} runs past the {}-byte payload",
            space.len
        ));
    }
    let mut err: *mut c_char = std::ptr::null_mut();
    let p = rel2abs_extent(rel, extent, &mut err) as *const u8;
    if !err.is_null() || p.is_null() {
        malformed_value(if err.is_null() { format!("relptr {rel} did not resolve") } else { cstr_take(err) });
    }
    p
}

/// Resolve the data of `n` elements of `width` bytes.
#[inline]
unsafe fn resolve_array(rel: RelPtr, n: usize, width: usize, space: MorlocSpace) -> *const u8 {
    match n.checked_mul(width) {
        Some(extent) => resolve(rel, extent, space),
        None => malformed_value(format!("an array of {n} {width}-byte elements overflows")),
    }
}

// ---------------------------------------------------------------------------
// Recur env (I4): thread-local stack of named-schema declarations. A back-ref
// (SerialType::Recur) resolves to the matching declaration higher on the walk.
// Entries hold a raw pointer into the caller's parsed schema tree, which
// outlives the walk (RAII scope pops before the tree is dropped).
// ---------------------------------------------------------------------------
thread_local! {
    static RECUR_ENV: RefCell<Vec<(String, *const Schema)>> = const { RefCell::new(Vec::new()) };
}

/// Push a named declaration onto the recur env; false when `schema` is not a
/// declaration (unnamed, or itself a back-reference).
fn recur_env_push(schema: &Schema) -> bool {
    match &schema.name {
        Some(name) if schema.serial_type != SerialType::Recur => {
            RECUR_ENV.with(|e| {
                let mut v = e.borrow_mut();
                // A node reached through a transparent wrapper (Box) carries
                // the declaration its parent just pushed.
                if v.last().map(|(_, p)| *p) == Some(schema as *const Schema) {
                    return false;
                }
                v.push((name.clone(), schema as *const Schema));
                true
            })
        }
        _ => false,
    }
}

fn recur_env_pop() {
    RECUR_ENV.with(|e| e.borrow_mut().pop());
}

fn recur_env_depth() -> usize {
    RECUR_ENV.with(|e| e.borrow().len())
}

fn recur_env_truncate(depth: usize) {
    RECUR_ENV.with(|e| e.borrow_mut().truncate(depth));
}

pub struct RecurScope {
    pushed: bool,
}
impl RecurScope {
    /// Push `schema`'s named declaration (if any) onto the recur env for the
    /// lifetime of the returned guard, so a back-reference met by a walk that
    /// starts under it resolves.
    pub fn enter(schema: &Schema) -> RecurScope {
        RecurScope { pushed: recur_env_push(schema) }
    }
}
impl Drop for RecurScope {
    fn drop(&mut self) {
        if self.pushed {
            recur_env_pop();
        }
    }
}

/// Normalize a possibly-Recur schema to its named declaration. Non-Recur
/// schemas pass through unchanged (so callers can use it unconditionally at
/// the top of a walk). Panics (compiler-bug abort) on an unresolvable back-ref.
#[inline]
pub fn resolve_recur(schema: &Schema) -> &Schema {
    if schema.serial_type != SerialType::Recur {
        return schema;
    }
    let name = schema.name.as_deref().unwrap_or("");
    let found = RECUR_ENV.with(|e| {
        e.borrow().iter().rev().find(|(n, _)| n == name).map(|(_, p)| *p)
    });
    match found {
        // SAFETY: the pointer references a declaration node in the same parsed
        // schema tree the caller borrows for the whole walk (I4).
        Some(p) => unsafe { &*p },
        None => panic!("MORLOC_INTERNAL_ABORT: Recur back-reference to undeclared schema '{name}'"),
    }
}

// ---------------------------------------------------------------------------
// SHM lifetime (I3): a deferred-free tracker flushed after each reply, plus a
// per-alloc RAII guard that reclaims a half-built block on panic.
// ---------------------------------------------------------------------------
/// Holds the deferred-release list so that the blocks are released when the
/// thread ends as well as after each reply, for what a thread holds outside
/// any dispatch.
struct ShmTracker(Cell<Vec<*mut c_void>>, Cell<u64>);

impl ShmTracker {
    fn take_live(&self) -> Vec<*mut c_void> {
        let g = unsafe { morloc_fork_generation() };
        let v = self.0.take();
        if self.1.get() == g {
            return v;
        }
        self.1.set(g);
        Vec::new()
    }
}

impl Drop for ShmTracker {
    fn drop(&mut self) {
        let v = self.take_live();
        for ptr in &v {
            let mut err: *mut c_char = std::ptr::null_mut();
            unsafe {
                shfree(*ptr, &mut err);
                discard_err(err);
            }
        }
    }
}

thread_local! {
    static SHM_TRACKER: ShmTracker = const { ShmTracker(Cell::new(Vec::new()), Cell::new(0)) };
}

fn track(ptr: *mut c_void) {
    SHM_TRACKER.with(|t| {
        let mut v = t.take_live();
        v.push(ptr);
        t.0.set(v);
    });
}

/// Finish with a packet: give back the shared memory it names, if it
/// names any, and free the packet itself when nothing built from it can
/// still be reading it. The codegen inserts this call where a packet's
/// scope ends, which is the last moment anything can know the packet is
/// done with -- a pool answering requests for as long as it is asked to
/// has no later one.
///
/// `owned` is false where the value read out of the packet is a function
/// value, which carries the packets of whatever it captured so that it
/// can be applied later or handed on again; those bytes are the packet's.
/// Every other value is read out into storage of its own.
///
/// # Safety
/// `packet` must be a packet this manifold owns and has finished reading.
pub unsafe fn release_packet(packet: *const u8, owned: bool) {
    if packet.is_null() {
        return;
    }
    if *packet.add(PKT_SOURCE_OFF) == PKT_SOURCE_RPTR {
        let block = mlc_tracked_block(packet);
        if !block.is_null() {
            release_tracked(block);
        }
    }
    if owned {
        libc::free(packet as *mut c_void);
    }
}

/// A packet built for one call's argument list. Dropping it releases it; a
/// temporary lives to the end of its statement, so one passed to a call is
/// released once the call has returned, or when a panic unwinds past it.
pub struct Packet(*mut u8);

impl Packet {
    pub fn new(packet: *mut u8) -> Packet {
        Packet(packet)
    }

    pub fn as_ptr(&self) -> *const u8 {
        self.0
    }
}

impl Drop for Packet {
    fn drop(&mut self) {
        unsafe { release_packet(self.0, true) }
    }
}

/// A packet a closure holds among its captures, passed on to the manifold
/// the closure calls. Read through `get`, so a closure captures the whole
/// wrapper rather than the pointer inside it.
#[derive(Clone, Copy)]
pub struct PacketRef(*const u8);

impl PacketRef {
    pub fn new(p: *const u8) -> PacketRef {
        PacketRef(p)
    }
    #[inline]
    pub fn get(self) -> *const u8 {
        self.0
    }
}

// SAFETY: STATE-3
unsafe impl Send for PacketRef {}
// SAFETY: STATE-3
unsafe impl Sync for PacketRef {}

/// Drop one tracker entry for this block and give its reference back.
/// Anything not tracked here belongs to someone else and is left alone.
unsafe fn release_tracked(block: *mut c_void) {
    let found = SHM_TRACKER.with(|t| {
        let mut v = t.take_live();
        let hit = v.iter().position(|p| *p == block);
        if let Some(i) = hit {
            v.swap_remove(i);
        }
        t.0.set(v);
        hit.is_some()
    });
    if found {
        let mut err: *mut c_char = std::ptr::null_mut();
        shfree(block, &mut err);
        discard_err(err);
    }
}

/// Free all deferred SHM blocks. The pool runs this once a dispatch's reply
/// holds the caller's reference, before sending it; generated `local_dispatch`/`remote_dispatch` also call it at
/// entry, for anything the thread held outside a dispatch.
pub fn dispatch_flush() {
    SHM_TRACKER.with(|t| {
        let v = t.take_live();
        for ptr in &v {
            let mut err: *mut c_char = std::ptr::null_mut();
            unsafe {
                shfree(*ptr, &mut err);
                discard_err(err);
            }
        }
        t.0.set(Vec::new());
    });
}

// ---------------------------------------------------------------------------
// The thread's frame stack (STATE-5): entries 1..depth are the trace lines
// (`\n  at <name> [rust] (mid=N, file:line:col)`) of the named calls recorded
// on it, outermost first. A named function pushes its line on entry and pops
// it in its return statement; a panic skips the pops, so a boundary
// (dispatch, `@try`, a closure) finds the calls it unwound through above the
// depth it saved (STATE-6). Const-initialised and without a destructor, so a
// generated function and the crash handler read it from the static
// thread-local block; the entries live in a mapping FRAMES_FREE unmaps when
// the thread ends.
// ---------------------------------------------------------------------------
struct FrameStack {
    base: Cell<*mut &'static str>,
    cap: Cell<usize>,
    depth: Cell<usize>,
}

struct FramesFree;

impl Drop for FramesFree {
    fn drop(&mut self) {
        FRAMES.with(|s| {
            let base = s.base.replace(std::ptr::null_mut());
            let cap = s.cap.replace(0);
            s.depth.set(0);
            std::sync::atomic::compiler_fence(std::sync::atomic::Ordering::SeqCst);
            if !base.is_null() {
                unsafe { libc::munmap(base as *mut c_void, frames_bytes(cap)) };
            }
        });
    }
}

thread_local! {
    static FRAMES: FrameStack = const {
        FrameStack { base: Cell::new(std::ptr::null_mut()), cap: Cell::new(0), depth: Cell::new(0) }
    };
    static FRAMES_FREE: FramesFree = const { FramesFree };
}

const FRAME_PREFIX: &str = "\n  at ";

fn page_bytes() -> usize {
    unsafe { libc::sysconf(libc::_SC_PAGESIZE) as usize }
}

fn frames_bytes(cap: usize) -> usize {
    cap * std::mem::size_of::<&'static str>() + page_bytes()
}

/// The bytes of machine stack the calling thread has, or 0 if unknown.
fn thread_stack_bytes() -> usize {
    #[cfg(target_os = "macos")]
    unsafe {
        libc::pthread_get_stacksize_np(libc::pthread_self())
    }
    #[cfg(not(target_os = "macos"))]
    unsafe {
        let mut attr: libc::pthread_attr_t = std::mem::zeroed();
        let mut n: usize = 0;
        if libc::pthread_getattr_np(libc::pthread_self(), &mut attr) == 0 {
            libc::pthread_attr_getstacksize(&attr, &mut n);
            libc::pthread_attr_destroy(&mut attr);
        }
        n
    }
}

/// Lazily committed address space for 2^28 calls, or eight per 16 bytes of
/// the thread's machine stack if that is more: more calls than the machine
/// stack holds however many the optimizer inlines into one frame. Where the
/// system will not reserve that much, the eight per 16 bytes alone. Its
/// untouched pages are no part of a core dump.
fn frames_map(bytes: usize) -> *mut c_void {
    let flags = libc::MAP_PRIVATE | libc::MAP_ANONYMOUS | libc::MAP_NORESERVE;
    let prot = libc::PROT_READ | libc::PROT_WRITE;
    let len = bytes + page_bytes();
    let p = unsafe { libc::mmap(std::ptr::null_mut(), len, prot, flags, -1, 0) };
    #[cfg(target_os = "linux")]
    if p != libc::MAP_FAILED {
        unsafe { libc::madvise(p, len, libc::MADV_DONTDUMP) };
    }
    p
}

fn frames_reserve() -> (*mut c_void, usize) {
    let page = page_bytes();
    let entry = std::mem::size_of::<&'static str>();
    let mut stack = thread_stack_bytes();
    if stack == 0 {
        stack = 64 << 20;
    }
    let needed = ((stack / 16 * 8 + 2) * entry).div_ceil(page) * page;
    let bytes = ((1usize << 28) * entry).max(needed);
    let p = frames_map(bytes);
    if p != libc::MAP_FAILED || bytes == needed {
        return (p, bytes);
    }
    (frames_map(needed), needed)
}

/// Reserves the calling thread's stack, with a guard page after it. A thread
/// reaches generated code only through a boundary, which calls this first
/// (`frame_enter`).
#[cold]
#[inline(never)]
fn frame_init() {
    let page = page_bytes();
    let (p, bytes) = frames_reserve();
    if p == libc::MAP_FAILED {
        morloc_infra_abort("cannot reserve the frame stack");
    }
    if unsafe { libc::mprotect((p as *mut u8).add(bytes) as *mut c_void, page, libc::PROT_NONE) } != 0 {
        morloc_infra_abort("cannot guard the frame stack");
    }
    // A thread already releasing its thread-locals keeps the mapping until
    // it exits.
    let _ = FRAMES_FREE.try_with(|_| ());
    let s = frame_stack();
    s.cap.set(bytes / std::mem::size_of::<&'static str>());
    std::sync::atomic::compiler_fence(std::sync::atomic::Ordering::SeqCst);
    s.base.set(p as *mut &'static str);
}

// The calling thread's stack. The closure captures nothing, so where `with`
// is not inlined the call passes nothing through memory, and the push and
// pop that use the stack are inlined into the generated function.
#[inline(always)]
fn frame_stack() -> &'static FrameStack {
    FRAMES.with(|s| unsafe { &*(s as *const FrameStack) })
}

/// The reservation holds every call the thread's machine stack can, so a
/// push needs no check; a stack deeper than it was sized for faults on the
/// guard page.
#[inline(always)]
pub fn frame_push(line: &'static str) {
    let s = frame_stack();
    let depth = s.depth.get() + 1;
    unsafe { *s.base.get().add(depth) = line };
    std::sync::atomic::compiler_fence(std::sync::atomic::Ordering::SeqCst);
    s.depth.set(depth);
}

#[inline(always)]
pub fn frame_pop() {
    let s = frame_stack();
    s.depth.set(s.depth.get().wrapping_sub(1));
}

#[inline(always)]
pub fn frame_depth() -> usize {
    frame_stack().depth.get()
}

/// STATE-6: a boundary's entry; the depth it saves.
#[inline(always)]
pub fn frame_enter() -> usize {
    let s = frame_stack();
    if s.base.get().is_null() {
        frame_init();
    }
    s.depth.get()
}

#[inline(always)]
pub fn frame_restore(saved: usize) {
    frame_stack().depth.set(saved)
}

/// STATE-6: restores `saved` and returns the lines above it, innermost first.
pub fn frame_take(saved: usize) -> String {
    FRAMES.with(|s| {
        let depth = s.depth.replace(saved);
        let mut out = String::new();
        let mut k = depth;
        while k > saved && k < s.cap.get() {
            out.push_str(unsafe { *s.base.get().add(k) });
            k -= 1;
        }
        out
    })
}

/// STATE-6: the catch of a closure, which code outside morloc may call and
/// whose panic it may catch. A closed pipe passes on as it is; any other
/// panic is raised again as a throw carrying its message and trace, without
/// the hook, which already decided at the panic (PANIC-9).
#[cold]
#[inline(never)]
pub fn closure_rethrow(saved: usize, payload: Box<dyn std::any::Any + Send>) -> ! {
    if payload.is::<MorlocPipeClosed>() {
        frame_restore(saved);
        std::panic::resume_unwind(payload)
    }
    let text = format!("{}{}", panic_message(payload.as_ref()), frame_take(saved));
    if payload.is::<MorlocConversionFailure>() {
        conversion_failure(text)
    }
    std::panic::resume_unwind(Box::new(MorlocThrow(text)))
}

/// STATE-5: the catch of a named leaf.
#[cold]
#[inline(never)]
pub fn leaf_unwind(line: &'static str, payload: Box<dyn std::any::Any + Send>) -> ! {
    frame_enter();
    frame_push(line);
    std::panic::resume_unwind(payload)
}

/// STATE-6: the catch of a leaf closure, whose `line` is `None` when it is
/// unnamed.
#[cold]
#[inline(never)]
pub fn leaf_closure_unwind(line: Option<&'static str>, payload: Box<dyn std::any::Any + Send>) -> ! {
    let saved = frame_enter();
    if let Some(line) = line {
        frame_push(line);
    }
    closure_rethrow(saved, payload)
}

/// Held by a generated function that calls sourced code and records no
/// call: its drop runs after the call, so the call is never compiled to a
/// tail jump that would leave no frame at the call (PANIC-15). A function
/// that records its call pops after its result, which does the same.
pub struct CallFrame;

impl Drop for CallFrame {
    #[inline(always)]
    fn drop(&mut self) {
        std::hint::black_box(());
    }
}

/// The frame the calling thread is executing, for the crash handler.
unsafe extern "C" fn current_frame(len: *mut usize) -> *const c_char {
    let line = FRAMES.with(|s| {
        let depth = s.depth.get();
        std::sync::atomic::compiler_fence(std::sync::atomic::Ordering::SeqCst);
        if depth > 0 && depth < s.cap.get() {
            Some(unsafe { *s.base.get().add(depth) })
        } else {
            None
        }
    });
    match line {
        Some(l) => {
            let name = l.strip_prefix(FRAME_PREFIX).unwrap_or(l);
            *len = name.len();
            name.as_ptr() as *const c_char
        }
        None => {
            *len = 0;
            std::ptr::null()
        }
    }
}

/// Report a fatal signal with the executing manifold, then die of it.
/// PANIC-1: a hook in this binary's own standard library that takes
/// libmorloc's decision, for a platform where the pool does not share
/// libmorloc's standard library and so not the hook libmorloc installs.
pub fn install_panic_hook() {
    std::panic::set_hook(Box::new(|info| {
        let file = info.location().map(|l| l.file()).unwrap_or("");
        let line = morloc_runtime_types::panic::Report::of(info);
        let fatal = morloc_runtime_types::panic::fatal_marked();
        let line = line.as_bytes();
        unsafe { morloc_panic_decide(file.as_ptr(), file.len(), line.as_ptr(), line.len(), fatal) };
    }));
}

/// LIFE-6: a Rust pool refuses a libmorloc of another build than its
/// nexus's; its own compiled-in code records no build id.
pub fn require_build() {
    extern "C" {
        fn morloc_require_build(binding: u64);
    }
    unsafe { morloc_require_build(0) };
}

pub fn install_crash_handler() {
    extern "C" {
        fn morloc_install_crash_handler(
            lang: *const c_char,
            current_frame: Option<unsafe extern "C" fn(*mut usize) -> *const c_char>,
        );
    }
    unsafe { morloc_install_crash_handler(b"rust\0".as_ptr() as *const c_char, Some(current_frame)) };
}

/// RAII wrapper for a labeled manifold: emits the start line on construction,
/// the pass line and the benchmark record when the body returns, and the fail
/// line if the body unwinds instead.
///
/// A guard rather than a `catch_unwind` because the failure path is exactly
/// what `Drop` already models: `catch_unwind` would demand `UnwindSafe` of
/// every manifold body, which a body holding raw pointers cannot promise.
///
/// The template strings are NUL-terminated literals emitted by the compiler,
/// so they are passed straight through without an allocation. An absent
/// template (the user nulled that subfield) is an empty string, and empty
/// means "emit nothing".
pub struct LogGuard {
    group: &'static str,
    pass_tmpl: &'static str,
    fail_tmpl: &'static str,
    bench_key: &'static str,
    call_id: u64,
    t0: std::time::Instant,
}

impl LogGuard {
    #[inline]
    pub fn new(
        group: &'static str,
        start_tmpl: &'static str,
        pass_tmpl: &'static str,
        fail_tmpl: &'static str,
        bench_key: &'static str,
    ) -> LogGuard {
        let call_id = unsafe { morloc_log_next_id() };
        if !start_tmpl.is_empty() {
            emit_log(start_tmpl, group, 0.0, call_id);
        }
        LogGuard {
            group,
            pass_tmpl,
            fail_tmpl,
            bench_key,
            call_id,
            t0: std::time::Instant::now(),
        }
    }
}

impl Drop for LogGuard {
    /// Both outcomes are reported from `Drop` rather than from an explicit
    /// call at the end of the body: a generated manifold body ends in
    /// `return <expr>;`, so any statement placed after it is unreachable.
    /// Dropping happens on every path out, and `thread::panicking()` is what
    /// separates the two. Only the success path records a timing -- a call
    /// that unwound did not do the work being measured.
    #[inline]
    fn drop(&mut self) {
        let dt = self.t0.elapsed().as_secs_f64();
        if std::thread::panicking() {
            if !self.fail_tmpl.is_empty() {
                emit_log(self.fail_tmpl, self.group, dt, self.call_id);
            }
            return;
        }
        if !self.pass_tmpl.is_empty() {
            emit_log(self.pass_tmpl, self.group, dt, self.call_id);
        }
        if !self.bench_key.is_empty() {
            if let Ok(k) = CString::new(self.bench_key) {
                unsafe { morloc_bench_record(k.as_ptr(), dt) };
            }
        }
    }
}

fn emit_log(tmpl: &str, group: &str, seconds: f64, call_id: u64) {
    let (t, g) = match (CString::new(tmpl), CString::new(group)) {
        (Ok(t), Ok(g)) => (t, g),
        _ => return,
    };
    unsafe { morloc_log_emit(t.as_ptr(), g.as_ptr(), seconds, call_id) };
}

struct ShmGuard(Option<*mut c_void>);
impl ShmGuard {
    fn new(ptr: *mut c_void) -> ShmGuard { ShmGuard(Some(ptr)) }
    /// Hand ownership off (to the tracker); Drop no longer frees.
    fn commit(mut self) { self.0 = None; }
}
impl Drop for ShmGuard {
    fn drop(&mut self) {
        if let Some(ptr) = self.0 {
            let mut err: *mut c_char = std::ptr::null_mut();
            unsafe {
                shfree(ptr, &mut err);
                discard_err(err);
            }
        }
    }
}

// ---------------------------------------------------------------------------
// The marshalling traits.
//
// A value is marshalled in three passes -- size, write, read -- and each is an
// explicit-stack walk, so a value's depth is bounded by memory rather than by
// the worker thread's stack. `shm_size`, `write` and `read` are the entry
// points; for a compound type their default bodies run a walk, and the type
// supplies the walk's steps. A leaf (a scalar or a string) marks `IS_LEAF`,
// implements the entry points directly, and is handled inline by whichever
// step reaches it.
//
// `shm_size` returns the FULL size (inline width + variable region, incl.
// worst-case alignment padding). `write` fills the inline slot at `dest` and
// appends variable data at `*cursor`, advancing it. `read` reconstructs a
// native value; `base` is the inline-packet/test buffer base or null for SHM.
//
// Frames are only needed when the schema can describe a value of unbounded
// depth, which is when it holds a back-reference. Otherwise the walk runs in
// direct mode: a compound child is stepped by calling its step from the
// parent's, and the depth is the schema's own height. A framed read is
// bottom-up: a node's step pushes a finish frame and then its compound
// children; the finish frame pops the children's values off a typed value
// stack and pushes the node's own.
// ---------------------------------------------------------------------------
pub trait ToVoidstar {
    /// A scalar: sized and written directly, never given a frame.
    const IS_LEAF: bool = false;
    /// A scalar whose every value is written in its inline slot at an `Int`
    /// schema, with no tail, so its size is the schema's width.
    const INLINE: bool = false;

    fn shm_size(&self, schema: &Schema) -> usize
    where
        Self: Sized,
    {
        let mut w = SizeWalk::new(schema);
        w.child(self, schema, false);
        w.run()
    }
    /// # Safety
    /// `dest` must point at a `schema.width`-byte inline slot and `*cursor`
    /// into a buffer with at least `self.shm_size(schema)` bytes remaining.
    unsafe fn write(&self, dest: *mut u8, cursor: &mut *mut u8, schema: &Schema)
    where
        Self: Sized,
    {
        let mut w = WriteWalk::new(schema, cursor);
        w.child(self, dest, schema);
        w.run();
    }
    /// Write a leaf from inside a walk, which may be placing the value in a
    /// stream's buffer (SLOT-36).
    ///
    /// # Safety
    /// As for `write`.
    unsafe fn write_leaf(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema)
    where
        Self: Sized,
    {
        self.write(dest, w.cursor, schema)
    }
    /// Write `self` as one `@write` batch in place (SLOT-37), or say that
    /// it takes a voidstar copy: not a sequence, or a stream that refuses.
    ///
    /// # Safety
    /// `schema` is the batch's list schema.
    unsafe fn write_in_place(&self, schema: &Schema, level: i64, handle: u64) -> InPlace
    where
        Self: Sized,
    {
        let _ = (schema, level, handle);
        InPlace::Copy(None, Converted::default())
    }
    /// Add this node's own bytes to the walk and hand it the compound
    /// children. `schema` is resolved; `idx` is the element to visit for a
    /// sequence stepped one element per visit, else 0.
    fn size_step(&self, w: &mut SizeWalk, schema: &Schema, idx: usize) {
        let _ = (w, schema, idx);
        morloc_infra_abort("size_step reached a type that has no walk step")
    }
    /// Write this node's own slot and hand the walk the compound children.
    ///
    /// # Safety
    /// As for `write`.
    unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, idx: usize) {
        let _ = (w, dest, schema, idx);
        morloc_infra_abort("write_step reached a type that has no walk step")
    }
    /// A table exports itself as an Arrow C Data Interface pair instead of
    /// walking the voidstar layout; every other type has no Arrow form.
    fn arrow_export(&self) -> Option<(FFI_ArrowArray, FFI_ArrowSchema)> {
        None
    }
    /// Write `xs` as an array's element data in one copy. Only a scalar
    /// whose bytes are exactly `elem`'s (same kind, same width) does so;
    /// false leaves the caller to write element by element.
    ///
    /// # Safety
    /// `dst` must have room for `xs.len() * elem.width` bytes.
    unsafe fn write_array(xs: &[Self], elem: &Schema, dst: *mut u8) -> bool
    where
        Self: Sized,
    {
        let _ = (xs, elem, dst);
        false
    }
}
pub trait FromVoidstar: Sized {
    /// A scalar: read directly, never given a frame.
    const IS_LEAF: bool = false;

    /// # Safety
    /// `data` must point at a valid `schema`-shaped inline slot; `base` is the
    /// relptr resolution base (see `resolve`).
    unsafe fn read(schema: &Schema, data: *const u8, space: MorlocSpace) -> Self {
        let mut w = ReadWalk::new(schema, space);
        w.read_root::<Self>(schema, data)
    }
    /// Framed read, first half: push this node's finish frame, then its
    /// compound children. `schema` is resolved.
    ///
    /// # Safety
    /// As for `read`.
    unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, idx: usize) {
        let _ = (w, schema, data, idx);
        morloc_infra_abort("read_step reached a type that has no walk step")
    }
    /// Build the value: leaf fields are read here, compound children come
    /// from `w.child_read` (popped in a framed walk, read on the spot in a
    /// direct one, in the order the step pushed them).
    ///
    /// # Safety
    /// As for `read`.
    unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
        let _ = (w, schema, data);
        morloc_infra_abort("read_finish reached a type that has no walk step")
    }
    /// A table builds itself from an imported Arrow C Data Interface pair;
    /// every other type has no Arrow form.
    ///
    /// # Safety
    /// `array` and `schema` must be valid, unreleased structs.
    unsafe fn arrow_import(array: FFI_ArrowArray, schema: &FFI_ArrowSchema) -> Option<Self> {
        let _ = (array, schema);
        None
    }
    /// Read `n` elements of array data in one pass, under the rule of
    /// `ToVoidstar::write_array`; None leaves the caller to read element
    /// by element.
    ///
    /// # Safety
    /// `src` must point at `n * elem.width` readable bytes, at any alignment.
    unsafe fn read_array(elem: &Schema, src: *const u8, n: usize) -> Option<Vec<Self>> {
        let _ = (elem, src, n);
        None
    }
    /// Whether the `n` elements at `src` are values of `Self` where they lie,
    /// so that a slice of them is a `&[Self]`.
    ///
    /// # Safety
    /// `src` must point at `n * elem.width` readable bytes, at any alignment.
    unsafe fn viewable(elem: &Schema, src: *const u8, n: usize) -> bool {
        let _ = (elem, src, n);
        false
    }
    /// A list type, built from pieces by `seq_with_capacity` and
    /// `read_append`.
    const SEQ: bool = false;
    /// An empty list with room for `n` elements; None when there is no room.
    fn seq_with_capacity(n: usize) -> Option<Self> {
        let _ = n;
        morloc_infra_abort("seq_with_capacity reached a type that is not a list")
    }
    /// Read the list of `schema` at `data` onto the end of `acc`.
    ///
    /// # Safety
    /// As for `read`.
    unsafe fn read_append(acc: &mut Self, schema: &Schema, data: *const u8, space: MorlocSpace) {
        let _ = (acc, schema, data, space);
        morloc_infra_abort("read_append reached a type that is not a list")
    }
}

// ---- walks ----------------------------------------------------------------

/// True iff a back-reference occurs anywhere under `schema`.
pub fn schema_has_recur(schema: &Schema) -> bool {
    schema.serial_type == SerialType::Recur || schema.parameters.iter().any(schema_has_recur)
}

/// Unwinds the recur env to its depth at the walk's start, so a panic
/// (`morloc_throw`) mid-walk leaves no entries behind.
struct EnvMark(usize);
impl EnvMark {
    fn new() -> EnvMark {
        EnvMark(recur_env_depth())
    }
}
impl Drop for EnvMark {
    fn drop(&mut self) {
        recur_env_truncate(self.0);
    }
}

type SizeStep = unsafe fn(&mut SizeWalk, &Schema, *const u8, usize);

#[derive(Clone, Copy)]
struct SizeFrame {
    step: Option<SizeStep>, // None: pop the recur env
    schema: *const Schema,
    obj: *const u8,
    idx: usize,
    inline_slot: bool, // the parent already counted this node's width
    env_pushed: bool,
}

/// The converted value of each packed field the size walk made, for the
/// write walk to write, so a field converts once per write.
#[derive(Default)]
pub struct Converted {
    made: std::collections::HashMap<(usize, std::any::TypeId, usize), Box<dyn std::any::Any>>,
    /// A size walk has filled the table.
    sized: bool,
}

impl Converted {
    /// The converted value of field `idx` (of type `which`) at address
    /// `field`: the one already made, else a new one.
    fn get_or_make<R: 'static>(&mut self, field: usize, which: std::any::TypeId, idx: usize, convert: impl FnOnce() -> R) -> *const R {
        self.get_or_make_in(false, true, field, which, idx, convert)
    }

    /// As `get_or_make`; in a write walk (`writes`), missing a value the
    /// size walk should have made (one not of fixed width) is a defect,
    /// since making it again could write more than was sized.
    fn get_or_make_in<R: 'static>(&mut self, writes: bool, fixed: bool, field: usize, which: std::any::TypeId, idx: usize, convert: impl FnOnce() -> R) -> *const R {
        let key = (field, which, idx);
        if let Some(b) = self.made.get(&key) {
            match b.downcast_ref::<R>() {
                Some(r) => return r as *const R,
                None => morloc_infra_abort("a converted value was found under another type's key"),
            }
        }
        if writes && self.sized && !fixed {
            morloc_infra_abort("a write walk met a converted value its size walk did not make");
        }
        let b = Box::new(convert());
        let r: *const R = &*b;
        self.made.insert(key, b);
        r
    }
}

pub struct SizeWalk<'c> {
    stack: Vec<SizeFrame>,
    cur: SizeFrame,
    keep: Vec<Box<dyn std::any::Any>>,
    pub total: isize,
    /// The root has no back-reference: nothing needs a frame.
    pub direct: bool,
    converted: *mut Converted,
    table: std::marker::PhantomData<&'c mut Converted>,
}

unsafe fn size_thunk<T: ToVoidstar>(w: &mut SizeWalk, s: &Schema, obj: *const u8, idx: usize) {
    (*(obj as *const T)).size_step(w, s, idx)
}

impl<'c> SizeWalk<'c> {
    pub fn new(root: &Schema) -> SizeWalk<'c> {
        SizeWalk {
            stack: Vec::new(),
            cur: SizeFrame { step: None, schema: std::ptr::null(), obj: std::ptr::null(), idx: 0, inline_slot: false, env_pushed: false },
            keep: Vec::new(),
            total: 0,
            direct: !schema_has_recur(root),
            converted: std::ptr::null_mut(),
            table: std::marker::PhantomData,
        }
    }

    /// A walk whose packed fields keep their converted values in
    /// `converted`.
    pub fn with_converted(root: &Schema, converted: &'c mut Converted) -> SizeWalk<'c> {
        converted.sized = true;
        let mut w = SizeWalk::new(root);
        w.converted = converted;
        w
    }

    /// A field written in converted form, converted once per write.
    pub fn child_converted<R: ToVoidstar + 'static>(&mut self, field: usize, which: std::any::TypeId, idx: usize, convert: impl FnOnce() -> R, schema: &Schema, inline_slot: bool) {
        // A value of fixed width, and an inline integer at an Int schema,
        // size the same whatever they hold, so they are converted only where
        // they are written.
        let s = resolve_recur(schema);
        if s.is_fixed_width() || (R::INLINE && s.serial_type == SerialType::Int) {
            if !inline_slot {
                self.total += s.width as isize;
            }
            return;
        }
        let r: *const R = if self.converted.is_null() {
            self.keep_ref(convert())
        } else {
            // SAFETY: `converted` is non-null only as the `&mut` `with_converted` took.
            unsafe { (*self.converted).get_or_make(field, which, idx, convert) }
        };
        // SAFETY: `converted` is non-null only as the `&mut` `with_converted` took.
        self.child(unsafe { &*r }, schema, inline_slot);
    }

    /// A child of a schema that cannot describe unbounded depth is stepped
    /// by call.
    pub fn flat(&self, schema: &Schema) -> bool {
        self.direct || !schema_has_recur(schema)
    }

    /// Size the next value with the same walk.
    fn reset(&mut self) {
        self.stack.clear();
        self.keep.clear();
        self.total = 0;
    }

    /// Account for a child. A leaf is summed here; a compound child is
    /// stepped by call or by frame. `inline_slot` says the child's fixed
    /// width lies inside the parent's (tuple and record fields), so only its
    /// tail is added.
    pub fn child<T: ToVoidstar>(&mut self, v: &T, schema: &Schema, inline_slot: bool) {
        if T::IS_LEAF {
            let s = resolve_recur(schema);
            self.total += v.shm_size(s) as isize;
            if inline_slot {
                self.total -= s.width as isize;
            }
        } else if self.flat(schema) {
            if inline_slot {
                self.total -= schema.width as isize;
            }
            v.size_step(self, schema, 0);
        } else {
            self.stack.push(SizeFrame {
                step: Some(size_thunk::<T>),
                schema,
                obj: v as *const T as *const u8,
                idx: 0,
                inline_slot,
                env_pushed: false,
            });
        }
    }

    fn keep_ref<T: 'static>(&mut self, v: T) -> *const T {
        let b = Box::new(v);
        let r: *const T = &*b;
        self.keep.push(b);
        r
    }

    /// Visit the current node again for element `idx`.
    pub fn resume(&mut self, idx: usize) {
        let mut f = self.cur;
        f.idx = idx;
        f.inline_slot = false;
        f.env_pushed = true;
        self.stack.push(f);
    }

    /// A variant slot plus the out-of-line payload of one arm.
    pub fn variant_payload<T: ToVoidstar>(&mut self, schema: &Schema, arm: &Schema, payload: &T) {
        let a = resolve_recur(arm);
        self.total += (schema.width + (a.alignment().max(1) - 1)) as isize;
        self.child(payload, a, false);
    }

    /// A variant slot plus the out-of-line slot of one arm whose fields the
    /// caller then sizes one by one, each inline (`child(.., true)`), from
    /// the value itself: an arm of a user-written enum.
    pub fn variant_arm<'s>(&mut self, schema: &Schema, arm: &'s Schema) -> &'s Schema {
        let a = resolve_recur(arm);
        self.total += (schema.width + (a.alignment().max(1) - 1)) as isize;
        self.total += a.width as isize;
        a
    }

    /// As `variant_payload`, for a payload made from the value at
    /// `obj` once per write, so the write walk writes the one sized.
    pub fn variant_payload_converted<T: ToVoidstar + 'static>(&mut self, schema: &Schema, arm: &Schema, obj: usize, idx: usize, make: impl FnOnce() -> T) {
        let r: *const T = if self.converted.is_null() {
            self.keep_ref(make())
        } else {
            // SAFETY: `converted` is non-null only as the `&mut` `with_converted` took.
            unsafe { (*self.converted).get_or_make(obj, std::any::TypeId::of::<T>(), idx, make) }
        };
        // SAFETY: `converted` is non-null only as the `&mut` `with_converted` took.
        self.variant_payload(schema, arm, unsafe { &*r });
    }

    pub fn run(&mut self) -> usize {
        let _mark = EnvMark::new();
        while let Some(mut f) = self.stack.pop() {
            let step = match f.step {
                None => {
                    recur_env_pop();
                    continue;
                }
                Some(step) => step,
            };
            // SAFETY: frames only hold schemas of the tree the walk was
            // started on, which outlives the walk.
            let s = resolve_recur(unsafe { &*f.schema });
            if !f.env_pushed && recur_env_push(s) {
                self.stack.push(SizeFrame { step: None, ..f });
                f.env_pushed = true;
            }
            if f.inline_slot {
                self.total -= s.width as isize;
            }
            self.cur = f;
            unsafe { step(self, s, f.obj, f.idx) };
        }
        self.total.max(0) as usize
    }
}

type WriteStep = unsafe fn(&mut WriteWalk, &Schema, *mut u8, *const u8, usize);

#[derive(Clone, Copy)]
struct WriteFrame {
    step: Option<WriteStep>,
    schema: *const Schema,
    dest: *mut u8,
    obj: *const u8,
    idx: usize,
    aux: *mut u8, // a sequence's element region, carried across its visits
    env_pushed: bool,
}

pub struct WriteWalk<'a> {
    stack: Vec<WriteFrame>,
    cur: WriteFrame,
    keep: Vec<Box<dyn std::any::Any>>,
    pub cursor: &'a mut *mut u8,
    pub direct: bool,
    // SLOT-36: in a stream's buffer, offsets are relative to `base` and
    // parts aligned relative to `origin`; null for shared-memory relptrs.
    base: *mut u8,
    origin: *mut u8,
    // SLOT-36: deferred child frames, for the layout in a stream's buffer.
    later: Vec<WriteFrame>,
    in_step: bool,
    deferring: bool,
    converted: *mut Converted,
    table: std::marker::PhantomData<&'a mut Converted>,
}

unsafe fn write_thunk<T: ToVoidstar>(w: &mut WriteWalk, s: &Schema, dest: *mut u8, obj: *const u8, idx: usize) {
    (*(obj as *const T)).write_step(w, dest, s, idx)
}

unsafe fn write_leaf_thunk<T: ToVoidstar>(w: &mut WriteWalk, s: &Schema, dest: *mut u8, obj: *const u8, _idx: usize) {
    (*(obj as *const T)).write_leaf(w, dest, s)
}

impl<'a> WriteWalk<'a> {
    pub fn new(root: &Schema, cursor: &'a mut *mut u8) -> WriteWalk<'a> {
        WriteWalk {
            stack: Vec::new(),
            cur: WriteFrame { step: None, schema: std::ptr::null(), dest: std::ptr::null_mut(), obj: std::ptr::null(), idx: 0, aux: std::ptr::null_mut(), env_pushed: false },
            keep: Vec::new(),
            cursor,
            direct: !schema_has_recur(root),
            base: std::ptr::null_mut(),
            origin: std::ptr::null_mut(),
            later: Vec::new(),
            in_step: false,
            deferring: false,
            converted: std::ptr::null_mut(),
            table: std::marker::PhantomData,
        }
    }

    /// A walk that writes the converted values `converted` holds.
    pub fn with_converted(root: &Schema, cursor: &'a mut *mut u8, converted: &'a mut Converted) -> WriteWalk<'a> {
        let mut w = WriteWalk::new(root, cursor);
        w.converted = converted;
        w
    }

    /// A field written in converted form: the value the size walk made, or
    /// one made here when no size walk ran.
    ///
    /// # Safety
    /// As for `child`.
    pub unsafe fn child_converted<R: ToVoidstar + 'static>(&mut self, field: usize, which: std::any::TypeId, idx: usize, convert: impl FnOnce() -> R, dest: *mut u8, schema: &Schema) {
        // A value of fixed width, or an inline integer at an Int schema, was
        // not converted by the size walk; it is converted here, once, and
        // written at once, since it holds no part a later step writes.
        let s = resolve_recur(schema);
        if s.is_fixed_width() || (R::INLINE && s.serial_type == SerialType::Int) {
            let v = convert();
            self.child(&v, dest, schema);
            return;
        }
        let r: *const R = if self.converted.is_null() {
            self.keep_ref(convert())
        } else {
            // SAFETY: `converted` is non-null only as the `&mut` `with_converted` took.
            (*self.converted).get_or_make_in(true, false, field, which, idx, convert)
        };
        self.child(&*r, dest, schema);
    }

    /// Write the next value into a stream buffer's room, its cursor at
    /// `data`.
    fn place(&mut self, data: *mut u8, base: *mut u8, origin: *mut u8) {
        *self.cursor = data;
        self.base = base;
        self.origin = origin;
        self.keep.clear();
        self.later.clear();
        self.in_step = false;
        self.deferring = false;
    }

    pub fn flat(&self, schema: &Schema) -> bool {
        self.direct || !schema_has_recur(schema)
    }

    /// The relative pointer to `p`.
    ///
    /// # Safety
    /// `p` lies in the block the walk writes.
    pub unsafe fn rel(&self, p: *mut u8) -> RelPtr {
        if self.base.is_null() {
            to_rel(p)
        } else {
            (p as usize - self.base as usize) as RelPtr
        }
    }

    /// The data pointer of an empty array or string.
    pub fn empty_rel(&self) -> RelPtr {
        if self.base.is_null() { RELNULL } else { 0 }
    }

    /// Move the cursor to the next multiple of `align`.
    pub fn align(&mut self, align: usize) {
        let c = *self.cursor as usize;
        *self.cursor = if self.origin.is_null() {
            align_up(c, align)
        } else {
            let o = self.origin as usize;
            o + align_up(c - o, align)
        } as *mut u8;
    }

    /// Write a child into its slot: a leaf now, a compound node by call or
    /// by frame.
    ///
    /// # Safety
    /// `dest` must be the child's slot in a buffer sized by `shm_size`.
    pub unsafe fn child<T: ToVoidstar>(&mut self, v: &T, dest: *mut u8, schema: &Schema) {
        let frame = |step: WriteStep| WriteFrame {
            step: Some(step),
            schema,
            dest,
            obj: v as *const T as *const u8,
            idx: 0,
            aux: std::ptr::null_mut(),
            env_pushed: false,
        };
        if T::IS_LEAF {
            // A Rust Int is always inline, so it has no tail.
            let s = resolve_recur(schema);
            if self.deferring && !s.is_fixed_width() && s.serial_type != SerialType::Int {
                self.later.push(frame(write_leaf_thunk::<T>));
            } else {
                v.write_leaf(self, dest, s);
            }
        } else if self.deferring && !resolve_recur(schema).is_fixed_width() {
            self.later.push(frame(write_thunk::<T>));
        } else if self.flat(schema) {
            v.write_step(self, dest, schema, 0);
        } else if self.in_step && !self.base.is_null() {
            self.later.push(frame(write_thunk::<T>));
            self.deferring = true;
        } else {
            self.stack.push(frame(write_thunk::<T>));
        }
    }

    fn keep_ref<T: 'static>(&mut self, v: T) -> *const T {
        let b = Box::new(v);
        let r: *const T = &*b;
        self.keep.push(b);
        r
    }

    /// Visit the current node again for element `idx`, carrying `aux`.
    pub fn resume(&mut self, idx: usize, aux: *mut u8) {
        let mut f = self.cur;
        f.idx = idx;
        f.aux = aux;
        f.env_pushed = true;
        self.stack.push(f);
    }

    /// The pointer the current node carried over from its previous visit.
    pub fn aux(&self) -> *mut u8 {
        self.cur.aux
    }

    /// Take an aligned slot of `inner`'s width from the cursor.
    ///
    /// # Safety
    /// The buffer must have room for it (see `shm_size`).
    pub unsafe fn alloc(&mut self, inner: &Schema) -> *mut u8 {
        self.align(inner.alignment().max(1));
        let slot = *self.cursor;
        *self.cursor = slot.add(inner.width);
        slot
    }

    /// A variant slot for an arm with fields: the tag, determined padding,
    /// and a pointer to the payload written at the cursor.
    ///
    /// # Safety
    /// `dest` must point at a writable slot of at least the schema's width,
    /// and the buffer must have room for the payload (see `shm_size`).
    pub unsafe fn variant_payload<T: ToVoidstar>(&mut self, dest: *mut u8, arm: &Schema, tag: u8, payload: &T) {
        let (slot, a) = self.variant_arm(dest, arm, tag);
        self.child(payload, slot, a);
    }

    /// A variant slot and the out-of-line slot of one arm, whose fields the
    /// caller then writes one by one at the arm's offsets, from the value
    /// itself: an arm of a user-written enum.
    ///
    /// # Safety
    /// As for `variant_payload`.
    pub unsafe fn variant_arm<'s>(&mut self, dest: *mut u8, arm: &'s Schema, tag: u8) -> (*mut u8, &'s Schema) {
        *dest = tag;
        core::ptr::write_bytes(dest.add(1), 0, VARIANT_PAYLOAD_OFFSET - 1);
        let a = resolve_recur(arm);
        let slot = self.alloc(a);
        core::ptr::write_unaligned(dest.add(VARIANT_PAYLOAD_OFFSET) as *mut RelPtr, self.rel(slot));
        (slot, a)
    }

    /// As `variant_payload`, for a payload made from the value at
    /// `obj` once per write: the one the size walk made, when it ran.
    ///
    /// # Safety
    /// As for `variant_payload`.
    pub unsafe fn variant_payload_converted<T: ToVoidstar + 'static>(&mut self, dest: *mut u8, arm: &Schema, tag: u8, obj: usize, idx: usize, make: impl FnOnce() -> T) {
        let r: *const T = if self.converted.is_null() {
            self.keep_ref(make())
        } else {
            // SAFETY: `converted` is non-null only as the `&mut` `with_converted` took.
            (*self.converted).get_or_make_in(true, resolve_recur(arm).is_fixed_width(), obj, std::any::TypeId::of::<T>(), idx, make)
        };
        self.variant_payload(dest, arm, tag, &*r);
    }

    pub fn run(&mut self) {
        let _mark = EnvMark::new();
        while let Some(mut f) = self.stack.pop() {
            let step = match f.step {
                None => {
                    recur_env_pop();
                    continue;
                }
                Some(step) => step,
            };
            let s = resolve_recur(unsafe { &*f.schema });
            if !f.env_pushed && recur_env_push(s) {
                self.stack.push(WriteFrame { step: None, ..f });
                f.env_pushed = true;
            }
            self.cur = f;
            self.in_step = true;
            self.deferring = false;
            unsafe { step(self, s, f.dest, f.obj, f.idx) };
            self.in_step = false;
            self.deferring = false;
            if !self.later.is_empty() {
                self.stack.extend(self.later.drain(..).rev());
            }
        }
    }
}

/// Finished values of a framed read, each written in place at an aligned
/// offset with its destructor on record, so a panic mid-walk drops exactly
/// the values still on the stack.
pub struct ValueStack {
    buf: *mut u8,
    cap: usize,
    len: usize,
    ledger: Vec<ValueEntry>,
}

struct ValueEntry {
    off: usize,
    size: usize,
    drop: unsafe fn(*mut u8),
}

const VALUE_STACK_ALIGN: usize = 16;

unsafe fn drop_thunk<T>(p: *mut u8) {
    core::ptr::drop_in_place(p as *mut T)
}

impl ValueStack {
    fn new() -> ValueStack {
        ValueStack { buf: std::ptr::null_mut(), cap: 0, len: 0, ledger: Vec::new() }
    }

    fn reserve(&mut self, end: usize) {
        if end <= self.cap {
            return;
        }
        let new_cap = end.max(self.cap * 2).max(256);
        let new_layout = std::alloc::Layout::from_size_align(new_cap, VALUE_STACK_ALIGN).unwrap();
        // SAFETY: the buffer is always allocated with this alignment, so a
        // realloc keeps every offset aligned as it was.
        let p = unsafe {
            if self.cap == 0 {
                std::alloc::alloc(new_layout)
            } else {
                let old = std::alloc::Layout::from_size_align(self.cap, VALUE_STACK_ALIGN).unwrap();
                std::alloc::realloc(self.buf, old, new_cap)
            }
        };
        if p.is_null() {
            std::alloc::handle_alloc_error(new_layout);
        }
        self.buf = p;
        self.cap = new_cap;
    }

    pub fn push<T>(&mut self, v: T) {
        let align = std::mem::align_of::<T>();
        if align > VALUE_STACK_ALIGN {
            morloc_infra_abort("value stack: over-aligned type");
        }
        let off = align_up(self.len, align);
        let end = off + std::mem::size_of::<T>();
        self.reserve(end.max(1));
        // SAFETY: [off, end) is inside the buffer and aligned for T.
        unsafe { core::ptr::write(self.buf.add(off) as *mut T, v) };
        self.ledger.push(ValueEntry { off, size: std::mem::size_of::<T>(), drop: drop_thunk::<T> });
        self.len = end;
    }

    pub fn pop<T>(&mut self) -> T {
        let e = match self.ledger.pop() {
            Some(e) => e,
            None => morloc_infra_abort("value stack: pop on an empty stack"),
        };
        if e.size != std::mem::size_of::<T>() {
            morloc_infra_abort("value stack: popped a value of another type");
        }
        // SAFETY: the entry records a live T written at `off`.
        let v = unsafe { core::ptr::read(self.buf.add(e.off) as *const T) };
        self.len = e.off;
        v
    }

    /// The value on top, in place.
    pub fn top_mut<T>(&mut self) -> &mut T {
        let e = match self.ledger.last() {
            Some(e) => e,
            None => morloc_infra_abort("value stack: top of an empty stack"),
        };
        if e.size != std::mem::size_of::<T>() {
            morloc_infra_abort("value stack: top is a value of another type");
        }
        unsafe { &mut *(self.buf.add(e.off) as *mut T) }
    }
}

impl Drop for ValueStack {
    fn drop(&mut self) {
        for e in self.ledger.drain(..).rev() {
            unsafe { (e.drop)(self.buf.add(e.off)) };
        }
        if self.cap > 0 {
            let layout = std::alloc::Layout::from_size_align(self.cap, VALUE_STACK_ALIGN).unwrap();
            unsafe { std::alloc::dealloc(self.buf, layout) };
        }
    }
}

type ReadStep = unsafe fn(&mut ReadWalk, &Schema, *const u8, usize);
type ReadFinish = unsafe fn(&mut ReadWalk, &Schema, *const u8);

#[derive(Clone, Copy)]
enum ReadFrame {
    Step { step: ReadStep, schema: *const Schema, data: *const u8, idx: usize, env_pushed: bool },
    Finish { finish: ReadFinish, schema: *const Schema, data: *const u8 },
    PopEnv,
}

pub struct ReadWalk {
    stack: Vec<ReadFrame>,
    cur: ReadFrame,
    pub values: ValueStack,
    pub space: MorlocSpace,
    pub direct: bool,
}

unsafe fn read_step_thunk<T: FromVoidstar>(w: &mut ReadWalk, s: &Schema, data: *const u8, idx: usize) {
    T::read_step(w, s, data, idx)
}

unsafe fn read_finish_thunk<T: FromVoidstar>(w: &mut ReadWalk, s: &Schema, data: *const u8) {
    let v = T::read_finish(w, s, data);
    w.values.push(v);
}

impl ReadWalk {
    pub fn new(root: &Schema, space: MorlocSpace) -> ReadWalk {
        ReadWalk {
            stack: Vec::new(),
            cur: ReadFrame::PopEnv,
            values: ValueStack::new(),
            space,
            direct: !schema_has_recur(root),
        }
    }

    pub fn flat(&self, schema: &Schema) -> bool {
        self.direct || !schema_has_recur(schema)
    }

    /// # Safety
    /// As for `FromVoidstar::read`.
    pub unsafe fn read_root<T: FromVoidstar>(&mut self, schema: &Schema, data: *const u8) -> T {
        if self.flat(schema) {
            T::read_finish(self, resolve_recur(schema), data)
        } else {
            self.child_step::<T>(schema, data);
            self.run();
            self.values.pop::<T>()
        }
    }

    /// Push this node's finish frame; the step then pushes the children the
    /// finish will pop.
    pub fn push_finish<T: FromVoidstar>(&mut self, schema: &Schema, data: *const u8) {
        self.stack.push(ReadFrame::Finish { finish: read_finish_thunk::<T>, schema, data });
    }

    /// Give a child a frame when its schema can describe unbounded depth.
    /// A leaf, or a child whose schema has no back-reference, needs none:
    /// the parent's finish reads it on the spot.
    pub fn child_step<T: FromVoidstar>(&mut self, schema: &Schema, data: *const u8) {
        if T::IS_LEAF || self.flat(schema) {
            return;
        }
        self.stack.push(ReadFrame::Step { step: read_step_thunk::<T>, schema, data, idx: 0, env_pushed: false });
    }

    /// A child's value: a leaf is read now, a child with no back-reference
    /// in its schema is read on the spot, and a framed child is popped --
    /// children framed first come off first, so a finish takes them in the
    /// order its step framed them.
    ///
    /// # Safety
    /// As for `FromVoidstar::read`.
    pub unsafe fn child_read<T: FromVoidstar>(&mut self, schema: &Schema, data: *const u8) -> T {
        if T::IS_LEAF {
            T::read(resolve_recur(schema), data, self.space)
        } else if self.flat(schema) {
            T::read_finish(self, resolve_recur(schema), data)
        } else {
            self.values.pop::<T>()
        }
    }

    pub fn resume(&mut self, idx: usize) {
        if let ReadFrame::Step { step, schema, data, .. } = self.cur {
            self.stack.push(ReadFrame::Step { step, schema, data, idx, env_pushed: true });
        }
    }

    /// The out-of-line payload of a variant slot.
    ///
    /// # Safety
    /// `data` must point at a variant slot whose payload pointer is live.
    pub unsafe fn payload_ptr(&self, data: *const u8, arm: &Schema) -> *const u8 {
        let rel = core::ptr::read_unaligned(data.add(VARIANT_PAYLOAD_OFFSET) as *const RelPtr);
        resolve(rel, resolve_recur(arm).width, self.space)
    }

    pub fn run(&mut self) {
        let _mark = EnvMark::new();
        while let Some(f) = self.stack.pop() {
            match f {
                ReadFrame::PopEnv => recur_env_pop(),
                ReadFrame::Finish { finish, schema, data } => {
                    unsafe { finish(self, &*schema, data) };
                }
                ReadFrame::Step { step, schema, data, idx, env_pushed } => {
                    let s = resolve_recur(unsafe { &*schema });
                    let mut pushed = env_pushed;
                    if !pushed && recur_env_push(s) {
                        self.stack.push(ReadFrame::PopEnv);
                        pushed = true;
                    }
                    self.cur = ReadFrame::Step { step, schema, data, idx, env_pushed: pushed };
                    unsafe { step(self, s, data, idx) };
                }
            }
        }
    }
}

// ---- tables ---------------------------------------------------------------
// A table never takes the voidstar path: `put_value` and `get_value` route a
// Table-typed schema through the Arrow C Data Interface, so the walk methods
// are unreachable for it.
impl ToVoidstar for RecordBatch {
    const IS_LEAF: bool = true;
    fn shm_size(&self, _schema: &Schema) -> usize {
        morloc_infra_abort("a table cannot be written through the voidstar path")
    }
    unsafe fn write(&self, _dest: *mut u8, _cursor: &mut *mut u8, _schema: &Schema) {
        morloc_infra_abort("a table cannot be written through the voidstar path")
    }
    fn arrow_export(&self) -> Option<(FFI_ArrowArray, FFI_ArrowSchema)> {
        let data = StructArray::from(self.clone()).into_data();
        match to_ffi(&data) {
            Ok(pair) => Some(pair),
            Err(e) => morloc_throw(format!("exporting table: {}", e)),
        }
    }
}
impl FromVoidstar for RecordBatch {
    const IS_LEAF: bool = true;
    unsafe fn read(_schema: &Schema, _data: *const u8, _space: MorlocSpace) -> Self {
        morloc_infra_abort("a table cannot be read through the voidstar path")
    }
    unsafe fn arrow_import(array: FFI_ArrowArray, schema: &FFI_ArrowSchema) -> Option<Self> {
        match from_ffi(array, schema) {
            Ok(data) => Some(RecordBatch::from(StructArray::from(data))),
            Err(e) => morloc_throw(format!("importing table: {}", e)),
        }
    }
}

// ---- scalars --------------------------------------------------------------
// Map a stream-handle SerialType to the `MLC_KIND_*` open-kind byte the reader
// reopens with (0/1/2). Distinct from the schema enum value (21/22/23).
#[inline]
fn handle_kind(t: SerialType) -> u8 {
    match t {
        SerialType::IFile => 0,
        SerialType::IStream => 1,
        SerialType::OStream => 2,
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => 0,
    }
}

/// One copy of `xs`' bytes to `dst`. Valid for any `T` all of whose bytes
/// are its wire form.
#[inline]
unsafe fn copy_array_out<T>(xs: &[T], dst: *mut u8) {
    core::ptr::copy_nonoverlapping(xs.as_ptr() as *const u8, dst, std::mem::size_of_val(xs));
}

/// One copy of `n` `T`s from a possibly misaligned `src`. Valid when every
/// `T`-sized run of the source bytes is a value of `T`: for any `T` if every
/// bit pattern is a value, otherwise only after the bytes are checked.
#[inline]
unsafe fn copy_array_in<T>(src: *const u8, n: usize) -> Vec<T> {
    let mut v = Vec::<T>::with_capacity(n);
    core::ptr::copy_nonoverlapping(src, v.as_mut_ptr() as *mut u8, n * std::mem::size_of::<T>());
    v.set_len(n);
    v
}

/// Tells a `Copy` type from another at build: the inherent constant, present
/// only for a `Copy` type, is found before the trait's.
#[doc(hidden)]
pub struct MlcIsCopy<T>(std::marker::PhantomData<T>);
#[doc(hidden)]
pub trait MlcNotCopy {
    const COPY: bool = false;
}
impl<T> MlcNotCopy for MlcIsCopy<T> {}
impl<T: Copy> MlcIsCopy<T> {
    pub const COPY: bool = true;
}

/// RUST-4: checks a user's fieldless enum against its morloc type.
#[macro_export]
macro_rules! check_mapped_enum {
    ($t:ty: $($ctor:ident = $tag:literal),+ $(,)?) => {
        const _: () = {
            #[allow(unused_imports)]
            use $crate::MlcNotCopy as _;
            assert!(
                $crate::MlcIsCopy::<$t>::COPY,
                concat!("the Rust enum `", stringify!($t), "`, mapped to a morloc type, must be `Copy`: add `#[derive(Clone, Copy)]`")
            );
        };
        $(const _: () = assert!(
            <$t>::$ctor as i128 == $tag,
            concat!("the Rust enum `", stringify!($t), "`, mapped to a morloc type, must number `", stringify!($ctor),
                "` as ", stringify!($tag), ", its place in the morloc type: remove the enum's numbers, or make them equal")
        );)+
        const _: fn(&$t) = |x| match x { $(<$t>::$ctor)|+ => () };
    };
}

/// Whether a fieldless enum `T` may cross as its bytes at `elem`. Its
/// discriminants are its wire tags (RUST-4), so only its width is in question.
fn byte_enum_crosses_as_bytes<T>(elem: &Schema) -> bool {
    std::mem::size_of::<T>() == 1
        && elem.width == 1
        && (elem.serial_type == SerialType::Enum || elem.serial_type == SerialType::Alphabet)
}

/// `ToVoidstar::write_array` for a generated fieldless enum.
///
/// # Safety
/// As for `ToVoidstar::write_array`.
pub unsafe fn byte_enum_write_array<T: Copy>(xs: &[T], elem: &Schema, dst: *mut u8) -> bool {
    if !byte_enum_crosses_as_bytes::<T>(elem) {
        return false;
    }
    copy_array_out(xs, dst);
    true
}

/// `FromVoidstar::read_array` for a generated fieldless enum: one pass
/// checking every byte is a tag of `T`, then one copy. A byte that is not
/// gives None, leaving the element-by-element read to refuse it.
///
/// # Safety
/// As for `FromVoidstar::read_array`.
pub unsafe fn byte_enum_read_array<T: Copy>(elem: &Schema, src: *const u8, n: usize, tags: &[u8]) -> Option<Vec<T>> {
    byte_enum_viewable::<T>(elem, src, n, tags).then(|| copy_array_in::<T>(src, n))
}

/// `FromVoidstar::viewable` for a fieldless enum.
///
/// # Safety
/// As for `FromVoidstar::viewable`.
pub unsafe fn byte_enum_viewable<T: Copy>(elem: &Schema, src: *const u8, n: usize, tags: &[u8]) -> bool {
    if !byte_enum_crosses_as_bytes::<T>(elem) {
        return false;
    }
    let mut ok = [0u8; 256];
    for &t in tags {
        ok[usize::from(t)] = 1;
    }
    let bytes = core::slice::from_raw_parts(src, n);
    let mut acc = [1u8; 8];
    let mut chunks = bytes.chunks_exact(8);
    for c in &mut chunks {
        for k in 0..8 {
            acc[k] &= ok[usize::from(c[k])];
        }
    }
    for &b in chunks.remainder() {
        acc[0] &= ok[usize::from(b)];
    }
    acc.iter().all(|&a| a != 0)
}

#[inline]
fn is_own_kind<T>(elem: &Schema, kind: SerialType) -> bool {
    elem.serial_type == kind && elem.width == std::mem::size_of::<T>()
}

macro_rules! int_impl {
    ($t:ty, $kind:ident) => {
        impl ToVoidstar for $t {
            const IS_LEAF: bool = true;
            const INLINE: bool = true;
            #[inline]
            fn shm_size(&self, schema: &Schema) -> usize { schema.width }
            #[inline]
            unsafe fn write(&self, dest: *mut u8, cursor: &mut *mut u8, schema: &Schema) {
                match schema.serial_type {
                    // A stream handle (IFile/IStream/OStream) is a u64 slot id
                    // that crosses a boundary as a 16-byte tagged field, not a
                    // bare int. The forwarder emits TAG_HANDLE (inline slot id);
                    // `cursor` would advance past a path suballoc under TAG_PATH.
                    SerialType::IFile | SerialType::OStream | SerialType::IStream => {
                        let mut err: *mut c_char = std::ptr::null_mut();
                        let rc = mlc_write_handle_voidstar(
                            *self as i64,
                            dest as *mut c_void,
                            cursor as *mut *mut u8 as *mut *mut c_void,
                            &mut err,
                        );
                        if rc != 0 {
                            morloc_throw(reason_or_abort(err, "mlc_write_handle_voidstar"));
                        }
                    }
                    // v1 never emits multi-limb (I6 handles consume).
                    SerialType::Int => {
                        let v = i64::try_from(*self as i128).unwrap_or_else(|_| {
                            morloc_throw(format!("{} does not fit the Int this Rust value is written as", *self))
                        });
                        core::ptr::write_unaligned(dest as *mut i64, 1);
                        core::ptr::write_unaligned(dest.add(INT_WORD_OFFSET) as *mut i64, v);
                    }
                    SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16
                    | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16
                    | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64
                    | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map
                    | SerialType::Optional | SerialType::Table | SerialType::Recur | SerialType::Variant
                    | SerialType::Enum | SerialType::Alphabet => write_int(schema, dest, *self as i128),
                }
            }
            #[inline]
            unsafe fn write_array(xs: &[Self], elem: &Schema, dst: *mut u8) -> bool {
                if !is_own_kind::<$t>(elem, SerialType::$kind) {
                    return false;
                }
                copy_array_out(xs, dst);
                true
            }
        }
        impl FromVoidstar for $t {
            const IS_LEAF: bool = true;
            #[inline]
            unsafe fn read(schema: &Schema, data: *const u8, space: MorlocSpace) -> Self {
                match schema.serial_type {
                    // Read the 16-byte tagged field (payload at offset 8) and
                    // re-resolve it to a local handle -- NOT the plain-int path,
                    // which would read the tag byte at offset 0.
                    SerialType::IFile | SerialType::OStream | SerialType::IStream => {
                        let mut err: *mut c_char = std::ptr::null_mut();
                        let storage = schema.storage.as_ref().map_or(std::ptr::null(), |r| std::sync::Arc::as_ptr(r) as *const c_void);
                        let handle = mlc_read_handle_root(
                            data as *const c_void,
                            space,
                            handle_kind(schema.serial_type),
                            storage,
                            &mut err,
                        );
                        if !err.is_null() || handle < 0 {
                            morloc_throw(reason_or_abort(err, "mlc_read_handle_root"));
                        }
                        handle as $t
                    }
                    SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => {
                        let v = read_int(schema, data);
                        <$t>::try_from(v).unwrap_or_else(|_| does_not_hold(stringify!($t), v))
                    }
                }
            }
            #[inline]
            unsafe fn read_array(elem: &Schema, src: *const u8, n: usize) -> Option<Vec<Self>> {
                is_own_kind::<$t>(elem, SerialType::$kind).then(|| copy_array_in(src, n))
            }
            unsafe fn viewable(elem: &Schema, src: *const u8, _n: usize) -> bool {
                is_own_kind::<$t>(elem, SerialType::$kind) && (src as *const $t).is_aligned()
            }
        }
    };
}
int_impl!(i8, Sint8); int_impl!(i16, Sint16); int_impl!(i32, Sint32); int_impl!(i64, Sint64);
int_impl!(u8, Uint8); int_impl!(u16, Uint16); int_impl!(u32, Uint32); int_impl!(u64, Uint64);
int_impl!(usize, Uint64); int_impl!(isize, Sint64);

// Write `v` at the schema's own width, which may be narrower or wider than
// the Rust integer it came from; a value the slot cannot hold is an error,
// never a truncation or a write past the slot.
#[inline]
unsafe fn write_int(schema: &Schema, dest: *mut u8, v: i128) {
    match schema.serial_type {
        SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64
        | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 => {
            if let Some(Err(e)) = morloc_runtime_types::width::write_int_slot(schema.serial_type, dest, v) {
                morloc_throw(format!("Integer overflow: {e}"))
            }
        }
        SerialType::Enum => match morloc_runtime_types::width::arm_tag(v, schema.size) {
            Some(tag) => core::ptr::write_unaligned(dest, tag),
            None => morloc_throw(format!("{v} is not a valid Enum value")),
        },
        SerialType::Alphabet => match u8::try_from(v).ok().filter(|&b| schema.alphabet_has(b)) {
            Some(b) => core::ptr::write_unaligned(dest, b),
            None => morloc_throw(format!("{v} is not a symbol of its alphabet")),
        },
        other @ (SerialType::Nil | SerialType::Bool | SerialType::Float32 | SerialType::Float64 | SerialType::String
        | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional
        | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile
        | SerialType::OStream | SerialType::IStream | SerialType::Variant) => {
            morloc_throw(format!("cannot write an integer where the schema holds {other:?}"))
        }
    }
}

// A value the native type cannot hold ends the read (NATIVE-11).
#[cold]
#[inline(never)]
fn does_not_hold(native: &str, v: i128) -> ! {
    morloc_throw(format!("value {v} out of range for the Rust type `{native}` that holds it"))
}

// Read an integer at schema width, widening to i128 (the common carrier);
// rejects multi-limb Int (I6). Mirrors cppmorloc.hpp:1128-1168.
#[inline]
unsafe fn read_int(schema: &Schema, data: *const u8) -> i128 {
    match schema.serial_type {
        SerialType::Sint8 => core::ptr::read_unaligned(data as *const i8) as i128,
        SerialType::Sint16 => core::ptr::read_unaligned(data as *const i16) as i128,
        SerialType::Sint32 => core::ptr::read_unaligned(data as *const i32) as i128,
        SerialType::Sint64 => core::ptr::read_unaligned(data as *const i64) as i128,
        SerialType::Uint8 => core::ptr::read_unaligned(data as *const u8) as i128,
        SerialType::Uint16 => core::ptr::read_unaligned(data as *const u16) as i128,
        SerialType::Uint32 => core::ptr::read_unaligned(data as *const u32) as i128,
        SerialType::Uint64 => core::ptr::read_unaligned(data as *const u64) as i128,
        SerialType::Int => {
            let size = core::ptr::read_unaligned(data as *const i64);
            if size > 1 {
                morloc_throw(format!("Integer overflow: {size}-limb integer does not fit in a fixed-width type"));
            }
            if size == 0 { 0 } else { core::ptr::read_unaligned(data.add(INT_WORD_OFFSET) as *const i64) as i128 }
        }
        SerialType::Enum | SerialType::Alphabet => i128::from(core::ptr::read_unaligned::<u8>(data)),
        SerialType::Nil | SerialType::Bool | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant => {
            morloc_throw(format!("cannot read an integer where the schema holds {:?}", schema.serial_type))
        }
    }
}

macro_rules! float_impl {
    ($t:ty, $kind:ident, $to_f32:expr) => {
        impl ToVoidstar for $t {
            const IS_LEAF: bool = true;
            #[inline]
            fn shm_size(&self, schema: &Schema) -> usize { schema.width }
            #[inline]
            unsafe fn write(&self, dest: *mut u8, _cursor: &mut *mut u8, schema: &Schema) {
                // At the schema's own width, which may differ from `$t`'s.
                match schema.serial_type {
                    SerialType::Float32 => core::ptr::write_unaligned(dest as *mut f32, $to_f32(*self)),
                    SerialType::Float64 => core::ptr::write_unaligned(dest as *mut f64, *self as f64),
                    SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16
                    | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16
                    | SerialType::Uint32 | SerialType::Uint64 | SerialType::String | SerialType::Array
                    | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int
                    | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream
                    | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => morloc_throw(format!(
                        "cannot write a float where the schema holds {:?}", schema.serial_type
                    )),
                }
            }
            #[inline]
            unsafe fn write_array(xs: &[Self], elem: &Schema, dst: *mut u8) -> bool {
                if !is_own_kind::<$t>(elem, SerialType::$kind) {
                    return false;
                }
                copy_array_out(xs, dst);
                true
            }
        }
        impl FromVoidstar for $t {
            const IS_LEAF: bool = true;
            #[inline]
            unsafe fn read(schema: &Schema, data: *const u8, _space: MorlocSpace) -> Self {
                match schema.serial_type {
                    SerialType::Float32 => core::ptr::read_unaligned(data as *const f32) as $t,
                    SerialType::Float64 if std::mem::size_of::<$t>() < 8 => morloc_throw(
                        "the Rust type `f32` cannot hold a `Real` without rounding it; give it a type whose form is `F32`".to_string(),
                    ),
                    SerialType::Float64 => core::ptr::read_unaligned(data as *const f64) as $t,
                    SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16
                    | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16
                    | SerialType::Uint32 | SerialType::Uint64 | SerialType::String | SerialType::Array
                    | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int
                    | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream
                    | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => morloc_throw(format!(
                        "cannot read a float where the schema holds {:?}", schema.serial_type
                    )),
                }
            }
            #[inline]
            unsafe fn read_array(elem: &Schema, src: *const u8, n: usize) -> Option<Vec<Self>> {
                is_own_kind::<$t>(elem, SerialType::$kind).then(|| copy_array_in(src, n))
            }
            unsafe fn viewable(elem: &Schema, src: *const u8, _n: usize) -> bool {
                is_own_kind::<$t>(elem, SerialType::$kind) && (src as *const $t).is_aligned()
            }
        }
    };
}
float_impl!(f32, Float32, |x: f32| x);
float_impl!(f64, Float64, |x: f64| morloc_runtime_types::width::f32_nearest(x)
    .unwrap_or_else(|e| morloc_throw(e.to_string())));

// No other type has `bool` for a form (NATIVE-11).
#[inline]
fn require_bool(schema: &Schema) {
    if schema.serial_type != SerialType::Bool {
        morloc_throw(format!("the Rust type `bool` cannot hold a value of schema type {:?}", schema.serial_type));
    }
}

impl ToVoidstar for bool {
    const IS_LEAF: bool = true;
    #[inline]
    fn shm_size(&self, schema: &Schema) -> usize { schema.width }
    #[inline]
    unsafe fn write(&self, dest: *mut u8, _cursor: &mut *mut u8, schema: &Schema) {
        require_bool(schema);
        core::ptr::write_unaligned(dest, u8::from(*self));
    }
    #[inline]
    unsafe fn write_array(xs: &[Self], elem: &Schema, dst: *mut u8) -> bool {
        if !is_own_kind::<bool>(elem, SerialType::Bool) {
            return false;
        }
        copy_array_out(xs, dst);
        true
    }
}
impl FromVoidstar for bool {
    const IS_LEAF: bool = true;
    #[inline]
    unsafe fn read(schema: &Schema, data: *const u8, _space: MorlocSpace) -> Self {
        require_bool(schema);
        core::ptr::read_unaligned(data) == 1
    }
    #[inline]
    unsafe fn read_array(elem: &Schema, src: *const u8, n: usize) -> Option<Vec<Self>> {
        is_own_kind::<bool>(elem, SerialType::Bool)
            .then(|| core::slice::from_raw_parts(src, n).iter().map(|&b| b == 1).collect())
    }
}

// ---- Unit () (NIL, the value of `<E> ()` effect results) -------------------
// NIL has an empty slot (width 0) and no variable region; nothing is
// written or read.
impl ToVoidstar for () {
    const IS_LEAF: bool = true;
    #[inline]
    fn shm_size(&self, schema: &Schema) -> usize { schema.width }
    #[inline]
    unsafe fn write(&self, _dest: *mut u8, _cursor: &mut *mut u8, _schema: &Schema) {}
}
impl FromVoidstar for () {
    const IS_LEAF: bool = true;
    #[inline]
    unsafe fn read(_schema: &Schema, _data: *const u8, _space: MorlocSpace) -> Self {}
}

// ---- String (Str, I5: UTF-8 text by contract) -----------------------------
impl ToVoidstar for String {
    const IS_LEAF: bool = true;
    fn shm_size(&self, schema: &Schema) -> usize { schema.width + self.len() }
    unsafe fn write(&self, dest: *mut u8, cursor: &mut *mut u8, _schema: &Schema) {
        // String bytes are placed UNALIGNED (unlike Vec, which aligns) --
        // mirrors cppmorloc bytes_to_voidstar.
        let n = self.len();
        let data_rel = if n == 0 {
            RELNULL
        } else {
            let r = to_rel(*cursor);
            core::ptr::copy_nonoverlapping(self.as_ptr(), *cursor, n);
            *cursor = (*cursor).add(n);
            r
        };
        core::ptr::write_unaligned(dest as *mut Array, Array { size: n, data: data_rel });
    }
    unsafe fn write_leaf(&self, w: &mut WriteWalk, dest: *mut u8, _schema: &Schema) {
        let n = self.len();
        let data_rel = if n == 0 {
            w.empty_rel()
        } else {
            let at = *w.cursor;
            core::ptr::copy_nonoverlapping(self.as_ptr(), at, n);
            *w.cursor = at.add(n);
            w.rel(at)
        };
        core::ptr::write_unaligned(dest as *mut Array, Array { size: n, data: data_rel });
    }
}
impl FromVoidstar for String {
    const IS_LEAF: bool = true;
    unsafe fn read(_schema: &Schema, data: *const u8, space: MorlocSpace) -> Self {
        let a = core::ptr::read_unaligned(data as *const Array);
        if a.size == 0 {
            return String::new();
        }
        let p = resolve(a.data, a.size, space);
        let bytes = core::slice::from_raw_parts(p, a.size).to_vec();
        match String::from_utf8(bytes) {
            Ok(s) => s,
            Err(e) => morloc_throw(&format!(
                "a Str that is not valid UTF-8 (byte {} of {})",
                e.utf8_error().valid_up_to(),
                a.size
            )), // I5
        }
    }
}

// ---- sequences (Array wire form): Vec (List) and VecDeque (Deque) ----------
// Both serialize identically -- a contiguous Array of elements, copied in bulk
// when the element type's `write_array`/`read_array` allows it and otherwise
// written and read one at a time; they differ only in the container
// constructor, back-insert method, and how the elements are seen as slices.
// `$push` is amortized O(1) for both, so neither adds a copy over the other.
//
// In a framed walk a sequence is visited once per element: the step handles
// element `idx` and re-pushes its own frame beneath the element's, so the
// frame stack stays proportional to depth rather than to element count. A
// framed read keeps the growing container on the value stack and moves each
// finished element into it on the next visit.
trait TwoSlices<T> {
    fn two_slices(&self) -> (&[T], &[T]);
}
impl<T> TwoSlices<T> for Vec<T> {
    fn two_slices(&self) -> (&[T], &[T]) {
        (self.as_slice(), &[])
    }
}
impl<T> TwoSlices<T> for VecDeque<T> {
    fn two_slices(&self) -> (&[T], &[T]) {
        self.as_slices()
    }
}

macro_rules! seq_impl {
    ($container:ident, $push:ident) => {
impl<T: ToVoidstar> ToVoidstar for $container<T> {
    fn size_step(&self, w: &mut SizeWalk, schema: &Schema, idx: usize) {
        let elem = resolve_recur(&schema.parameters[0]);
        if idx == 0 {
            // width slot + worst-case cursor alignment padding + element data
            w.total += schema.width as isize;
            if self.is_empty() {
                return;
            }
            w.total += (elem.array_data_alignment() - 1) as isize;
            if elem.is_fixed_width() {
                w.total += (self.len() * elem.width) as isize;
                return;
            }
            if T::IS_LEAF || w.flat(elem) {
                for x in self {
                    w.child(x, elem, false);
                }
                return;
            }
        }
        if idx < self.len() {
            if idx + 1 < self.len() {
                w.resume(idx + 1);
            }
            w.child(&self[idx], elem, false);
        }
    }
    unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, idx: usize) {
        let n = self.len();
        let elem = resolve_recur(&schema.parameters[0]);
        let width = elem.width;
        let start = if idx == 0 {
            if n == 0 {
                core::ptr::write_unaligned(dest as *mut Array, Array { size: 0, data: w.empty_rel() });
                return;
            }
            // align cursor for element data (bumps to 64 for primitive numerics)
            w.align(elem.array_data_alignment());
            let start = *w.cursor;
            *w.cursor = start.add(n * width);
            core::ptr::write_unaligned(dest as *mut Array, Array { size: n, data: w.rel(start) });
            if T::IS_LEAF || w.flat(elem) {
                let (a, b) = self.two_slices();
                if T::write_array(a, elem, start) && T::write_array(b, elem, start.add(a.len() * width)) {
                    return;
                }
                for (i, x) in self.iter().enumerate() {
                    w.child(x, start.add(i * width), elem);
                }
                return;
            }
            start
        } else {
            w.aux()
        };
        if idx + 1 < n {
            w.resume(idx + 1, start);
        }
        w.child(&self[idx], start.add(idx * width), elem);
    }
    unsafe fn write_in_place(&self, schema: &Schema, level: i64, handle: u64) -> InPlace {
        write_seq_in_place(self.two_slices(), schema, level, handle)
    }
}
impl<T: FromVoidstar> FromVoidstar for $container<T> {
    const SEQ: bool = true;
    fn seq_with_capacity(n: usize) -> Option<Self> {
        let mut v = $container::new();
        v.try_reserve(n).ok()?;
        Some(v)
    }
    unsafe fn read_append(acc: &mut Self, schema: &Schema, data: *const u8, space: MorlocSpace) {
        acc.extend(Self::read(schema, data, space));
    }
    unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, idx: usize) {
        let a = core::ptr::read_unaligned(data as *const Array);
        let elem = resolve_recur(&schema.parameters[0]);
        if idx == 0 {
            if T::IS_LEAF || a.size == 0 || w.flat(elem) {
                let v = Self::read_finish(w, schema, data);
                w.values.push(v);
                return;
            }
            w.values.push($container::<T>::with_capacity(a.size));
        } else {
            let x = w.values.pop::<T>();
            w.values.top_mut::<$container<T>>().$push(x);
        }
        if idx < a.size {
            let start = resolve_array(a.data, a.size, elem.width, w.space);
            w.resume(idx + 1);
            w.child_step::<T>(elem, start.add(idx * elem.width));
        }
    }
    unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
        let a = core::ptr::read_unaligned(data as *const Array);
        if a.size == 0 {
            return $container::new();
        }
        let elem = resolve_recur(&schema.parameters[0]);
        let start = resolve_array(a.data, a.size, elem.width, w.space);
        let width = elem.width;
        if let Some(v) = T::read_array(elem, start, a.size) {
            return $container::from(v);
        }
        let mut out = $container::with_capacity(a.size);
        for i in 0..a.size {
            out.$push(w.child_read::<T>(elem, start.add(i * width)));
        }
        out
    }
}
    };
}
seq_impl!(Vec, push);
seq_impl!(VecDeque, push_back);

// ---- Option (?T) ----------------------------------------------------------
// The slot is a relptr. Absent -> RELNULL. Present -> an aligned slot for the
// inner T at the cursor, its relptr in this slot, then T's body.
impl<T: ToVoidstar> ToVoidstar for Option<T> {
    fn size_step(&self, w: &mut SizeWalk, schema: &Schema, _idx: usize) {
        match self {
            None => w.total += schema.width as isize,
            Some(v) => {
                let inner = resolve_recur(&schema.parameters[0]);
                w.total += (schema.width + (inner.alignment().max(1) - 1)) as isize;
                w.child(v, inner, false);
            }
        }
    }
    unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, _idx: usize) {
        match self {
            None => core::ptr::write_unaligned(dest as *mut RelPtr, RELNULL),
            Some(v) => {
                let inner = resolve_recur(&schema.parameters[0]);
                let slot = w.alloc(inner);
                core::ptr::write_unaligned(dest as *mut RelPtr, w.rel(slot));
                w.child(v, slot, inner);
            }
        }
    }
}
impl<T: FromVoidstar> FromVoidstar for Option<T> {
    unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, _idx: usize) {
        w.push_finish::<Self>(schema, data);
        let rel = core::ptr::read_unaligned(data as *const RelPtr);
        if rel != RELNULL {
            w.child_step::<T>(&schema.parameters[0], resolve(rel, resolve_recur(&schema.parameters[0]).width, w.space));
        }
    }
    unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
        let rel = core::ptr::read_unaligned(data as *const RelPtr);
        if rel == RELNULL {
            return None;
        }
        Some(w.child_read::<T>(&schema.parameters[0], resolve(rel, resolve_recur(&schema.parameters[0]).width, w.space)))
    }
}

// ---- Variant slots (payload-bearing `data`) --------------------------------
//
// A variant is a tag byte, seven bytes of padding, and a relative pointer to
// the arm's fields -- the same slot shape as Optional, with a tag in front.
// The walks carry the payload (`variant_payload` on each); these cover the
// nullary arm and the tag, so that layout stays here rather than in generated
// pool code: the offsets, the alignment of the out-of-line payload and the
// relative-pointer encoding are the runtime's business, and a pool cannot
// reach them anyway (RelPtr and its helpers are not part of this crate's
// public API).

/// Write a variant slot for an arm with no fields: the tag, determined
/// padding, and a null payload pointer.
///
/// # Safety
/// `dest` must point at a writable slot of at least the schema's width.
pub unsafe fn write_variant_nullary(dest: *mut u8, tag: u8) {
    *dest = tag;
    core::ptr::write_bytes(dest.add(1), 0, VARIANT_PAYLOAD_OFFSET - 1);
    core::ptr::write_unaligned(dest.add(VARIANT_PAYLOAD_OFFSET) as *mut RelPtr, RELNULL);
}

/// The tag a variant slot carries.
///
/// # Safety
/// `data` must point at a variant slot.
pub unsafe fn read_variant_tag(data: *const u8) -> u8 {
    *data
}

// ---- Box (cycle-break indirection, I7) ------------------------------------
// Transparent on the wire: the box's step is its pointee's, so a sequence
// stepped one element per visit through a Box resumes correctly.
impl<T: ToVoidstar> ToVoidstar for Box<T> {
    const IS_LEAF: bool = T::IS_LEAF;
    fn shm_size(&self, schema: &Schema) -> usize {
        (**self).shm_size(schema)
    }
    unsafe fn write(&self, dest: *mut u8, cursor: &mut *mut u8, schema: &Schema) {
        (**self).write(dest, cursor, schema)
    }
    unsafe fn write_leaf(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema) {
        (**self).write_leaf(w, dest, schema)
    }
    fn size_step(&self, w: &mut SizeWalk, schema: &Schema, idx: usize) {
        (**self).size_step(w, schema, idx)
    }
    unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, idx: usize) {
        (**self).write_step(w, dest, schema, idx)
    }
}
impl<T: FromVoidstar> FromVoidstar for Box<T> {
    const IS_LEAF: bool = T::IS_LEAF;
    unsafe fn read(schema: &Schema, data: *const u8, space: MorlocSpace) -> Self {
        Box::new(T::read(schema, data, space))
    }
    unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, _idx: usize) {
        w.push_finish::<Self>(schema, data);
        w.child_step::<T>(schema, data);
    }
    unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
        Box::new(w.child_read::<T>(schema, data))
    }
}

// Transparent on the wire: a wire form may refer into the value it is made
// from.
impl<T: ToVoidstar> ToVoidstar for &T {
    const IS_LEAF: bool = T::IS_LEAF;
    fn shm_size(&self, schema: &Schema) -> usize {
        (**self).shm_size(schema)
    }
    unsafe fn write(&self, dest: *mut u8, cursor: &mut *mut u8, schema: &Schema) {
        (**self).write(dest, cursor, schema)
    }
    unsafe fn write_leaf(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema) {
        (**self).write_leaf(w, dest, schema)
    }
    fn size_step(&self, w: &mut SizeWalk, schema: &Schema, idx: usize) {
        (**self).size_step(w, schema, idx)
    }
    unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, idx: usize) {
        (**self).write_step(w, dest, schema, idx)
    }
}

// Transparent on the wire, exactly as Box: a field of a user-written type may
// hold its value in an Arc.
impl<T: ToVoidstar> ToVoidstar for std::sync::Arc<T> {
    const IS_LEAF: bool = T::IS_LEAF;
    fn shm_size(&self, schema: &Schema) -> usize {
        (**self).shm_size(schema)
    }
    unsafe fn write(&self, dest: *mut u8, cursor: &mut *mut u8, schema: &Schema) {
        (**self).write(dest, cursor, schema)
    }
    unsafe fn write_leaf(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema) {
        (**self).write_leaf(w, dest, schema)
    }
    fn size_step(&self, w: &mut SizeWalk, schema: &Schema, idx: usize) {
        (**self).size_step(w, schema, idx)
    }
    unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, idx: usize) {
        (**self).write_step(w, dest, schema, idx)
    }
}
impl<T: FromVoidstar> FromVoidstar for std::sync::Arc<T> {
    const IS_LEAF: bool = T::IS_LEAF;
    unsafe fn read(schema: &Schema, data: *const u8, space: MorlocSpace) -> Self {
        std::sync::Arc::new(T::read(schema, data, space))
    }
    unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, _idx: usize) {
        w.push_finish::<Self>(schema, data);
        w.child_step::<T>(schema, data);
    }
    unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
        std::sync::Arc::new(w.child_read::<T>(schema, data))
    }
}

// ---- Fields of a user-written struct or enum arm -----------------------------
//
// A field of a user-written struct (REC-8) or enum arm (RUST-4) holds its
// morloc type T as it is or behind a Box or an Arc, and an optional one may
// hold its pointer inside the Option. Generated code names T and reaches the
// field only through these traits, so the type the user wrote is checked
// against morloc's.

/// A field holding a value of morloc type `T`.
#[diagnostic::on_unimplemented(
    message = "a field of a user-written Rust type holds `{Self}`, but its morloc type is `{T}` in Rust",
    label = "expected `{T}`, `Box<{T}>` or `Arc<{T}>`",
    note = "declare the field's morloc type to match the Rust one (`U32` for `u32`, `[U32]` for `Vec<u32>`), or change the Rust field",
    note = "an optional field is an `Option` of the value, or of a `Box` or an `Arc` of it",
    note = "an enum arm is a tuple variant with one field per morloc field (`Add(Box<Expr>, Box<Expr>)`)"
)]
pub trait MlcField<T>: Sized {
    /// What a pointer in the field holds.
    type Inner;
    fn from_field(v: T) -> Self;
    /// The value moved out, or the field back when another holder shares it.
    fn try_unfield(self) -> Result<T, Self>;
    /// The value moved out, `copy` making what a shared pointer holds.
    fn unfield(self, copy: impl FnOnce(&Self::Inner) -> Self::Inner) -> T;
}

/// A field read in place at morloc's type.
#[diagnostic::on_unimplemented(
    message = "a field of a user-written Rust type holds `{Self}`, which cannot be read as `{T}`, its morloc type in Rust",
    note = "the field's type must be its morloc type, alone or in a `Box` or an `Arc`; an optional field that holds a pointer is read as a copy, so what it points to must be `Clone`"
)]
pub trait MlcView<T>: MlcField<T> {
    type Ref<'a>: std::ops::Deref<Target = T>
    where
        Self: 'a,
        T: 'a;
    fn field(&self) -> Self::Ref<'_>;
    fn mlc_copied(&self) -> T
    where
        T: Clone;
}

/// A field changed in place.
pub trait MlcFieldMut<T>: MlcField<T> {
    fn field_mut(&mut self, copy: impl FnOnce(&T) -> T) -> &mut T;
}

/// The field itself, once its type is known to hold `T`: a pointer is
/// transparent on the wire, so the field is marshalled as it is.
#[inline(always)]
pub fn held_field<T, F: MlcField<T>>(f: &F) -> &F {
    f
}

macro_rules! view_in_place {
    () => {
        type Ref<'a>
            = &'a T
        where
            Self: 'a,
            T: 'a;
        #[inline(always)]
        fn field(&self) -> &T {
            self
        }
        #[inline(always)]
        fn mlc_copied(&self) -> T
        where
            T: Clone,
        {
            T::clone(self)
        }
    };
}

impl<T> MlcField<T> for T {
    type Inner = T;
    #[inline(always)]
    fn from_field(v: T) -> Self {
        v
    }
    #[inline(always)]
    fn try_unfield(self) -> Result<T, Self> {
        Ok(self)
    }
    #[inline(always)]
    fn unfield(self, _copy: impl FnOnce(&T) -> T) -> T {
        self
    }
}
impl<T> MlcView<T> for T {
    view_in_place!();
}
impl<T> MlcFieldMut<T> for T {
    #[inline(always)]
    fn field_mut(&mut self, _copy: impl FnOnce(&T) -> T) -> &mut T {
        self
    }
}

impl<T> MlcField<T> for Box<T> {
    type Inner = T;
    fn from_field(v: T) -> Self {
        Box::new(v)
    }
    fn try_unfield(self) -> Result<T, Self> {
        Ok(*self)
    }
    fn unfield(self, _copy: impl FnOnce(&T) -> T) -> T {
        *self
    }
}
impl<T> MlcView<T> for Box<T> {
    view_in_place!();
}
impl<T> MlcFieldMut<T> for Box<T> {
    fn field_mut(&mut self, _copy: impl FnOnce(&T) -> T) -> &mut T {
        self
    }
}

impl<T> MlcField<T> for std::sync::Arc<T> {
    type Inner = T;
    fn from_field(v: T) -> Self {
        std::sync::Arc::new(v)
    }
    fn try_unfield(self) -> Result<T, Self> {
        std::sync::Arc::try_unwrap(self)
    }
    fn unfield(self, copy: impl FnOnce(&T) -> T) -> T {
        std::sync::Arc::try_unwrap(self).unwrap_or_else(|a| copy(&a))
    }
}
impl<T> MlcView<T> for std::sync::Arc<T> {
    view_in_place!();
}
impl<T> MlcFieldMut<T> for std::sync::Arc<T> {
    fn field_mut(&mut self, copy: impl FnOnce(&T) -> T) -> &mut T {
        if std::sync::Arc::get_mut(self).is_none() {
            *self = std::sync::Arc::new(copy(self));
        }
        match std::sync::Arc::get_mut(self) {
            Some(v) => v,
            None => unreachable!(),
        }
    }
}

/// RUST-6: a pointer-sized field holds the 64-bit integer of its sign.
macro_rules! sized_field {
    ($num:ty, $held:ty, $f:ident => $get:expr, $v:ident => $put:expr) => {
        impl MlcField<$num> for $held {
            type Inner = $num;
            #[inline(always)]
            fn from_field($v: $num) -> Self {
                $put
            }
            #[inline(always)]
            fn try_unfield(self) -> Result<$num, Self> {
                Ok(self.mlc_copied())
            }
            #[inline(always)]
            fn unfield(self, _copy: impl FnOnce(&$num) -> $num) -> $num {
                self.mlc_copied()
            }
        }
        impl MlcView<$num> for $held {
            type Ref<'a> = FieldCopy<$num>;
            #[inline(always)]
            fn field(&self) -> FieldCopy<$num> {
                FieldCopy(self.mlc_copied())
            }
            #[inline(always)]
            fn mlc_copied(&self) -> $num {
                let $f = self;
                $get as $num
            }
        }
    };
}
sized_field!(u64, usize, f => *f, v => v as usize);
sized_field!(u64, Box<usize>, f => **f, v => Box::new(v as usize));
sized_field!(u64, std::sync::Arc<usize>, f => **f, v => std::sync::Arc::new(v as usize));
sized_field!(i64, isize, f => *f, v => v as isize);
sized_field!(i64, Box<isize>, f => **f, v => Box::new(v as isize));
sized_field!(i64, std::sync::Arc<isize>, f => **f, v => std::sync::Arc::new(v as isize));

/// An optional field that holds a pointer has no `Option<T>` in memory to
/// lend, so a read of it holds a copy.
pub struct FieldCopy<T>(T);
impl<T> std::ops::Deref for FieldCopy<T> {
    type Target = T;
    fn deref(&self) -> &T {
        &self.0
    }
}

macro_rules! view_a_copy {
    ($t:ty) => {
        type Ref<'a>
            = FieldCopy<$t>
        where
            Self: 'a,
            $t: 'a;
        fn field(&self) -> FieldCopy<$t> {
            FieldCopy(MlcView::<$t>::mlc_copied(self))
        }
    };
}

impl<T> MlcField<Option<T>> for Option<Box<T>> {
    type Inner = T;
    fn from_field(v: Option<T>) -> Self {
        v.map(Box::new)
    }
    fn try_unfield(self) -> Result<Option<T>, Self> {
        Ok(self.map(|b| *b))
    }
    fn unfield(self, _copy: impl FnOnce(&T) -> T) -> Option<T> {
        self.map(|b| *b)
    }
}
impl<T: Clone> MlcView<Option<T>> for Option<Box<T>> {
    view_a_copy!(Option<T>);
    fn mlc_copied(&self) -> Option<T> {
        self.as_deref().cloned()
    }
}

impl<T> MlcField<Option<T>> for Option<std::sync::Arc<T>> {
    type Inner = T;
    fn from_field(v: Option<T>) -> Self {
        v.map(std::sync::Arc::new)
    }
    fn try_unfield(self) -> Result<Option<T>, Self> {
        self.map(std::sync::Arc::try_unwrap).transpose().map_err(Some)
    }
    fn unfield(self, copy: impl FnOnce(&T) -> T) -> Option<T> {
        self.map(|a| a.unfield(copy))
    }
}
impl<T: Clone> MlcView<Option<T>> for Option<std::sync::Arc<T>> {
    view_a_copy!(Option<T>);
    fn mlc_copied(&self) -> Option<T> {
        self.as_deref().cloned()
    }
}

// An optional that refers to its own record is boxed in Rust, whatever
// pointer the user's field holds.
impl<T> MlcField<Option<Box<T>>> for Option<std::sync::Arc<T>> {
    type Inner = T;
    fn from_field(v: Option<Box<T>>) -> Self {
        v.map(std::sync::Arc::from)
    }
    fn try_unfield(self) -> Result<Option<Box<T>>, Self> {
        self.map(std::sync::Arc::try_unwrap).transpose().map(|v| v.map(Box::new)).map_err(Some)
    }
    fn unfield(self, copy: impl FnOnce(&T) -> T) -> Option<Box<T>> {
        self.map(|a| Box::new(a.unfield(copy)))
    }
}
impl<T: Clone> MlcView<Option<Box<T>>> for Option<std::sync::Arc<T>> {
    view_a_copy!(Option<Box<T>>);
    fn mlc_copied(&self) -> Option<Box<T>> {
        self.as_deref().map(|v| Box::new(v.clone()))
    }
}

// ---- Deferred release of recursive nodes ------------------------------------
//
// A value morloc generates may hold its own type again at any depth: the arms
// of a generated `data` type and the node of a generated record that refers
// to itself are reference-counted nodes, declared in each crate that uses
// them. Dropping the last owner of a deep chain would otherwise run one drop
// frame per level and overflow the stack at a depth the heap could easily
// hold. While one drop is draining, every further last-owner release on the
// thread (`rec_release`) hands its block to the drain's worklist and returns;
// the outermost release pops and frees until the list is empty. Depth then
// costs heap.
pub mod rec_drain {
    use std::cell::Cell;

    /// A block waiting to be freed: the raw `Arc` pointer and the function
    /// that reconstitutes and drops it with its real type.
    pub type Entry = (*mut u8, unsafe fn(*mut u8));

    thread_local! {
        // STATE-2: the running drain's worklist; null when none runs.
        static QUEUE: Cell<*mut Vec<Entry>> = const { Cell::new(std::ptr::null_mut()) };
    }

    pub enum State {
        /// A drain is running on this thread: hand it the block.
        Active,
        /// No drain: this drop starts one.
        Inactive,
        /// Thread-local storage is gone (thread teardown): drop directly.
        Unavailable,
    }

    pub fn state() -> State {
        match QUEUE.try_with(|q| q.get().is_null()) {
            Ok(false) => State::Active,
            Ok(true) => State::Inactive,
            Err(_) => State::Unavailable,
        }
    }

    /// Queue a block for the running drain. Fails only when the worklist
    /// cannot grow; the caller then drops synchronously.
    pub fn push(e: Entry) -> Result<(), ()> {
        QUEUE
            .try_with(|q| {
                let p = q.get();
                if p.is_null() {
                    return Err(());
                }
                // SAFETY: STATE-2: non-null only inside 'run', which owns it.
                unsafe { (*p).try_reserve(1).map_err(|_| ())?; (*p).push(e); }
                Ok(())
            })
            .unwrap_or(Err(()))
    }

    /// Run `release` as the outermost drop of a drain: every further
    /// last-owner drop on this thread is queued while it runs, and the queue
    /// is drained before this returns, including while unwinding from a
    /// panic inside a drop.
    pub fn run(release: impl FnOnce()) {
        let mut queue: Vec<Entry> = Vec::new();
        let guard = Guard(&mut queue);
        if QUEUE.try_with(|q| q.set(guard.0)).is_err() {
            drop(guard);
            release();
            return;
        }
        release();
        drop(guard);
    }

    struct Guard(*mut Vec<Entry>);

    impl Drop for Guard {
        fn drop(&mut self) {
            // SAFETY: STATE-2: the worklist is declared before the guard in
            // 'run'; an entry is popped before its drop, which may push more.
            while let Some((ptr, f)) = unsafe { (*self.0).pop() } {
                // A panic in one block's drop must not escape a drop that
                // may itself be running during unwinding.
                if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe { f(ptr) })).is_err() {
                    unsafe { crate::morloc_panic_caught() };
                }
            }
            let _ = QUEUE.try_with(|q| {
                if q.get() == self.0 {
                    q.set(std::ptr::null_mut());
                }
            });
        }
    }

    #[cfg(test)]
    pub fn idle() -> bool {
        QUEUE.with(|q| q.get().is_null())
    }
}

/// A recursive node as a generated crate declares one, for the runtime's own
/// tests of the drain and the walks.
#[cfg(test)]
pub(crate) struct RecNode<T>(std::mem::ManuallyDrop<std::sync::Arc<T>>);

#[cfg(test)]
impl<T> RecNode<T> {
    pub fn new(v: T) -> Self {
        RecNode(std::mem::ManuallyDrop::new(std::sync::Arc::new(v)))
    }

    /// The value if `Arc::try_unwrap` gives it, else the box back.
    pub fn try_into_inner(self) -> Result<T, RecNode<T>> {
        let mut me = std::mem::ManuallyDrop::new(self);
        // SAFETY: `me` is not dropped and its Arc is not used after this take.
        let rc = unsafe { std::mem::ManuallyDrop::take(&mut me.0) };
        std::sync::Arc::try_unwrap(rc).map_err(|rc| RecNode(std::mem::ManuallyDrop::new(rc)))
    }
}

/// Copy `x`, a value held in a payload that is shared: a `Clone` type is
/// cloned, and any other fails the call ('MlcCopy').
#[macro_export]
macro_rules! mlc_copy {
    ($x:expr) => {{
        #[allow(unused_imports)]
        use $crate::{MlcCopyClone, MlcCopyFail};
        (&$crate::MlcCopy(&$x)).mlc_copy()
    }};
}

/// The copy a take falls back to when the payload is shared. A type that is
/// `Clone` is cloned; any other type cannot be copied, so the call fails.
/// The choice is made at the concrete type by method resolution: write
/// `(&::rustmorloc::MlcCopy(&x)).mlc_copy()` with both traits in scope.
pub struct MlcCopy<'a, T>(pub &'a T);

pub trait MlcCopyClone<T> {
    fn mlc_copy(&self) -> T;
}

impl<'a, T: Clone> MlcCopyClone<T> for MlcCopy<'a, T> {
    fn mlc_copy(&self) -> T {
        self.0.clone()
    }
}

pub trait MlcCopyFail<T> {
    fn mlc_copy(&self) -> T;
}

impl<'a, T> MlcCopyFail<T> for &MlcCopy<'a, T> {
    fn mlc_copy(&self) -> T {
        morloc_throw_as(format!(
            "a value of type `{}` is held in more than one place and cannot be copied (it is not Clone)",
            std::any::type_name::<T>()
        ))
    }
}

/// The box around a constructor's payload, taken apart at the last use of
/// the value that holds it: the payload is moved out when the box is its
/// only owner, and otherwise the part needed is copied ('MlcCopy'). A generated
/// type's arms are its crate's nodes; a user-written arm's fields are taken
/// through `MlcField` instead.
pub trait MlcTake: Sized {
    type Payload;
    fn take_with<R>(self, owned: impl FnOnce(Self::Payload) -> R, shared: impl FnOnce(&Self::Payload) -> R) -> R;
}

impl<T> MlcTake for Box<T> {
    type Payload = T;
    fn take_with<R>(self, owned: impl FnOnce(T) -> R, _shared: impl FnOnce(&T) -> R) -> R {
        owned(*self)
    }
}

#[cfg(test)]
impl<T> MlcTake for RecNode<T> {
    type Payload = T;
    fn take_with<R>(self, owned: impl FnOnce(T) -> R, shared: impl FnOnce(&T) -> R) -> R {
        match self.try_into_inner() {
            Ok(v) => owned(v),
            Err(b) => shared(&b),
        }
    }
}

impl<T> MlcTake for std::rc::Rc<T> {
    type Payload = T;
    fn take_with<R>(self, owned: impl FnOnce(T) -> R, shared: impl FnOnce(&T) -> R) -> R {
        match std::rc::Rc::try_unwrap(self) {
            Ok(v) => owned(v),
            Err(rc) => shared(&rc),
        }
    }
}

impl<T> MlcTake for std::sync::Arc<T> {
    type Payload = T;
    fn take_with<R>(self, owned: impl FnOnce(T) -> R, shared: impl FnOnce(&T) -> R) -> R {
        match std::sync::Arc::try_unwrap(self) {
            Ok(v) => owned(v),
            Err(arc) => shared(&arc),
        }
    }
}

#[cfg(test)]
impl<T> From<T> for RecNode<T> {
    fn from(v: T) -> Self {
        RecNode::new(v)
    }
}

#[cfg(test)]
impl<T> std::ops::Deref for RecNode<T> {
    type Target = T;
    fn deref(&self) -> &T {
        &self.0
    }
}

#[cfg(test)]
impl<T> Clone for RecNode<T> {
    fn clone(&self) -> Self {
        RecNode(std::mem::ManuallyDrop::new(std::sync::Arc::clone(&self.0)))
    }
}

#[cfg(test)]
impl<T: std::fmt::Debug> std::fmt::Debug for RecNode<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        (**self).fmt(f)
    }
}

#[cfg(test)]
impl<T: PartialEq> PartialEq for RecNode<T> {
    fn eq(&self, other: &Self) -> bool {
        **self == **other
    }
}

unsafe fn rec_drop_thunk<T>(p: *mut u8) {
    drop(std::sync::Arc::from_raw(p as *const T));
}

#[cfg(test)]
impl<T> Drop for RecNode<T> {
    fn drop(&mut self) {
        // SAFETY: the field is taken exactly once, here.
        let rc = unsafe { std::mem::ManuallyDrop::take(&mut self.0) };
        rec_release(rc);
    }
}

/// Release one holder of a recursive node (STATE-8): a `RecNode`, or the node
/// of a generated record that refers to itself (GEN-1).
pub fn rec_release<T>(mut rc: std::sync::Arc<T>) {
    // STATE-2: uniqueness, not a count, picks the owner that drains.
    if std::sync::Arc::get_mut(&mut rc).is_none() {
        drop(rc);
        return;
    }
    match rec_drain::state() {
        rec_drain::State::Active => {
            let raw = std::sync::Arc::into_raw(rc) as *mut u8;
            if rec_drain::push((raw, rec_drop_thunk::<T>)).is_err() {
                // SAFETY: `raw` came from `into_raw` just above.
                unsafe { rec_drop_thunk::<T>(raw) };
            }
        }
        rec_drain::State::Inactive => rec_drain::run(|| drop(rc)),
        rec_drain::State::Unavailable => drop(rc),
    }
}

// Transparent on the wire, exactly as Box.
#[cfg(test)]
impl<T: ToVoidstar> ToVoidstar for RecNode<T> {
    const IS_LEAF: bool = T::IS_LEAF;
    fn shm_size(&self, schema: &Schema) -> usize {
        (**self).shm_size(schema)
    }
    unsafe fn write(&self, dest: *mut u8, cursor: &mut *mut u8, schema: &Schema) {
        (**self).write(dest, cursor, schema)
    }
    unsafe fn write_leaf(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema) {
        (**self).write_leaf(w, dest, schema)
    }
    fn size_step(&self, w: &mut SizeWalk, schema: &Schema, idx: usize) {
        (**self).size_step(w, schema, idx)
    }
    unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, idx: usize) {
        (**self).write_step(w, dest, schema, idx)
    }
}
#[cfg(test)]
impl<T: FromVoidstar> FromVoidstar for RecNode<T> {
    const IS_LEAF: bool = T::IS_LEAF;
    unsafe fn read(schema: &Schema, data: *const u8, space: MorlocSpace) -> Self {
        RecNode::new(T::read(schema, data, space))
    }
    unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, _idx: usize) {
        w.push_finish::<Self>(schema, data);
        w.child_step::<T>(schema, data);
    }
    unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
        RecNode::new(w.child_read::<T>(schema, data))
    }
}

// ---- tuples ---------------------------------------------------------------
macro_rules! tuple_impl {
    ($($T:ident $idx:tt),+) => {
        impl<$($T: ToVoidstar),+> ToVoidstar for ($($T,)+) {
            fn size_step(&self, w: &mut SizeWalk, schema: &Schema, _idx: usize) {
                w.total += schema.width as isize;
                $(
                    w.child(&self.$idx, &schema.parameters[$idx], true);
                )+
            }
            unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, _idx: usize) {
                $(
                    w.child(&self.$idx, dest.add(schema.offsets[$idx]), &schema.parameters[$idx]);
                )+
            }
        }
        impl<$($T: FromVoidstar),+> FromVoidstar for ($($T,)+) {
            unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, _idx: usize) {
                w.push_finish::<Self>(schema, data);
                $(
                    w.child_step::<$T>(&schema.parameters[$idx], data.add(schema.offsets[$idx]));
                )+
            }
            unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
                ($(
                    w.child_read::<$T>(&schema.parameters[$idx], data.add(schema.offsets[$idx])),
                )+)
            }
        }
    };
}

// A one-element tuple. Unused while tuples came only from morloc's `(a, b)`
// syntax, which has no one-element form -- but a `data` arm carrying a
// single field is boxed as `(T,)`, so the impl is needed.
tuple_impl!(A 0);
tuple_impl!(A 0, B 1);
tuple_impl!(A 0, B 1, C 2);
tuple_impl!(A 0, B 1, C 2, D 3);
tuple_impl!(A 0, B 1, C 2, D 3, E 4);
tuple_impl!(A 0, B 1, C 2, D 3, E 4, F 5);
tuple_impl!(A 0, B 1, C 2, D 3, E 4, F 5, G 6);
tuple_impl!(A 0, B 1, C 2, D 3, E 4, F 5, G 6, H 7);

mod fv;
pub use fv::*;

// ---------------------------------------------------------------------------
// Packet bridge (production). `put_value` serializes a native value into a
// C-allocated data packet (I1); `get_value` reconstructs a native value from
// an argument packet. Both bracket the walk in a recur scope.
// ---------------------------------------------------------------------------

/// # Safety
/// `schema` must describe `value`'s wire type.
pub unsafe fn put_value<T: ToVoidstar>(value: &T, schema: &CSchema) -> *mut u8 {
    put_value_as(value, schema, false)
}

thread_local! {
    static REPLY: Cell<*mut u8> = const { Cell::new(std::ptr::null_mut()) };
}

/// `put_value` for a dispatched manifold's result (PANIC-10).
///
/// # Safety
/// `schema` must describe `value`'s wire type.
pub unsafe fn put_reply<T: ToVoidstar>(value: &T, schema: &CSchema) -> *mut u8 {
    let packet = put_value(value, schema);
    REPLY.with(|r| r.set(packet));
    packet
}

/// `put_value`, with `self_contained` asking for a packet that carries
/// the value inside it rather than a reference to a shared-memory block:
/// for a value that must outlive this dispatch's blocks, such as a
/// closure's captured value applied back later from another pool.
///
/// # Safety
/// `schema` must describe `value`'s wire type.
pub unsafe fn put_value_as<T: ToVoidstar>(value: &T, schema: &CSchema, self_contained: bool) -> *mut u8 {
    crossing(|| pack_value(value, schema, self_contained))
}

unsafe fn pack_value<T: ToVoidstar>(value: &T, schema: &CSchema, self_contained: bool) -> *mut u8 {
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    let _recur = RecurScope::enter(schema);
    if schema.serial_type == SerialType::Table {
        return match arrow_put(value, schema_c) {
            Ok(relptr) => {
                let cs = schema_c;
                let mut err: *mut c_char = std::ptr::null_mut();
                let packet = if self_contained {
                    let block = rel2abs(relptr, &mut err);
                    if block.is_null() {
                        throw_from_c(err, "rel2abs failed in put_value");
                    }
                    // The packet carries a copy of the table, so the block
                    // is not needed past this call.
                    let packet = make_inline_data_packet(block, cs, &mut err);
                    release_tracked(block);
                    packet
                } else {
                    make_arrow_data_packet(relptr, cs)
                };
                if packet.is_null() {
                    throw_from_c(err, "table packet construction failed in put_value");
                }
                packet
            }
            Err(err) => throw_from_c(err, "arrow_to_shm failed in put_value"),
        };
    }
    let mut converted = Converted::default();
    let total = size_converted(value, schema, &mut converted).max(1);
    let mut err: *mut c_char = std::ptr::null_mut();
    let root = shmalloc(total, &mut err) as *mut u8;
    if root.is_null() {
        throw_from_c(err, "shmalloc failed in put_value");
    }
    let guard = ShmGuard::new(root as *mut c_void);
    let mut cursor = root.add(schema.width);
    write_converted(value, root, &mut cursor, schema, &mut converted); // panic -> guard shfree
    let relptr = abs2rel(root as *mut c_void, &mut err);
    let cs = schema_c;
    let packet = if self_contained {
        make_inline_data_packet(root as *mut c_void, cs, &mut err)
    } else {
        make_data_packet_auto(root as *mut c_void, relptr, cs, &mut err)
    };
    if packet.is_null() {
        throw_from_c(err, "packet construction failed in put_value"); // guard shfree
    }
    // A packet that references the block keeps it until this dispatch ends;
    // one that carries its data inline no longer needs it, and the guard
    // frees it now.
    if *packet.add(PKT_SOURCE_OFF) == PKT_SOURCE_RPTR {
        guard.commit();
        track(root as *mut c_void);
    }
    packet
}

/// Lay a table out as a block of this pool's own, released with this
/// dispatch, and return its reference. `Err` carries the C error string.
unsafe fn arrow_put<T: ToVoidstar>(value: &T, cs: &CSchema) -> Result<isize, *mut c_char> {
    let (mut array, ffi_schema) = match value.arrow_export() {
        Some(pair) => pair,
        None => morloc_infra_abort("Table-typed value is not an Arrow record batch"),
    };
    let mut err: *mut c_char = std::ptr::null_mut();
    // Consumes `array`; its Drop is then a no-op.
    let relptr = arrow_to_shm_typed(&mut array, &ffi_schema, cs, &mut err);
    drop(array);
    drop(ffi_schema);
    if !err.is_null() {
        return Err(err);
    }
    let root = rel2abs(relptr, &mut err);
    discard_err(err);
    if !root.is_null() {
        track(root);
    }
    Ok(relptr)
}

/// A copy of an argument packet for a manifold to return as its result.
/// The argument itself lives in the call the dispatcher frees before it
/// sends and frees the result, so it cannot be returned; the copy holds its
/// own reference to any shared memory the packet names, tracked here like
/// every other packet this pool returns.
pub unsafe fn dup_packet(packet: *const u8) -> *mut u8 {
    let mut block: *mut c_void = std::ptr::null_mut();
    let mut err: *mut c_char = std::ptr::null_mut();
    let copy = morloc_dup_packet(packet, &mut block, &mut err);
    if !err.is_null() {
        morloc_infra_abort(cstr_take(err));
    }
    if !block.is_null() {
        track(block);
    }
    copy
}

/// # Safety
/// `packet` must be a valid data packet whose schema matches `schema`.
pub unsafe fn get_value<T: FromVoidstar>(packet: *const u8, schema: &CSchema) -> T {
    crossing(|| read_packet(packet, schema))
}

unsafe fn read_packet<T: FromVoidstar>(packet: *const u8, schema: &CSchema) -> T {
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    let _recur = RecurScope::enter(schema);
    let source = *packet.add(PKT_SOURCE_OFF);
    let format = *packet.add(PKT_FORMAT_OFF);

    if schema.serial_type == SerialType::Table {
        // A table is a block. It arrives by reference, or in a form the
        // runtime materializes into a block of this pool's own: the file
        // an argument names, a cached result read back, or a captured
        // value carried inline.
        let materialized = source != PKT_SOURCE_RPTR;
        let cs = schema_c;
        let mut err: *mut c_char = std::ptr::null_mut();
        let block = get_morloc_data_packet_value(packet, cs, &mut err);
        if block.is_null() || !err.is_null() {
            // PANIC-13: a value read from a file or carried inline is input;
            // PANIC-14: one another pool built is not.
            if !materialized {
                morloc_infra_abort(&reason_or_abort(err, "reading a table argument"));
            }
            morloc_throw(reason_or_abort(err, "reading a table argument"));
        }
        // A materialized block is released here unless the tracker takes
        // it; a referenced one belongs to its sender until acquired.
        let guard = ShmGuard(if materialized { Some(block as *mut c_void) } else { None });
        if arrow_validate(block as *const c_void, cs, &mut err) != 0 {
            morloc_throw(cstr_take(err));
        }
        // The batch holds the block for exactly as long as it reads it: a
        // table that arrived by reference takes one of its own, while a
        // block this pool materialized passes its only reference to the
        // view.
        let mut ffi_schema = FFI_ArrowSchema::empty();
        let mut array = FFI_ArrowArray::empty();
        let acquire = if materialized { 0 } else { 1 };
        if arrow_from_shm_owned(block as *const c_void, acquire, &mut ffi_schema, &mut array, &mut err) != 0 {
            morloc_throw(reason_or_abort(err, "viewing a table argument"));
        }
        guard.commit();
        return match <T as FromVoidstar>::arrow_import(array, &ffi_schema) {
            Some(v) => v,
            None => morloc_infra_abort("Table-typed value requested as a non-Arrow type"),
        };
    }
    if format == PKT_FORMAT_ARROW {
        morloc_infra_abort("Arrow packet received for a non-table type");
    }

    let body = open_body(packet, schema_c, schema);
    // PANIC-14
    let _built = body.built.then(RuntimeValueRead::enter);
    <T as FromVoidstar>::read(schema, body.data, body.space)
}

/// Where the value of a packet lies, and the block that holds it when it is
/// not in the packet itself.
struct Body {
    data: *const u8,
    space: MorlocSpace,
    held: Option<ShmGuard>,
    /// The value was built by another pool, not read from input.
    built: bool,
}

/// The body of a data packet of any type but a table.
unsafe fn open_body(packet: *const u8, schema_c: &CSchema, schema: &Schema) -> Body {
    let source = *packet.add(PKT_SOURCE_OFF);
    let format = *packet.add(PKT_FORMAT_OFF);
    let compression = *packet.add(PKT_COMPRESSION_OFF);
    let encryption = *packet.add(PKT_ENCRYPTION_OFF);
    // A payload that is compressed or encrypted cannot be walked where it
    // lies. Those fall through to the general path, which expands the body
    // and re-enters. Testing for the plain values rather than against the
    // known transforms keeps a future one from being read as raw bytes.
    if source == PKT_SOURCE_MESG
        && format == PKT_FORMAT_VOIDSTAR
        && compression == PKT_COMPRESSION_NONE
        && encryption == PKT_ENCRYPTION_NONE
    {
        // Inline: voidstar lives in the packet buffer; relptrs are buffer-relative.
        let meta = core::ptr::read_unaligned(packet.add(PKT_OFFSET_OFF) as *const u32) as usize;
        let payload = packet.add(PKT_HEADER_SIZE + meta);
        let length = core::ptr::read_unaligned(packet.add(PKT_LENGTH_OFF) as *const u64) as usize;
        if length < schema.width {
            morloc_throw(format!("a {length}-byte inline payload cannot hold its {}-byte value", schema.width));
        }
        return Body { data: payload, space: MorlocSpace::payload(payload, length), held: None, built: false };
    }

    // SHM path (RPTR, or an inline or file packet): resolve via the C ABI, base = null.
    let cs = schema_c;
    let mut err: *mut c_char = std::ptr::null_mut();
    let voidstar = get_morloc_data_packet_value(packet, cs, &mut err);
    if voidstar.is_null() || !err.is_null() {
        // PANIC-13, PANIC-14
        if source == PKT_SOURCE_RPTR {
            morloc_infra_abort(&reason_or_abort(err, "reading an argument"));
        }
        morloc_throw(reason_or_abort(err, "reading an argument"));
    }
    if source == PKT_SOURCE_RPTR {
        // A value that arrived by reference is read under a reference of
        // this pool's own. Whoever handed over the packet keeps it alive
        // meanwhile -- a caller blocked in its call, or the donated
        // reference a foreign call's result carries -- so a refusal means
        // the block is already gone.
        let acquired = shincref(voidstar as *mut c_void, &mut err);
        discard_err(err);
        if !acquired {
            morloc_infra_abort("received value's shared-memory block is no longer live");
        }
    }
    // The reference taken above, or the block this pool materialized for a
    // payload that did not arrive by reference, is dropped with the body.
    Body {
        data: voidstar,
        space: MorlocSpace::SHM,
        held: Some(ShmGuard::new(voidstar as *mut c_void)),
        built: source == PKT_SOURCE_RPTR,
    }
}

/// A type whose value a `Wire` may lend without decoding it.
pub trait View: FromVoidstar {
    type Elem;
    /// The elements of the value at `data`, where they lie, or None when they
    /// cannot be used there. A value that `read` refuses gives None.
    ///
    /// # Safety
    /// As for `FromVoidstar::read`.
    unsafe fn view(schema: &Schema, data: *const u8, space: MorlocSpace) -> Option<(*const Self::Elem, usize)>;
    /// # Safety
    /// `data` and `n` are what `view` gave, and its body is still held.
    unsafe fn copied(data: *const Self::Elem, n: usize) -> Self;
}

impl View for String {
    type Elem = u8;
    unsafe fn view(_schema: &Schema, data: *const u8, space: MorlocSpace) -> Option<(*const u8, usize)> {
        let a = core::ptr::read_unaligned(data as *const Array);
        if a.size == 0 {
            return Some((core::ptr::NonNull::dangling().as_ptr(), 0));
        }
        let p = resolve(a.data, a.size, space);
        core::str::from_utf8(core::slice::from_raw_parts(p, a.size)).ok().map(|_| (p, a.size))
    }
    unsafe fn copied(data: *const u8, n: usize) -> Self {
        // SAFETY: `view` checked the bytes.
        String::from_utf8_unchecked(copy_array_in(data, n))
    }
}

impl<A: FromVoidstar> View for Vec<A> {
    type Elem = A;
    unsafe fn view(schema: &Schema, data: *const u8, space: MorlocSpace) -> Option<(*const A, usize)> {
        let a = core::ptr::read_unaligned(data as *const Array);
        if a.size == 0 {
            return Some((core::ptr::NonNull::dangling().as_ptr(), 0));
        }
        let elem = resolve_recur(&schema.parameters[0]);
        let start = resolve_array(a.data, a.size, elem.width, space);
        A::viewable(elem, start, a.size).then_some((start as *const A, a.size))
    }
    unsafe fn copied(data: *const A, n: usize) -> Self {
        copy_array_in(data as *const u8, n)
    }
}

/// OWN-12: an argument that only sourced functions take, held where it
/// arrived until one of them needs a value of its own.
pub struct Wire<T: View> {
    view: Option<(*const T::Elem, usize)>,
    /// Set from the start when there is no view.
    value: std::sync::OnceLock<T>,
    held: Option<ShmGuard>,
    forks: u64,
}

// SAFETY: the view is of an immutable value that the handle keeps in place.
unsafe impl<T: View + Send> Send for Wire<T> where T::Elem: Sync {}
unsafe impl<T: View + Sync + Send> Sync for Wire<T> where T::Elem: Sync {}

impl<T: View> Wire<T> {
    fn elems(&self) -> Option<&[T::Elem]> {
        // SAFETY: `view` gave these, and `held` or the packet keeps them.
        self.view.map(|(p, n)| unsafe { core::slice::from_raw_parts(p, n) })
    }
    fn value(&self) -> &T {
        self.value.get_or_init(|| self.copy())
    }
    fn copy(&self) -> T {
        match self.view {
            // SAFETY: as for `elems`.
            Some((p, n)) => unsafe { T::copied(p, n) },
            None => morloc_infra_abort("OWN-12: an argument has neither a view nor a value"),
        }
    }
    fn owned(mut self) -> T {
        self.value.take().unwrap_or_else(|| self.copy())
    }
}

impl<T: View> Drop for Wire<T> {
    fn drop(&mut self) {
        // FORK-1
        if self.forks != FORK_COUNT.load(std::sync::atomic::Ordering::Relaxed) {
            if let Some(g) = self.held.take() {
                g.commit();
            }
        }
    }
}

/// OWN-12: `get_value` for an argument that only sourced functions take.
///
/// # Safety
/// As for `get_value`; the packet outlives the handle.
pub unsafe fn wire_value<T: View>(packet: *const u8, schema_c: &CSchema) -> Wire<T> {
    crossing(|| {
        let schema: &Schema = CSchema::tree(schema_c);
        let _recur = RecurScope::enter(schema);
        let body = open_body(packet, schema_c, schema);
        // PANIC-14
        let _built = body.built.then(RuntimeValueRead::enter);
        let forks = FORK_COUNT.load(std::sync::atomic::Ordering::Relaxed);
        match T::view(schema, body.data, body.space) {
            Some(view) => Wire { view: Some(view), value: std::sync::OnceLock::new(), held: body.held, forks },
            None => Wire { view: None, value: T::read(schema, body.data, body.space).into(), held: None, forks },
        }
    })
}

impl<'a> FromArg<Lend<'a, Wire<String>>> for &'a str {
    #[inline]
    fn from_arg(s: Lend<'a, Wire<String>>) -> Self {
        match s.0.elems() {
            // SAFETY: `view` checked the bytes.
            Some(b) => unsafe { core::str::from_utf8_unchecked(b) },
            None => s.0.value(),
        }
    }
}
impl<'a> FromArg<Lend<'a, Wire<String>>> for &'a String {
    fn from_arg(s: Lend<'a, Wire<String>>) -> Self {
        s.0.value()
    }
}
impl<'a> FromArg<Lend<'a, Wire<String>>> for String {
    fn from_arg(s: Lend<'a, Wire<String>>) -> Self {
        s.0.value.get().cloned().unwrap_or_else(|| s.0.copy())
    }
}
impl<A: FromVoidstar> std::ops::Deref for Wire<Vec<A>> {
    type Target = [A];
    #[inline]
    fn deref(&self) -> &[A] {
        self.elems().unwrap_or_else(|| self.value())
    }
}

/// The value given, left where it is.
fn given<'a, T>(s: Give<'a, T>) -> &'a T {
    <&T as FromArg<Give<'a, T>>>::from_arg(s)
}
impl<'a> FromArg<Give<'a, Wire<String>>> for &'a str {
    #[inline]
    fn from_arg(s: Give<'a, Wire<String>>) -> Self {
        Self::from_arg(Lend(given(s)))
    }
}
impl<'a> FromArg<Give<'a, Wire<String>>> for &'a String {
    fn from_arg(s: Give<'a, Wire<String>>) -> Self {
        given(s).value()
    }
}
impl<'a> FromArg<Give<'a, Wire<String>>> for String {
    fn from_arg(s: Give<'a, Wire<String>>) -> Self {
        <Wire<String> as FromArg<Give<'a, Wire<String>>>>::from_arg(s).owned()
    }
}
impl<'a, A: FromVoidstar> FromArg<Give<'a, Wire<Vec<A>>>> for &'a [A] {
    #[inline]
    fn from_arg(s: Give<'a, Wire<Vec<A>>>) -> Self {
        given(s)
    }
}
impl<'a, A: FromVoidstar> FromArg<Give<'a, Wire<Vec<A>>>> for Vec<A> {
    fn from_arg(s: Give<'a, Wire<Vec<A>>>) -> Self {
        <Wire<Vec<A>> as FromArg<Give<'a, Wire<Vec<A>>>>>::from_arg(s).owned()
    }
}

/// Serialize a captured value into a SELF-CONTAINED wire packet: the packet
/// embeds its voidstar rather than a SHM relptr that would dangle once the
/// producing manifold's SHM is reclaimed (a crossing closure is applied
/// back later, from another pool). Returns the owned packet bytes. Port of
/// the C++ pool's `_mlc_reify_capture`.
///
/// # Safety
/// `schema` must describe `value`'s wire type.
pub unsafe fn reify_capture<T: ToVoidstar>(value: &T, schema: &CSchema) -> Vec<u8> {
    let packet = put_value_as(value, schema, true);
    let offset = core::ptr::read_unaligned(packet.add(PKT_OFFSET_OFF) as *const u32) as usize;
    let length = core::ptr::read_unaligned(packet.add(PKT_LENGTH_OFF) as *const u64) as usize;
    let n = PKT_HEADER_SIZE + offset + length;
    let bytes = std::slice::from_raw_parts(packet as *const u8, n).to_vec();
    libc::free(packet as *mut c_void);
    bytes
}

// ---------------------------------------------------------------------------
// Cross-pool foreign call. Port of the C++ pool's `foreign_call_v`: build a
// local-call packet, round-trip it over the peer pool's socket, surface a
// fail-packet result as a catchable throw (I2), and incref/track a returned
// RPTR result so the peer pool's next dispatch flush cannot reclaim data this
// pool still references (I3).
// ---------------------------------------------------------------------------

// The pool tmpdir (argv[2]); socket filenames resolve against it. Set once at
// startup by the generated pool's main() before any dispatch.
static TMPDIR: std::sync::OnceLock<CString> = std::sync::OnceLock::new();

/// The socket file name of `lang`'s pool, relative to the pool tmpdir.
pub fn pool_socket(lang: &str) -> String {
    format!("{}{}", morloc_runtime_types::POOL_SOCKET_PREFIX, lang)
}

/// Record the pool tmpdir (argv[2]) for foreign-call socket resolution.
pub fn set_tmpdir(dir: &str) {
    let _ = TMPDIR.set(CString::new(dir).unwrap_or_default());
}

/// # Safety
/// `args` must be valid argument packets for manifold `mid` on the peer pool
/// served at `socket_filename` (relative to the pool tmpdir).
pub unsafe fn foreign_call(socket_filename: &str, mid: u32, args: &[*const u8]) -> *mut u8 {
    let tmpdir = TMPDIR
        .get()
        .map(|s| s.to_string_lossy().into_owned())
        .unwrap_or_default();
    let socket_path = match CString::new(format!("{}/{}", tmpdir, socket_filename)) {
        Ok(s) => s,
        Err(_) => morloc_throw("foreign_call: socket path contains an interior NUL"),
    };

    let mut err: *mut c_char = std::ptr::null_mut();
    let packet = make_morloc_local_call_packet(mid, args.as_ptr(), args.len(), &mut err);
    if !err.is_null() {
        morloc_infra_abort(cstr_take(err));
    }

    let result = send_and_receive_over_socket(socket_path.as_ptr(), packet, &mut err);
    libc::free(packet as *mut c_void);
    if !err.is_null() {
        morloc_infra_abort(cstr_take(err));
    }

    finalize_call_result(result)
}

/// Shared post-processing for a packet returned by a cross-pool or remote call:
/// a fail packet becomes a catchable throw (I2); an RPTR (SHM-backed) result is
/// increfed + tracked so the peer's next dispatch flush cannot reclaim data
/// this pool still references (I3).
unsafe fn finalize_call_result(result: *mut u8) -> *mut u8 {
    if morloc_packet_is_pipe_closed(result) {
        libc::free(result as *mut c_void);
        pipe_closed();
    }
    let mut fail_err: *mut c_char = std::ptr::null_mut();
    let fail_msg = get_morloc_data_packet_error_message(result, &mut fail_err);
    discard_err(fail_err);
    if !fail_msg.is_null() {
        let msg = cstr_take(fail_msg);
        let conversion_failed = morloc_packet_is_conversion_failure(result);
        libc::free(result as *mut c_void);
        if conversion_failed {
            conversion_failure(msg);
        }
        morloc_throw(msg);
    }

    let mut refused: *mut c_char = std::ptr::null_mut();
    let block = mlc_packet_block(result, &mut refused);
    if !refused.is_null() {
        let msg = cstr_take(refused);
        libc::free(result as *mut c_void);
        morloc_infra_abort(&msg);
    }
    if !block.is_null() {
        // SHM-3, SHM-8
        track(block);
    }

    result
}

/// Issue a remote (SLURM/nexus-dispatched) call to manifold `mid`. The args are
/// already-serialized argument packets (as in `foreign_call`); the runtime
/// rewrites them to self-contained form and dispatches to the nexus. Mirrors
/// the C++ pool's `remote_call` path.
///
/// # Safety
/// `args` must be valid argument packets for the remote manifold `mid`.
#[allow(clippy::too_many_arguments)]
pub unsafe fn remote_call(
    mid: u32,
    socket_basename: &str,
    cache_dir: &str,
    mem: i32,
    time: i32,
    cpus: i32,
    gpus: i32,
    args: &[*const u8],
) -> *mut u8 {
    let socket_c = match CString::new(socket_basename) {
        Ok(s) => s,
        Err(_) => morloc_throw("remote_call: socket name contains an interior NUL"),
    };
    let cache_c = match CString::new(cache_dir) {
        Ok(s) => s,
        Err(_) => morloc_throw("remote_call: cache dir contains an interior NUL"),
    };
    let resources = Resources { memory: mem, time, cpus, gpus };
    let mut err: *mut c_char = std::ptr::null_mut();
    let result = remote_call_ffi(
        mid as i32,
        socket_c.as_ptr(),
        cache_c.as_ptr(),
        &resources,
        args.as_ptr(),
        args.len(),
        &mut err,
    );
    if !err.is_null() {
        morloc_throw(cstr_take(err));
    }
    finalize_call_result(result)
}

// ---- on-disk result cache (`a@fn` / @cache) -------------------------------
//
// Content-addressed cache: key = hash(manifold id + serialized args), value =
// the result packet. On a hit the cached packet is returned directly (no
// recompute); on a miss the body runs and its packet is stored. Mirrors the
// C++ pool's cache wrapping (morloc_cache_* C ABI).

/// Compute the cache key over the manifold id and the serialized arg packets.
///
/// # Safety
/// `packets` must be valid argument packets whose wire types match `schemas`.
pub unsafe fn cache_key(mid: u32, packets: &[*const u8], schemas: &[&CSchema]) -> u64 {
    assert_eq!(packets.len(), schemas.len(), "@cache: one schema per packet");
    let mut err: *mut c_char = std::ptr::null_mut();
    let key = morloc_cache_key_compute(mid, packets.as_ptr(), schemas.as_ptr() as *const *const CSchema, packets.len(), &mut err);
    check_err(err);
    key
}

/// Look up a cached result packet, recording a hit or miss. A null result is a
/// miss (the caller then computes and calls `cache_store`).
///
/// # Safety
/// Calls into the libmorloc C ABI.
pub unsafe fn cache_lookup(key: u64, label: &str) -> *mut u8 {
    let label_c = cstr_arg(label, "@cache");
    let mut size: usize = 0;
    let mut err: *mut c_char = std::ptr::null_mut();
    let cached = morloc_cache_lookup(key, label_c.as_ptr(), &mut size, &mut err);
    check_err(err);
    if cached.is_null() {
        morloc_cache_record_miss();
    } else {
        morloc_cache_record_hit();
    }
    cached
}

/// Store a freshly-computed result packet under `key`, recording the store.
///
/// # Safety
/// `data` must be a valid result packet whose wire type matches `schema`.
pub unsafe fn cache_store(key: u64, label: &str, data: *const u8, schema: &CSchema) {
    let label_c = cstr_arg(label, "@cache");
    let mut err: *mut c_char = std::ptr::null_mut();
    let size = morloc_packet_size(data, &mut err);
    check_err(err);
    let ok = morloc_cache_store(key, label_c.as_ptr(), data, size, schema, &mut err);
    if !ok {
        morloc_throw(reason_or_abort(err, "@cache"));
    }
    morloc_cache_record_store();
}

// ---- @show / @read : value <-> JSON text via the C ABI --------------------

// Build `value` into a freshly SHM-allocated voidstar, hand it to `f`, then
// free the voidstar. Mirrors cppmorloc's `to_voidstar(...)` + `shfree` pattern.
unsafe fn with_voidstar<T: ToVoidstar, R>(
    value: &T,
    schema: &CSchema,
    f: impl FnOnce(*mut c_void, *const CSchema, &mut *mut c_char) -> R,
) -> R {
    with_voidstar_sized(value, schema, None, Converted::default(), f)
}

/// `with_voidstar` for a value whose size may already be known.
unsafe fn with_voidstar_sized<T: ToVoidstar, R>(
    value: &T,
    schema_c: &CSchema,
    known: Option<usize>,
    mut converted: Converted,
    f: impl FnOnce(*mut c_void, *const CSchema, &mut *mut c_char) -> R,
) -> R {
    let schema: &Schema = CSchema::tree(schema_c);
    let _recur = RecurScope::enter(schema);
    let total = known.unwrap_or_else(|| size_converted(value, schema, &mut converted)).max(1);
    let mut err: *mut c_char = std::ptr::null_mut();
    let root = shmalloc(total, &mut err) as *mut u8;
    if root.is_null() {
        morloc_throw(reason_or_abort(err, "shmalloc"));
    }
    let guard = ShmGuard::new(root as *mut c_void);
    let mut cursor = root.add(schema.width);
    write_converted(value, root, &mut cursor, schema, &mut converted); // panic -> guard shfree
    if cursor as usize > root as usize + total {
        morloc_infra_abort("a value was written past the size computed for it");
    }
    let r = f(root as *mut c_void, schema_c, &mut err);
    drop(guard); // the C call has consumed the voidstar; free it now
    if !err.is_null() {
        morloc_throw(cstr_take(err));
    }
    r
}

/// @show: serialize a value to its JSON text representation.
pub unsafe fn show<T: ToVoidstar>(value: &T, schema: &CSchema) -> String {
    let json = with_voidstar(value, schema, |vs, cs, err| mlc_show(vs, cs, err));
    let s = std::ffi::CStr::from_ptr(json).to_string_lossy().into_owned();
    libc::free(json as *mut c_void);
    s
}

/// Decode a morloc packet held as bytes, as an argument packet is decoded.
/// `@unpack` is synthesized for `@parse` commands only.
pub unsafe fn unpack<T: FromVoidstar>(packet: &[u8], schema: &CSchema) -> T {
    if packet.len() < PKT_HEADER_SIZE {
        morloc_throw("@unpack: packet is shorter than its header");
    }
    // PANIC-14: only a pool passes a value by reference.
    if packet[PKT_SOURCE_OFF] == PKT_SOURCE_RPTR {
        morloc_throw("@unpack: the bytes are a reference into shared memory, not a value");
    }
    read_packet::<T>(packet.as_ptr(), schema)
}

/// @read: parse JSON text into a typed value; a parse failure is a catchable
/// morloc error (so `@catch` can recover it).
pub unsafe fn read<T: FromVoidstar>(s: &str, schema: &CSchema) -> T {
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    let _recur = RecurScope::enter(schema);
    let json = match CString::new(s) {
        Ok(c) => c,
        Err(_) => morloc_throw("@read: input contains an interior NUL byte"),
    };
    let mut err: *mut c_char = std::ptr::null_mut();
    let voidstar = mlc_read(json.as_ptr(), schema_c, &mut err);
    if !err.is_null() || voidstar.is_null() {
        morloc_throw(format!("@read: {}", reason_or_abort(err, "@read")));
    }
    let _built = RuntimeValueRead::enter();
    read_freed(voidstar, schema)
}

/// Read a value from an owned SHM block and free the block, also when the
/// read throws.
unsafe fn read_freed<T: FromVoidstar>(voidstar: *mut c_void, schema: &Schema) -> T {
    let _block = ShmGuard::new(voidstar);
    <T as FromVoidstar>::read(schema, voidstar as *const u8, MorlocSpace::SHM)
}

// ---- File / stream / IO intrinsics ----------------------------------------
//
// Thin bridges over the libmorloc `mlc_*` C ABI, mirroring the C++ pool's
// `_mlc_*` helpers (binders/cpp/pool.cpp). The runtime owns all IO state; a
// shim only marshals values and propagates errors. Value-in ops stage the
// value through `with_voidstar`; value-out ops reconstruct a runtime-returned
// SHM voidstar via `FromVoidstar` then `shfree` it (the `@load`/`@read`
// shape). A handle is an opaque `u64` slot id (the ABI uses `i64`); the error
// string is always checked BEFORE the i64->u64 narrowing so a -1 error
// sentinel never becomes a bogus handle.

/// Convert a borrowed string arg to a CString, raising a catchable morloc
/// error on an interior NUL byte (matches `@read`).
unsafe fn cstr_arg(s: &str, what: &str) -> CString {
    match CString::new(s) {
        Ok(c) => c,
        Err(_) => morloc_throw(format!("{}: string contains an interior NUL byte", what)),
    }
}

/// Propagate a C-ABI error string as a catchable morloc throw (the Rust
/// analogue of the C++ `PROPAGATE_ERROR` macro). No-op when `err` is null.
#[inline]
unsafe fn check_err(err: *mut c_char) {
    if !err.is_null() {
        morloc_throw(cstr_take(err));
    }
}

/// Propagate a C-ABI error, then narrow an `i64` handle to the `u64` slot id
/// used in generated pools. The error is checked FIRST so a -1 sentinel is
/// never cast to `u64::MAX`.
#[inline]
unsafe fn handle_or_throw(handle: i64, err: *mut c_char, what: &str) -> u64 {
    check_err(err);
    if handle < 0 {
        failed_without_reason(what)
    }
    handle as u64
}

/// `read_voidstar` for a value the runtime built from its own schema.
unsafe fn read_runtime_voidstar<T: FromVoidstar>(
    voidstar: *mut c_void,
    err: *mut c_char,
    schema: &Schema,
    what: &str,
) -> T {
    let _built = RuntimeValueRead::enter();
    read_voidstar(voidstar, err, schema, what)
}

/// Reconstruct a value from a runtime-returned SHM voidstar (the `@load`
/// shape): propagate any error, reject null, read via `FromVoidstar`, then
/// `shfree` the SHM block.
unsafe fn read_voidstar<T: FromVoidstar>(
    voidstar: *mut c_void,
    err: *mut c_char,
    schema: &Schema,
    what: &str,
) -> T {
    if !err.is_null() || voidstar.is_null() {
        morloc_throw(format!("{}: {}", what, reason_or_abort(err, what)));
    }
    let _recur = RecurScope::enter(schema);
    read_freed(voidstar, schema)
}

/// @hash: content hash of a value as a hex string.
pub unsafe fn hash<T: ToVoidstar>(value: &T, schema: &CSchema) -> String {
    let h = with_voidstar(value, schema, |vs, cs, err| mlc_hash(vs, cs, err));
    if h.is_null() {
        failed_without_reason("@hash");
    }
    cstr_take(h)
}

/// The runtime's check of @narrow over a value as its wire form: the error
/// naming the first byte that is not a symbol (INTR-11), if there is one.
unsafe fn narrow_msg<In: ToVoidstar>(value: &In, src: &CSchema, dst: &CSchema) -> Option<String> {
    with_voidstar(value, src, |vs, cs, err| {
        if mlc_narrow_check(vs, cs, dst, err) == 0 {
            return None;
        }
        Some(if err.is_null() { "@narrow failed".to_string() } else { cstr_take(std::mem::replace(err, std::ptr::null_mut())) })
    })
}

/// @widen of a value of any shape (INTR-10): read through its wire form.
pub unsafe fn widen<Out: FromVoidstar, In: ToVoidstar>(value: &In, src: &CSchema, dst: &CSchema) -> Out {
    with_voidstar(value, src, |vs, _, _| {
        let schema: &Schema = CSchema::tree(dst);
        let _recur = RecurScope::enter(schema);
        <Out as FromVoidstar>::read(schema, vs as *const u8, MorlocSpace::SHM)
    })
}

/// @narrow of a value of any shape (INTR-11): checked, then read through its
/// wire form.
pub unsafe fn narrow<Out: FromVoidstar, In: ToVoidstar, R>(
    value: &In,
    src: &CSchema,
    dst: &CSchema,
    ok: impl FnOnce(Out) -> R,
    err: impl FnOnce(String) -> R,
) -> R {
    let read = with_voidstar(value, src, |vs, cs, e| {
        if mlc_narrow_check(vs, cs, dst, e) != 0 {
            return Err(if e.is_null() { "@narrow failed".to_string() } else { cstr_take(std::mem::replace(e, std::ptr::null_mut())) });
        }
        let schema: &Schema = CSchema::tree(dst);
        let _recur = RecurScope::enter(schema);
        Ok(<Out as FromVoidstar>::read(schema, vs as *const u8, MorlocSpace::SHM))
    });
    match read {
        Ok(v) => ok(v),
        Err(msg) => err(msg),
    }
}

/// A type whose value is one byte, any symbol of its alphabet (SUM-8).
///
/// # Safety
/// The type is one byte wide, align 1, and every value is a byte the wire
/// form of its schema accepts.
pub unsafe trait ByteSym: Copy {}
unsafe impl ByteSym for u8 {}

/// A run of bytes: a `Str`, or a list of a `ByteSym`.
pub trait ByteSeq {
    fn byte_run(&self) -> &[u8];
    /// # Safety
    /// Each byte is a value of the element type (for a `String`, the bytes
    /// are UTF-8).
    unsafe fn from_byte_run(v: Vec<u8>) -> Self;
    fn into_byte_run(self) -> Vec<u8>;
}

impl ByteSeq for String {
    fn byte_run(&self) -> &[u8] {
        self.as_bytes()
    }
    unsafe fn from_byte_run(v: Vec<u8>) -> Self {
        String::from_utf8_unchecked(v)
    }
    fn into_byte_run(self) -> Vec<u8> {
        self.into_bytes()
    }
}

impl<A: ByteSym> ByteSeq for Vec<A> {
    fn byte_run(&self) -> &[u8] {
        // SAFETY: ByteSym is one byte wide, align 1.
        unsafe { std::slice::from_raw_parts(self.as_ptr() as *const u8, self.len()) }
    }
    unsafe fn from_byte_run(v: Vec<u8>) -> Self {
        let mut v = std::mem::ManuallyDrop::new(v);
        Vec::from_raw_parts(v.as_mut_ptr() as *mut A, v.len(), v.capacity())
    }
    fn into_byte_run(self) -> Vec<u8> {
        let mut v = std::mem::ManuallyDrop::new(self);
        // SAFETY: ByteSym is one byte wide, align 1, so the allocation's
        // layout is that of a Vec<u8> of the same capacity.
        unsafe { Vec::from_raw_parts(v.as_mut_ptr() as *mut u8, v.len(), v.capacity()) }
    }
}

/// Whether every byte is a symbol of the alphabet a list schema holds; true
/// for any other schema.
unsafe fn byte_run_fits(bs: &[u8], dst: &CSchema) -> bool {
    let d: &Schema = CSchema::tree(dst);
    let elem = if d.serial_type == SerialType::Array { d.parameters.first() } else { None };
    match elem.filter(|e| e.serial_type == SerialType::Alphabet) {
        Some(e) => {
            let mut ok = [false; 256];
            for b in e.alphabet_symbols() {
                ok[usize::from(b)] = true;
            }
            bs.iter().fold(true, |a, b| a & ok[usize::from(*b)])
        }
        None => true,
    }
}

/// @widen between runs of bytes (INTR-10) of a value still in use: one copy.
pub unsafe fn widen_bytes<Out: ByteSeq, In: ByteSeq>(value: &In) -> Out {
    Out::from_byte_run(value.byte_run().to_vec())
}

/// @widen between runs of bytes of a value handed over: its buffer becomes
/// the result's.
pub unsafe fn widen_bytes_owned<Out: ByteSeq, In: ByteSeq>(value: In) -> Out {
    Out::from_byte_run(value.into_byte_run())
}

/// @narrow between runs of bytes (INTR-11) of a value still in use: one check
/// pass, then one copy.
pub unsafe fn narrow_bytes<Out: ByteSeq, In: ByteSeq + ToVoidstar, R>(
    value: &In,
    src: &CSchema,
    dst: &CSchema,
    ok: impl FnOnce(Out) -> R,
    err: impl FnOnce(String) -> R,
) -> R {
    if !byte_run_fits(value.byte_run(), dst) {
        if let Some(msg) = narrow_msg(value, src, dst) {
            return err(msg);
        }
    }
    ok(widen_bytes(value))
}

/// @narrow between runs of bytes of a value handed over: one check pass, and
/// its buffer becomes the result's.
pub unsafe fn narrow_bytes_owned<Out: ByteSeq, In: ByteSeq + ToVoidstar, R>(
    value: In,
    src: &CSchema,
    dst: &CSchema,
    ok: impl FnOnce(Out) -> R,
    err: impl FnOnce(String) -> R,
) -> R {
    if !byte_run_fits(value.byte_run(), dst) {
        if let Some(msg) = narrow_msg(&value, src, dst) {
            return err(msg);
        }
    }
    ok(widen_bytes_owned(value))
}

/// @eq / @le: -1, 0 or 1 as `a` orders before, with or after `b`.
pub unsafe fn compare<T: ToVoidstar>(a: &T, b: &T, schema: &CSchema) -> i32 {
    with_voidstar(a, schema, |va, cs, _| with_voidstar(b, schema, |vb, _, err| mlc_compare(va, vb, cs, err)))
}

/// @savej: write a value to disk as JSON.
pub unsafe fn save_json<T: ToVoidstar>(value: &T, schema: &CSchema, level: i64, path: &str) {
    let path_c = cstr_arg(path, "@savej");
    let rc = with_voidstar(value, schema, |vs, cs, err| {
        mlc_save_json(vs, cs, level, path_c.as_ptr(), err)
    });
    if rc != 0 {
        failed_without_reason("@savej");
    }
}

/// @save: write a value to disk as a voidstar data packet. `level` is the
/// compression level, range-checked by the runtime. Returns unit.
pub unsafe fn save<T: ToVoidstar>(value: &T, schema: &CSchema, level: i64, path: &str) {
    let path_c = cstr_arg(path, "@save");
    let rc = with_voidstar(value, schema, |vs, cs, err| {
        mlc_save_voidstar(vs, cs, level, path_c.as_ptr(), err)
    });
    if rc != 0 {
        failed_without_reason("@save");
    }
}

/// @load: read a saved packet from disk into a typed value.
pub unsafe fn load<T: FromVoidstar>(schema: &CSchema, path: &str) -> T {
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    let path_c = cstr_arg(path, "@load");
    let mut err: *mut c_char = std::ptr::null_mut();
    // SLOT-25: a stream file of this list type is read as its whole IFile
    // slice; any other file, or one that does not open as an IFile, takes the
    // general load.
    if T::SEQ {
        let h = mlc_open_ifile(schema_c, path_c.as_ptr(), &mut err);
        if err.is_null() && h >= 0 {
            struct Opened(i64);
            impl Drop for Opened {
                fn drop(&mut self) {
                    if self.0 >= 0 {
                        let mut e: *mut c_char = std::ptr::null_mut();
                        unsafe {
                            mlc_close(self.0, &mut e);
                            if !e.is_null() {
                                libc::free(e as *mut c_void);
                            }
                        }
                    }
                }
            }
            let mut opened = Opened(h);
            let value = ifile_slice::<T>(schema, h as u64, None, None, "@load");
            opened.0 = -1;
            let mut close_err: *mut c_char = std::ptr::null_mut();
            if mlc_close(h, &mut close_err) != 0 || !close_err.is_null() {
                morloc_throw(format!("@load: {}", reason_or_abort(close_err, "@load")));
            }
            return value;
        }
        if !err.is_null() {
            libc::free(err as *mut c_void);
            err = std::ptr::null_mut();
        }
    }
    let voidstar = mlc_load(path_c.as_ptr(), schema_c, &mut err);
    read_voidstar(voidstar, err, schema, "@load")
}

/// @open (IFile): the file must store what `schema` describes.
pub unsafe fn open_ifile(schema: &CSchema, path: &str) -> u64 {
    let path_c = cstr_arg(path, "@open");
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_open_ifile(schema, path_c.as_ptr(), &mut err);
    handle_or_throw(h, err, "@open")
}

/// @close: close a stream/file handle.
pub unsafe fn close(handle: u64) {
    let mut err: *mut c_char = std::ptr::null_mut();
    if mlc_close(handle as i64, &mut err) == morloc_runtime_types::MLC_RESULT_PIPE_CLOSED {
        pipe_closed()
    }
    check_err(err);
}

/// @close on a registered temp-file path: unlink it.
pub unsafe fn unlink_tmp(path: &str) {
    let path_c = cstr_arg(path, "@close");
    let mut err: *mut c_char = std::ptr::null_mut();
    mlc_unlink_tmp(path_c.as_ptr(), &mut err);
    check_err(err);
}

/// @fschema: read a file's element schema string without opening it. A missing
/// schema (null result) reads as the empty string, which `cstr_take` yields.
pub unsafe fn fschema(path: &str) -> String {
    let path_c = cstr_arg(path, "@fschema");
    let mut err: *mut c_char = std::ptr::null_mut();
    let s = mlc_fschema(path_c.as_ptr(), &mut err);
    check_err(err);
    cstr_take(s)
}

/// @flen: total element count of an IFile.
pub unsafe fn ifile_length(handle: u64) -> i64 {
    let mut err: *mut c_char = std::ptr::null_mut();
    let n = mlc_ifile_length(handle as i64, &mut err);
    check_err(err);
    n
}

/// @next: decode an IStream's current sub-packet as `[a]` where it lies and
/// advance the cursor (SLOT-25); an empty list at the end.
pub unsafe fn next<T: FromVoidstar>(schema: &CSchema, handle: u64) -> T {
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    struct Decoded<'a, T> {
        schema: &'a Schema,
        value: Option<T>,
        unwinding: Option<Box<dyn std::any::Any + Send>>,
    }
    // SLOT-25: a throw while decoding must not unwind through the runtime,
    // so it is held here and resumed once the runtime has returned.
    unsafe extern "C" fn next_decode<T: FromVoidstar>(c: *mut c_void, data: *const c_void, space: MorlocSpace) -> i32 {
        let d = &mut *(c as *mut Decoded<T>);
        let schema = d.schema;
        match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _recur = RecurScope::enter(schema);
            <T as FromVoidstar>::read(schema, data as *const u8, space)
        })) {
            Ok(v) => {
                d.value = Some(v);
                0
            }
            Err(p) => {
                d.unwinding = Some(p);
                1
            }
        }
    }
    let mut d = Decoded::<T> { schema, value: None, unwinding: None };
    let mut err: *mut c_char = std::ptr::null_mut();
    let rc = mlc_next_with(handle as i64, next_decode::<T>, &mut d as *mut Decoded<T> as *mut c_void, &mut err);
    if rc < 0 {
        morloc_throw(format!("@next: {}", reason_or_abort(err, "@next")));
    }
    if let Some(p) = d.unwinding {
        std::panic::resume_unwind(p);
    }
    match d.value {
        Some(v) => v,
        None => failed_without_reason("@next"),
    }
}

/// @replay: call `f` on every frame (sub-packet) of the stream, in order,
/// each as the list it holds. An empty frame is an empty list; only the end
/// of the stream stops the loop.
pub unsafe fn replay<E, F: Invoke1<Vec<E>, ()>>(schema: &CSchema, handle: u64, f: F)
where
    Vec<E>: FromVoidstar,
{
    replay_owned(schema, handle, |frame: Vec<E>| f.invoke(&frame))
}

/// @replay whose function takes each frame by value, so the frame can be
/// taken apart without a copy (a frame of a packed element is unpacked).
pub unsafe fn replay_owned<E, F: Fn(Vec<E>)>(schema: &CSchema, handle: u64, f: F)
where
    Vec<E>: FromVoidstar,
{
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    loop {
        let mut err: *mut c_char = std::ptr::null_mut();
        let mut eof: i32 = 0;
        let voidstar = mlc_next_frame(handle as i64, &mut eof, &mut err);
        if eof != 0 && err.is_null() {
            break;
        }
        let frame: Vec<E> = read_voidstar(voidstar, err, schema, "@replay");
        let _fork = ForkGuard::new();
        f(frame);
    }
}

/// @streamLayout: per-sub-packet layout of an IFile as `[(U64,U64,U64)]`.
pub unsafe fn stream_layout<T: FromVoidstar>(schema: &CSchema, handle: u64) -> T {
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    let mut err: *mut c_char = std::ptr::null_mut();
    let voidstar = mlc_stream_layout(handle as i64, &mut err);
    read_runtime_voidstar(voidstar, err, schema, "@streamLayout")
}

/// @stream: derive an IStream handle from an IFile handle.
pub unsafe fn stream(ifile_handle: u64) -> u64 {
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_stream(ifile_handle as i64, &mut err);
    handle_or_throw(h, err, "@stream")
}

/// @write: emit one batch to an OStream handle, in place where the stream
/// takes it (SLOT-37), else from a voidstar copy, which `mlc_write` copies
/// synchronously.
pub unsafe fn write<T: ToVoidstar>(schema: &CSchema, level: i64, value: &T, handle: u64) {
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    let (total, converted) = match value.write_in_place(schema, level, handle) {
        InPlace::Done => return,
        InPlace::Copy(total, converted) => (total, converted),
    };
    let rc = with_voidstar_sized(value, schema_c, total, converted, |vs, _cs, err| {
        mlc_write(level, handle as i64, vs, err)
    });
    stream_result(rc, std::ptr::null_mut(), "@write");
}

/// SIDE-12, SLOT-35: a sink's write that panics fails its stream.
pub unsafe fn sink_write<T: ToVoidstar>(schema: &CSchema, level: i64, value: &T, handle: u64) {
    guarded_put(handle, || write(schema, level, value, handle))
}

/// What `ToVoidstar::write_in_place` did: wrote the batch, or left it to the
/// voidstar copy, with the copy's size when it already knows it.
pub enum InPlace {
    Done,
    /// The copy's size when known, and the converted values its sizing
    /// made.
    Copy(Option<usize>, Converted),
}

/// The size of `value` written at `schema`, its converted fields kept in
/// `converted`.
pub fn size_converted<T: ToVoidstar>(value: &T, schema: &Schema, converted: &mut Converted) -> usize {
    let mut w = SizeWalk::with_converted(schema, converted);
    w.child(value, schema, false);
    w.run()
}

/// Write `value` as `ToVoidstar::write` does, writing the converted values
/// in `converted`.
///
/// # Safety
/// As for `ToVoidstar::write`.
pub unsafe fn write_converted<T: ToVoidstar>(value: &T, dest: *mut u8, cursor: &mut *mut u8, schema: &Schema, converted: &mut Converted) {
    let mut w = WriteWalk::with_converted(schema, cursor, converted);
    w.child(value, dest, schema);
    w.run();
}

/// The result of an mlc_write_* call: the pipe-closed code is its own
/// condition, an errmsg a catchable throw.
unsafe fn stream_result(rc: i32, err: *mut c_char, what: &str) {
    if rc == morloc_runtime_types::MLC_RESULT_PIPE_CLOSED {
        pipe_closed()
    }
    check_err(err);
    if rc != 0 {
        failed_without_reason(what);
    }
}

/// SLOT-36: where one element is encoded in a stream's buffer.
#[repr(C)]
pub struct MlcRoom {
    slot: *mut u8,
    data: *mut u8,
    end: *mut u8,
    base: *mut u8,
    origin: *mut u8,
}

/// SLOT-37: aborts the open in-place batch unless disarmed.
struct WriteTxn(bool);
impl Drop for WriteTxn {
    fn drop(&mut self) {
        if self.0 {
            unsafe { mlc_write_abort() };
        }
    }
}

/// Write the elements `a` then `b` of a batch in place (SLOT-36), or leave
/// it to the voidstar copy when the stream refuses. Each element is sized
/// before the batch opens.
unsafe fn write_seq_in_place<T: ToVoidstar>((a, b): (&[T], &[T]), schema: &Schema, level: i64, handle: u64) -> InPlace {
    let _recur = RecurScope::enter(schema);
    let elem = resolve_recur(&schema.parameters[0]);
    // A table element has no voidstar size; the stream refuses it in place.
    if elem.serial_type == SerialType::Table {
        return InPlace::Copy(None, Converted::default());
    }
    let w = elem.width;
    let run = (elem.is_fixed_width() || elem.serial_type == SerialType::Int) && w > 0;
    let mut converted = Converted::default();
    let sizes: Vec<usize> = if run {
        Vec::new()
    } else {
        let mut sw = SizeWalk::with_converted(elem, &mut converted);
        a.iter()
            .chain(b)
            .map(|x| {
                sw.reset();
                sw.child(x, elem, false);
                sw.run()
            })
            .collect()
    };
    let mut err: *mut c_char = std::ptr::null_mut();
    let rc = mlc_write_begin(level, handle as i64, 0, &mut err);
    if rc == morloc_runtime_types::MLC_WRITE_FALLBACK {
        // The list's own size: its header, the data's alignment slack, and
        // each element's.
        let n = a.len() + b.len();
        let total = (!run).then(|| schema.width + if n > 0 { elem.array_data_alignment() - 1 } else { 0 } + sizes.iter().sum::<usize>());
        return InPlace::Copy(total, converted);
    }
    stream_result(rc, err, "@write");
    let mut txn = WriteTxn(true);
    let mut reached: *const u8 = std::ptr::null();
    let mut cursor: *mut u8 = std::ptr::null_mut();
    let mut ww = WriteWalk::with_converted(elem, &mut cursor, &mut converted);
    if run {
        for mut part in [a, b] {
            while !part.is_empty() {
                let mut slots: *mut u8 = std::ptr::null_mut();
                let mut k: u64 = 0;
                let rc = mlc_write_place_run(part.len() as u64, reached, &mut slots, &mut k, &mut err);
                stream_result(rc, err, "@write");
                let (now, rest) = part.split_at(k as usize);
                if !T::write_array(now, elem, slots) {
                    ww.place(std::ptr::null_mut(), std::ptr::null_mut(), std::ptr::null_mut());
                    for (m, x) in now.iter().enumerate() {
                        ww.child(x, slots.add(m * w), elem);
                    }
                    ww.run();
                }
                reached = slots.add(now.len() * w);
                part = rest;
            }
        }
    } else {
        for (x, &size) in a.iter().chain(b).zip(&sizes) {
            let mut room = MlcRoom {
                slot: std::ptr::null_mut(),
                data: std::ptr::null_mut(),
                end: std::ptr::null_mut(),
                base: std::ptr::null_mut(),
                origin: std::ptr::null_mut(),
            };
            let rc = mlc_write_place(size as u64, reached, &mut room, &mut err);
            stream_result(rc, err, "@write");
            ww.place(room.data, room.base, room.origin);
            ww.child(x, room.slot, elem);
            ww.run();
            reached = *ww.cursor;
        }
    }
    drop(ww);
    txn.0 = false;
    let rc = mlc_write_commit(reached, &mut err);
    stream_result(rc, err, "@write");
    InPlace::Done
}

/// @append: open an existing stream file for append, returning a fresh handle.
pub unsafe fn append(schema: &CSchema, path: &str) -> u64 {
    let path_c = cstr_arg(path, "@append");
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_append(schema, path_c.as_ptr(), &mut err);
    handle_or_throw(h, err, "@append")
}

/// @concat: byte-level concatenation of N stream files into `dest`.
pub unsafe fn concat(paths: &[String], dest: &str) {
    // Bind the CStrings to a named local so the *const c_char array does not
    // dangle (the classic `.map(|s| CString::new(s).as_ptr())` use-after-free).
    let path_cs: Vec<CString> = paths.iter().map(|p| cstr_arg(p, "@concat")).collect();
    let ptrs: Vec<*const c_char> = path_cs.iter().map(|c| c.as_ptr()).collect();
    let dest_c = cstr_arg(dest, "@concat");
    let mut err: *mut c_char = std::ptr::null_mut();
    let rc = mlc_concat(ptrs.as_ptr(), ptrs.len(), dest_c.as_ptr(), &mut err);
    check_err(err);
    if rc != 0 {
        failed_without_reason("@concat");
    }
}

/// @flush: force buffered elements out as a sub-packet.
pub unsafe fn flush(handle: u64) {
    let mut err: *mut c_char = std::ptr::null_mut();
    if mlc_flush(handle as i64, &mut err) == morloc_runtime_types::MLC_RESULT_PIPE_CLOSED {
        pipe_closed()
    }
    check_err(err);
}

/// @tell: current @stdout element count.
pub unsafe fn tell() -> u64 {
    let mut err: *mut c_char = std::ptr::null_mut();
    let n = mlc_tell(&mut err);
    check_err(err);
    n
}

/// @tmpfile: create + register a temp file, returning its path.
pub unsafe fn tmpfile() -> String {
    let mut err: *mut c_char = std::ptr::null_mut();
    let s = mlc_tmpfile(&mut err);
    check_err(err);
    if s.is_null() {
        failed_without_reason("@tmpfile");
    }
    cstr_take(s)
}

// -- Gathers and folds (model/runtime/side.md, fold.md) -----------------

pub trait Batch: Sized + 'static {
    fn join(batches: Vec<Self>) -> Self;
}

impl<E: 'static> Batch for Vec<E> {
    fn join(mut batches: Vec<Self>) -> Self {
        if batches.len() == 1 {
            return batches.pop().unwrap_or_default();
        }
        let n = batches.iter().map(|b| b.len()).sum();
        let mut out = Vec::with_capacity(n);
        for b in batches {
            out.extend(b);
        }
        out
    }
}

#[repr(C)]
struct GatherList<L> {
    tag: std::any::TypeId,
    batches: Vec<L>,
}

unsafe extern "C" fn gather_append<L: Batch>(container: *mut c_void, item: *mut c_void) {
    if *(container as *const std::any::TypeId) != std::any::TypeId::of::<L>() {
        morloc_infra_abort("@gather: a batch was put with another type than its gather's");
    }
    let list = &mut *(container as *mut GatherList<L>);
    list.batches.push(std::ptr::read(item as *mut L));
}

struct SideReader(*mut c_void);
impl Drop for SideReader {
    fn drop(&mut self) {
        unsafe { mlc_side_reader_free(self.0) };
    }
}

unsafe fn side_take(h: u64) -> SideReader {
    let mut err: *mut c_char = std::ptr::null_mut();
    let r = mlc_side_take(h as i64, &mut err);
    check_err(err);
    if r.is_null() {
        failed_without_reason("@gather");
    }
    SideReader(r)
}

unsafe fn side_each<L: FromVoidstar>(schema: &CSchema, reader: &SideReader, mut each: impl FnMut(L)) {
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    loop {
        let mut err: *mut c_char = std::ptr::null_mut();
        let mut eof: i32 = 0;
        let vs = mlc_side_next(reader.0, schema_c, &mut eof, &mut err);
        if eof != 0 && err.is_null() {
            break;
        }
        each(read_voidstar(vs, err, schema, "@gather"));
    }
}

unsafe fn side_put<T: ToVoidstar>(schema: &CSchema, h: u64, batch: &T) {
    let rc = with_voidstar(batch, schema, |vs, cs, err| mlc_side_put(h as i64, cs, vs, err));
    if rc != 0 {
        failed_without_reason("@gather");
    }
}

/// SIDE-6
pub unsafe fn gather_native<L: Batch + FromVoidstar + Send, F: Invoke1<u64, ()>>(schema: &CSchema, f: F) -> L {
    let mut list = GatherList::<L> { tag: std::any::TypeId::of::<L>(), batches: Vec::new() };
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_side_new(&mut list as *mut GatherList<L> as *mut c_void, &mut err);
    check_err(err);
    let h = h as u64;
    struct Abandon(Option<i64>);
    impl Drop for Abandon {
        fn drop(&mut self) {
            if let Some(h) = self.0 {
                unsafe { mlc_side_drop(h) };
            }
        }
    }
    let mut abandon = Abandon(Some(h as i64));
    { let _fork = ForkGuard::new(); f.invoke(&h) };
    abandon.0 = None;
    let reader = side_take(h);
    side_each::<L>(schema, &reader, |b| list.batches.push(b));
    L::join(std::mem::take(&mut list.batches))
}

/// RUST-5: an argument the caller still needs, lent to a sourced function.
pub struct Lend<'a, T>(pub &'a T);
/// RUST-5: an argument the caller is done with, given to a sourced function.
pub struct Give<'a, T>(pub &'a mut Option<T>);

/// RUST-5: the conversion a sourced function's parameter type selects.
#[diagnostic::on_unimplemented(
    message = "RUST-5: a sourced Rust function cannot take `{Self}` for this argument",
    note = "write the parameter as T or &T, &str for Str, or Vec<A> or &[A] for a list (never &Vec<A>); never &mut or a generic"
)]
pub trait FromArg<S>: Sized {
    fn from_arg(s: S) -> Self;
}

impl<'a, T> FromArg<Lend<'a, T>> for &'a T {
    #[inline(always)]
    fn from_arg(s: Lend<'a, T>) -> Self {
        s.0
    }
}

impl<'a, T: Clone> FromArg<Lend<'a, T>> for T {
    #[inline(always)]
    fn from_arg(s: Lend<'a, T>) -> Self {
        s.0.clone()
    }
}

impl<'a, T> FromArg<Give<'a, T>> for T {
    #[inline(always)]
    fn from_arg(s: Give<'a, T>) -> Self {
        match s.0.take() {
            Some(v) => v,
            None => morloc_infra_abort("RUST-5: an argument was given twice"),
        }
    }
}

impl<'a, T> FromArg<Give<'a, T>> for &'a T {
    #[inline(always)]
    fn from_arg(s: Give<'a, T>) -> Self {
        match s.0.as_ref() {
            Some(v) => v,
            None => morloc_infra_abort("RUST-5: an argument was given twice"),
        }
    }
}

impl<'a> FromArg<Lend<'a, String>> for &'a str {
    #[inline(always)]
    fn from_arg(s: Lend<'a, String>) -> Self {
        s.0.as_str()
    }
}

impl<'a> FromArg<Give<'a, String>> for &'a str {
    #[inline(always)]
    fn from_arg(s: Give<'a, String>) -> Self {
        <&String as FromArg<Give<'a, String>>>::from_arg(s).as_str()
    }
}

impl<'a, A> FromArg<Lend<'a, Vec<A>>> for &'a [A] {
    #[inline(always)]
    fn from_arg(s: Lend<'a, Vec<A>>) -> Self {
        s.0.as_slice()
    }
}

impl<'a, A> FromArg<Give<'a, Vec<A>>> for &'a [A] {
    #[inline(always)]
    fn from_arg(s: Give<'a, Vec<A>>) -> Self {
        <&Vec<A> as FromArg<Give<'a, Vec<A>>>>::from_arg(s).as_slice()
    }
}

/// RUST-5: an optional or a path read in place.
macro_rules! lent_arg {
    ([$($g:tt)*] $from:ty => $to:ty, $s:ident => $e:expr) => {
        impl<'a, $($g)*> FromArg<Lend<'a, $from>> for $to {
            #[inline(always)]
            fn from_arg(s: Lend<'a, $from>) -> Self {
                let $s = s.0;
                $e
            }
        }
        impl<'a, $($g)*> FromArg<Give<'a, $from>> for $to {
            #[inline(always)]
            fn from_arg(s: Give<'a, $from>) -> Self {
                let $s = given(s);
                $e
            }
        }
    };
}
lent_arg!([T] Option<T> => Option<&'a T>, s => s.as_ref());
lent_arg!([] Option<String> => Option<&'a str>, s => s.as_deref());
lent_arg!([] Option<String> => Option<&'a std::path::Path>, s => s.as_deref().map(std::path::Path::new));
lent_arg!([A] Option<Vec<A>> => Option<&'a [A]>, s => s.as_deref());
lent_arg!([] String => &'a std::path::Path, s => std::path::Path::new(s));
lent_arg!([] Wire<String> => &'a std::path::Path, s => std::path::Path::new(<&str>::from_arg(Lend(s))));

const _: () = assert!(size_of::<usize>() == size_of::<u64>() && align_of::<usize>() == align_of::<u64>());

/// RUST-6: a 64-bit integer as the parameter type a sourced function gives it.
#[diagnostic::on_unimplemented(
    message = "RUST-6: a sourced Rust function cannot take `{Self}` for a `{N}`",
    note = "a U64 parameter is written u64 or usize, an I64 one i64 or isize, never a reference or a generic"
)]
pub trait FromNumber<N>: Sized {
    fn from_number(n: N) -> Self;
}

/// RUST-6: what a sourced function returns, as morloc's type `T`.
#[diagnostic::on_unimplemented(
    message = "RUST-6: a sourced Rust function cannot return `{Self}` for a `{T}`",
    note = "a U64 is returned as u64 or usize, an I64 as i64 or isize"
)]
pub trait Returned<T> {
    fn returned(self) -> T;
}

/// RUST-6: a list of 64-bit integers as a parameter's type.
#[diagnostic::on_unimplemented(
    message = "RUST-5: a sourced Rust function cannot take `{Self}` for this argument",
    note = "write the parameter as Vec<A> or &[A], A being u64 or usize for a U64 and i64 or isize for an I64"
)]
pub trait FromNumbers<'a, N>: Sized {
    fn lent(xs: &'a [N]) -> Self;
    fn given<L: Numbers<N>>(xs: &'a mut Option<L>) -> Self;
}

/// A list of numbers a sourced function is given: a vector, or one not decoded.
pub trait Numbers<N> {
    fn numbers(&self) -> &[N];
    fn into_numbers(self) -> Vec<N>;
}
impl<N> Numbers<N> for Vec<N> {
    fn numbers(&self) -> &[N] {
        self
    }
    fn into_numbers(self) -> Vec<N> {
        self
    }
}
impl<N: FromVoidstar> Numbers<N> for Wire<Vec<N>> {
    fn numbers(&self) -> &[N] {
        self
    }
    fn into_numbers(self) -> Vec<N> {
        self.owned()
    }
}

macro_rules! number_forms {
    ($num:ty, $form:ty) => {
        impl FromNumber<$num> for $form {
            #[inline(always)]
            fn from_number(n: $num) -> Self {
                n as $form
            }
        }
        impl Returned<$num> for $form {
            #[inline(always)]
            fn returned(self) -> $num {
                self as $num
            }
        }
        impl Returned<Option<$num>> for Option<$form> {
            #[inline(always)]
            fn returned(self) -> Option<$num> {
                self.map(|n| n as $num)
            }
        }
        impl Returned<Vec<$num>> for Vec<$form> {
            #[inline(always)]
            fn returned(self) -> Vec<$num> {
                let mut v = std::mem::ManuallyDrop::new(self);
                // SAFETY: the two types have one size, alignment and set of values.
                unsafe { Vec::from_raw_parts(v.as_mut_ptr() as *mut $num, v.len(), v.capacity()) }
            }
        }
        impl<'a> FromNumbers<'a, $num> for &'a [$form] {
            #[inline(always)]
            fn lent(xs: &'a [$num]) -> Self {
                // SAFETY: the two types have one size, alignment and set of values.
                unsafe { std::slice::from_raw_parts(xs.as_ptr() as *const $form, xs.len()) }
            }
            #[inline(always)]
            fn given<L: Numbers<$num>>(xs: &'a mut Option<L>) -> Self {
                match xs {
                    Some(v) => Self::lent(v.numbers()),
                    None => morloc_infra_abort("RUST-5: an argument was given twice"),
                }
            }
        }
        impl<'a> FromNumbers<'a, $num> for Vec<$form> {
            #[inline(always)]
            fn lent(xs: &'a [$num]) -> Self {
                <&[$form]>::lent(xs).to_vec()
            }
            #[inline(always)]
            fn given<L: Numbers<$num>>(xs: &'a mut Option<L>) -> Self {
                match xs.take() {
                    Some(v) => {
                        let mut v = std::mem::ManuallyDrop::new(v.into_numbers());
                        // SAFETY: the two types have one size, alignment and set of values.
                        unsafe { Vec::from_raw_parts(v.as_mut_ptr() as *mut $form, v.len(), v.capacity()) }
                    }
                    None => morloc_infra_abort("RUST-5: an argument was given twice"),
                }
            }
        }
    };
}
number_forms!(u64, u64);
number_forms!(u64, usize);
number_forms!(i64, i64);
number_forms!(i64, isize);

/// RUST-6
#[inline(always)]
pub fn pass_number<N, P: FromNumber<N>>(n: N) -> P {
    P::from_number(n)
}

/// RUST-6
#[inline(always)]
pub fn lend_numbers<'a, N, P: FromNumbers<'a, N>>(xs: &'a [N]) -> P {
    P::lent(xs)
}

/// RUST-6
#[inline(always)]
pub fn give_numbers<'a, N, L: Numbers<N>, P: FromNumbers<'a, N>>(xs: &'a mut Option<L>) -> P {
    P::given(xs)
}

/// RUST-6
#[inline(always)]
pub fn returned<T, R: Returned<T>>(r: R) -> T {
    r.returned()
}

/// RUST-5: a list argument the caller still needs, lent as a slice.
pub struct LendList<'a, A>(pub &'a [A]);
/// RUST-5: a list argument the caller is done with.
pub struct GiveList<'a, A>(pub &'a mut Option<Vec<A>>);

impl<'a, A> FromArg<LendList<'a, A>> for &'a [A] {
    #[inline(always)]
    fn from_arg(s: LendList<'a, A>) -> Self {
        s.0
    }
}

impl<'a, A: Clone> FromArg<LendList<'a, A>> for Vec<A> {
    #[inline(always)]
    fn from_arg(s: LendList<'a, A>) -> Self {
        s.0.to_vec()
    }
}

impl<'a, A> FromArg<GiveList<'a, A>> for Vec<A> {
    #[inline(always)]
    fn from_arg(s: GiveList<'a, A>) -> Self {
        match s.0.take() {
            Some(v) => v,
            None => morloc_infra_abort("RUST-5: an argument was given twice"),
        }
    }
}

impl<'a, A> FromArg<GiveList<'a, A>> for &'a [A] {
    #[inline(always)]
    fn from_arg(s: GiveList<'a, A>) -> Self {
        match s.0.as_ref() {
            Some(v) => v.as_slice(),
            None => morloc_infra_abort("RUST-5: an argument was given twice"),
        }
    }
}

/// What a list argument is given from: a vector, or the handle of one that is
/// not decoded.
pub trait ListArg: Sized + 'static {
    type Given<'a>;
    fn given(slot: &mut Option<Self>) -> Self::Given<'_>;
}
impl<A: 'static> ListArg for Vec<A> {
    type Given<'a> = GiveList<'a, A>;
    #[inline(always)]
    fn given(slot: &mut Option<Self>) -> GiveList<'_, A> {
        GiveList(slot)
    }
}
impl<A: FromVoidstar + 'static> ListArg for Wire<Vec<A>> {
    type Given<'a> = Give<'a, Self>;
    #[inline(always)]
    fn given(slot: &mut Option<Self>) -> Give<'_, Self> {
        Give(slot)
    }
}

/// RUST-5
#[inline(always)]
pub fn lend_list<'a, A, P: FromArg<LendList<'a, A>>>(x: &'a [A]) -> P {
    P::from_arg(LendList(x))
}

/// RUST-5
#[inline(always)]
pub fn give_list<'a, L: ListArg, P: FromArg<L::Given<'a>>>(x: &'a mut Option<L>) -> P {
    P::from_arg(L::given(x))
}

/// RUST-5
#[inline(always)]
pub fn lend<'a, T, P: FromArg<Lend<'a, T>>>(x: &'a T) -> P {
    P::from_arg(Lend(x))
}

/// RUST-5
#[inline(always)]
pub fn give<'a, T, P: FromArg<Give<'a, T>>>(x: &'a mut Option<T>) -> P {
    P::from_arg(Give(x))
}

/// FORK-17
static FORK_COUNT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

extern "C" fn count_fork() {
    FORK_COUNT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
}

static FORK_COUNT_INSTALLED: std::sync::Once = std::sync::Once::new();

/// FORK-17
pub fn install_fork_count() {
    FORK_COUNT_INSTALLED.call_once(|| unsafe {
        libc::pthread_atfork(None, None, Some(count_fork));
    });
}

/// FORK-17
pub struct ForkGuard(u64);

impl ForkGuard {
    #[inline(always)]
    #[allow(clippy::new_without_default)]
    pub fn new() -> Self {
        install_fork_count();
        ForkGuard(FORK_COUNT.load(std::sync::atomic::Ordering::Relaxed))
    }
}

impl Drop for ForkGuard {
    #[inline(always)]
    fn drop(&mut self) {
        if FORK_COUNT.load(std::sync::atomic::Ordering::Relaxed) != self.0 {
            unsafe { mlc_exit_forked() };
        }
    }
}

/// SIDE-12: armed for a put, so a put that panics or throws fails its sink.
struct SinkPut(i64);

impl Drop for SinkPut {
    fn drop(&mut self) {
        unsafe { mlc_sink_failed(self.0) };
    }
}

fn guarded_put(h: u64, put: impl FnOnce()) {
    let guard = SinkPut(h as i64);
    put();
    std::mem::forget(guard);
}

/// SIDE-4: a gather id puts to its record, a stream handle to its stream.
pub unsafe fn gather_put<L: Batch + ToVoidstar + Send>(schema: &CSchema, h: u64, batch: L) {
    guarded_put(h, || gather_put_unguarded(schema, h, batch))
}

unsafe fn gather_put_unguarded<L: Batch + ToVoidstar + Send>(schema: &CSchema, h: u64, batch: L) {
    if (h as i64) >= 0 {
        write(schema, 0, &batch, h);
        return;
    }
    let mut slot = std::mem::ManuallyDrop::new(batch);
    let mut err: *mut c_char = std::ptr::null_mut();
    let r = mlc_side_with_native(h as i64, 0, gather_append::<L>, &mut *slot as *mut L as *mut c_void, &mut err);
    if r == 1 {
        return;
    }
    let batch = std::mem::ManuallyDrop::into_inner(slot);
    check_err(err);
    if r != 0 {
        failed_without_reason("@gather");
    }
    side_put(schema, h, &batch);
}

/// The handle is the stream.
pub unsafe fn gather_file<L: FromVoidstar, F: Invoke1<u64, ()>>(schema: &CSchema, f: F) -> L {
    let path = tmpfile();
    let o = open_ostream(schema, &path);
    { let _fork = ForkGuard::new(); f.invoke(&o) };
    close(o);
    let xs = load::<L>(schema, &path);
    unlink_tmp(&path);
    xs
}

#[repr(C)]
struct FoldValue<B> {
    tag: std::any::TypeId,
    value: B,
}

unsafe fn fold_value<B: 'static>(p: *mut c_void) -> Box<FoldValue<B>> {
    if *(p as *const std::any::TypeId) != std::any::TypeId::of::<B>() {
        morloc_infra_abort("@fold: a batch was put with another accumulator type than its fold's");
    }
    Box::from_raw(p as *mut FoldValue<B>)
}

// FOLD-8: producer threads copy init one at a time, since B need not be Sync.
#[repr(C)]
struct FoldInit<B> {
    tag: std::any::TypeId,
    value: std::sync::Mutex<B>,
}

// FOLD-6: under the entry lock, so it only counts a reference to init; the
// put copies it.
unsafe extern "C" fn fold_fresh<B: 'static>(init: *mut c_void) -> *mut c_void {
    std::sync::Arc::increment_strong_count(init as *const FoldInit<B>);
    init
}

unsafe fn fold_init<B: Clone + 'static>(p: *mut c_void) -> Box<FoldValue<B>> {
    let init = std::sync::Arc::from_raw(p as *const FoldInit<B>);
    if init.tag != std::any::TypeId::of::<B>() {
        morloc_infra_abort("@fold: a batch was put with another accumulator type than its fold's");
    }
    let value = init.value.lock().unwrap_or_else(|p| p.into_inner()).clone();
    Box::new(FoldValue { tag: init.tag, value })
}

struct FoldValues<B: 'static>(Vec<Box<FoldValue<B>>>);

unsafe fn fold_values<B: 'static>(values: *mut *mut c_void, n: usize) -> FoldValues<B> {
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        out.push(fold_value::<B>(*values.add(i)));
    }
    libc::free(values as *mut c_void);
    FoldValues(out)
}

/// fold.md, FOLD-8: the slots, and the side records `replay` steps from
/// init (FOLD-3), combined; an empty fold is its init.
unsafe fn fold_with<B, C, F>(init: &B, combine: C, f: F, replay: impl FnOnce(&SideReader) -> Option<B>) -> B
where
    B: Clone + Send + 'static,
    C: Fn(B, B) -> B,
    F: Invoke1<u64, ()>,
{
    let ctx = std::sync::Arc::into_raw(std::sync::Arc::new(FoldInit {
        tag: std::any::TypeId::of::<B>(),
        value: std::sync::Mutex::new(init.clone()),
    }));
    struct Ctx<B>(*const FoldInit<B>);
    impl<B> Drop for Ctx<B> {
        fn drop(&mut self) {
            drop(unsafe { std::sync::Arc::from_raw(self.0) });
        }
    }
    let _ctx = Ctx(ctx);
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_fold_new(ctx as *mut c_void, fold_fresh::<B>, &mut err);
    check_err(err);
    struct Abandon<B: 'static>(Option<i64>, std::marker::PhantomData<B>);
    impl<B: 'static> Drop for Abandon<B> {
        fn drop(&mut self) {
            if let Some(h) = self.0 {
                let (mut values, mut n) = (std::ptr::null_mut(), 0usize);
                unsafe {
                    mlc_fold_drop(h, &mut values, &mut n);
                    drop(fold_values::<B>(values, n));
                }
            }
        }
    }
    let mut abandon = Abandon::<B>(Some(h), std::marker::PhantomData);
    { let _fork = ForkGuard::new(); f.invoke(&(h as u64)) };
    abandon.0 = None;
    let (mut values, mut n) = (std::ptr::null_mut(), 0usize);
    let r = mlc_fold_take(h, &mut values, &mut n, &mut err);
    let held = fold_values::<B>(values, n);
    check_err(err);
    if r.is_null() {
        failed_without_reason("@fold");
    }
    let side = replay(&SideReader(r));
    let mut acc: Option<B> = None;
    for v in held.0.into_iter().map(|v| v.value).chain(side) {
        acc = Some(match acc {
            Some(a) => { let _fork = ForkGuard::new(); combine(a, v) }
            None => v,
        });
    }
    acc.unwrap_or_else(|| init.clone())
}

pub unsafe fn fold<B, L, S, C, F>(schema: &CSchema, init: &B, step: S, combine: C, f: F) -> B
where
    B: Clone + Send + 'static,
    L: FromVoidstar,
    S: Fn(B, &L) -> B,
    C: Fn(B, B) -> B,
    F: Invoke1<u64, ()>,
{
    fold_with(init, combine, f, |reader| {
        let mut side: Option<B> = None;
        side_each::<L>(schema, reader, |b| {
            let acc = side.take().unwrap_or_else(|| init.clone());
            side = Some({ let _fork = ForkGuard::new(); step(acc, &b) });
        });
        side
    })
}

/// SIDE-10: a schemaless side file holds only poison records.
pub unsafe fn fold_schemaless<B, L, S, C, F>(init: &B, _step: S, combine: C, f: F) -> B
where
    B: Clone + Send + 'static,
    S: Fn(B, &L) -> B,
    C: Fn(B, B) -> B,
    F: Invoke1<u64, ()>,
{
    fold_with(init, combine, f, |reader| {
        let mut err: *mut c_char = std::ptr::null_mut();
        let mut eof: i32 = 0;
        mlc_side_next(reader.0, std::ptr::null(), &mut eof, &mut err);
        check_err(err);
        None
    })
}

/// FOLD-1: step this thread's slot, or hand the batch to `side`.
unsafe fn fold_step<B, L, S>(step: S, h: u64, batch: &L, side: impl FnOnce())
where
    B: Clone + Send + 'static,
    S: Fn(B, &L) -> B,
{
    let mut err: *mut c_char = std::ptr::null_mut();
    let (mut p, mut fresh) = (std::ptr::null_mut(), 0i32);
    let r = mlc_fold_checkout(h as i64, &mut p, &mut fresh, &mut err);
    check_err(err);
    if r == 0 {
        side();
        return;
    }
    struct Failed(Option<i64>);
    impl Drop for Failed {
        fn drop(&mut self) {
            if let Some(h) = self.0 {
                unsafe { mlc_fold_failed(h) };
            }
        }
    }
    let mut failed = Failed(Some(h as i64));
    let v = if fresh != 0 { fold_init::<B>(p) } else { fold_value::<B>(p) };
    let FoldValue { tag, value } = *v;
    let value = { let _fork = ForkGuard::new(); step(value, batch) };
    failed.0 = None;
    let raw = Box::into_raw(Box::new(FoldValue { tag, value }));
    if mlc_fold_store(h as i64, raw as *mut c_void, &mut err) != 0 {
        drop(Box::from_raw(raw));
        check_err(err);
        failed_without_reason("@fold");
    }
}

/// FOLD-1, FOLD-9
pub unsafe fn fold_put<B, L, S>(schema: &CSchema, step: S, h: u64, batch: &L)
where
    B: Clone + Send + 'static,
    L: ToVoidstar,
    S: Fn(B, &L) -> B,
{
    guarded_put(h, || {
        if (h as i64) >= 0 {
            let rc = with_voidstar(batch, schema, |vs, _cs, err| mlc_put_batch(h as i64, vs, err));
            stream_result(rc, std::ptr::null_mut(), "@fold");
        } else {
            fold_step(step, h, batch, || side_put(schema, h, batch));
        }
    })
}

/// SIDE-10: a batch with no wire form poisons the side file.
pub unsafe fn fold_put_schemaless<B, L, S>(step: S, h: u64, batch: &L)
where
    B: Clone + Send + 'static,
    S: Fn(B, &L) -> B,
{
    guarded_put(h, || {
        if (h as i64) >= 0 {
            morloc_throw("@fold: this fold reads its batches from a stream, but its batch type has no wire form in Rust");
        }
        fold_step(step, h, batch, || {
            let mut err: *mut c_char = std::ptr::null_mut();
            mlc_side_put(h as i64, std::ptr::null(), std::ptr::null(), &mut err);
            check_err(err);
        });
    })
}

/// @open (OStream): open a file for writing with the element schema.
pub unsafe fn open_ostream(schema: &CSchema, path: &str) -> u64 {
    let path_c = cstr_arg(path, "@open");
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_open_ostream(schema, path_c.as_ptr(), &mut err);
    handle_or_throw(h, err, "@open")
}

/// @open (IStream): open a file for streamed reading with the element schema.
pub unsafe fn open_istream(schema: &CSchema, path: &str) -> u64 {
    let path_c = cstr_arg(path, "@open");
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_open_istream(schema, path_c.as_ptr(), &mut err);
    handle_or_throw(h, err, "@open")
}

/// A channel for a streamed @parse argument: one handle, written by its
/// producer and read by any pool.
pub unsafe fn open_channel(schema: &CSchema) -> u64 {
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_open_channel(schema, &mut err);
    handle_or_throw(h, err, "@channel")
}

/// Start the producer `f` on the channel as a separate dispatch in its home
/// pool, without waiting for it. The channel travels as the producer's
/// OStream argument, after its captured values.
pub unsafe fn spawn<R>(f: &FnValue1<u64, R>, handle: u64, schema: &CSchema) {
    let (home, mid, mut captured) = require_origin(reify(f));
    captured.push(reify_capture(&handle, schema));
    let ptrs: Vec<*const u8> = captured.iter().map(|c| c.as_ptr()).collect();
    let tmpdir = TMPDIR
        .get()
        .map(|s| s.to_string_lossy().into_owned())
        .unwrap_or_default();
    let sock = cstr_arg(&format!("{}/{}", tmpdir, pool_socket(&home)), "@spawn");
    let mut err: *mut c_char = std::ptr::null_mut();
    mlc_spawn(sock.as_ptr(), mid as u32, ptrs.as_ptr(), ptrs.len(), handle as i64, &mut err);
    if !err.is_null() {
        morloc_infra_abort(cstr_take(err));
    }
}

/// Release a channel; raises the producer's failure, unchanged, if a reader
/// was handed it.
pub unsafe fn settle(handle: u64) {
    let mut err: *mut c_char = std::ptr::null_mut();
    mlc_settle(handle as i64, &mut err);
    if !err.is_null() {
        morloc_throw(cstr_take(err));
    }
}

/// @stdin: open the process stdin as an IStream of the element schema.
pub unsafe fn open_stdin(schema: &CSchema) -> u64 {
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_open_stdin(schema, &mut err);
    handle_or_throw(h, err, "@stdin")
}

/// @stdout: open the process stdout as an OStream of the element schema.
pub unsafe fn open_stdout(schema: &CSchema) -> u64 {
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_open_stdout(schema, &mut err);
    handle_or_throw(h, err, "@stdout")
}

/// @stderr: open the process stderr as an OStream of the element schema.
pub unsafe fn open_stderr(schema: &CSchema) -> u64 {
    let mut err: *mut c_char = std::ptr::null_mut();
    let h = mlc_open_stderr(schema, &mut err);
    handle_or_throw(h, err, "@stderr")
}

/// @ifile_walk: unified IFile pattern walker. `path` encodes the walk-step
/// chain; `args` are the runtime bracket bounds (optional ints, absent slots
/// take the default). `T` is the materialised result type.
pub unsafe fn ifile_walk<T: FromVoidstar>(
    schema: &CSchema,
    handle: u64,
    path: &str,
    args: &[Option<i64>],
) -> T {
    let schema_c: &CSchema = schema;
    let schema: &Schema = CSchema::tree(schema_c);
    let packed: Vec<IFileWalkArg> = args
        .iter()
        .map(|a| IFileWalkArg::opt(*a))
        .collect();
    if T::SEQ && path == ".[:]" && args.len() == 3 && args[2].map_or(true, |step| step == 1) {
        return ifile_slice::<T>(schema, handle, args[0], args[1], "@ifile_walk");
    }
    let path_c = cstr_arg(path, "@ifile_walk");
    let args_ptr = if packed.is_empty() { std::ptr::null() } else { packed.as_ptr() };
    let mut err: *mut c_char = std::ptr::null_mut();
    let voidstar = mlc_ifile_walk(
        handle as i64,
        path_c.as_ptr(),
        args_ptr,
        packed.len() as u64,
        &mut err,
    );
    read_voidstar(voidstar, err, schema, "@ifile_walk")
}

struct Sliced<'a, T> {
    schema: &'a Schema,
    value: Option<T>,
    unwinding: Option<Box<dyn std::any::Any + Send>>,
}

// SLOT-25: a throw in a callback must not unwind through the runtime, so it
// is held and resumed once the runtime has returned.
unsafe extern "C" fn slice_begin<T: FromVoidstar>(c: *mut c_void, n: u64) -> i32 {
    let d = &mut *(c as *mut Sliced<T>);
    match std::panic::catch_unwind(|| match T::seq_with_capacity(n as usize) {
        Some(v) => v,
        None => morloc_throw(format!("@ifile_walk: no memory for a slice of {n} elements")),
    }) {
        Ok(v) => {
            d.value = Some(v);
            0
        }
        Err(p) => {
            d.unwinding = Some(p);
            1
        }
    }
}

unsafe extern "C" fn slice_decode<T: FromVoidstar>(c: *mut c_void, data: *const c_void, space: MorlocSpace) -> i32 {
    let d = &mut *(c as *mut Sliced<T>);
    let schema = d.schema;
    let Some(acc) = d.value.as_mut() else {
        morloc_infra_abort("@ifile_walk: a slice piece came before its length")
    };
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        let _recur = RecurScope::enter(schema);
        T::read_append(acc, schema, data as *const u8, space)
    })) {
        Ok(()) => 0,
        Err(p) => {
            d.unwinding = Some(p);
            1
        }
    }
}

/// `.[start:stop]` of a list-valued IFile, each sub-packet's part read
/// where it lies onto the end of the list (SLOT-25).
unsafe fn ifile_slice<T: FromVoidstar>(schema: &Schema, handle: u64, start: Option<i64>, stop: Option<i64>, what: &str) -> T {
    let arg = |v: Option<i64>| IFileWalkArg { has: v.is_some() as u8, _pad: [0; 7], value: v.unwrap_or(0) };
    let bounds = [arg(start), arg(stop)];
    let mut d = Sliced::<T> { schema, value: None, unwinding: None };
    let mut err: *mut c_char = std::ptr::null_mut();
    let rc = mlc_ifile_slice_with(
        handle as i64,
        bounds.as_ptr(),
        slice_begin::<T>,
        slice_decode::<T>,
        &mut d as *mut Sliced<T> as *mut c_void,
        &mut err,
    );
    if rc < 0 {
        morloc_throw(format!("{what}: {}", reason_or_abort(err, what)));
    }
    if let Some(p) = d.unwinding {
        std::panic::resume_unwind(p);
    }
    match d.value {
        Some(v) if rc == 0 => v,
        _ => failed_without_reason(what),
    }
}

/// String interpolation: alternate `fragments[0], insertions[0], fragments[1],
/// insertions[1], ..., fragments[n]`. `fragments` has exactly one more element
/// than `insertions` (the compiler guarantees this). Mirrors the C++ pool's
/// `interweave_strings`. Both sides are borrowed (`&str`) and appended in place,
/// so no argument is copied before the single sized allocation.
pub fn interweave_strings(fragments: &[&str], insertions: &[&str]) -> String {
    let cap: usize = fragments.iter().map(|s| s.len()).sum::<usize>()
        + insertions.iter().map(|s| s.len()).sum::<usize>();
    let mut out = String::with_capacity(cap);
    for (i, ins) in insertions.iter().enumerate() {
        out.push_str(fragments[i]);
        out.push_str(ins);
    }
    out.push_str(fragments[fragments.len() - 1]);
    out
}

// ---- fail packets (I1: always C-allocated via make_fail_packet) -----------

/// Free a C-allocated error string whose message we intend to ignore.
#[inline]
unsafe fn discard_err(err: *mut c_char) {
    if !err.is_null() {
        libc::free(err as *mut c_void);
    }
}

unsafe fn cstr_take(err: *mut c_char) -> String {
    if err.is_null() {
        return String::new();
    }
    let s = std::ffi::CStr::from_ptr(err).to_string_lossy().into_owned();
    libc::free(err as *mut c_void);
    s
}

unsafe fn throw_from_c(err: *mut c_char, fallback: &str) -> ! {
    morloc_throw(if err.is_null() { fallback.to_string() } else { cstr_take(err) })
}

/// Build a C-allocated fail packet (I1). Used by the generated dispatch guard.
///
/// # Safety
/// Calls into the libmorloc C ABI.
pub unsafe fn fail_packet(msg: &str) -> *mut u8 {
    let c = CString::new(msg).unwrap_or_else(|_| {
        CString::new(msg.replace('\0', "\\0")).expect("every NUL is escaped")
    });
    make_fail_packet(c.as_ptr())
}

// ---------------------------------------------------------------------------
// Dispatch guard (I2): run a manifold body, converting a MorlocThrow or a
// panic in user code to a catchable fail packet (PANIC-6). A panic in this
// runtime's own frames ends the pool before it unwinds here (PANIC-5).
// Generated dispatch arms wrap their body in this.
// ---------------------------------------------------------------------------
pub fn dispatch_guard<F>(f: F) -> *mut u8
where
    F: FnOnce() -> *mut u8 + std::panic::UnwindSafe,
{
    // PANIC-6: libmorloc's hook lets a panic outside this runtime's own
    // frames unwind to here.
    let outer = unsafe { morloc_catch_scope(MORLOC_SCOPE_HOST) };
    // STATE-6
    let saved = frame_enter();
    let outer_reply = REPLY.with(|r| r.replace(std::ptr::null_mut()));
    let result = std::panic::catch_unwind(f);
    let built = REPLY.with(|r| r.replace(outer_reply));
    unsafe { morloc_catch_scope(outer) };
    if result.is_err() && !built.is_null() {
        unsafe { libc::free(built as *mut c_void) };
    }
    match result {
        Ok(p) => {
            if frame_depth() != saved {
                morloc_infra_abort(format!(
                    "frame stack depth {} at the end of a dispatch that began at {saved}",
                    frame_depth()
                ));
            }
            p
        }
        Err(payload) if payload.is::<MorlocPipeClosed>() => {
            frame_restore(saved);
            let msg = CString::new(PIPE_CLOSED_MESSAGE).unwrap();
            unsafe { make_pipe_closed_packet(msg.as_ptr()) }
        }
        Err(payload) => {
            let msg = panic_message(payload.as_ref());
            let full = format!("{}{}", msg, frame_take(saved));
            if payload.is::<MorlocConversionFailure>() {
                note_conversion_failure(&full);
            }
            unsafe { fail_packet(&full) }
        }
    }
}


// ---------------------------------------------------------------------------
// Tests: round-trip the identical walk against a local buffer (buffer-relative
// relptrs via TEST_BASE), so no libmorloc.so / SHM state is required (I: the
// plan's Stage-1 standalone-testability note).
// ---------------------------------------------------------------------------
#[cfg(test)]
mod panic_classifier_tests {
    use super::*;

    include!("panic_probe_user.rs");
    include!("panic_probe_pool.rs");

    const USER: &str = "/home/u/proj/h.rs";
    const POOL: &str = "/pool/src/main.rs";

    fn frame(i: usize, symbol: &str, file: Option<&str>) -> String {
        let mut t = format!("  {i:2}:     0x{i:x} - {symbol}\n");
        if let Some(f) = file {
            let placed = f.rsplitn(3, ':').take(2).all(all_digits) && f.matches(':').count() >= 2;
            let at = if placed { f.to_string() } else { format!("{f}:1:1") };
            t.push_str(&format!("                               at {at}\n"));
        }
        t
    }

    /// A trace in std's full format: the hook's frames (this runtime's
    /// classifier among them unless `untrusted`, plus `above`), the panic
    /// machinery, a panicking std function, then `below`.
    fn trace(above: &[(&str, Option<&str>)], below: &[(&str, Option<&str>)], untrusted: bool) -> String {
        let rt = format!("{}lib.rs", this_crate_dirs()[1]);
        let mut fs: Vec<(String, Option<String>)> = vec![("std[h]::backtrace::Backtrace::force_capture".into(), Some("/rustc/H/library/std/src/backtrace.rs".into()))];
        for (sym, f) in above {
            fs.push((sym.to_string(), f.map(String::from)));
        }
        if !untrusted {
            fs.push(("rustmorloc::panic_is_runtime".into(), Some(rt)));
            fs.push(("pool::__morloc_classify_panic".into(), Some(POOL.into())));
        }
        fs.push(("std[h]::panicking::panic_with_hook".into(), Some("/rustc/H/library/std/src/panicking.rs".into())));
        fs.push(("std[h]::sys::backtrace::__rust_end_short_backtrace".into(), Some("/rustc/H/library/std/src/sys/backtrace.rs".into())));
        fs.push(("core[h]::panicking::panic".into(), Some("/rustc/H/library/core/src/panicking.rs".into())));
        fs.push(("core[h]::iter::adapters::step_by::new".into(), Some("/rustc/H/library/core/src/iter/adapters/step_by.rs".into())));
        for (sym, f) in below {
            fs.push((sym.to_string(), f.map(String::from)));
        }
        fs.iter().enumerate().map(|(i, (sym, f))| frame(i, sym, f.as_deref())).collect()
    }

    fn walk(t: &str) -> bool {
        walk_is_runtime(t, &[POOL], &[USER], &[])
    }

    #[test]
    fn a_source_belongs_to_the_user_the_runtime_or_neither() {
        let user = [USER];
        let pool = ["src/main.rs", POOL];
        let types = format!("{}schema.rs", morloc_runtime_types::panic::source_dirs()[1]);
        assert_eq!(side_of(USER, &pool, &user), Side::User);
        assert_eq!(side_of(POOL, &pool, &user), Side::Runtime);
        assert_eq!(side_of("src/main.rs", &pool, &user), Side::Runtime);
        for d in this_crate_dirs() {
            assert_eq!(side_of(&format!("{d}x.rs"), &pool, &user), Side::Runtime);
        }
        assert_eq!(side_of(&types, &pool, &user), Side::Runtime);
        assert_eq!(side_of("/rustc/H/library/core/src/x.rs", &pool, &user), Side::Neither);
        assert_eq!(side_of("/home/u/.cargo/registry/src/x/arrow/lib.rs", &pool, &user), Side::Neither);
    }

    #[test]
    fn a_file_below_a_user_directory_is_the_users_unless_claimed_or_hidden() {
        let pool = ["/home/u/proj/b/pools/rust/src/main.rs"];
        let user = [USER, "/home/u/proj/", "/home/u/"];
        assert_eq!(side_of("/home/u/proj/sub/helper.rs", &pool, &user), Side::User);
        assert_eq!(side_of(pool[0], &pool, &user), Side::Runtime);
        assert_eq!(side_of("/home/u/.cargo/registry/src/x/arrow/lib.rs", &pool, &user), Side::Neither);
        assert_eq!(side_of("/home/u/projx/a.rs", &pool, &["/home/u/proj/"]), Side::Neither);
        for d in this_crate_dirs().iter() {
            assert_eq!(side_of(&format!("{d}x.rs"), &pool, &["/"]), Side::Runtime);
        }
        assert_eq!(side_of("/home/u/proj/sub/./b.rs", &pool, &user), Side::User);
        assert_eq!(side_of("/home/u/proj/sub/../c.rs", &pool, &["/home/u/proj/sub/"]), Side::Neither);
        assert_eq!(side_of("/home/u/proj/sub/../c.rs", &pool, &["/home/u/proj/"]), Side::User);
        assert_eq!(side_of("/rustc/H/library/core/src/x.rs", &pool, &["/"]), Side::Neither);
        assert_eq!(side_of("/usr/local/cargo/registry/src/x/arrow/lib.rs", &pool, &["/usr/"]), Side::Neither);
    }

    #[test]
    fn a_runtime_crates_frame_is_the_runtimes_from_any_file() {
        assert!(runtime_symbol("morloc_runtime[1a2b]::fold::checkout"));
        assert!(runtime_symbol("<rustmorloc::X as core::ops::Drop>::drop"));
        assert!(!runtime_symbol("morloc_runtimex::f"));
        assert!(!runtime_symbol("pool_ab12::m1"));
        let t = trace(&[], &[("morloc_runtime[h]::fold::checkout", Some("/elsewhere/fold.rs")), ("u", Some(USER))], false);
        assert!(walk_is_runtime(&t, &[POOL], &[USER, "/"], &[]));
    }

    #[test]
    fn a_location_names_its_line_with_or_without_a_column() {
        assert_eq!(split_location("/x/src/main.rs:120:5"), ("/x/src/main.rs", Some(120), Some(5)));
        assert_eq!(split_location("/x/src/main.rs:120"), ("/x/src/main.rs", Some(120), None));
        assert_eq!(split_location("C:/a:b/main.rs:7:1"), ("C:/a:b/main.rs", Some(7), Some(1)));
        assert_eq!(split_location("/x/src/main.rs"), ("/x/src/main.rs", None, None));
    }

    #[test]
    fn a_frame_at_a_registered_call_of_the_generated_source_is_the_users() {
        let at = format!("{POOL}:7:13");
        let t = trace(&[], &[("dep::f", Some("/elsewhere/dep.rs")), ("pool::m1", Some(&at))], false);
        assert!(!walk_is_runtime(&t, &[POOL], &[USER], &[(7, 13)]));
        assert!(walk_is_runtime(&t, &[POOL], &[USER], &[(7, 14)]));
        assert!(walk_is_runtime(&t, &[POOL], &[USER], &[(8, 13)]));
    }

    #[test]
    fn a_function_value_frame_forwards_to_its_caller() {
        let fv = format!("{}fv.rs", this_crate_dirs()[1]);
        let call = format!("{POOL}:7:20");
        let closure = ("rustmorloc::fv::crossing1::{{closure}}", Some(fv.as_str()));
        let inlined = ("{{closure}}<i64, i64>", Some(fv.as_str()));
        let nested = ("rustmorloc::fv::staged2::<i64, i64, i64>::{{closure}}::{{closure}}", Some(fv.as_str()));
        let callback = ("<alloc::sync::Arc<dyn Fn(&i64) -> i64> as rustmorloc::fv::IntoCallback1<i64, i64>>::into_callback::{{closure}}", Some(fv.as_str()));
        for frame in [closure, inlined, nested, callback] {
            let t = trace(&[], &[("dep::f", Some("/elsewhere/dep.rs")), frame, ("pool::m1", Some(&call))], false);
            assert!(!walk_is_runtime(&t, &[POOL], &[USER], &[(7, 20)]), "{}", frame.0);
            assert!(walk_is_runtime(&t, &[POOL], &[USER], &[]));
        }
        let rt = format!("{}lib.rs", this_crate_dirs()[1]);
        let t = trace(&[], &[("dep::f", Some("/elsewhere/dep.rs")), ("rustmorloc::x", Some(rt.as_str())), ("pool::m1", Some(&call))], false);
        assert!(walk_is_runtime(&t, &[POOL], &[USER], &[(7, 20)]));
        let generated = format!("{POOL}:3:5");
        let t = trace(&[], &[("pool::m1::{{closure}}", Some(&generated)), closure, ("pool::m1", Some(&call))], false);
        assert!(walk_is_runtime(&t, &[POOL], &[USER], &[(7, 20)]));
        for registry in [
            "rustmorloc::fv::apply1_2",
            "rustmorloc::fv::reify_env::{{closure}}",
            "<pool::m5::{{closure}} as rustmorloc::fv::Invoke0<i64>>::invoke",
            "rustmorloc::fv::registered::<(i64,), rustmorloc::fv::crossing1::{closure#0}>",
        ] {
            let t = trace(&[], &[("dep::f", Some("/elsewhere/dep.rs")), (registry, Some(fv.as_str())), ("pool::m1", Some(&call))], false);
            assert!(walk_is_runtime(&t, &[POOL], &[USER], &[(7, 20)]), "{registry}");
        }
    }

    #[test]
    fn the_first_user_or_runtime_frame_below_the_panic_decides() {
        assert!(!walk(&trace(&[], &[("h::f", Some(USER)), ("pool::m1", Some(POOL))], false)));
        assert!(walk(&trace(&[], &[("pool::m1", Some(POOL)), ("h::f", Some(USER))], false)));
        assert!(!walk(&trace(&[], &[("dep::g", Some("/reg/dep/lib.rs")), ("h::f", Some(USER))], false)));
        let rt = format!("{}x.rs", this_crate_dirs()[1]);
        assert!(walk(&trace(&[], &[("arrow::a", Some("/reg/arrow/lib.rs")), ("rustmorloc::x", Some(&rt)), ("h::f", Some(USER))], false)));
    }

    #[test]
    fn frames_above_the_panic_machinery_do_not_decide() {
        assert!(walk(&trace(&[("h::hooked", Some(USER))], &[("pool::m1", Some(POOL))], false)));
    }

    #[test]
    fn the_catch_below_the_panicking_code_is_not_the_panic_machinery() {
        let catch = ("std[h]::panicking::catch_unwind::do_call", Some("/rustc/H/library/std/src/panicking.rs"));
        assert!(!walk(&trace(&[], &[("h::f", Some(USER)), catch, ("pool::dispatch", Some(POOL))], false)));
    }

    #[test]
    fn an_untrusted_trace_is_the_runtimes() {
        assert!(walk(&trace(&[], &[("h::f", Some(USER))], true)));
    }

    #[test]
    fn a_trace_without_the_pools_classifier_frame_is_untrusted() {
        let rt = format!("{}lib.rs", this_crate_dirs()[1]);
        let t = trace(&[("rustmorloc::panic_is_runtime", Some(&rt))], &[("h::f", Some(USER))], true);
        assert!(walk(&t));
    }

    #[test]
    fn an_unresolved_frame_of_unknown_code_is_the_runtimes() {
        assert!(walk(&trace(&[], &[("glue::unresolved", None), ("h::f", Some(USER))], false)));
        assert!(!walk(&trace(&[], &[("core[h]::option::unwrap", None), ("h::f", Some(USER))], false)));
    }

    #[test]
    fn a_trace_without_files_is_the_runtimes() {
        assert!(walk("   0: 0x1 - hook\n   1: 0x2 - core::panicking::panic\n   2: 0x3 - main\n"));
    }

    const CHILD_ENV: &str = morloc_runtime_types::env::TEST_CHILD.name;

    fn verdict_of_child(name: &str) -> i32 {
        verdict_of_child_in(name, std::env::current_dir().unwrap())
    }

    fn verdict_of_child_in(name: &str, dir: impl AsRef<std::path::Path>) -> i32 {
        std::process::Command::new(std::env::current_exe().unwrap())
            .current_dir(dir)
            .args([&format!("panic_classifier_tests::{name}"), "--exact", "--ignored", "--test-threads=1"])
            .env(CHILD_ENV, module_path!())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status()
            .unwrap()
            .code()
            .unwrap_or(-1)
    }

    fn classify_in_child(work: impl FnOnce()) {
        if std::env::var_os(CHILD_ENV).is_none() {
            return;
        }
        register_pool_files(&[POOL_FILE, POOL_FILE_ABS], &[USER_FILE, USER_FILE_ABS], &[]);
        std::panic::set_hook(Box::new(|info| {
            let file = info.location().map(|l| l.file()).unwrap_or("");
            let runtime = probe_classify_panic(file.as_ptr(), file.len());
            unsafe { libc::_exit(if runtime { 11 } else { 10 }) };
        }));
        work();
        unsafe { libc::_exit(3) };
    }

    #[test]
    fn a_std_panic_raised_for_user_code_is_the_users() {
        assert_eq!(verdict_of_child("child_user_steps"), 10);
    }

    #[test]
    fn a_classification_does_not_depend_on_the_working_directory() {
        assert_eq!(verdict_of_child_in("child_user_steps", env!("CARGO_MANIFEST_DIR")), 10);
        assert_eq!(verdict_of_child_in("child_user_steps", "/"), 10);
    }

    #[test]
    #[ignore]
    fn child_user_steps() {
        classify_in_child(|| { user_steps(0); });
    }

    #[test]
    fn a_std_panic_raised_by_runtime_code_inside_a_user_generic_is_the_runtimes() {
        assert_eq!(verdict_of_child("child_runtime_steps_in_user_generic"), 11);
    }

    #[test]
    #[ignore]
    fn child_runtime_steps_in_user_generic() {
        classify_in_child(|| { user_apply(|| (0..10).step_by(std::hint::black_box(0)).count()); });
    }

    #[test]
    fn a_panic_at_a_user_line_is_the_users() {
        assert_eq!(verdict_of_child("child_user_index"), 10);
    }

    #[test]
    #[ignore]
    fn child_user_index() {
        classify_in_child(|| { user_index(&[1], std::hint::black_box(5)); });
    }
}

#[cfg(test)]
mod copy_tests {
    use super::*;
    use std::sync::Arc;

    struct NotClone(i64);

    #[test]
    fn a_shared_payload_of_a_clone_type_is_copied() {
        #[allow(unused_imports)]
        use super::{MlcCopyClone, MlcCopyFail};
        let held = vec![1i64, 2];
        let copy: Vec<i64> = (&MlcCopy(&held)).mlc_copy();
        assert_eq!(copy, held);
    }

    #[test]
    fn a_shared_payload_of_a_type_that_is_not_clone_fails_the_call() {
        #[allow(unused_imports)]
        use super::{MlcCopyClone, MlcCopyFail};
        let held = NotClone(3);
        let r = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _: NotClone = (&MlcCopy(&held)).mlc_copy();
        }));
        let payload = r.expect_err("copying a value that is not Clone must fail");
        assert!(payload.downcast_ref::<MorlocThrow>().is_some(), "the failure is a morloc throw");
        assert_eq!(held.0, 3);
    }

    #[test]
    fn taking_a_shared_payload_that_is_not_clone_fails_the_call() {
        let a: Arc<NotClone> = Arc::new(NotClone(7));
        let keep = Arc::clone(&a);
        let r = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            a.take_with(|x| x.0, |x| crate::mlc_copy!(*x).0)
        }));
        assert!(r.expect_err("a shared payload cannot be taken").downcast_ref::<MorlocThrow>().is_some());
        assert_eq!(keep.0, 7);
    }

    #[test]
    fn a_unique_payload_that_is_not_clone_is_moved_out() {
        #[allow(unused_imports)]
        use super::{MlcCopyClone, MlcCopyFail};
        let a: Arc<NotClone> = Arc::new(NotClone(7));
        let v = a.take_with(|x| x.0, |x| (&MlcCopy(x)).mlc_copy().0);
        assert_eq!(v, 7);
    }
}

#[cfg(test)]
mod user_field_tests {
    use super::*;
    use std::sync::Arc;

    // Not Clone: plain and Box fields never need it.
    #[derive(Debug, PartialEq)]
    struct Once(i64);

    #[test]
    fn plain_box_and_arc_fields_hold_morloc_values() {
        let p: Once = MlcField::<Once>::from_field(Once(3));
        let mut b: Box<Once> = MlcField::<Once>::from_field(Once(4));
        let a: Arc<Once> = MlcField::<Once>::from_field(Once(5));
        assert_eq!(MlcView::<Once>::field(&p).0 + MlcView::<Once>::field(&b).0 + MlcView::<Once>::field(&a).0, 12);
        assert!(std::ptr::eq(MlcView::<Once>::field(&a), &*a));
        MlcFieldMut::<Once>::field_mut(&mut b, |_| unreachable!()).0 = 6;
        assert_eq!(MlcField::<Once>::unfield(b, |_| unreachable!()), Once(6));
        assert_eq!(MlcField::<Once>::unfield(p, |_| unreachable!()), Once(3));
        assert_eq!(MlcField::<Once>::unfield(a, |_| unreachable!()), Once(5));
    }

    #[test]
    fn an_arc_field_is_taken_when_unique_and_copied_when_shared() {
        let a: Arc<String> = MlcField::<String>::from_field("x".to_string());
        let keep = Arc::clone(&a);
        let a = MlcField::<String>::try_unfield(a).unwrap_err();
        assert_eq!(MlcField::<String>::unfield(a, String::clone), "x");
        assert_eq!(Arc::strong_count(&keep), 1);
        let mut other = Arc::clone(&keep);
        MlcFieldMut::<String>::field_mut(&mut other, String::clone).push('y');
        assert_eq!((keep.as_str(), other.as_str()), ("x", "xy"));
        assert_eq!(MlcField::<String>::unfield(keep, |_| unreachable!()), "x");
    }

    #[test]
    fn an_optional_field_is_lent_unless_a_pointer_holds_its_value() {
        let p: Option<Once> = MlcField::<Option<Once>>::from_field(Some(Once(1)));
        assert!(std::ptr::eq(MlcView::<Option<Once>>::field(&p), &p));
        let b: Option<Box<i64>> = MlcField::<Option<i64>>::from_field(Some(7));
        let a: Option<Arc<i64>> = MlcField::<Option<i64>>::from_field(None);
        assert_eq!(*MlcView::<Option<i64>>::field(&b), Some(7));
        assert_eq!(MlcView::<Option<i64>>::mlc_copied(&a), None);
        assert_eq!(MlcField::<Option<i64>>::unfield(b, |_| unreachable!()), Some(7));
        assert!(std::ptr::eq(held_field::<Option<i64>, _>(&a), &a));
        let once: Option<Arc<Once>> = MlcField::<Option<Once>>::from_field(Some(Once(2)));
        assert_eq!(MlcField::<Option<Once>>::unfield(once, |_| unreachable!()), Some(Once(2)));
        let own: Option<Arc<i64>> = MlcField::<Option<Box<i64>>>::from_field(Some(Box::new(8)));
        assert_eq!(MlcView::<Option<Box<i64>>>::mlc_copied(&own), Some(Box::new(8)));
    }
}

#[cfg(test)]
mod runtime_failure_tests {
    use super::*;
    use morloc_runtime_types::panic::PANIC_EXIT_STATUS;
    use morloc_runtime_types::schema::parse_schema;

    const CHILD_ENV: &str = morloc_runtime_types::env::TEST_CHILD.name;

    fn status_of_child(name: &str) -> i32 {
        std::process::Command::new(std::env::current_exe().unwrap())
            .args([&format!("runtime_failure_tests::{name}"), "--exact", "--ignored", "--test-threads=1"])
            .env(CHILD_ENV, module_path!())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status()
            .unwrap()
            .code()
            .unwrap_or(-1)
    }

    fn in_child(work: impl FnOnce()) {
        if std::env::var_os(CHILD_ENV).is_none() {
            return;
        }
        work();
        unsafe { libc::_exit(3) };
    }

    fn reason(text: &str) -> *mut c_char {
        let c = CString::new(text).unwrap();
        unsafe { libc::strdup(c.as_ptr()) }
    }

    #[test]
    fn a_runtime_value_failure_without_a_reason_ends_the_pool() {
        assert_eq!(status_of_child("child_reads_a_null_value_without_a_reason"), PANIC_EXIT_STATUS);
    }

    #[test]
    #[ignore]
    fn child_reads_a_null_value_without_a_reason() {
        in_child(|| {
            let schema = parse_schema("as").unwrap();
            let _: Vec<String> = unsafe { read_voidstar(std::ptr::null_mut(), std::ptr::null_mut(), &schema, "@load") };
        });
    }

    #[test]
    fn a_runtime_handle_failure_without_a_reason_ends_the_pool() {
        assert_eq!(status_of_child("child_gets_a_bad_handle_without_a_reason"), PANIC_EXIT_STATUS);
    }

    #[test]
    #[ignore]
    fn child_gets_a_bad_handle_without_a_reason() {
        in_child(|| {
            unsafe { handle_or_throw(-1, std::ptr::null_mut(), "@open") };
        });
    }

    #[test]
    fn a_region_outside_a_runtime_built_value_ends_the_pool() {
        assert_eq!(status_of_child("child_reads_past_a_runtime_built_value"), PANIC_EXIT_STATUS);
    }

    #[test]
    #[ignore]
    fn child_reads_past_a_runtime_built_value() {
        in_child(|| {
            let buf = [0u8; 8];
            let _built = RuntimeValueRead::enter();
            unsafe { resolve(0, 64, MorlocSpace::payload(buf.as_ptr(), buf.len())) };
        });
    }

    #[test]
    fn a_region_outside_an_input_value_is_a_catchable_error() {
        let buf = [0u8; 8];
        let caught = std::panic::catch_unwind(|| unsafe { resolve(0, 64, MorlocSpace::payload(buf.as_ptr(), buf.len())) });
        assert!(panic_message(caught.unwrap_err().as_ref()).contains("runs past"));
    }

    #[test]
    fn the_pools_own_hook_ends_the_process_on_a_panic_outside_a_catch() {
        assert_eq!(status_of_child("child_panics_under_the_pools_hook"), PANIC_EXIT_STATUS);
    }

    #[test]
    #[ignore]
    fn child_panics_under_the_pools_hook() {
        in_child(|| {
            install_panic_hook();
            let _ = std::panic::catch_unwind(|| interweave_strings(&[], &["x"]));
        });
    }

    #[test]
    fn the_pools_own_hook_lets_a_panic_in_a_host_scope_unwind() {
        assert_eq!(status_of_child("child_panics_in_a_host_scope_under_the_pools_hook"), 42);
    }

    #[test]
    #[ignore]
    fn child_panics_in_a_host_scope_under_the_pools_hook() {
        in_child(|| {
            install_panic_hook();
            let outer = unsafe { morloc_catch_scope(MORLOC_SCOPE_HOST) };
            let caught = std::panic::catch_unwind(|| panic!("user")).is_err();
            unsafe { morloc_catch_scope(outer) };
            if caught {
                unsafe { libc::_exit(42) };
            }
        });
    }

    #[test]
    fn a_runtime_failure_with_a_reason_is_a_catchable_error() {
        let schema = parse_schema("as").unwrap();
        let caught = std::panic::catch_unwind(|| {
            let _: Vec<String> = unsafe { read_voidstar(std::ptr::null_mut(), reason("no such file"), &schema, "@load") };
        })
        .unwrap_err();
        assert_eq!(panic_message(caught.as_ref()), "@load: no such file");
    }

    #[test]
    fn a_closed_pipe_passes_through_try() {
        let escaped = std::panic::catch_unwind(|| {
            mlc_try(|| -> i64 { pipe_closed() }, |_| "ok".to_string(), |e| format!("caught {e}"))
        })
        .unwrap_err();
        assert!(escaped.is::<MorlocPipeClosed>());
    }

    #[test]
    fn a_closed_pipe_fails_the_call_with_its_own_message() {
        let packet = dispatch_guard(|| -> *mut u8 { pipe_closed() });
        let mut err: *mut c_char = std::ptr::null_mut();
        let msg = unsafe { get_morloc_data_packet_error_message(packet, &mut err) };
        assert!(err.is_null());
        assert_eq!(unsafe { cstr_take(msg) }, PIPE_CLOSED_MESSAGE);
        assert!(unsafe { morloc_packet_is_pipe_closed(packet) });
        unsafe { libc::free(packet as *mut c_void) };
    }

    #[test]
    fn a_reply_built_before_the_manifold_unwinds_is_released_by_the_dispatch() {
        struct PanicsOnDrop;
        impl Drop for PanicsOnDrop {
            fn drop(&mut self) {
                panic!("drop");
            }
        }
        let outer = 0x10 as *mut u8;
        REPLY.with(|r| r.set(outer));
        let packet = dispatch_guard(|| -> *mut u8 {
            let _d = PanicsOnDrop;
            let msg = CString::new("built").unwrap();
            let p = unsafe { make_fail_packet(msg.as_ptr()) };
            REPLY.with(|r| r.set(p));
            p
        });
        assert_eq!(REPLY.with(|r| r.replace(std::ptr::null_mut())), outer);
        unsafe { libc::free(packet as *mut c_void) };
    }

    #[test]
    fn a_failed_conversion_passes_try_and_closures_and_fails_the_call_with_its_message() {
        let packet = dispatch_guard(|| -> *mut u8 {
            mlc_try(
                || {
                    match std::panic::catch_unwind(|| cross(|n: i64| -> i64 { if n > 0 { morloc_throw("too big") } else { n } }, 1)) {
                        Ok(_) => (),
                        Err(p) => closure_rethrow(frame_depth(), p),
                    }
                },
                |_| std::ptr::null_mut(),
                |_| std::ptr::null_mut(),
            )
        });
        let mut err: *mut c_char = std::ptr::null_mut();
        let msg = unsafe { get_morloc_data_packet_error_message(packet, &mut err) };
        assert!(err.is_null());
        assert_eq!(unsafe { cstr_take(msg) }, "too big");
        unsafe { libc::free(packet as *mut c_void) };
    }

    #[test]
    fn the_failure_of_a_value_is_not_its_conversions() {
        let caught = mlc_try(
            || cross(|n: i64| n, morloc_throw_as::<i64>("made")),
            |_| String::new(),
            |e| e,
        );
        assert_eq!(caught, "made");
    }

    #[test]
    fn a_callee_whose_pipe_closed_ends_the_callers_call_past_try() {
        let msg = CString::new("closed downstream").unwrap();
        let packet = unsafe { make_pipe_closed_packet(msg.as_ptr()) };
        let escaped = std::panic::catch_unwind(|| {
            mlc_try(|| -> usize { (unsafe { finalize_call_result(packet) }) as usize }, |_| 0, |_| 1)
        })
        .unwrap_err();
        assert!(escaped.is::<MorlocPipeClosed>());
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use morloc_runtime_types::schema::parse_schema;

    fn wire_of<T: View>(schema: &str, bytes: &[u8]) -> Option<(*const T::Elem, usize)> {
        let schema = parse_schema(schema).expect("parse schema");
        unsafe { T::view(&schema, bytes.as_ptr(), MorlocSpace::payload(bytes.as_ptr(), bytes.len())) }
    }

    /// An array header and its data, `pad` bytes past the header.
    fn array_bytes(n: usize, data: &[u8], pad: usize) -> Vec<u8> {
        let mut v = n.to_ne_bytes().to_vec();
        v.extend((16 + pad as i64).to_ne_bytes());
        v.resize(16 + pad, 0);
        v.extend(data);
        v
    }

    #[test]
    fn a_view_is_the_wire_bytes_and_only_when_they_are_a_value() {
        let text = array_bytes(3, b"abc", 0);
        assert_eq!(wire_of::<String>("s", &text), Some((text[16..].as_ptr(), 3)));
        assert!(wire_of::<String>("s", &array_bytes(2, &[0xff, 0x61], 0)).is_none());
        assert_eq!(wire_of::<Vec<u8>>("au1", &text), Some((text[16..].as_ptr(), 3)));
        // another width, and Int, whose wire form is not an i64
        assert!(wire_of::<Vec<i64>>("ai4", &array_bytes(2, &[0; 8], 0)).is_none());
        assert!(wire_of::<Vec<i64>>("aj", &array_bytes(1, &[0; 16], 0)).is_none());
    }

    #[test]
    fn a_misaligned_array_has_no_view() {
        let hits = (0..8).filter(|&pad| wire_of::<Vec<i64>>("ai8", &array_bytes(2, &[0; 16], pad)).is_some());
        assert_eq!(hits.count(), 1);
    }

    #[test]
    fn a_wire_argument_goes_to_every_form_of_parameter() {
        fn wire<T: View>(view: &[T::Elem]) -> Wire<T> {
            Wire { view: Some((view.as_ptr(), view.len())), value: std::sync::OnceLock::new(), held: None, forks: FORK_COUNT.load(std::sync::atomic::Ordering::Relaxed) }
        }
        fn slice(xs: &[i64]) -> *const i64 { xs.as_ptr() }
        fn vec(xs: Vec<i64>) -> *const i64 { assert_eq!(xs, [1, 2]); xs.as_ptr() }
        fn text(s: &str) -> *const u8 { s.as_ptr() }
        fn string(s: String) -> usize { s.len() }
        fn string_ref(s: &String) -> *const u8 { s.as_ptr() }
        let xs = [1i64, 2];
        let w = wire::<Vec<i64>>(&xs);
        assert_eq!(slice(lend_list(&w)), xs.as_ptr());
        assert_ne!(vec(lend_list(&w)), xs.as_ptr());
        assert_eq!(slice(give_list(&mut Some(w))), xs.as_ptr());
        assert_ne!(vec(give_list(&mut Some(wire::<Vec<i64>>(&xs)))), xs.as_ptr());
        let s = b"abc";
        let w = wire::<String>(s);
        assert_eq!(text(lend(&w)), s.as_ptr());
        let decoded = string_ref(lend(&w));
        assert_eq!(string_ref(lend(&w)), decoded);
        assert_eq!(string(lend(&w)), 3);
        let kept: String = give(&mut Some(w));
        assert_eq!(kept.as_ptr(), decoded);
    }

    /// A u64 above i64::MAX has no inline Int form; it is refused rather
    /// than wrapped negative.
    #[test]
    fn a_u64_too_large_for_an_inline_int_is_refused() {
        let schema = parse_schema("j").expect("parse schema");
        let mut slot = [0u8; 16];
        let mut cursor = slot.as_mut_ptr();
        let dest = slot.as_mut_ptr();
        unsafe { (i64::MAX as u64).write(dest, &mut cursor, &schema) };
        assert_eq!(i64::from_le_bytes(slot[8..16].try_into().unwrap()), i64::MAX);
        let big = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe {
            let mut cursor = slot.as_mut_ptr();
            (i64::MAX as u64 + 1).write(dest, &mut cursor, &schema)
        }));
        assert!(big.is_err(), "u64 2^63 was written as an inline Int");
    }

    /// Write `value` as `schema_str` into a zeroed 16-byte slot guarded by
    /// sentinel bytes; returns the slot or the thrown message.
    unsafe fn write_slot<T: ToVoidstar>(schema_str: &str, value: T) -> Result<[u8; 32], String> {
        let schema = parse_schema(schema_str).expect("parse schema");
        let mut buf = [0xAAu8; 32];
        let dest = buf.as_mut_ptr().add(8);
        std::ptr::write_bytes(dest, 0, schema.width);
        let mut cursor = dest.add(schema.width);
        let r = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            value.write(dest, &mut cursor, &schema);
        }));
        match r {
            Ok(()) => Ok(buf),
            Err(e) => Err(e.downcast_ref::<MorlocThrow>().map(|t| t.0.clone()).unwrap_or_default()),
        }
    }

    /// An integer written at a narrower schema writes exactly that width,
    /// and a value that does not fit is an error, not a truncation or an
    /// overwrite of the next slot.
    #[test]
    fn integer_writes_respect_schema_width() {
        unsafe {
            // -2 has every high byte set, so a write wider than the slot shows.
            let buf = write_slot("i1", -2i64).unwrap();
            assert_eq!(buf[8], 0xFE);
            assert!(buf[9..].iter().all(|&b| b == 0xAA), "wrote past a 1-byte slot");
            assert!(write_slot("u1", 300i64).is_err(), "300 fit in a u8");
            assert!(write_slot("u2", -1i32).is_err(), "-1 fit in a u16");
            assert!(write_slot("f8", 3i64).is_err(), "an int wrote a float's bits");
            let buf = write_slot("u8", 7u8).unwrap();
            assert_eq!(u64::from_le_bytes(buf[8..16].try_into().unwrap()), 7);
        }
    }

    /// A float is written at the schema's own width, and not at all into a
    /// slot that does not hold a float.
    #[test]
    fn float_writes_respect_schema_width() {
        unsafe {
            let buf = write_slot("f4", 1.5f64).unwrap();
            assert_eq!(f32::from_le_bytes(buf[8..12].try_into().unwrap()), 1.5);
            assert!(buf[12..].iter().all(|&b| b == 0xAA), "wrote past a 4-byte slot");
            let buf = write_slot("f8", 2.25f32).unwrap();
            assert_eq!(f64::from_le_bytes(buf[8..16].try_into().unwrap()), 2.25);
            assert!(write_slot("i8", 1.0f64).is_err(), "a float wrote an int's bits");
        }
        let s = parse_schema("i8").unwrap();
        let bytes = 7i64.to_le_bytes();
        let r = std::panic::catch_unwind(|| unsafe { <f64 as FromVoidstar>::read(&s, bytes.as_ptr(), MorlocSpace::SHM) });
        assert!(r.is_err(), "an f64 read an int's bits");
    }

    /// Reading an integer from a slot that does not hold one is an error.
    #[test]
    fn integer_reads_reject_non_integer_slots() {
        let f = parse_schema("f8").unwrap();
        let bytes = 1.5f64.to_le_bytes();
        let r = std::panic::catch_unwind(|| unsafe { <i64 as FromVoidstar>::read(&f, bytes.as_ptr(), MorlocSpace::SHM) });
        assert!(r.is_err(), "an i64 read a float's bits");
        let s = parse_schema("i1").unwrap();
        let v = unsafe { <i64 as FromVoidstar>::read(&s, [0xFFu8].as_ptr(), MorlocSpace::SHM) };
        assert_eq!(v, -1);
    }

    /// Serialize `value` into a fresh buffer and read it back, exercising the
    /// same shm_size/write/read the production pool uses.
    unsafe fn roundtrip<T: ToVoidstar + FromVoidstar>(schema_str: &str, value: &T) -> T {
        let schema = parse_schema(schema_str).expect("parse schema");
        let _recur = RecurScope::enter(&schema);
        let total = value.shm_size(&schema).max(1);
        let mut buf = vec![0u8; total + 64]; // slack for alignment bumps
        let base = buf.as_mut_ptr();
        TEST_BASE.with(|b| b.set(Some(base as usize)));
        let mut cursor = base.add(schema.width);
        value.write(base, &mut cursor, &schema);
        let out = <T as FromVoidstar>::read(&schema, base, MorlocSpace::payload(base, buf.len()));
        TEST_BASE.with(|b| b.set(None));
        out
    }

    /// `value` written as `schema_str` into a buffer of its own, relptrs
    /// relative to its start.
    unsafe fn piece_bytes<T: ToVoidstar>(schema: &Schema, value: &T) -> Vec<u8> {
        let _recur = RecurScope::enter(schema);
        let mut buf = vec![0u8; value.shm_size(schema).max(1) + 64];
        let base = buf.as_mut_ptr();
        TEST_BASE.with(|b| b.set(Some(base as usize)));
        let mut cursor = base.add(schema.width);
        value.write(base, &mut cursor, schema);
        TEST_BASE.with(|b| b.set(None));
        buf
    }

    /// SLOT-25: the pieces of an in-place slice, each in a space of its
    /// own, read onto the end of one list, which `on_begin` sized.
    #[test]
    fn slice_pieces_read_onto_one_list() {
        unsafe fn pieces<T: ToVoidstar + FromVoidstar + PartialEq + std::fmt::Debug + Clone>(schema_str: &str, parts: &[Vec<T>]) {
            let schema = parse_schema(schema_str).unwrap();
            let total: usize = parts.iter().map(|p| p.len()).sum();
            let mut d = Sliced::<Vec<T>> { schema: &schema, value: None, unwinding: None };
            let ctx = &mut d as *mut Sliced<Vec<T>> as *mut c_void;
            assert_eq!(slice_begin::<Vec<T>>(ctx, total as u64), 0);
            assert!(d.value.as_ref().unwrap().capacity() >= total);
            for p in parts {
                let mut bytes = piece_bytes(&schema, p);
                let space = MorlocSpace::payload(bytes.as_mut_ptr(), bytes.len());
                assert_eq!(slice_decode::<Vec<T>>(ctx, bytes.as_ptr() as *const c_void, space), 0);
            }
            let want: Vec<T> = parts.iter().flatten().cloned().collect();
            assert_eq!(d.value.unwrap(), want, "{schema_str}");
        }
        unsafe {
            pieces::<f64>("af8", &[vec![1.5, 2.5], vec![], vec![3.5], vec![4.5, 5.5, 6.5]]);
            pieces::<String>("as", &[vec!["a".into(), "".into()], vec!["bcd".into()], vec!["e".into()]]);
            pieces::<(String, Vec<i64>)>("at2sai8", &[vec![("x".into(), vec![1, 2])], vec![("yy".into(), vec![]), ("z".into(), vec![3])]]);
        }
    }

    /// SLOT-25: a piece that fails to read is held as an unwinding, not
    /// thrown through the runtime, and fails the callback.
    #[test]
    fn a_slice_piece_that_fails_is_held_for_after_the_runtime() {
        let schema = parse_schema("af8").unwrap();
        let mut d = Sliced::<Vec<f64>> { schema: &schema, value: None, unwinding: None };
        let ctx = &mut d as *mut Sliced<Vec<f64>> as *mut c_void;
        unsafe {
            assert_eq!(slice_begin::<Vec<f64>>(ctx, 3), 0);
            let mut good = piece_bytes(&schema, &vec![1.0f64]);
            let space = MorlocSpace::payload(good.as_mut_ptr(), good.len());
            assert_eq!(slice_decode::<Vec<f64>>(ctx, good.as_ptr() as *const c_void, space), 0);
            let mut bad = piece_bytes(&schema, &vec![2.0f64, 3.0]);
            bad[0..8].copy_from_slice(&1000usize.to_le_bytes());
            let space = MorlocSpace::payload(bad.as_mut_ptr(), bad.len());
            assert_eq!(slice_decode::<Vec<f64>>(ctx, bad.as_ptr() as *const c_void, space), 1);
        }
        let held = d.unwinding.take().expect("the failure was not held");
        assert!(held.downcast_ref::<MorlocThrow>().is_some_and(|t| t.0.contains("runs past")), "not the read's throw");
    }

    /// A list type is read by slices; any other type keeps the copying walk.
    #[test]
    fn only_list_types_are_read_by_slices() {
        assert!(<Vec<f64> as FromVoidstar>::SEQ);
        assert!(<std::collections::VecDeque<String> as FromVoidstar>::SEQ);
        assert!(!<f64 as FromVoidstar>::SEQ);
        assert!(!<String as FromVoidstar>::SEQ);
        assert!(!<(i64, f64) as FromVoidstar>::SEQ);
    }

    /// Lay a flattened voidstar into a packet body and read it back through
    /// `get_value`, which is what a pool actually calls. `roundtrip` covers
    /// the walk; this covers the decision to walk in place, including the
    /// header fields that decide it.
    unsafe fn inline_packet_roundtrip<T: ToVoidstar + FromVoidstar>(
        schema_str: &str,
        value: &T,
        compression: u8,
    ) -> T {
        let schema_c = ParsedSchema::parse(schema_str).expect("parse schema");
        let schema = CSchema::tree(&*schema_c).clone();
        let body = {
            let _recur = RecurScope::enter(&schema);
            let total = value.shm_size(&schema).max(1);
            let mut buf = vec![0u8; total + 64];
            let base = buf.as_mut_ptr();
            TEST_BASE.with(|b| b.set(Some(base as usize)));
            let mut cursor = base.add(schema.width);
            value.write(base, &mut cursor, &schema);
            TEST_BASE.with(|b| b.set(None));
            buf
        };

        let mut packet = vec![0u8; PKT_HEADER_SIZE + body.len()];
        packet[PKT_SOURCE_OFF] = PKT_SOURCE_MESG;
        packet[PKT_FORMAT_OFF] = PKT_FORMAT_VOIDSTAR;
        packet[PKT_COMPRESSION_OFF] = compression;
        packet[PKT_ENCRYPTION_OFF] = PKT_ENCRYPTION_NONE;
        // No metadata block; the body starts immediately after the header.
        packet[PKT_OFFSET_OFF..PKT_OFFSET_OFF + 4].copy_from_slice(&0u32.to_le_bytes());
        packet[PKT_LENGTH_OFF..PKT_LENGTH_OFF + 8]
            .copy_from_slice(&(body.len() as u64).to_le_bytes());
        packet[PKT_HEADER_SIZE..].copy_from_slice(&body);

        // Relptrs in the body are relative to wherever the body begins, so
        // point the walk's base at its position inside the packet.
        let base = packet.as_ptr().add(PKT_HEADER_SIZE);
        TEST_BASE.with(|b| b.set(Some(base as usize)));
        let out = get_value::<T>(packet.as_ptr(), &schema_c);
        TEST_BASE.with(|b| b.set(None));
        out
    }

    #[test]
    fn inline_packets_read_in_place() {
        unsafe {
            assert_eq!(inline_packet_roundtrip("i8", &42i64, PKT_COMPRESSION_NONE), 42i64);
            assert_eq!(
                inline_packet_roundtrip("s", &"hello".to_string(), PKT_COMPRESSION_NONE),
                "hello".to_string(),
            );
            assert_eq!(
                inline_packet_roundtrip("s", &String::new(), PKT_COMPRESSION_NONE),
                String::new(),
            );
            let nested: Vec<Vec<i64>> = vec![vec![1, 2], vec![], vec![3]];
            assert_eq!(
                inline_packet_roundtrip("aai8", &nested, PKT_COMPRESSION_NONE),
                nested,
            );
            let strs: Vec<String> = vec!["a".into(), "".into(), "ccc".into()];
            assert_eq!(
                inline_packet_roundtrip("as", &strs, PKT_COMPRESSION_NONE),
                strs,
            );
        }
    }

    #[test]
    fn scalars() {
        unsafe {
            assert_eq!(roundtrip::<i64>("i8", &-42i64), -42);
            assert_eq!(roundtrip::<i32>("i4", &1234i32), 1234);
            assert_eq!(roundtrip::<u64>("u8", &99u64), 99);
            assert_eq!(roundtrip::<f64>("f8", &3.5f64), 3.5);
            assert_eq!(roundtrip::<f32>("f4", &2.5f32), 2.5);
            assert!(roundtrip::<bool>("b", &true));
            assert!(!roundtrip::<bool>("b", &false));
        }
    }

    #[test]
    fn strings() {
        unsafe {
            assert_eq!(roundtrip::<String>("s", &"hello".to_string()), "hello");
            assert_eq!(roundtrip::<String>("s", &String::new()), "");
            assert_eq!(roundtrip::<String>("s", &"unicode: \u{00e9}\u{00e8}".to_string()),
                       "unicode: \u{00e9}\u{00e8}");
        }
    }

    #[test]
    fn vectors() {
        unsafe {
            let v = vec![1i64, 2, 3, 4];
            assert_eq!(roundtrip::<Vec<i64>>("ai8", &v), v);
            let empty: Vec<i64> = vec![];
            assert_eq!(roundtrip::<Vec<i64>>("ai8", &empty), empty);
            let vs = vec!["a".to_string(), "bb".to_string(), "ccc".to_string()];
            assert_eq!(roundtrip::<Vec<String>>("as", &vs), vs);
            let vv = vec![vec![1i64, 2], vec![3], vec![]];
            assert_eq!(roundtrip::<Vec<Vec<i64>>>("aai8", &vv), vv);
        }
    }

    unsafe fn try_roundtrip<T: ToVoidstar + FromVoidstar>(schema_str: &str, value: &T) -> Result<T, String> {
        std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| roundtrip(schema_str, value)))
            .map_err(|e| e.downcast_ref::<MorlocThrow>().map(|t| t.0.clone()).unwrap_or_default())
    }

    /// Write `xs` as `schema_str` and return the element data the array
    /// header points at, checking its alignment.
    unsafe fn array_data<T: ToVoidstar>(schema_str: &str, xs: &T, align: usize) -> Vec<u8> {
        let schema = parse_schema(schema_str).expect("parse schema");
        let total = xs.shm_size(&schema).max(1);
        let mut buf = vec![0u8; total + 64];
        let base = buf.as_mut_ptr();
        TEST_BASE.with(|b| b.set(Some(base as usize)));
        let mut cursor = base.add(schema.width);
        xs.write(base, &mut cursor, &schema);
        TEST_BASE.with(|b| b.set(None));
        let a = core::ptr::read_unaligned(base as *const Array);
        if a.size == 0 {
            return Vec::new();
        }
        let p = base.add(a.data as usize);
        assert_eq!(p as usize % align, 0, "{schema_str}: element data misaligned");
        assert!(p.add(a.size * schema.parameters[0].width) <= base.add(total), "{schema_str}: wrote past its size");
        core::slice::from_raw_parts(p, a.size * schema.parameters[0].width).to_vec()
    }

    macro_rules! check_primitive_vectors {
        ($t:ty, $schema:expr, $gen:expr) => {
            for n in [0usize, 1, 63, 64, 65, 1 << 20] {
                let xs: Vec<$t> = (0..n).map($gen).collect();
                let bytes: Vec<u8> = xs.iter().flat_map(|x| x.to_le_bytes()).collect();
                unsafe {
                    assert_eq!(array_data($schema, &xs, 64), bytes, "{} n={n}", $schema);
                    assert_eq!(roundtrip::<Vec<$t>>($schema, &xs), xs, "{} n={n}", $schema);
                }
            }
        };
    }

    #[repr(u8)]
    #[derive(Clone, Copy, PartialEq, Debug)]
    enum Dna { A = 65, C = 67, G = 71, T = 84 }
    const DNA_TAGS: &[u8] = b"ACGT";

    /// A bulk read of an alphabet sequence copies a valid run and declines
    /// one holding a non-member anywhere, at lengths either side of the
    /// check's unrolling.
    #[test]
    fn a_bulk_alphabet_read_declines_any_non_member() {
        let s = parse_schema("A4ACGT").unwrap();
        for n in [1usize, 7, 8, 9, 63, 64, 65, 1000] {
            let good: Vec<u8> = (0..n).map(|i| b"ACGT"[i % 4]).collect();
            let v = unsafe { byte_enum_read_array::<Dna>(&s, good.as_ptr(), n, DNA_TAGS) }.expect("a valid run");
            assert_eq!(v.iter().map(|&d| d as u8).collect::<Vec<_>>(), good);
            let mut back = vec![0u8; n];
            assert!(unsafe { byte_enum_write_array(&v, &s, back.as_mut_ptr()) });
            assert_eq!(back, good);
            for at in [0, n / 2, n - 1] {
                let mut bad = good.clone();
                bad[at] = b'N';
                assert!(unsafe { byte_enum_read_array::<Dna>(&s, bad.as_ptr(), n, DNA_TAGS) }.is_none(), "n={n} at={at}");
            }
        }
    }

    /// The bulk path is declined when the element is not a one-byte enum or
    /// alphabet.
    #[test]
    fn a_bulk_enum_path_needs_an_enum_element() {
        let xs = b"ACGT";
        let u8s = parse_schema("u1").unwrap();
        assert!(unsafe { byte_enum_read_array::<Dna>(&u8s, xs.as_ptr(), 4, DNA_TAGS) }.is_none());
    }

    /// `try_into_inner` gives the value of a box with one handle and returns
    /// a box that has another.
    #[test]
    fn a_rec_box_gives_up_its_value_only_when_unshared() {
        let b = RecNode::new((vec![1u8, 2], 7i64));
        assert_eq!(b.try_into_inner().map(|t| t.0).ok(), Some(vec![1, 2]));
        let b = RecNode::new((vec![3u8], 8i64));
        let other = b.clone();
        let back = b.try_into_inner().err().expect("a shared box gave up its value");
        assert_eq!((*back).1, 8);
        assert_eq!((*other).0, vec![3]);
    }

    /// Primitive vectors under their own schema: 64-byte aligned element
    /// data holding exactly the values' bytes, and a lossless round trip.
    #[test]
    fn primitive_vectors_under_their_own_schema() {
        check_primitive_vectors!(u8, "au1", |i| i as u8);
        check_primitive_vectors!(i8, "ai1", |i| (i as i8).wrapping_sub(100));
        check_primitive_vectors!(u16, "au2", |i| (i * 7) as u16);
        check_primitive_vectors!(i16, "ai2", |i| ((i * 7) as i16).wrapping_neg());
        check_primitive_vectors!(u32, "au4", |i| (i as u32).wrapping_mul(2654435761));
        check_primitive_vectors!(i32, "ai4", |i| (i as i32).wrapping_neg());
        check_primitive_vectors!(u64, "au8", |i| (i as u64).wrapping_mul(0x9E3779B97F4A7C15));
        check_primitive_vectors!(i64, "ai8", |i| -(i as i64) * 1_000_003);
        check_primitive_vectors!(f32, "af4", |i| i as f32 * 0.5 - 3.0);
        check_primitive_vectors!(f64, "af8", |i| i as f64 * 0.25 - 1e9);
        for n in [0usize, 1, 63, 64, 65, 1 << 20] {
            let xs: Vec<bool> = (0..n).map(|i| i % 3 == 0).collect();
            let bytes: Vec<u8> = xs.iter().map(|&b| b as u8).collect();
            unsafe {
                assert_eq!(array_data("ab", &xs, 1), bytes, "ab n={n}");
                if n > 0 {
                    let mut buf = vec![0u8; xs.shm_size(&parse_schema("ab").unwrap()) + 64];
                    let base = buf.as_mut_ptr();
                    let start = align_up(base as usize, 64) as *mut u8;
                    let s = parse_schema("ab").unwrap();
                    TEST_BASE.with(|b| b.set(Some(start as usize)));
                    let mut cursor = start.add(s.width);
                    xs.write(start, &mut cursor, &s);
                    TEST_BASE.with(|b| b.set(None));
                    let a = core::ptr::read_unaligned(start as *const Array);
                    assert_eq!(a.data as usize, s.width, "Bool data was padded: alignment is 1 on the wire");
                }
                assert_eq!(roundtrip::<Vec<bool>>("ab", &xs), xs, "ab n={n}");
            }
        }
    }

    /// The bulk hooks are taken exactly when the element schema is the
    /// type's own kind and width. The bytes are the same either way, so
    /// only this test notices a fall back to element-by-element copying.
    #[test]
    fn bulk_array_hooks_taken_only_for_own_kind_and_width() {
        unsafe fn takes<T: ToVoidstar + FromVoidstar + Clone>(schema: &str, x: T) -> (bool, bool) {
            let s = parse_schema(schema).unwrap();
            let xs = vec![x; 3];
            let mut dst = vec![0u8; 3 * s.width.max(16)];
            let w = T::write_array(&xs, &s, dst.as_mut_ptr());
            let r = T::read_array(&s, dst.as_ptr(), 3).is_some();
            (w, r)
        }
        unsafe {
            assert_eq!(takes("u1", 1u8), (true, true));
            assert_eq!(takes("i1", 1i8), (true, true));
            assert_eq!(takes("u2", 1u16), (true, true));
            assert_eq!(takes("i4", 1i32), (true, true));
            assert_eq!(takes("u8", 1u64), (true, true));
            assert_eq!(takes("i8", 1i64), (true, true));
            assert_eq!(takes("f4", 1f32), (true, true));
            assert_eq!(takes("f8", 1f64), (true, true));
            assert_eq!(takes("b", true), (true, true));
            assert_eq!(takes("i1", 1u8), (false, false));
            assert_eq!(takes("u1", 1i8), (false, false));
            assert_eq!(takes("i4", 1i64), (false, false));
            assert_eq!(takes("i8", 1i32), (false, false));
            assert_eq!(takes("f4", 1f64), (false, false));
            assert_eq!(takes("f4", 1u32), (false, false));
            assert_eq!(takes("u4", 1f32), (false, false));
            assert_eq!(takes("j", 1i64), (false, false));
            assert_eq!(takes("u1", true), (false, false));
            assert_eq!(takes("b", 1u8), (false, false));
            assert_eq!(takes("u8", Some(1u64)), (false, false));
        }
    }

    /// Off the bulk path, element-by-element range checks and conversions
    /// still apply.
    #[test]
    fn mismatched_vectors_keep_their_checks() {
        unsafe {
            assert!(try_roundtrip::<Vec<u8>>("ai1", &vec![1, 200]).is_err(), "200 fit in an i8");
            assert!(try_roundtrip::<Vec<i64>>("ai4", &vec![1, i64::from(i32::MAX) + 1]).is_err(), "fit in an i32");
            assert_eq!(roundtrip::<Vec<i64>>("ai4", &vec![-5, 7]), vec![-5, 7]);
            assert_eq!(roundtrip::<Vec<f64>>("af4", &vec![0.1, 2.5]), vec![0.1f32 as f64, 2.5]);
            assert_eq!(array_data("aj", &vec![3i64, -4], 1).len(), 32, "Int slots are 16 bytes");
            assert_eq!(roundtrip::<Vec<i64>>("aj", &vec![3, -4]), vec![3, -4]);
            let f = parse_schema("af4").unwrap();
            let xs = vec![1.5f32];
            let total = xs.shm_size(&f) + 64;
            let mut buf = vec![0u8; total];
            let base = buf.as_mut_ptr();
            TEST_BASE.with(|b| b.set(Some(base as usize)));
            let mut cursor = base.add(f.width);
            xs.write(base, &mut cursor, &f);
            let r = std::panic::catch_unwind(|| <Vec<u32> as FromVoidstar>::read(&f, base, MorlocSpace::payload(base, total)));
            TEST_BASE.with(|b| b.set(None));
            assert!(r.is_err(), "a u32 vector read a float's bits");
        }
    }

    /// A Bool byte other than 0 or 1 reads as false, element by element and
    /// in bulk.
    #[test]
    fn bool_bytes_other_than_one_read_false() {
        let s = parse_schema("b").unwrap();
        let bytes = [0u8, 1, 2, 255];
        let v = unsafe { <bool as FromVoidstar>::read_array(&s, bytes.as_ptr(), 4) }.unwrap();
        assert_eq!(v, vec![false, true, false, false]);
        let one = unsafe { <bool as FromVoidstar>::read(&s, [2u8].as_ptr(), MorlocSpace::SHM) };
        assert!(!one);
    }

    /// The source of a bulk read need not be aligned for the element type.
    #[test]
    fn bulk_reads_accept_a_misaligned_source() {
        let s = parse_schema("f8").unwrap();
        let xs = [1.5f64, -2.0, 1e300];
        let mut buf = vec![0u8; 8 * xs.len() + 1];
        for (i, x) in xs.iter().enumerate() {
            buf[1 + 8 * i..9 + 8 * i].copy_from_slice(&x.to_le_bytes());
        }
        let v = unsafe { <f64 as FromVoidstar>::read_array(&s, buf.as_ptr().add(1), xs.len()) }.unwrap();
        assert_eq!(v, xs);
    }

    /// NaN payloads, signalling ones included, survive scalars and vectors
    /// bit for bit.
    #[test]
    fn float_nan_payloads_are_bit_exact() {
        let s32 = f32::from_bits(0x7f80_0001);
        let q32 = f32::from_bits(0xffc0_1234);
        let s64 = f64::from_bits(0x7ff0_0000_0000_0001);
        let q64 = f64::from_bits(0xfff8_0000_dead_beef);
        unsafe {
            for x in [s32, q32] {
                assert_eq!(roundtrip::<f32>("f4", &x).to_bits(), x.to_bits());
                let v = roundtrip::<Vec<f32>>("af4", &vec![x, x]);
                assert!(v.iter().all(|y| y.to_bits() == x.to_bits()));
            }
            for x in [s64, q64] {
                assert_eq!(roundtrip::<f64>("f8", &x).to_bits(), x.to_bits());
                let v = roundtrip::<Vec<f64>>("af8", &vec![x, x]);
                assert!(v.iter().all(|y| y.to_bits() == x.to_bits()));
            }
        }
    }

    /// A VecDeque whose ring buffer has wrapped writes both halves in order.
    #[test]
    fn wrapped_deques_round_trip() {
        let mut d: VecDeque<u16> = VecDeque::with_capacity(8);
        for i in 0..6 {
            d.push_back(i);
        }
        for _ in 0..4 {
            d.pop_front();
        }
        for i in 6..11 {
            d.push_back(i);
        }
        let (a, b) = d.as_slices();
        assert!(!a.is_empty() && !b.is_empty(), "the deque did not wrap");
        unsafe {
            assert_eq!(roundtrip::<VecDeque<u16>>("au2", &d), d);
            let bytes: Vec<u8> = d.iter().flat_map(|x| x.to_le_bytes()).collect();
            assert_eq!(array_data("au2", &d, 64), bytes);
        }
    }

    #[test]
    fn options() {
        unsafe {
            assert_eq!(roundtrip::<Option<i64>>("?i8", &Some(7i64)), Some(7));
            assert_eq!(roundtrip::<Option<i64>>("?i8", &None), None);
            assert_eq!(roundtrip::<Option<String>>("?s", &Some("x".to_string())), Some("x".to_string()));
        }
    }

    #[test]
    fn tuples() {
        unsafe {
            let t = (1i64, "hi".to_string());
            assert_eq!(roundtrip::<(i64, String)>("t2i8s", &t), t);
            let t3 = (1i64, 2.5f64, vec![9i64, 8]);
            assert_eq!(roundtrip::<(i64, f64, Vec<i64>)>("t3i8f8ai8", &t3), t3);
        }
    }

    #[test]
    fn nested() {
        unsafe {
            let v: Vec<(i64, Option<String>)> =
                vec![(1, Some("a".to_string())), (2, None), (3, Some("ccc".to_string()))];
            assert_eq!(roundtrip::<Vec<(i64, Option<String>)>>("at2i8?s", &v), v);
        }
    }

    // A recursive record `LL { head: Int, tail: ?LL }` -- exactly the shape the
    // translator emits, cycle-break box included. Schema:
    // &2LL m2 4head j 4tail ?^2LL. The default drop is iterative through
    // RecNode, so a deep chain tests the walk and the release together.
    #[derive(Debug, PartialEq, Clone)]
    struct LL {
        head: i64,
        tail: Option<RecNode<LL>>,
    }
    impl ToVoidstar for LL {
        fn size_step(&self, w: &mut SizeWalk, schema: &Schema, _idx: usize) {
            w.total += schema.width as isize;
            w.child(&self.head, &schema.parameters[0], true);
            w.child(&self.tail, &schema.parameters[1], true);
        }
        unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, _idx: usize) {
            w.child(&self.head, dest.add(schema.offsets[0]), &schema.parameters[0]);
            w.child(&self.tail, dest.add(schema.offsets[1]), &schema.parameters[1]);
        }
    }
    impl FromVoidstar for LL {
        unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, _idx: usize) {
            w.push_finish::<Self>(schema, data);
            w.child_step::<i64>(&schema.parameters[0], data.add(schema.offsets[0]));
            w.child_step::<Option<RecNode<LL>>>(&schema.parameters[1], data.add(schema.offsets[1]));
        }
        unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
            LL {
                head: w.child_read::<i64>(&schema.parameters[0], data.add(schema.offsets[0])),
                tail: w.child_read::<Option<RecNode<LL>>>(&schema.parameters[1], data.add(schema.offsets[1])),
            }
        }
    }

    #[test]
    fn recursive_record() {
        unsafe {
            const SCHEMA: &str = "&2LLm24headj4tail?^2LL";
            // head uses `j` (MORLOC_INT inline bignum), tail is the cycle-break.
            let single = LL { head: 5, tail: None };
            assert_eq!(roundtrip::<LL>(SCHEMA, &single), single);

            // 1 -> 2 -> 3 chain through the recursive optional (Box at cycles, I7).
            let chain = LL {
                head: 1,
                tail: Some(RecNode::new(LL {
                    head: 2,
                    tail: Some(RecNode::new(LL { head: 3, tail: None })),
                })),
            };
            assert_eq!(roundtrip::<LL>(SCHEMA, &chain), chain);

            // Nested under a Vec -- the case the C++ write path mishandles;
            // here each element's RecurScope::enter makes the back-ref resolve.
            let list = vec![
                LL { head: 10, tail: None },
                LL { head: 20, tail: Some(RecNode::new(LL { head: 21, tail: None })) },
            ];
            assert_eq!(roundtrip::<Vec<LL>>(&format!("a{SCHEMA}"), &list), list);
        }
    }

    // Every owner of a deep shared chain drops it on its own small-stack
    // thread at once. Whichever drop releases the last reference frees the
    // chain, and it must do so through the drain, not one frame per level.
    #[test]
    fn deep_recursive_value_dropped_concurrently() {
        const DEPTH: i64 = 300_000;
        for _ in 0..4 {
            let mut chain = LL { head: 0, tail: None };
            for i in 1..=DEPTH {
                chain = LL { head: i, tail: Some(RecNode::new(chain)) };
            }
            let tail = chain.tail.clone().unwrap();
            drop(chain);
            let barrier = std::sync::Arc::new(std::sync::Barrier::new(4));
            let handles: Vec<_> = (0..4)
                .map(|_| {
                    let mine = tail.clone();
                    let b = barrier.clone();
                    std::thread::Builder::new()
                        .stack_size(256 * 1024)
                        .spawn(move || {
                            b.wait();
                            drop(mine);
                        })
                        .unwrap()
                })
                .collect();
            drop(tail);
            for h in handles {
                h.join().expect("a concurrent drop overflowed its stack");
            }
        }
    }

    #[test]
    fn a_drain_leaves_nothing_behind_on_its_thread() {
        std::thread::spawn(|| {
            let mut chain = LL { head: 0, tail: None };
            for i in 1..=100 {
                chain = LL { head: i, tail: Some(RecNode::new(chain)) };
            }
            drop(chain);
            assert!(rec_drain::idle());
        })
        .join()
        .expect("thread");
    }

    // A chain far deeper than a 2 MiB test thread's stack could walk one
    // frame per level: the size, write and read passes must stay flat.
    #[test]
    fn deep_recursive_record() {
        // Built, walked, counted and dropped on a thread whose stack could
        // not hold one frame per level.
        on_small_stack(|| unsafe {
            const SCHEMA: &str = "&2LLm24headj4tail?^2LL";
            const DEPTH: i64 = 1_000_000;
            let mut chain = LL { head: 0, tail: None };
            for i in 1..=DEPTH {
                chain = LL { head: i, tail: Some(RecNode::new(chain)) };
            }
            let got = roundtrip::<LL>(SCHEMA, &chain);
            let mut n = 0;
            let mut cur = &got;
            while let Some(next) = &cur.tail {
                n += 1;
                cur = next;
            }
            assert_eq!(n, DEPTH);
            assert_eq!(got.head, DEPTH);
            assert_eq!(cur.head, 0);
            // A shared tail: the chain is released through both owners.
            let shared = LL { head: -1, tail: got.tail.clone() };
            drop(got);
            drop(shared);
            drop(chain);
        });
    }

    /// Run on a thread far smaller than any pool worker's, so a walk or a
    /// drop that spends a frame per level fails here first.
    fn on_small_stack<F: FnOnce() + Send + 'static>(f: F) {
        std::thread::Builder::new()
            .stack_size(256 * 1024)
            .spawn(f)
            .unwrap()
            .join()
            .unwrap();
    }

    // The enum shape the translator emits for a payload-bearing `data`:
    // every arm's fields behind one RecNode holding a tuple.
    #[derive(Debug, PartialEq, Clone)]
    enum Tree {
        Leaf,
        Node(RecNode<(i64, Tree, Tree)>),
    }
    impl ToVoidstar for Tree {
        fn size_step(&self, w: &mut SizeWalk, schema: &Schema, _idx: usize) {
            match self {
                Self::Leaf => w.total += schema.width as isize,
                Self::Node(mlc_b) => w.variant_payload(schema, &schema.parameters[1], mlc_b),
            }
        }
        unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, _idx: usize) {
            match self {
                Self::Leaf => write_variant_nullary(dest, 0),
                Self::Node(mlc_b) => w.variant_payload(dest, &schema.parameters[1], 1, mlc_b),
            }
        }
    }
    impl FromVoidstar for Tree {
        unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, _idx: usize) {
            w.push_finish::<Self>(schema, data);
            match read_variant_tag(data) {
                0 => {}
                1 => {
                    let p = w.payload_ptr(data, &schema.parameters[1]);
                    w.child_step::<RecNode<(i64, Tree, Tree)>>(&schema.parameters[1], p);
                }
                t => panic!("Tree: no constructor for tag {}", t),
            }
        }
        unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
            match read_variant_tag(data) {
                0 => Self::Leaf,
                1 => {
                    let p = w.payload_ptr(data, &schema.parameters[1]);
                    Self::Node(w.child_read::<RecNode<(i64, Tree, Tree)>>(&schema.parameters[1], p))
                }
                t => panic!("Tree: no constructor for tag {}", t),
            }
        }
    }

    #[test]
    fn deep_recursive_variant() {
        on_small_stack(|| unsafe {
            const SCHEMA: &str = "&4Treev24Leaf04Node3i8^4Tree^4Tree";
            const DEPTH: i64 = 1_000_000;
            let mut chain = Tree::Leaf;
            for i in 1..=DEPTH {
                chain = Tree::Node(RecNode::new((i, Tree::Leaf, chain)));
            }
            let got = roundtrip::<Tree>(SCHEMA, &chain);
            let mut n = 0;
            let mut cur = &got;
            while let Tree::Node(b) = cur {
                n += 1;
                cur = &b.2;
            }
            assert_eq!(n, DEPTH);
            // Projecting the spine clones the box, not the subtree.
            let tail = match &got { Tree::Node(b) => b.2.clone(), Tree::Leaf => Tree::Leaf };
            drop(got);
            drop(tail);
            drop(chain);
        });
    }

    // A recursive record whose compound fields have no back-reference of
    // their own on either side of the one that does: the finish must pop
    // each child's value in field order whichever way it was read.
    #[derive(Debug, PartialEq, Clone)]
    struct Doc {
        items: Vec<(i64, String)>,
        next: Option<Box<Doc>>,
        tag: (i64, i64),
    }
    impl Drop for Doc {
        fn drop(&mut self) {
            let mut next = self.next.take();
            while let Some(mut b) = next {
                next = b.next.take();
            }
        }
    }
    impl ToVoidstar for Doc {
        fn size_step(&self, w: &mut SizeWalk, schema: &Schema, _idx: usize) {
            w.total += schema.width as isize;
            w.child(&self.items, &schema.parameters[0], true);
            w.child(&self.next, &schema.parameters[1], true);
            w.child(&self.tag, &schema.parameters[2], true);
        }
        unsafe fn write_step(&self, w: &mut WriteWalk, dest: *mut u8, schema: &Schema, _idx: usize) {
            w.child(&self.items, dest.add(schema.offsets[0]), &schema.parameters[0]);
            w.child(&self.next, dest.add(schema.offsets[1]), &schema.parameters[1]);
            w.child(&self.tag, dest.add(schema.offsets[2]), &schema.parameters[2]);
        }
    }
    impl FromVoidstar for Doc {
        unsafe fn read_step(w: &mut ReadWalk, schema: &Schema, data: *const u8, _idx: usize) {
            w.push_finish::<Self>(schema, data);
            w.child_step::<Vec<(i64, String)>>(&schema.parameters[0], data.add(schema.offsets[0]));
            w.child_step::<Option<Box<Doc>>>(&schema.parameters[1], data.add(schema.offsets[1]));
            w.child_step::<(i64, i64)>(&schema.parameters[2], data.add(schema.offsets[2]));
        }
        unsafe fn read_finish(w: &mut ReadWalk, schema: &Schema, data: *const u8) -> Self {
            Doc {
                items: w.child_read::<Vec<(i64, String)>>(&schema.parameters[0], data.add(schema.offsets[0])),
                next: w.child_read::<Option<Box<Doc>>>(&schema.parameters[1], data.add(schema.offsets[1])),
                tag: w.child_read::<(i64, i64)>(&schema.parameters[2], data.add(schema.offsets[2])),
            }
        }
    }

    #[test]
    fn flat_fields_beside_a_recursive_one() {
        unsafe {
            const SCHEMA: &str = "&3Docm35itemsat2i8s4next?^3Doc3tagt2i8i8";
            let mut doc = Doc { items: vec![(0, "z".to_string())], next: None, tag: (0, 0) };
            for i in 1..=3 {
                doc = Doc {
                    items: vec![(i, format!("a{i}")), (i + 10, format!("b{i}"))],
                    next: Some(Box::new(doc)),
                    tag: (i, -i),
                };
            }
            assert_eq!(roundtrip::<Doc>(SCHEMA, &doc), doc);
        }
    }

    // --- function values -------------------------------------------------

    use std::sync::atomic::{AtomicU32, Ordering as AtOrd};
    use std::sync::Arc;

    fn origin_of(n: i64) -> ClosureOrigin {
        ("rust".to_string(), n, vec![vec![1u8]])
    }

    fn assert_thread_safe<T: Send + Sync>(_: &T) {}

    #[test]
    fn a_local_function_value_is_a_plain_closure_with_no_origin() {
        let f = local1((7i64,), |c: &(i64,), a: &i64| c.0 + a);
        let g: Arc<dyn Fn(&i64) -> i64 + Send + Sync> = f.clone();
        assert_eq!(f(&5), 12);
        assert_eq!(g(&5), 12);
        assert!(reify(&f).is_none());
    }

    #[test]
    fn a_crossing_value_builds_its_origin_once() {
        let count = Arc::new(AtomicU32::new(0));
        let f = crossing0(
            (count.clone(),),
            |_: &(Arc<AtomicU32>,)| 1i64,
            |c: &(Arc<AtomicU32>,)| {
                c.0.fetch_add(1, AtOrd::SeqCst);
                std::thread::sleep(std::time::Duration::from_millis(5));
                origin_of(9)
            },
        );
        std::thread::scope(|s| {
            for _ in 0..8 {
                s.spawn(|| assert_eq!(reify(&f), Some(origin_of(9))));
            }
        });
        assert_eq!(count.load(AtOrd::SeqCst), 1, "the origin must be built exactly once");
        assert_eq!(f(), 1);
    }

    #[test]
    fn a_clone_keeps_the_origin_and_a_host_wrapper_has_none() {
        let f = crossing1((2i64,), |c: &(i64,), a: &i64| c.0 * a, |_| origin_of(4));
        let g = f.clone();
        assert_eq!(reify(&g), Some(origin_of(4)));
        let h: Arc<dyn Fn(&i64) -> i64 + Send + Sync> = Arc::new(move |x| f(x));
        assert_eq!(h(&3), 6);
        assert!(reify(&h).is_none());
    }

    #[test]
    fn a_proxy_answers_with_the_origin_it_arrived_with() {
        // a value crossing A -> B -> C must call back to A, not to B
        let f = proxy1((), |_: &(), a: &i64| *a, origin_of(3));
        assert_eq!(reify(&f), Some(origin_of(3)));
        assert_eq!(reify(&f), Some(origin_of(3)));
    }

    #[test]
    fn a_partial_application_appends_its_argument_to_the_origin() {
        let f = crossing2((), |_: &(), a: &i64, b: &i64| a * 10 + b, |_| origin_of(5));
        let wired = pap2(&f, &7, Some(|x: &i64| x.to_le_bytes().to_vec()));
        assert_eq!(wired(&3), 73);
        let mut want = origin_of(5);
        want.2.push(7i64.to_le_bytes().to_vec());
        assert_eq!(reify(&wired), Some(want));
        let plain = apply1_2(&f, &8);
        assert_eq!(plain(&1), 81);
        assert!(reify(&plain).is_none());
    }

    #[test]
    fn a_staged_value_runs_its_step_and_crosses_as_its_flat_form() {
        let flat = crossing2((), |_: &(), a: &i64, b: &i64| a + b, |_| origin_of(6));
        let steps = Arc::new(AtomicU32::new(0));
        let counted = steps.clone();
        let step: Step2<i64, i64, i64> = Arc::new(move |a: &i64| {
            counted.fetch_add(1, AtOrd::SeqCst);
            let a = *a * 100;
            Arc::new(move |b: &i64| a + b) as FnValue1<i64, i64>
        });
        let f = staged2(flat, step);
        assert_eq!(f(&1, &2), 3);
        assert_eq!(apply1_2(&f, &1)(&2), 102);
        assert_eq!(steps.load(AtOrd::SeqCst), 1);
        assert_eq!(reify(&f), Some(origin_of(6)));
    }

    #[test]
    fn an_entry_goes_with_its_value() {
        let before = fv::registered_count();
        let fs: Vec<_> = (0..1000).map(|i| crossing1((i as i64,), |c: &(i64,), a: &i64| c.0 + a, |_| origin_of(1))).collect();
        let during = fv::registered_count();
        drop(fs);
        let after = fv::registered_count();
        assert!(during >= before + 1000 - 50, "{before} -> {during}");
        assert!(during - after >= 1000 - 50, "{during} -> {after}");
    }

    #[test]
    fn function_values_and_callbacks_are_called_from_other_threads() {
        let caps = (String::from("p-"), vec![1i64, 2, 3]);
        let f: FnValue1<String, String> =
            local1(caps, |c: &(String, Vec<i64>), a: &String| format!("{}{}{}", c.0, a, c.1.len()));
        let g = apply1_2(&local2((), |_: &(), a: &i64, b: &i64| a * b), &3);
        let t = local0((5i64,), |c: &(i64,)| c.0);
        let cb = IntoCallback1::into_callback(f.clone());
        let direct = IntoCallback1::into_callback(|x: &String| x.len());
        assert_thread_safe(&f);
        assert_thread_safe(&g);
        assert_thread_safe(&t);
        assert_thread_safe(&cb);
        assert_thread_safe(&RecNode::new(LL { head: 1, tail: None }));
        let out: Vec<(String, i64, i64, usize)> = std::thread::scope(|s| {
            let hs: Vec<_> = (0..4i64)
                .map(|i| {
                    let (f, g, t, cb, direct) = (&f, &g, &t, &cb, &direct);
                    s.spawn(move || {
                        let a = f(&i.to_string());
                        assert_eq!(a, cb(&i.to_string()));
                        (a, g(&i), t(), direct(&i.to_string()))
                    })
                })
                .collect();
            hs.into_iter().map(|h| h.join().unwrap()).collect()
        });
        assert_eq!(out[2], ("p-23".to_string(), 6, 5, 1));
    }

}

#[cfg(test)]
mod frame_stack_tests {
    use super::*;

    fn in_thread<T: Send + 'static>(f: impl FnOnce() -> T + Send + 'static) -> T {
        std::thread::spawn(f).join().unwrap()
    }

    #[test]
    fn a_boundary_takes_the_calls_above_its_depth_innermost_first_and_restores_it() {
        in_thread(|| {
            let outer = frame_enter();
            frame_push("\n  at a");
            let saved = frame_enter();
            frame_push("\n  at b");
            frame_push("\n  at c");
            assert_eq!(frame_take(saved), "\n  at c\n  at b");
            assert_eq!(frame_depth(), saved);
            frame_pop();
            assert_eq!(frame_depth(), outer);
        })
    }

    #[test]
    fn the_crash_report_names_the_innermost_recorded_call() {
        in_thread(|| {
            frame_enter();
            frame_push("\n  at outer [rust] (mid=1)");
            frame_push("\n  at inner [rust] (mid=2)");
            let mut len = 0usize;
            let p = unsafe { current_frame(&mut len) };
            let name = unsafe { std::str::from_utf8(std::slice::from_raw_parts(p as *const u8, len)).unwrap() };
            assert_eq!(name, "inner [rust] (mid=2)");
        })
    }

    #[test]
    fn a_closure_boundary_carries_the_calls_a_panic_unwound_and_restores_the_depth() {
        in_thread(|| {
            let saved = frame_enter();
            frame_push("\n  at caller");
            let inner = frame_depth();
            let caught = std::panic::catch_unwind(|| {
                let boundary = frame_enter();
                match std::panic::catch_unwind(|| {
                    frame_push("\n  at f");
                    frame_push("\n  at g");
                    panic!("boom");
                }) {
                    Ok(()) => (),
                    Err(p) => closure_rethrow(boundary, p),
                }
            });
            assert_eq!(frame_depth(), inner);
            let payload = caught.unwrap_err();
            let MorlocThrow(msg) = payload.downcast_ref::<MorlocThrow>().unwrap();
            assert!(msg.ends_with("boom\n  at g\n  at f"), "{msg}");
            frame_pop();
            assert_eq!(frame_depth(), saved);
        })
    }

    #[test]
    fn a_closed_pipe_passes_a_closure_boundary_unchanged_and_restores_the_depth() {
        in_thread(|| {
            let saved = frame_enter();
            let caught = std::panic::catch_unwind(|| {
                let boundary = frame_enter();
                match std::panic::catch_unwind(|| {
                    frame_push("\n  at f");
                    std::panic::resume_unwind(Box::new(MorlocPipeClosed));
                }) {
                    Ok(()) => (),
                    Err(p) => closure_rethrow(boundary, p),
                }
            });
            assert!(caught.unwrap_err().is::<MorlocPipeClosed>());
            assert_eq!(frame_depth(), saved);
        })
    }

    #[test]
    fn each_thread_has_its_own_frame_stack() {
        in_thread(|| {
            frame_enter();
            frame_push("\n  at here");
            let other = in_thread(|| {
                frame_enter();
                frame_depth()
            });
            assert_eq!(other, 0);
            assert_eq!(frame_depth(), 1);
        })
    }
}

#[cfg(test)]
mod fold_tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};

    extern "C" {
        fn shinit(basename: *const c_char, size: usize, errmsg: *mut *mut c_char) -> *mut c_void;
        fn shclose(errmsg: *mut *mut c_char) -> bool;
    }

    const CHILD_ENV: &str = morloc_runtime_types::env::TEST_CHILD.name;

    static COPYING: AtomicUsize = AtomicUsize::new(0);
    static OVERLAPS: AtomicUsize = AtomicUsize::new(0);

    // A Send accumulator need not be Sync, so two threads must never copy
    // one value at once (FOLD-8). This one counts copies that overlap.
    struct Probe(u64);
    impl Clone for Probe {
        fn clone(&self) -> Self {
            if COPYING.fetch_add(1, Ordering::SeqCst) > 0 {
                OVERLAPS.fetch_add(1, Ordering::SeqCst);
            }
            std::thread::sleep(std::time::Duration::from_millis(20));
            COPYING.fetch_sub(1, Ordering::SeqCst);
            Probe(self.0)
        }
    }

    fn step(acc: Probe, xs: &Vec<i64>) -> Probe {
        Probe(acc.0 + xs.len() as u64)
    }

    // The fold needs shared memory, so it runs in a child process of its own.
    #[test]
    fn producer_threads_never_copy_init_at_once() {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["fold_tests::child_folds_from_four_threads", "--exact", "--ignored", "--nocapture"])
            .env(CHILD_ENV, module_path!())
            .stdout(std::process::Stdio::null())
            .status()
            .unwrap();
        assert_eq!(status.code(), Some(0));
    }

    #[test]
    #[ignore]
    fn child_folds_from_four_threads() {
        if std::env::var_os(CHILD_ENV).is_none() {
            return;
        }
        let name = CString::new(format!("/morloc-fold-test-{}", std::process::id())).unwrap();
        let mut err: *mut c_char = std::ptr::null_mut();
        assert!(!unsafe { shinit(name.as_ptr(), 0x100000, &mut err) }.is_null());
        let sum = unsafe {
            fold_schemaless::<Probe, Vec<i64>, _, _, _>(
                &Probe(0),
                step,
                |a: Probe, b: Probe| Probe(a.0 + b.0),
                |h: &u64| {
                    let h = *h;
                    std::thread::scope(|s| {
                        for _ in 0..4 {
                            s.spawn(move || fold_put_schemaless::<Probe, Vec<i64>, _>(step, h, &vec![1, 2]));
                        }
                    });
                },
            )
        };
        let overlaps = OVERLAPS.load(Ordering::SeqCst);
        unsafe { shclose(&mut err) };
        eprintln!("sum {} overlaps {}", sum.0, overlaps);
        unsafe { libc::_exit(if sum.0 == 8 && overlaps == 0 { 0 } else { 1 }) };
    }
}
