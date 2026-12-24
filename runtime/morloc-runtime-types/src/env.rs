//! Every environment variable morloc reads or sets (model/runtime/env.md).
//!
//! This file uses only `std`: the build scripts include it by path.

use std::ffi::{OsStr, OsString};
use std::fmt;
use std::path::PathBuf;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Space {
    User,
    Plumbing,
    Ambient,
    Test,
    Script,
    Retired,
}

impl Space {
    pub const fn word(self) -> &'static str {
        match self {
            Space::User => "user",
            Space::Plumbing => "plumbing",
            Space::Ambient => "ambient",
            Space::Test => "test",
            Space::Script => "script",
            Space::Retired => "retired",
        }
    }
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct EnvError {
    pub name: &'static str,
    pub value: String,
    pub reason: String,
}

impl fmt::Display for EnvError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.value.is_empty() {
            write!(f, "{} {}", self.name, self.reason)
        } else {
            write!(f, "{}={:?}: {}", self.name, self.value, self.reason)
        }
    }
}

impl std::error::Error for EnvError {}

pub struct Var<K> {
    pub name: &'static str,
    pub space: Space,
    pub doc: &'static str,
    pub kind: K,
}

pub struct Flag {
    pub default: bool,
}

pub struct Bytes {
    pub default: u64,
    pub min: u64,
    pub max: u64,
}

pub struct Int {
    pub default: u64,
    pub min: u64,
    pub max: u64,
}

/// An integer whose default is computed where it is read.
pub struct Auto {
    pub default: &'static str,
    pub min: u64,
    pub max: u64,
}

pub struct Path {
    pub default: &'static str,
}

pub struct Text {
    pub default: &'static str,
}

pub struct Choice {
    pub words: &'static [&'static str],
    pub default: &'static str,
}

pub struct Topics {
    pub words: &'static [&'static str],
}

/// A name morloc no longer reads; its doc names what replaced it.
pub struct Retired;

const fn var<K>(name: &'static str, space: Space, kind: K, doc: &'static str) -> Var<K> {
    Var { name, space, doc, kind }
}
const fn flag(name: &'static str, space: Space, default: bool, doc: &'static str) -> Var<Flag> {
    var(name, space, Flag { default }, doc)
}
const fn bytes(name: &'static str, default: u64, doc: &'static str) -> Var<Bytes> {
    var(name, Space::User, Bytes { default, min: 0, max: u64::MAX }, doc)
}
const fn int(name: &'static str, space: Space, default: u64, min: u64, max: u64, doc: &'static str) -> Var<Int> {
    var(name, space, Int { default, min, max }, doc)
}
const fn auto(name: &'static str, space: Space, default: &'static str, min: u64, max: u64, doc: &'static str) -> Var<Auto> {
    var(name, space, Auto { default, min, max }, doc)
}
const fn path(name: &'static str, space: Space, default: &'static str, doc: &'static str) -> Var<Path> {
    var(name, space, Path { default }, doc)
}
const fn text(name: &'static str, space: Space, doc: &'static str) -> Var<Text> {
    var(name, space, Text { default: "" }, doc)
}
const fn retired(name: &'static str, doc: &'static str) -> Var<Retired> {
    var(name, Space::Retired, Retired, doc)
}

use Space::{Ambient, Plumbing, Script, Test, User};

/// The contract the user and ambient variables carry (ENV-10); the same
/// string as `envVersion` in library/Morloc/Version.hs.
pub const ENV_VERSION: &str = "1.2";

const KIB: u64 = 1 << 10;
const MIB: u64 = 1 << 20;
const GIB: u64 = 1 << 30;

pub const HOME: Var<Path> = path("MORLOC_HOME", User, "~/.local/share/morloc", "Where morloc is installed");
pub const STATE: Var<Path> = path("MORLOC_STATE", User, "$MORLOC_HOME", "Where built programs and the module database are kept");
pub const RUNTIME_DIR: Var<Path> = path("MORLOC_RUNTIME_DIR", User, "", "Runtime source tree that `morloc init` builds");
pub const LANG_PARAMS: Var<Text> = text("MORLOC_LANG_PARAMS", User, "Build parameters per language, LANG:KEY=VALUE");
pub const NEXUS: Var<Path> = path("MORLOC_NEXUS", User, "", "The morloc-nexus executable the router starts");
pub const BIN_LINK: Var<Flag> = flag("MORLOC_BIN_LINK", User, true, "Link the morloc executables onto PATH at init");
pub const BIN_LINK_DIR: Var<Path> = path("MORLOC_BIN_LINK_DIR", User, "~/.local/bin, if it exists", "Directory init links the morloc executables into");
pub const WORKSPACE: Var<Path> = path("MORLOC_WORKSPACE", User, "the nearest morloc-workspace.yaml", "Workspace file a build reads, or off for none");
pub const TMPDIR: Var<Path> = path("MORLOC_TMPDIR", User, "$TMPDIR, else /tmp", "Base directory for temporary files");
pub const KEEP_FILE_PACKETS: Var<Flag> = flag("MORLOC_KEEP_FILE_PACKETS", User, false, "Keep the packet files sent without shared memory");
pub const LOG_DIR: Var<Path> = path("MORLOC_LOG_DIR", User, "", "Directory each run writes its logs under");
pub const SUMMARY: Var<Path> = path("MORLOC_SUMMARY", User, "", "File the run summary is written to");
pub const QUIET: Var<Flag> = flag("MORLOC_QUIET", User, false, "Suppress morloc's own log lines");
pub const TRACE: Var<Topics> = var("MORLOC_TRACE", User, Topics { words: &["packet", "ipc", "arrow"] }, "Diagnostic traces printed to stderr");
pub const DEBUG_DIR: Var<Path> = path("MORLOC_DEBUG_DIR", User, "<run dir>/debug, else ./.morloc-debug", "Directory a --debug build writes its traces to");
pub const DEBUG_CACHE_DEPTH: Var<Int> = int("MORLOC_DEBUG_CACHE_DEPTH", User, 1, 0, u64::MAX, "Call depth whose values a --debug build caches");
pub const DEBUG_CACHE_MAX_BYTES: Var<Bytes> = bytes("MORLOC_DEBUG_CACHE_MAX_BYTES", 0, "Largest value a --debug build caches; 0 for no limit");
pub const DEBUG_RECURSION_CAP: Var<Int> = int("MORLOC_DEBUG_RECURSION_CAP", User, 3, 0, u32::MAX as u64, "Recursive calls a --debug build traces per function");
pub const VERIFY_INDEX: Var<Flag> = flag("MORLOC_VERIFY_INDEX", User, false, "Check a packet's index against its data when it is opened");
pub const SHM: Var<Flag> = flag("MORLOC_SHM", User, true, "Pass large values through shared memory");
pub const SHM_POISON: Var<Flag> = flag("MORLOC_SHM_POISON", User, false, "Overwrite shared memory when it is freed");
pub const SHM_STATS_PATH: Var<Path> = path("MORLOC_SHM_STATS_PATH", User, "", "File the peak shared memory in use is written to");
pub const NULL_CHECK: Var<Flag> = flag("MORLOC_NULL_CHECK", User, true, "Refuse a string that holds a NUL byte");
pub const UTF8_CHECK: Var<Flag> = flag("MORLOC_UTF8_CHECK", User, true, "Refuse a string that is not valid UTF-8");
pub const EVAL_AUTH: Var<Flag> = flag("MORLOC_EVAL_AUTH", User, true, "Require a token for eval on a listener others can reach");
pub const MCP_TOKEN: Var<Text> = text("MORLOC_MCP_TOKEN", User, "Bearer token a served program requires");
pub const BRIDGE_SOCKET: Var<Path> = path("MORLOC_BRIDGE_SOCKET", User, "", "Socket of the bridge that submits SLURM jobs");
pub const INLINE_BYTES: Var<Bytes> = bytes("MORLOC_INLINE_BYTES", 64 * KIB, "Largest value sent inside a packet");
pub const R_GC_BUDGET_BYTES: Var<Bytes> = bytes("MORLOC_R_GC_BUDGET_BYTES", 32 * MIB, "Shared memory an R pool takes between collections; 0 never");
pub const FORK_HEAP_PAD_BYTES: Var<Bytes> = var(
    "MORLOC_FORK_HEAP_PAD_BYTES",
    User,
    Bytes { default: 16 * MIB, min: 0, max: i32::MAX as u64 },
    "Heap a fork pool worker keeps past its top; 0 turns it off",
);
pub const MALLOC_TUNING: Var<Flag> = flag("MORLOC_MALLOC_TUNING", User, true, "Tune glibc malloc in pools");
pub const HEAP_TRIM_IDLE_MS: Var<Int> =
    int("MORLOC_HEAP_TRIM_IDLE_MS", User, 1000, 0, u64::MAX, "Quiet time before a pool returns free heap; 0 never");
pub const WRITE_BUFFER_BYTES: Var<Bytes> = var(
    "MORLOC_WRITE_BUFFER_BYTES",
    User,
    Bytes { default: 16 * MIB, min: 4 * KIB, max: u64::MAX },
    "Buffer a stream writer fills before it writes",
);
pub const IFILE_CACHE_BYTES: Var<Bytes> = bytes("MORLOC_IFILE_CACHE_BYTES", 256 * MIB, "Decoded file data a process keeps cached");
pub const VIEW_MAX_BUFFER_BYTES: Var<Bytes> = bytes("MORLOC_VIEW_MAX_BUFFER_BYTES", GIB, "Largest output view buffers without --force");
pub const CHANNEL_DEPTH: Var<Int> = int("MORLOC_CHANNEL_DEPTH", User, 4, 1, u64::MAX, "Values a stream channel holds before its writer waits");
pub const CACHE_BASE: Var<Path> = path(
    "MORLOC_CACHE_BASE",
    User,
    "$XDG_CACHE_HOME/morloc/cache, else ~/.cache/morloc/cache",
    "Directory of the call cache",
);
pub const CACHE_COMPRESSION_LEVEL: Var<Int> = int("MORLOC_CACHE_COMPRESSION_LEVEL", User, 0, 0, 9, "zstd level of cache entries; 0 stores them as they are");
pub const REGISTRY_SLOT_COUNT: Var<Int> = int("MORLOC_REGISTRY_SLOT_COUNT", User, 4096, 1, 65536, "Streams a program may have open at once");
pub const FRAME_WORKERS: Var<Auto> = auto("MORLOC_FRAME_WORKERS", User, "available CPUs, at most 16", 1, 16, "Threads that compress or decompress frames");
pub const WRITE_BEHIND_DEPTH: Var<Auto> = auto("MORLOC_WRITE_BEHIND_DEPTH", User, "frame workers, within 2 to 4", 0, 7, "Writes a stream may have in flight");
pub const POOL_IDLE_TIMEOUT_MS: Var<Int> = int("MORLOC_POOL_IDLE_TIMEOUT_MS", User, 60000, 0, u64::MAX, "Time a surplus pool worker waits before it exits");
pub const FILE_MAX_SCAN_SUBPACKETS: Var<Int> = int("MORLOC_FILE_MAX_SCAN_SUBPACKETS", User, 10000, 0, u64::MAX, "Subpackets `file` scans in a file with no footer");
pub const CSV_SNIFF_ROWS: Var<Int> = int("MORLOC_CSV_SNIFF_ROWS", User, 100, 0, u64::MAX, "Rows read to infer CSV column types; 0 reads text");
pub const THREADS: Var<Auto> = auto("MORLOC_THREADS", User, "available CPUs", 1, u64::MAX, "Threads a parallel library function uses");

pub const MODULE_NAME: Var<Text> = text("MORLOC_MODULE_NAME", Script, "Name of the module a setup script installs");
pub const MODULE_LIBRARY: Var<Text> = text("MORLOC_MODULE_LIBRARY", Script, "Library of the module a setup script installs");
pub const MODULE_VERSION: Var<Text> = text("MORLOC_MODULE_VERSION", Script, "Version of the module a setup script installs");
pub const MODULE_DIR: Var<Path> = path("MORLOC_MODULE_DIR", Script, "", "Directory of the module a setup script installs");
pub const PLANE_DIR: Var<Path> = path("MORLOC_PLANE_DIR", Script, "", "Directory of the installed modules");
pub const EXPOSE_CPP_DIR: Var<Path> = path("MORLOC_EXPOSE_CPP_DIR", Script, "", "Directory for C++ headers a module exposes");
pub const EXPOSE_PY_DIR: Var<Path> = path("MORLOC_EXPOSE_PY_DIR", Script, "", "Directory for Python modules a module exposes");
pub const EXPOSE_R_DIR: Var<Path> = path("MORLOC_EXPOSE_R_DIR", Script, "", "Directory for R files a module exposes");
pub const EXPOSE_LIB_DIR: Var<Path> = path("MORLOC_EXPOSE_LIB_DIR", Script, "", "Directory for shared libraries a setup script builds");

pub const NEXUS_PATH: Var<Path> = path("_MORLOC_NEXUS_PATH", Plumbing, "", "The nexus that started this pool");
pub const MANIFEST_PATH: Var<Path> = path("_MORLOC_MANIFEST_PATH", Plumbing, "", "Manifest of the program this pool belongs to");
pub const NEXUS_STDIO_SOCK: Var<Path> = path("_MORLOC_NEXUS_STDIO_SOCK", Plumbing, "", "Socket a pool reaches the nexus's stdio through");
pub const STDOUT: Var<Choice> =
    var("_MORLOC_STDOUT", Plumbing, Choice { words: &["direct", "stage", "refused"], default: "direct" }, "Where a pool's @stdout goes");
pub const CODE_CHECKS: Var<Flag> = flag("_MORLOC_CODE_CHECKS", Plumbing, false, "The program was built with --debug checks");
pub const PROGRAM_UTF8_CHECK: Var<Flag> =
    flag("_MORLOC_PROGRAM_UTF8_CHECK", Plumbing, true, "Off when the program was built with --unsafe-skip-utf8-check");
pub const LIFELINE: Var<Text> = text("_MORLOC_LIFELINE", Plumbing, "Pipe end that tells a child its nexus has ended");
pub const BUILD_ID: Var<Text> = text("_MORLOC_BUILD_ID", Plumbing, "Build id of the libmorloc the nexus loaded, in hex");
pub const POOL_HASH: Var<Text> = text("_MORLOC_POOL_HASH", Plumbing, "Fingerprint of a pool's source, in hex");
pub const BENCH_RECORDS: Var<Path> = path("_MORLOC_BENCH_RECORDS", Plumbing, "", "File a benchmarking run records timings in");
pub const RUN_DIR: Var<Path> = path("_MORLOC_RUN_DIR", Plumbing, "", "Directory of the run this process belongs to");
pub const RUN_PARENT_PID: Var<Auto> = auto("_MORLOC_RUN_PARENT_PID", Plumbing, "", 1, i32::MAX as u64, "Process that started the run in _MORLOC_RUN_DIR");
pub const PROG_NAME: Var<Text> = text("_MORLOC_PROG_NAME", Plumbing, "Name the program was invoked as");
pub const STANDALONE_CHILD: Var<Text> =
    text("_MORLOC_STANDALONE_CHILD", Plumbing, "Place of the program in a standalone child's arguments");
pub const INIT_VERBOSE: Var<Flag> = flag("_MORLOC_INIT_VERBOSE", Ambient, false, "The runtime install script prints what it does");
pub const ENV: Var<Text> = text("_MORLOC_ENV", Ambient, "Name of the managed environment the compiler runs in");
pub const IMMUTABLE: Var<Flag> = flag("_MORLOC_IMMUTABLE", Ambient, false, "The managed environment may not be changed");
pub const BUILD_HOOK: Var<Path> = path("_MORLOC_BUILD_HOOK", Ambient, "", "Program that provisions a build's dependencies");
pub const BIN: Var<Path> = path("_MORLOC_BIN", Ambient, "", "The compiler that started a build hook");
pub const STRICT_CONDA: Var<Flag> = flag("_MORLOC_STRICT_CONDA", Ambient, false, "Build only against the active conda prefix");
pub const INIT_INCREMENTAL: Var<Flag> = flag("_MORLOC_INIT_INCREMENTAL", Ambient, false, "Init rebuilds only what changed");
pub const ENV_STORE: Var<Path> = path("_MORLOC_ENV_STORE", Ambient, "", "Directory of mim's environments");
pub const PIXI: Var<Path> = path("_MORLOC_PIXI", Ambient, "", "The pixi executable mim uses");
pub const PIXI_DIR: Var<Path> = path("_MORLOC_PIXI_DIR", Ambient, "", "Directory of mim's pixi installation");
pub const ENV_CONTRACT: Var<Auto> = auto("_MORLOC_ENV_CONTRACT", Ambient, "", 0, u64::MAX, "The env_version MAJOR the manager speaks");

pub const TEST_CHILD: Var<Text> = text("MORLOC_TEST_CHILD", Test, "The test a re-executed test binary runs as a child");
pub const TEST_MOVES: Var<Flag> = flag("MORLOC_TEST_MOVES", Test, true, "Generated C++ and Rust move values");
pub const TEST_EMIT_ONLY: Var<Flag> = flag("MORLOC_TEST_EMIT_ONLY", Test, false, "morloc make writes the pool sources and compiles none");
pub const TEST_STANDALONE: Var<Path> = path("MORLOC_TEST_STANDALONE", Test, "", "morloc make writes one whole-run executable to this path");
pub const TEST_STANDALONE_MUSL: Var<Flag> = flag("MORLOC_TEST_STANDALONE_MUSL", Test, false, "That executable is static, built for musl");
pub const TEST_CPP_CHEAP_CHECK: Var<Flag> =
    flag("MORLOC_TEST_CPP_CHEAP_CHECK", Test, false, "C++ pools check the pure cheapness test against rendering");
pub const TEST_CPP_FORM_PROBE: Var<Flag> =
    flag("MORLOC_TEST_CPP_FORM_PROBE", Test, false, "C++ pools check each call's form against g++'s choice");
pub const TEST_SELF_CALL: Var<Flag> = flag("MORLOC_TEST_SELF_CALL", Test, true, "Off makes a pool's call to its own socket fail");
pub const TEST_ARROW_BORROW: Var<Flag> = flag("MORLOC_TEST_ARROW_BORROW", Test, true, "Tables in shared memory are borrowed, not copied");
pub const TEST_SHADOW_ELABORATE: Var<Flag> = flag("MORLOC_TEST_SHADOW_ELABORATE", Test, false, "The compiler runs the shadow elaborator");
pub const TEST_REQUIRE_NAMESPACES: Var<Flag> = flag("MORLOC_TEST_REQUIRE_NAMESPACES", Test, false, "Namespace tests fail rather than skip");
pub const TEST_MUTATIONS: Var<Int> = int("MORLOC_TEST_MUTATIONS", Test, 400, 0, u64::MAX, "Rounds of the reader mutation test");
pub const TEST_LAYOUT_PROP_CASES: Var<Int> = int("MORLOC_TEST_LAYOUT_PROP_CASES", Test, 200, 0, u64::MAX, "Cases each layout property test runs");
pub const TEST_LAYOUT_PROP_SEED: Var<Auto> = auto("MORLOC_TEST_LAYOUT_PROP_SEED", Test, "fixed seeds", 0, u64::MAX, "Seed of the layout property tests");
pub const TEST_BENCH_SCALE: Var<Int> = int("MORLOC_TEST_BENCH_SCALE", Test, 1, 1, u64::MAX, "Size multiplier of the layout benchmarks");
pub const TEST_BENCH_ONLY: Var<Text> = text("MORLOC_TEST_BENCH_ONLY", Test, "Layout benchmarks to run, comma-separated");
pub const TEST_BENCH_STREAM: Var<Path> = path("MORLOC_TEST_BENCH_STREAM", Test, "", "Stream file a layout benchmark reads");
pub const TEST_BENCH_SCHEMA: Var<Text> = text("MORLOC_TEST_BENCH_SCHEMA", Test, "Schema of MORLOC_TEST_BENCH_STREAM");
pub const TEST_BENCH_DEEP: Var<Flag> = flag("MORLOC_TEST_BENCH_DEEP", Test, false, "Stream benchmarks also run their deep cases");
pub const TEST_BUILD_PROBE: Var<Text> = text("MORLOC_TEST_BUILD_PROBE", Test, "What the build-id probe child does");
pub const TEST_SELECT: Var<Choice> =
    var("MORLOC_TEST_SELECT", Test, Choice { words: &["unit", "golden", "all"], default: "all" }, "Part of the Haskell test tree to run");
pub const TEST_SHARD: Var<Text> = text("MORLOC_TEST_SHARD", Test, "Golden shard to run, i/n");
pub const TEST_LEVEL: Var<Text> = text("MORLOC_TEST_LEVEL", Test, "Depth of the stress and daemon suites");
pub const TEST_GOLDEN_SNAPSHOT: Var<Path> = path("MORLOC_TEST_GOLDEN_SNAPSHOT", Test, "", "Directory golden test outputs are copied to");
pub const TEST_WRITE_SCHEMA_CORPUS: Var<Flag> = flag("MORLOC_TEST_WRITE_SCHEMA_CORPUS", Test, false, "The schema hint test rewrites its corpus");
pub const TEST_STRESS_LANGS: Var<Text> = text("MORLOC_TEST_STRESS_LANGS", Test, "Languages the stress suite runs");
pub const TEST_STRESS_WORKLOADS: Var<Text> = text("MORLOC_TEST_STRESS_WORKLOADS", Test, "Workloads the stress suite runs");
pub const TEST_MANAGER: Var<Path> = path("MORLOC_TEST_MANAGER", Test, "", "The mim executable the manager suite tests");
pub const TEST_PORT: Var<Auto> = auto("MORLOC_TEST_PORT", Test, "", 1, 65535, "Port the manager suite serves on");
pub const TEST_AUTH_PORT: Var<Auto> = auto("MORLOC_TEST_AUTH_PORT", Test, "", 1, 65535, "Port the manager suite's auth test serves on");

/// Names morloc read before ENV-1 gave each its namespace and kind (ENV-11).
pub const RETIRED: &[Var<Retired>] = &[
    retired("MORLOC_NO_SHM", "Use MORLOC_SHM=off"),
    retired("MORLOC_SKIP_NULL_CHECK", "Use MORLOC_NULL_CHECK=off"),
    retired("MORLOC_SKIP_UTF8_CHECK", "Use MORLOC_UTF8_CHECK=off"),
    retired("MORLOC_EVAL_ALLOW_NO_AUTH", "Use MORLOC_EVAL_AUTH=off"),
    retired("MORLOC_INLINE_SIZE", "Use MORLOC_INLINE_BYTES"),
    retired("MORLOC_DEBUG_CACHE_MAX", "Use MORLOC_DEBUG_CACHE_MAX_BYTES"),
    retired("MORLOC_R_GC_BUDGET", "Use MORLOC_R_GC_BUDGET_BYTES"),
    retired("MORLOC_FORK_HEAP_PAD", "Use MORLOC_FORK_HEAP_PAD_BYTES"),
    retired("MORLOC_SHM_STATS", "Use MORLOC_SHM_STATS_PATH"),
    retired("MORLOC_TRACE_CLOSE", "Use MORLOC_TRACE=ipc"),
    retired("MORLOC_ARROW_STATS", "Use MORLOC_TRACE=arrow"),
    retired("MORLOC_RUST_DIR", "Use MORLOC_RUNTIME_DIR"),
    retired("MORLOC_PAR_POOL", "Removed, with no replacement"),
    retired("MORLOC_PY_POOL", "Removed, with no replacement"),
    retired("MORLOC_RUN_BASE", "Removed, with no replacement"),
    retired("MORLOC_ENV", "Use _MORLOC_ENV and _MORLOC_ENV_CONTRACT; upgrade mim"),
    retired("MORLOC_IMMUTABLE", "Use _MORLOC_IMMUTABLE; upgrade mim"),
    retired("MORLOC_BUILD_HOOK", "Use _MORLOC_BUILD_HOOK; upgrade mim"),
    retired("MORLOC_BIN", "Use _MORLOC_BIN; upgrade mim"),
    retired("MORLOC_STRICT_CONDA", "Use _MORLOC_STRICT_CONDA; upgrade mim"),
    retired("MORLOC_INIT_INCREMENTAL", "Use _MORLOC_INIT_INCREMENTAL; upgrade mim"),
    retired("MORLOC_ENV_STORE", "Use _MORLOC_ENV_STORE; upgrade mim"),
    retired("MORLOC_PIXI", "Use _MORLOC_PIXI; upgrade mim"),
    retired("MORLOC_PIXI_DIR", "Use _MORLOC_PIXI_DIR; upgrade mim"),
    retired("MORLOC_INIT_VERBOSE", "Use _MORLOC_INIT_VERBOSE"),
    retired("MORLOC_NEXUS_PATH", "Use _MORLOC_NEXUS_PATH"),
    retired("MORLOC_MANIFEST_PATH", "Use _MORLOC_MANIFEST_PATH"),
    retired("MORLOC_NEXUS_STDIO_SOCK", "Use _MORLOC_NEXUS_STDIO_SOCK"),
    retired("MORLOC_STDOUT", "Use _MORLOC_STDOUT"),
    retired("MORLOC_CODE_CHECKS", "Use _MORLOC_CODE_CHECKS"),
    retired("MORLOC_PROGRAM_SKIPS_UTF8_CHECK", "Use _MORLOC_PROGRAM_UTF8_CHECK=off"),
    retired("MORLOC_LIFELINE", "Use _MORLOC_LIFELINE"),
    retired("MORLOC_BUILD_ID", "Use _MORLOC_BUILD_ID"),
    retired("MORLOC_POOL_HASH", "Use _MORLOC_POOL_HASH"),
    retired("MORLOC_BENCH_RECORDS", "Use _MORLOC_BENCH_RECORDS"),
    retired("MORLOC_RUN_DIR", "Use _MORLOC_RUN_DIR"),
    retired("MORLOC_RUN_PARENT_PID", "Use _MORLOC_RUN_PARENT_PID"),
    retired("MORLOC_PROG_NAME", "Use _MORLOC_PROG_NAME"),
    retired("MORLOC_CHECK_OWNERSHIP", "Removed, with no replacement"),
    retired("MORLOC_TEST_CHECK_OWNERSHIP", "Removed, with no replacement"),
    retired("MORLOC_NO_MOVES", "Use MORLOC_TEST_MOVES=off"),
    retired("MORLOC_FORBID_SELF_CALL", "Use MORLOC_TEST_SELF_CALL=off"),
    retired("MORLOC_ARROW_NO_BORROW", "Use MORLOC_TEST_ARROW_BORROW=off"),
    retired("MORLOC_SHADOW_ELABORATE", "Use MORLOC_TEST_SHADOW_ELABORATE"),
    retired("MORLOC_REQUIRE_NAMESPACES", "Use MORLOC_TEST_REQUIRE_NAMESPACES"),
    retired("MORLOC_LAYOUT_PROP_CASES", "Use MORLOC_TEST_LAYOUT_PROP_CASES"),
    retired("MORLOC_LAYOUT_PROP_SEED", "Use MORLOC_TEST_LAYOUT_PROP_SEED"),
    retired("MORLOC_BENCH_SCALE", "Use MORLOC_TEST_BENCH_SCALE"),
    retired("MORLOC_BENCH_ONLY", "Use MORLOC_TEST_BENCH_ONLY"),
    retired("MORLOC_BENCH_STREAM", "Use MORLOC_TEST_BENCH_STREAM"),
    retired("MORLOC_BENCH_SCHEMA", "Use MORLOC_TEST_BENCH_SCHEMA"),
    retired("MORLOC_GOLDEN_SNAPSHOT", "Use MORLOC_TEST_GOLDEN_SNAPSHOT"),
    retired("MORLOC_WRITE_SCHEMA_CORPUS", "Use MORLOC_TEST_WRITE_SCHEMA_CORPUS"),
    retired("MORLOC_STRESS_LANGS", "Use MORLOC_TEST_STRESS_LANGS"),
    retired("MORLOC_STRESS_WORKLOADS", "Use MORLOC_TEST_STRESS_WORKLOADS"),
    retired("MORLOC_MANAGER", "Use MORLOC_TEST_MANAGER"),
    retired("MORLOC_CLASSIFIER_TEST_CHILD", "Use MORLOC_TEST_CHILD"),
    retired("MORLOC_FOLD_TEST_CHILD", "Use MORLOC_TEST_CHILD"),
    retired("MORLOC_LEAF_PROPS_CHILD", "Use MORLOC_TEST_CHILD"),
    retired("MORLOC_ORIGIN_TEST_CHILD", "Use MORLOC_TEST_CHILD"),
    retired("MORLOC_PANIC_TEST_CHILD", "Use MORLOC_TEST_CHILD"),
    retired("MORLOC_RAW_WRITE_TEST_CHILD", "Use MORLOC_TEST_CHILD"),
    retired("MORLOC_RUNTIME_FAILURE_TEST_CHILD", "Use MORLOC_TEST_CHILD"),
    retired("MORLOC_SHM17_CHILD", "Use MORLOC_TEST_CHILD"),
    retired("MORLOC_POOL_DEATH_SCENARIO", "Use MORLOC_TEST_CHILD"),
    retired("MORLOC_REAP_WAITS_SCENARIO", "Use MORLOC_TEST_CHILD"),
];

pub const TABLE: &[&dyn Entry] = &[
    &HOME, &STATE, &RUNTIME_DIR, &LANG_PARAMS, &NEXUS, &BIN_LINK, &BIN_LINK_DIR, &WORKSPACE, &TMPDIR, &KEEP_FILE_PACKETS,
    &LOG_DIR, &SUMMARY, &QUIET, &TRACE, &DEBUG_DIR, &DEBUG_CACHE_DEPTH, &DEBUG_CACHE_MAX_BYTES,
    &DEBUG_RECURSION_CAP, &VERIFY_INDEX, &SHM, &SHM_POISON, &SHM_STATS_PATH, &NULL_CHECK, &UTF8_CHECK,
    &EVAL_AUTH, &MCP_TOKEN, &BRIDGE_SOCKET, &INLINE_BYTES, &R_GC_BUDGET_BYTES, &FORK_HEAP_PAD_BYTES,
    &MALLOC_TUNING, &HEAP_TRIM_IDLE_MS, &WRITE_BUFFER_BYTES, &IFILE_CACHE_BYTES, &VIEW_MAX_BUFFER_BYTES, &CHANNEL_DEPTH,
    &CACHE_BASE, &CACHE_COMPRESSION_LEVEL, &REGISTRY_SLOT_COUNT, &FRAME_WORKERS, &WRITE_BEHIND_DEPTH,
    &POOL_IDLE_TIMEOUT_MS, &FILE_MAX_SCAN_SUBPACKETS, &CSV_SNIFF_ROWS, &THREADS,
    &MODULE_NAME, &MODULE_LIBRARY, &MODULE_VERSION, &MODULE_DIR, &PLANE_DIR, &EXPOSE_CPP_DIR, &EXPOSE_PY_DIR,
    &EXPOSE_R_DIR, &EXPOSE_LIB_DIR,
    &NEXUS_PATH, &MANIFEST_PATH, &NEXUS_STDIO_SOCK, &STDOUT, &CODE_CHECKS, &PROGRAM_UTF8_CHECK, &LIFELINE,
    &BUILD_ID, &POOL_HASH, &BENCH_RECORDS, &RUN_DIR, &RUN_PARENT_PID, &PROG_NAME, &STANDALONE_CHILD, &INIT_VERBOSE, &ENV,
    &IMMUTABLE, &BUILD_HOOK, &BIN, &STRICT_CONDA, &INIT_INCREMENTAL, &ENV_STORE, &PIXI, &PIXI_DIR, &ENV_CONTRACT,
    &TEST_CHILD, &TEST_MOVES, &TEST_EMIT_ONLY, &TEST_STANDALONE, &TEST_STANDALONE_MUSL, &TEST_CPP_CHEAP_CHECK, &TEST_CPP_FORM_PROBE, &TEST_SELF_CALL, &TEST_ARROW_BORROW,
    &TEST_SHADOW_ELABORATE, &TEST_REQUIRE_NAMESPACES, &TEST_MUTATIONS, &TEST_LAYOUT_PROP_CASES,
    &TEST_LAYOUT_PROP_SEED, &TEST_BENCH_SCALE, &TEST_BENCH_ONLY, &TEST_BENCH_STREAM, &TEST_BENCH_SCHEMA,
    &TEST_BENCH_DEEP, &TEST_BUILD_PROBE, &TEST_SELECT, &TEST_SHARD, &TEST_LEVEL, &TEST_GOLDEN_SNAPSHOT,
    &TEST_WRITE_SCHEMA_CORPUS, &TEST_STRESS_LANGS, &TEST_STRESS_WORKLOADS, &TEST_MANAGER, &TEST_PORT,
    &TEST_AUTH_PORT,
];

pub trait Entry: Sync {
    fn name(&self) -> &'static str;
    fn space(&self) -> Space;
    fn doc(&self) -> &'static str;
    fn kind(&self) -> String;
    fn default(&self) -> String;
    /// Parse a value as this variable would be read.
    fn check(&self, value: Option<&OsStr>) -> Result<(), EnvError>;
}

macro_rules! entry {
    ($k:ty, $kind:expr, $default:expr, $check:expr) => {
        impl Entry for Var<$k> {
            fn name(&self) -> &'static str {
                self.name
            }
            fn space(&self) -> Space {
                self.space
            }
            fn doc(&self) -> &'static str {
                self.doc
            }
            fn kind(&self) -> String {
                ($kind)(&self.kind)
            }
            fn default(&self) -> String {
                ($default)(&self.kind)
            }
            fn check(&self, value: Option<&OsStr>) -> Result<(), EnvError> {
                ($check)(self, value)
            }
        }
    };
}

entry!(Flag, |_: &Flag| "bool".to_string(), |k: &Flag| on_off(k.default).to_string(), |v: &Var<Flag>, x| v.parse(x).map(drop));
entry!(Bytes, |_: &Bytes| "bytes".to_string(), |k: &Bytes| show_bytes(k.default), |v: &Var<Bytes>, x| v.parse(x).map(drop));
entry!(Int, |_: &Int| "int".to_string(), |k: &Int| k.default.to_string(), |v: &Var<Int>, x| v.parse(x).map(drop));
entry!(Auto, |_: &Auto| "int".to_string(), |k: &Auto| k.default.to_string(), |v: &Var<Auto>, x| v.parse(x).map(drop));
entry!(Path, |_: &Path| "path".to_string(), |k: &Path| k.default.to_string(), |_: &Var<Path>, _| Ok(()));
entry!(Text, |_: &Text| "text".to_string(), |k: &Text| k.default.to_string(), |v: &Var<Text>, x| v.parse(x).map(drop));
entry!(
    Choice,
    |k: &Choice| format!("enum({})", k.words.join("|")),
    |k: &Choice| k.default.to_string(),
    |v: &Var<Choice>, x| v.parse(x).map(drop)
);
entry!(Topics, |k: &Topics| format!("topics({})", k.words.join("|")), |_: &Topics| String::new(), |v: &Var<Topics>, x| v
    .parse(x)
    .map(drop));
entry!(Retired, |_: &Retired| "retired".to_string(), |_: &Retired| String::new(), |v: &Var<Retired>, x| v.parse(x));

fn on_off(b: bool) -> &'static str {
    if b {
        "on"
    } else {
        "off"
    }
}

fn show_bytes(n: u64) -> String {
    for (unit, size) in [("GiB", GIB), ("MiB", MIB), ("KiB", KIB)] {
        if n >= size && n % size == 0 {
            return format!("{}{unit}", n / size);
        }
    }
    n.to_string()
}

fn raw(name: &str) -> Option<OsString> {
    std::env::var_os(name).filter(|v| !v.is_empty())
}

fn nonempty(value: Option<&OsStr>) -> Option<&OsStr> {
    value.filter(|v| !v.is_empty())
}

impl<K> Var<K> {
    fn error(&self, value: &str, reason: impl Into<String>) -> EnvError {
        EnvError { name: self.name, value: value.to_string(), reason: reason.into() }
    }

    fn text_of<'a>(&self, value: &'a OsStr) -> Result<&'a str, EnvError> {
        value.to_str().ok_or_else(|| self.error(&value.to_string_lossy(), "not valid UTF-8"))
    }

    /// Whether the variable is set to a non-empty value.
    pub fn is_set(&self) -> bool {
        raw(self.name).is_some()
    }
}

pub const TRUE_WORDS: [&str; 4] = ["1", "true", "yes", "on"];
pub const FALSE_WORDS: [&str; 4] = ["0", "false", "no", "off"];

impl Var<Flag> {
    pub fn parse(&self, value: Option<&OsStr>) -> Result<bool, EnvError> {
        let Some(v) = nonempty(value) else { return Ok(self.kind.default) };
        let s = self.text_of(v)?;
        if TRUE_WORDS.iter().any(|w| s.eq_ignore_ascii_case(w)) {
            Ok(true)
        } else if FALSE_WORDS.iter().any(|w| s.eq_ignore_ascii_case(w)) {
            Ok(false)
        } else {
            Err(self.error(s, "not a boolean; use 1, true, yes or on, or 0, false, no or off"))
        }
    }

    pub fn get(&self) -> Result<bool, EnvError> {
        self.parse(raw(self.name).as_deref())
    }
}

pub const UNITS: &str = "B; K or KiB, M or MiB, G or GiB, T or TiB (powers of 1024); KB, MB, GB, TB (powers of 1000)";

/// The size `s` names in bytes (ENV-4).
pub fn parse_size(s: &str) -> Result<u64, String> {
    let digits = s.bytes().take_while(u8::is_ascii_digit).count();
    let (number, rest) = s.split_at(digits);
    if rest.starts_with('.') || rest.starts_with(',') && rest[1..].starts_with(|c: char| c.is_ascii_digit()) {
        return Err("fractional sizes are not allowed; use an integer in a smaller unit, e.g. 1536M for 1.5G".into());
    }
    if s.starts_with('-') {
        return Err("a size cannot be negative".into());
    }
    if number.is_empty() {
        return Err("a size is a decimal integer, then an optional unit".into());
    }
    let unit = rest.strip_prefix(' ').unwrap_or(rest);
    let scale: u64 = match unit.to_ascii_lowercase().as_str() {
        "" if rest.is_empty() => 1,
        "b" => 1,
        "k" | "kib" => 1 << 10,
        "m" | "mib" => 1 << 20,
        "g" | "gib" => 1 << 30,
        "t" | "tib" => 1 << 40,
        "kb" => 1_000,
        "mb" => 1_000_000,
        "gb" => 1_000_000_000,
        "tb" => 1_000_000_000_000,
        _ => return Err(format!("unknown unit {unit:?}; the units are {UNITS}")),
    };
    number
        .parse::<u64>()
        .ok()
        .and_then(|n| n.checked_mul(scale))
        .ok_or_else(|| format!("a size is at most {} bytes", u64::MAX))
}

/// The integer `s` names (ENV-5).
pub fn parse_int(s: &str) -> Result<u64, String> {
    if s.is_empty() || !s.bytes().all(|b| b.is_ascii_digit()) {
        return Err("not a decimal integer".into());
    }
    s.parse::<u64>().map_err(|_| format!("at most {} is allowed", u64::MAX))
}

fn in_range<K>(var: &Var<K>, s: &str, n: u64, min: u64, max: u64) -> Result<u64, EnvError> {
    if n < min || n > max {
        let bound = match (min, max) {
            (0, max) => format!("at most {max}"),
            (min, u64::MAX) => format!("at least {min}"),
            (min, max) => format!("between {min} and {max}"),
        };
        return Err(var.error(s, format!("must be {bound}")));
    }
    Ok(n)
}

impl Var<Bytes> {
    pub fn parse(&self, value: Option<&OsStr>) -> Result<u64, EnvError> {
        let Some(v) = nonempty(value) else { return Ok(self.kind.default) };
        let s = self.text_of(v)?;
        let n = parse_size(s).map_err(|why| self.error(s, why))?;
        in_range(self, s, n, self.kind.min, self.kind.max)
    }

    pub fn get(&self) -> Result<u64, EnvError> {
        self.parse(raw(self.name).as_deref())
    }
}

impl Var<Int> {
    pub fn parse(&self, value: Option<&OsStr>) -> Result<u64, EnvError> {
        let Some(v) = nonempty(value) else { return Ok(self.kind.default) };
        let s = self.text_of(v)?;
        let n = parse_int(s).map_err(|why| self.error(s, why))?;
        in_range(self, s, n, self.kind.min, self.kind.max)
    }

    pub fn get(&self) -> Result<u64, EnvError> {
        self.parse(raw(self.name).as_deref())
    }
}

impl Var<Auto> {
    /// `None` when unset: the reader computes the default.
    pub fn parse(&self, value: Option<&OsStr>) -> Result<Option<u64>, EnvError> {
        let Some(v) = nonempty(value) else { return Ok(None) };
        let s = self.text_of(v)?;
        let n = parse_int(s).map_err(|why| self.error(s, why))?;
        in_range(self, s, n, self.kind.min, self.kind.max).map(Some)
    }

    pub fn get(&self) -> Result<Option<u64>, EnvError> {
        self.parse(raw(self.name).as_deref())
    }
}

impl Var<Path> {
    pub fn get(&self) -> Option<PathBuf> {
        raw(self.name).map(PathBuf::from)
    }
}

impl Var<Text> {
    pub fn parse(&self, value: Option<&OsStr>) -> Result<Option<String>, EnvError> {
        nonempty(value).map(|v| self.text_of(v).map(str::to_string)).transpose()
    }

    pub fn get(&self) -> Result<Option<String>, EnvError> {
        self.parse(raw(self.name).as_deref())
    }
}

impl Var<Choice> {
    pub fn parse(&self, value: Option<&OsStr>) -> Result<&'static str, EnvError> {
        let Some(v) = nonempty(value) else { return Ok(self.kind.default) };
        let s = self.text_of(v)?;
        self.kind
            .words
            .iter()
            .find(|w| **w == s)
            .copied()
            .ok_or_else(|| self.error(s, format!("must be one of {}", self.kind.words.join(", "))))
    }

    pub fn get(&self) -> Result<&'static str, EnvError> {
        self.parse(raw(self.name).as_deref())
    }
}

impl Var<Retired> {
    pub fn parse(&self, value: Option<&OsStr>) -> Result<(), EnvError> {
        match nonempty(value) {
            None => Ok(()),
            Some(v) => Err(self.error(&v.to_string_lossy(), format!("retired, and morloc no longer reads it. {}.", self.doc))),
        }
    }
}

/// The topics a `Topics` variable turns on, as bits in the order of its words.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub struct TopicSet(pub u32);

impl Var<Topics> {
    pub fn parse(&self, value: Option<&OsStr>) -> Result<TopicSet, EnvError> {
        let Some(v) = nonempty(value) else { return Ok(TopicSet(0)) };
        let s = self.text_of(v)?;
        let mut set = 0u32;
        for word in s.split(',') {
            if word == "all" {
                set = (1 << self.kind.words.len()) - 1;
            } else if let Some(i) = self.kind.words.iter().position(|w| *w == word) {
                set |= 1 << i;
            } else {
                return Err(self.error(s, format!("unknown topic {word:?}; the topics are {} and all", self.kind.words.join(", "))));
            }
        }
        Ok(TopicSet(set))
    }

    pub fn get(&self) -> Result<TopicSet, EnvError> {
        self.parse(raw(self.name).as_deref())
    }

    pub fn has(&self, set: TopicSet, topic: &str) -> bool {
        self.kind.words.iter().position(|w| *w == topic).is_some_and(|i| set.0 & (1 << i) != 0)
    }
}

/// Check every user setting, every retired name (ENV-11) and the manager's
/// contract (ENV-12), as the nexus does before it starts a pool.
pub fn check_user_settings() -> Result<(), EnvError> {
    check_settings(|n| std::env::var_os(n))
}

fn check_settings(get: impl Fn(&str) -> Option<OsString>) -> Result<(), EnvError> {
    for e in entries().filter(|e| matches!(e.space(), Space::User | Space::Retired)) {
        e.check(get(e.name()).as_deref())?;
    }
    check_contract(get(ENV.name).as_deref(), get(ENV_CONTRACT.name).as_deref())
}

/// The env_version MAJOR this side speaks.
pub fn env_major() -> u64 {
    ENV_VERSION.split('.').next().and_then(|m| m.parse().ok()).unwrap_or(0)
}

/// ENV-12: a manager that starts morloc names the contract it speaks, and it
/// must be this one.
pub fn check_contract(env: Option<&OsStr>, contract: Option<&OsStr>) -> Result<(), EnvError> {
    let theirs = match ENV_CONTRACT.parse(contract)? {
        Some(m) => m,
        None if nonempty(env).is_some() => {
            return Err(ENV_CONTRACT.error(
                "",
                format!(
                    "is unset, but {} is: the manager that started morloc does not speak env_version {ENV_VERSION}; upgrade the manager (mim)",
                    ENV.name
                ),
            ))
        }
        None => return Ok(()),
    };
    let ours = env_major();
    if theirs == ours {
        return Ok(());
    }
    let upgrade = if theirs > ours { "upgrade morloc" } else { "upgrade the manager (mim)" };
    Err(ENV_CONTRACT.error(
        &theirs.to_string(),
        format!("the manager speaks env_version {theirs}, but morloc speaks env_version {ENV_VERSION}; {upgrade}"),
    ))
}

/// Whether a child of the nexus may inherit `name` (ENV-9).
pub fn inheritable(name: &OsStr) -> bool {
    let n = name.as_encoded_bytes();
    if n == MCP_TOKEN.name.as_bytes() {
        return false;
    }
    !n.starts_with(b"_MORLOC_") || TABLE.iter().any(|e| e.space() == Space::Ambient && e.name().as_bytes() == n)
}

/// Report an invalid setting read where no error can be returned, and exit.
/// The nexus checks every user setting before it starts a pool, so a pool
/// reaches this only when started some other way.
pub fn exit_on(e: EnvError) -> ! {
    eprintln!("morloc: {e}");
    std::process::exit(2)
}

fn user_home() -> Option<PathBuf> {
    #[allow(deprecated)]
    raw("HOME").map(PathBuf::from).or_else(std::env::home_dir).filter(|p| !p.as_os_str().is_empty())
}

/// MORLOC_HOME, else ~/.local/share/morloc (ENV-6).
pub fn morloc_home() -> Option<PathBuf> {
    home_from(std::env::var_os(HOME.name), user_home())
}

fn home_from(morloc_home: Option<OsString>, user_home: Option<PathBuf>) -> Option<PathBuf> {
    nonempty(morloc_home.as_deref()).map(PathBuf::from).or_else(|| user_home.map(|h| h.join(".local/share/morloc")))
}

/// MORLOC_STATE, else the morloc home (ENV-6).
pub fn morloc_state() -> Option<PathBuf> {
    STATE.get().or_else(morloc_home)
}

/// MORLOC_TMPDIR, else TMPDIR, else /tmp (ENV-6).
pub fn temp_base() -> PathBuf {
    temp_setting().map_or_else(|| PathBuf::from("/tmp"), |(_, dir)| dir)
}

/// The setting that names the base of temporary files, and its value: the
/// first of MORLOC_TMPDIR and TMPDIR that is set.
pub fn temp_setting() -> Option<(&'static str, PathBuf)> {
    TMPDIR.get().map(|d| (TMPDIR.name, d)).or_else(|| raw(USER_TMPDIR).map(|d| (USER_TMPDIR, PathBuf::from(d))))
}

pub const USER_TMPDIR: &str = "TMPDIR";

/// MORLOC_CACHE_BASE, else $XDG_CACHE_HOME/morloc/cache, else
/// ~/.cache/morloc/cache (ENV-6).
pub fn cache_base() -> Option<PathBuf> {
    CACHE_BASE
        .get()
        .or_else(|| raw("XDG_CACHE_HOME").map(|d| PathBuf::from(d).join("morloc/cache")))
        .or_else(|| user_home().map(|h| h.join(".cache/morloc/cache")))
}

/// The live variables, then the retired names.
pub fn entries() -> impl Iterator<Item = &'static dyn Entry> {
    TABLE.iter().copied().chain(RETIRED.iter().map(|r| r as &dyn Entry))
}

/// model/runtime/env.tsv, as the table gives it.
pub fn tsv() -> String {
    let mut out = String::from("name\tkind\tdefault\tnamespace\tdoc\n");
    for e in entries() {
        out += &format!("{}\t{}\t{}\t{}\t{}\n", e.name(), e.kind(), e.default(), e.space().word(), e.doc());
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn os(s: &str) -> Option<&OsStr> {
        Some(OsStr::new(s))
    }

    #[test]
    fn a_boolean_takes_four_words_each_way_in_any_case() {
        for w in ["1", "true", "TRUE", "True", "yes", "YES", "on", "On"] {
            assert_eq!(SHM.parse(os(w)), Ok(true), "{w}");
        }
        for w in ["0", "false", "FALSE", "no", "No", "off", "OFF"] {
            assert_eq!(SHM.parse(os(w)), Ok(false), "{w}");
        }
    }

    #[test]
    fn an_unset_or_empty_boolean_is_its_default() {
        assert_eq!(SHM.parse(None), Ok(true));
        assert_eq!(SHM.parse(os("")), Ok(true));
        assert_eq!(QUIET.parse(None), Ok(false));
        assert_eq!(QUIET.parse(os("")), Ok(false));
    }

    #[test]
    fn any_other_boolean_is_an_error_naming_the_variable_and_value() {
        for w in ["2", "y", "n", "enable", " 1", "1 ", "o n", "truee", "-1", "01"] {
            let e = SHM.parse(os(w)).unwrap_err();
            assert_eq!((e.name, e.value.as_str()), ("MORLOC_SHM", w));
            assert!(e.to_string().contains("MORLOC_SHM") && e.to_string().contains("yes"), "{e}");
        }
    }

    #[test]
    fn a_size_takes_every_unit_in_any_case() {
        let cases: &[(&str, u64)] = &[
            ("0", 0),
            ("7", 7),
            ("007", 7),
            ("5b", 5),
            ("5B", 5),
            ("2k", 2048),
            ("2K", 2048),
            ("2KiB", 2048),
            ("2kib", 2048),
            ("2KIB", 2048),
            ("3m", 3 << 20),
            ("3MiB", 3 << 20),
            ("4g", 4 << 30),
            ("4GiB", 4 << 30),
            ("5t", 5 << 40),
            ("5TiB", 5 << 40),
            ("2kb", 2_000),
            ("2KB", 2_000),
            ("3MB", 3_000_000),
            ("3mb", 3_000_000),
            ("4GB", 4_000_000_000),
            ("5TB", 5_000_000_000_000),
            ("16 MiB", 16 << 20),
            ("1 b", 1),
            ("18446744073709551615", u64::MAX),
            ("16777215T", 16777215 << 40),
        ];
        for (s, n) in cases {
            assert_eq!(parse_size(s), Ok(*n), "{s}");
        }
    }

    #[test]
    fn a_size_rejects_fractions_signs_spaces_and_unknown_units() {
        let fraction = parse_size("1.5g").unwrap_err();
        assert!(fraction.contains("fractional"), "{fraction}");
        assert!(parse_size("0.5").unwrap_err().contains("fractional"));
        assert!(parse_size("1,5M").unwrap_err().contains("fractional"));
        assert!(parse_size("-1").unwrap_err().contains("negative"));
        assert!(parse_size("-1M").unwrap_err().contains("negative"));
        for s in ["M", "MiB", " 5", "+5", "", " "] {
            assert!(parse_size(s).is_err(), "{s}");
        }
        for s in ["5  M", "5 ", "5M ", "5 M B", "5x", "5KIBB", "5mi", "5kibibytes", "5bytes", "5e3", "0x10", "5_000"] {
            let e = parse_size(s).unwrap_err();
            assert!(e.contains("unknown unit") && e.contains("KiB"), "{s}: {e}");
        }
    }

    #[test]
    fn a_size_past_the_largest_count_is_an_error() {
        for s in ["18446744073709551616", "16777216T", "17TB00", "99999999999999999999999G"] {
            assert!(parse_size(s).is_err(), "{s}");
        }
        assert!(parse_size("18446744073709551616").unwrap_err().contains("at most"));
        assert!(parse_size("16777216TiB").unwrap_err().contains("at most"));
    }

    #[test]
    fn a_size_variable_names_itself_and_keeps_its_bounds() {
        assert_eq!(INLINE_BYTES.parse(None), Ok(65536));
        assert_eq!(INLINE_BYTES.parse(os("")), Ok(65536));
        assert_eq!(INLINE_BYTES.parse(os("1k")), Ok(1024));
        let e = INLINE_BYTES.parse(os("1.5k")).unwrap_err();
        assert_eq!(e.name, "MORLOC_INLINE_BYTES");
        assert!(WRITE_BUFFER_BYTES.parse(os("4095")).unwrap_err().reason.contains("at least 4096"));
        assert_eq!(WRITE_BUFFER_BYTES.parse(os("4K")), Ok(4096));
        assert!(FORK_HEAP_PAD_BYTES.parse(os("2G")).unwrap_err().reason.contains("at most"));
        assert_eq!(FORK_HEAP_PAD_BYTES.parse(os("0")), Ok(0));
    }

    #[test]
    fn an_integer_is_plain_decimal_within_its_bounds() {
        assert_eq!(parse_int("0"), Ok(0));
        assert_eq!(parse_int("0042"), Ok(42));
        assert_eq!(parse_int("18446744073709551615"), Ok(u64::MAX));
        for s in ["", " 1", "1 ", "+1", "-1", "1.0", "1e3", "0x10", "1_000", "1k", "ten"] {
            assert!(parse_int(s).is_err(), "{s}");
        }
        assert!(parse_int("18446744073709551616").unwrap_err().contains("at most"));
        assert_eq!(CHANNEL_DEPTH.parse(None), Ok(4));
        assert_eq!(CHANNEL_DEPTH.parse(os("")), Ok(4));
        assert!(CHANNEL_DEPTH.parse(os("0")).unwrap_err().reason.contains("at least 1"));
        assert!(REGISTRY_SLOT_COUNT.parse(os("65537")).unwrap_err().reason.contains("between 1 and 65536"));
        assert!(CACHE_COMPRESSION_LEVEL.parse(os("10")).unwrap_err().reason.contains("at most 9"));
        assert_eq!(FRAME_WORKERS.parse(None), Ok(None));
        assert_eq!(FRAME_WORKERS.parse(os("3")), Ok(Some(3)));
        assert!(FRAME_WORKERS.parse(os("17")).is_err());
        assert!(FRAME_WORKERS.parse(os("0")).is_err());
    }

    #[test]
    fn an_empty_path_is_unset() {
        assert_eq!(nonempty(os("")), None);
        let user = Some(PathBuf::from("/u"));
        assert_eq!(home_from(Some("".into()), user.clone()), Some(PathBuf::from("/u/.local/share/morloc")));
        assert_eq!(home_from(None, user.clone()), Some(PathBuf::from("/u/.local/share/morloc")));
        assert_eq!(home_from(Some("/m".into()), user), Some(PathBuf::from("/m")));
        assert!(TMPDIR.check(os("")).is_ok());
        assert!(TMPDIR.check(os("/x y")).is_ok());
    }

    #[test]
    fn an_enum_takes_only_its_exact_words() {
        assert_eq!(STDOUT.parse(None), Ok("direct"));
        assert_eq!(STDOUT.parse(os("stage")), Ok("stage"));
        for s in ["Stage", "STAGE", " stage", "stage ", "staged", "other"] {
            let e = STDOUT.parse(os(s)).unwrap_err();
            assert!(e.reason.contains("direct, stage, refused"), "{s}: {e}");
        }
    }

    #[test]
    fn a_topic_list_takes_known_topics_or_all() {
        let set = |s| TRACE.parse(os(s)).unwrap();
        assert_eq!(TRACE.parse(None), Ok(TopicSet(0)));
        assert_eq!(set("packet"), TopicSet(1));
        assert_eq!(set("ipc,arrow"), TopicSet(6));
        assert_eq!(set("all"), TopicSet(7));
        assert_eq!(set("packet,all"), TopicSet(7));
        assert!(TRACE.has(set("ipc"), "ipc") && !TRACE.has(set("ipc"), "arrow"));
        for s in ["1", "Packet", "packet,", ",packet", "packet,,ipc", "packet ipc", "packet, ipc", "close"] {
            let e = TRACE.parse(os(s)).unwrap_err();
            assert!(e.reason.contains("packet, ipc, arrow"), "{s}: {e}");
        }
    }

    #[test]
    fn text_that_is_not_utf8_is_an_error() {
        use std::os::unix::ffi::OsStrExt;
        let bad = OsStr::from_bytes(b"\xff");
        assert!(MCP_TOKEN.parse(Some(bad)).is_err());
        assert!(SHM.parse(Some(bad)).is_err());
        assert_eq!(MCP_TOKEN.parse(os("")), Ok(None));
    }

    #[test]
    fn every_variable_is_declared_once_under_its_namespace() {
        let mut seen = std::collections::HashSet::new();
        for e in entries() {
            let n = e.name();
            assert!(seen.insert(n), "{n} declared twice");
            assert!(n.bytes().all(|b| b.is_ascii_uppercase() || b.is_ascii_digit() || b == b'_'), "{n}");
            let ok = match e.space() {
                Space::Plumbing | Space::Ambient => n.starts_with("_MORLOC_"),
                Space::Test => n.starts_with("MORLOC_TEST_"),
                Space::User | Space::Script => n.starts_with("MORLOC_") && !n.starts_with("MORLOC_TEST_"),
                Space::Retired => n.starts_with("MORLOC_"),
            };
            assert!(ok, "{n} is not named for its namespace {:?}", e.space());
            assert_eq!(n.ends_with("_BYTES"), e.kind() == "bytes", "{n}: ENV-4");
            if e.kind() == "bool" {
                for neg in ["NO_", "SKIP_", "DISABLE_", "FORBID_", "ALLOW_NO_"] {
                    assert!(!n.contains(neg), "{n}: ENV-3 names a boolean positively");
                }
            }
            assert!(!e.doc().is_empty() && !e.doc().ends_with('.') && e.doc().len() <= 60, "{n}: {}", e.doc());
            assert!(!e.doc().contains('\t') && !e.default().contains('\t'));
        }
    }

    #[test]
    fn the_eval_lock_is_waived_only_by_an_off_word() {
        for w in ["1", "on", "true", "yes", ""] {
            assert_eq!(EVAL_AUTH.parse(os(w)), Ok(true), "{w}");
        }
        for w in ["0", "off", "false", "no"] {
            assert_eq!(EVAL_AUTH.parse(os(w)), Ok(false), "{w}");
        }
        assert!(EVAL_AUTH.parse(os("waive")).is_err());
    }

    #[test]
    fn a_default_size_shows_in_its_largest_whole_unit() {
        assert_eq!(show_bytes(0), "0");
        assert_eq!(show_bytes(65536), "64KiB");
        assert_eq!(show_bytes(16 << 20), "16MiB");
        assert_eq!(show_bytes(1 << 30), "1GiB");
        assert_eq!(show_bytes(1000), "1000");
        for e in TABLE.iter().filter(|e| e.kind() == "bytes") {
            assert!(e.check(Some(OsStr::new(&e.default()))).is_ok(), "{}", e.name());
        }
    }

    #[test]
    fn only_plumbing_and_the_token_are_kept_from_children() {
        assert!(inheritable(OsStr::new("_MORLOC_IMMUTABLE")));
        assert!(!inheritable(OsStr::new("_MORLOC_POOL_HASH")));
        assert!(!inheritable(OsStr::new("_MORLOC_ANYTHING")));
        assert!(!inheritable(OsStr::new("MORLOC_MCP_TOKEN")));
        assert!(inheritable(OsStr::new("MORLOC_SHM")));
        assert!(inheritable(OsStr::new("MORLOC_MCP_TOKENS")));
        assert!(inheritable(OsStr::new("PATH")));
    }

    #[test]
    fn a_retired_name_is_an_error_naming_its_replacement() {
        let get = |pairs: &'static [(&'static str, &'static str)]| {
            move |n: &str| pairs.iter().find(|(k, _)| *k == n).map(|(_, v)| OsString::from(v))
        };
        let e = check_settings(get(&[("MORLOC_NO_SHM", "1")])).unwrap_err();
        assert_eq!(e.name, "MORLOC_NO_SHM");
        assert!(e.to_string().contains("retired") && e.to_string().contains("MORLOC_SHM=off"), "{e}");
        let e = check_settings(get(&[("MORLOC_BUILD_HOOK", "/x/mim")])).unwrap_err();
        assert!(e.to_string().contains("_MORLOC_BUILD_HOOK") && e.to_string().contains("upgrade mim"), "{e}");
        assert!(check_settings(get(&[("MORLOC_NO_SHM", "")])).is_ok());
        assert!(check_settings(get(&[("MORLOC_SHM", "off")])).is_ok());
        let live: std::collections::HashSet<_> = TABLE.iter().map(|e| e.name()).collect();
        for r in RETIRED {
            assert!(r.doc.starts_with("Use ") || r.doc == "Removed, with no replacement", "{}: {}", r.name, r.doc);
            for (k, _) in r.doc.match_indices("MORLOC_") {
                let from = if r.doc[..k].ends_with('_') { k - 1 } else { k };
                let name: String = r.doc[from..].chars().take_while(|c| c.is_ascii_uppercase() || c.is_ascii_digit() || *c == '_').collect();
                assert!(live.contains(name.as_str()), "{} names {name}, which is not a live variable", r.name);
            }
            assert!(r.parse(os("x")).is_err() && r.parse(os("")).is_ok() && r.parse(None).is_ok(), "{}", r.name);
        }
    }

    #[test]
    fn the_names_a_pre_table_mim_exports_are_each_refused() {
        let exported: &[(&str, &str)] = &[
            ("MORLOC_ENV", "container"),
            ("MORLOC_BUILD_HOOK", "/opt/morloc-runtime/mim"),
            ("MORLOC_BIN", "/opt/morloc-runtime/morloc"),
            ("MORLOC_PIXI", "/opt/pixi/bin/pixi"),
            ("MORLOC_PIXI_DIR", "/env"),
            ("MORLOC_ENV_STORE", "/opt/morloc-state"),
            ("MORLOC_BIN_LINK_DIR", ""),
        ];
        let lookup = |pairs: Vec<(&'static str, &'static str)>| {
            move |n: &str| pairs.iter().find(|(k, _)| *k == n).map(|(_, v)| OsString::from(v))
        };
        assert!(check_settings(lookup(exported.to_vec())).is_err());
        for (name, value) in exported {
            let r = check_settings(lookup(vec![(*name, *value)]));
            if value.is_empty() {
                assert!(r.is_ok(), "{name}: {r:?}");
            } else {
                let e = r.unwrap_err();
                assert_eq!(e.name, *name);
                assert!(e.to_string().contains(&format!("_{name}")) && e.to_string().contains("upgrade mim"), "{e}");
            }
        }
    }

    #[test]
    fn a_manager_must_name_this_env_version() {
        assert_eq!(env_major(), 1);
        assert!(check_contract(None, None).is_ok());
        assert!(check_contract(os("env"), os("1")).is_ok());
        assert!(check_contract(None, os("1")).is_ok());
        let e = check_contract(os("env"), None).unwrap_err();
        assert!(e.to_string().contains("_MORLOC_ENV_CONTRACT") && e.to_string().contains("upgrade the manager"), "{e}");
        let e = check_contract(os("env"), os("2")).unwrap_err();
        assert!(e.to_string().contains("env_version 2") && e.to_string().contains(ENV_VERSION) && e.to_string().contains("upgrade morloc"), "{e}");
        let e = check_contract(None, os("0")).unwrap_err();
        assert!(e.to_string().contains("env_version 0") && e.to_string().contains("upgrade the manager"), "{e}");
        assert!(check_contract(None, os("one")).is_err());
        assert!(check_contract(None, os("1.0")).is_err());
        assert!(check_contract(os(""), None).is_ok());
    }

    #[test]
    fn the_shared_variables_change_only_with_a_new_env_version() {
        let mut lines: Vec<String> = TABLE
            .iter()
            .filter(|e| matches!(e.space(), Space::User | Space::Ambient))
            .map(|e| format!("{}\t{}\t{}\n", e.name(), e.kind(), e.space().word()))
            .collect();
        lines.sort();
        let hash = lines.concat().bytes().fold(0xcbf29ce484222325u64, |h, b| (h ^ b as u64).wrapping_mul(0x100000001b3));
        let version_hs = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../library/Morloc/Version.hs");
        let text = std::fs::read_to_string(&version_hs).unwrap();
        let haskell = text
            .lines()
            .find_map(|l| l.strip_prefix("envVersion = MT.pack \""))
            .and_then(|r| r.strip_suffix('"'))
            .unwrap_or_else(|| panic!("no envVersion in {}", version_hs.display()));
        assert_eq!(haskell, ENV_VERSION, "envVersion in Version.hs and ENV_VERSION in env.rs differ");
        assert_eq!(
            (ENV_VERSION, format!("{hash:016x}")),
            ("1.2", "f4873414c8edf440".to_string()),
            "the user or ambient variables changed: bump envVersion in library/Morloc/Version.hs and ENV_VERSION here \
             (MINOR for an addition, MAJOR otherwise), then pin the new pair"
        );
    }

    #[test]
    fn the_model_lists_every_variable_in_the_table() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../model/runtime/env.tsv");
        let want = tsv();
        let have = std::fs::read_to_string(&path).unwrap_or_default();
        if have != want {
            std::fs::write(&path, &want).unwrap();
            panic!("{} was stale and has been regenerated from env.rs; it now reads:\n{want}", path.display());
        }
    }
}
