//! Morloc manifest schema (v2) -- canonical Rust types.
//!
//! The morloc compiler emits a standalone `manifest.json` describing every
//! exported command's interface. This crate is the **single source of
//! truth** for that schema's Rust representation. Both the CLI nexus
//! (`morloc-nexus`) and the C-FFI runtime (`morloc-runtime`) depend on
//! these types so neither has to maintain its own deserialization
//! logic.
//!
//! ## Versioning
//!
//! The manifest does not carry a dedicated schema version. Manifests
//! are transient build artifacts (always regenerated on `morloc make`,
//! never stored in version control), so the morloc compiler version
//! recorded in the [`Build`] sub-object serves as the staleness
//! indicator. The check happens in [`parse_manifest`].
//!
//! This crate's `CARGO_PKG_VERSION` is the compiler's version (ART-5,
//! SHIM-7).
//!
//! ## Extension slots
//!
//! Every entity object (manifest, pool, command, arg, return, group,
//! service) carries:
//!
//! - `constraints: Vec<Constraint>` -- enforceable rules. Currently
//!   the compiler emits only the `kind` constraint on named-type args
//!   (record/object/table). Future constraints (`min`, `max`, `regex`,
//!   `length`, `non_empty`, `row_count`, ...) will append to this
//!   list without any schema change.
//!
//! - `metadata: BTreeMap<String, serde_json::Value>` -- free-form
//!   informational key-value pairs. Always emitted as `{}` today;
//!   reserved so consumers never have to check whether the field
//!   exists. Future doc hints, studio annotations, telemetry tags,
//!   etc. live here until they stabilize into first-class fields.
//!
//! Many of these slots are `#[allow(dead_code)]` because no current
//! consumer reads them. They are deliberate forward-compatible
//! placeholders, not vestigial fields.
//!
//! ## Unknown-field tolerance
//!
//! All structs use `#[serde(default)]` on optional fields and silently
//! ignore unknown JSON keys. A manifest written by a newer morloc
//! compiler will still parse with an older nexus (modulo the version
//! mismatch error in [`parse_manifest`]).

pub mod call_args;
pub mod cli_value;
use serde::Deserialize;
use morloc_runtime_types::schema::{Schema, SchemaRoot, WriterSchema};
use std::collections::BTreeMap;
use std::sync::Arc;

/// Convenient alias for the `metadata` extension slot. Using
/// `BTreeMap` (rather than `HashMap` or raw `serde_json::Value`) gives
/// us (a) compile-time enforcement that metadata is always a JSON
/// object, and (b) deterministic iteration order for stable diffs.
pub type Metadata = BTreeMap<String, serde_json::Value>;

/// A schema of the manifest, parsed the first time it is read and kept
/// (FMT-12, INIT-3).
#[derive(Default)]
pub struct SchemaCell(morloc_runtime_types::publish_once::PublishOnce<Result<Arc<SchemaRoot>, String>>);

impl SchemaCell {
    /// The root of `concrete`, which writes `general`: the hint-free text
    /// of the same type. Without `general`, `concrete` is the text, so it
    /// must hold no hints.
    pub fn get(&self, concrete: &str, general: Option<&str>) -> Result<&Arc<SchemaRoot>, String> {
        self.0
            .get_or_init(|| {
                match general {
                    Some(g) => SchemaRoot::compiled(concrete, Some(g)),
                    None => SchemaRoot::parse(concrete),
                }
                .map_err(|e| format!("the manifest schema '{concrete}' cannot be read: {e}"))
            })
            .as_ref()
            .map_err(Clone::clone)
    }
}

impl Clone for SchemaCell {
    fn clone(&self) -> Self {
        let cell = SchemaCell::default();
        if let Some(v) = self.0.get() {
            cell.0.get_or_init(|| v.clone());
        }
        cell
    }
}

impl std::fmt::Debug for SchemaCell {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("SchemaCell").field(&self.0.get()).finish()
    }
}

// -- Top-level manifest -------------------------------------------------------

/// The top-level manifest object. Written as a standalone `manifest.json`
/// in each program's build directory; the launcher wrappers point at it.
#[derive(Debug, Deserialize)]
#[allow(dead_code)]
pub struct Manifest {
    /// Program identifier -- comes from the morloc `module` declaration.
    pub name: String,
    /// Compiler-sourced build metadata (path, timestamp, version).
    /// Distinct from the user-sourced top-level `metadata` slot.
    pub build: Build,
    /// Language pool daemons that this program dispatches to.
    #[serde(default)]
    pub pools: Vec<Pool>,
    /// Exported commands the user can invoke.
    #[serde(default)]
    pub commands: Vec<Command>,
    /// Command groups for organizing CLI subcommands in help output.
    #[serde(default)]
    pub groups: Vec<CmdGroup>,
    /// Daemon-mode service configuration. None for normal CLI mode.
    #[serde(default)]
    pub service: Option<Service>,
    /// Module-level description lines (from docstrings before `module`).
    /// Shown after "Usage:" and before "Nexus options" in top-level help.
    #[serde(default)]
    pub desc: Vec<String>,
    /// Epilogue blocks shown at the end of top-level help output.
    #[serde(default)]
    pub epilogues: Vec<Vec<String>>,
    /// When true, suppress the runtime NUL-in-Str scan that normally
    /// fires at every cross-pool boundary into a language with
    /// `allow_string_null = false`. Set via `morloc make
    /// --unsafe-skip-null-check`. Default false: checks enabled.
    #[serde(default)]
    pub unsafe_skip_null_check: bool,
    /// When true, the pools do not check that a Str they send is valid
    /// UTF-8 (FMT-10). Set via `morloc make --unsafe-skip-utf8-check`.
    #[serde(default)]
    pub unsafe_skip_utf8_check: bool,
    /// Inline-vs-routed threshold in bytes. None = use libmorloc's
    /// compile-time default (64 KiB). 0 = never inline. Set via
    /// `morloc make --inline-size`. The nexus forwards this value to
    /// libmorloc via the `MORLOC_INLINE_BYTES` env var and an FFI
    /// setter; pool processes inherit the env var on spawn.
    #[serde(default)]
    pub inline_size: Option<i64>,
    /// When true, the runtime never uses shared memory: data above the
    /// inline threshold is written to a temp file and passed by path.
    /// Set via `morloc make --no-shm`. Forwarded to libmorloc via the
    /// `MORLOC_SHM=off` env var and an FFI setter.
    #[serde(default)]
    pub no_shm: bool,
    /// Directory where file-packet intermediates land when SHM is
    /// disabled. None = libmorloc's default (`$TMPDIR` or `/tmp`).
    /// Set via `morloc make --tmpdir`. Forwarded to libmorloc via
    /// the `MORLOC_TMPDIR` env var; the file-packet writer uses it
    /// as the parent directory for `morloc-pkt-<pid>-<seq>.bin`.
    ///
    /// **Persistence:** when Some, file packets are NOT
    /// auto-cleaned at end-of-eval (intended for test/debug
    /// inspection of the wire-level traffic). When None (default),
    /// files are unlinked via `eval_arena` when the eval that
    /// produced them ends.
    #[serde(default)]
    pub tmpdir: Option<String>,
    /// Run-scope log templates rendered at compile time (the
    /// `{module}` / `{version}` / `{morloc_version}` / color-code
    /// placeholders are already substituted). Runtime placeholders
    /// (`{name}`, `{run_id}`, `{started_at}`, `{finished_at}`,
    /// `{runtime}`, `{pid}`, `{hostname}`, `{exit_code}`, `{error}`)
    /// are filled by the nexus when emitting the line. `None` when
    /// the program YAML declared no run-scope templates.
    #[serde(default)]
    pub run_log: Option<RunLog>,
    /// Optional codegen features the underlying binary supports. The
    /// nexus's per-mode clap builder reveals option groups keyed off
    /// these strings: `"log"` is always present and unlocks the
    /// `--log-dir` / `--summary` / `--quiet` group; `"debug_trace"`
    /// unlocks the `--debug-cache-depth` / `--debug-cache-max` /
    /// `--debug-recursion-cap` group; future capabilities (`"slurm"`,
    /// `"sanitizer"`, `"profile"`) each get their own string. A
    /// binary without a capability literally cannot accept (or
    /// display) the corresponding flags -- clap rejects them as
    /// unknown.
    #[serde(default = "default_capabilities")]
    pub capabilities: Vec<String>,
    /// **Reserved.** User-sourced free-form annotations on the module.
    /// Always emitted as `{}` today. Distinct from `build` (which is
    /// compiler-sourced).
    #[serde(default)]
    pub metadata: Metadata,
}

fn default_capabilities() -> Vec<String> {
    vec!["log".to_string()]
}

/// Compiler-sourced metadata about how this manifest was produced.
///
/// Future build fields (`hash`, `source_hash`, `host`, `user`, `system`,
/// `dependencies`, `cflags`, `reproducible`, ...) will be added directly
/// to this struct as additive non-breaking changes -- no sub-metadata
/// nesting required.
#[derive(Debug, Deserialize)]
#[allow(dead_code)]
pub struct Build {
    /// Build directory marker. Emitted as "." (the manifest's own
    /// directory): pool exec paths are relative to the manifest file, so
    /// no absolute build path is recorded and the directory is relocatable.
    pub path: String,
    /// Unix timestamp at which the manifest was generated.
    pub time: i64,
    /// Version of the morloc compiler that produced this manifest. The
    /// nexus compares this against its own compile-time
    /// `CARGO_PKG_VERSION` in [`parse_manifest`] (ART-5); a mismatch
    /// produces an actionable "rebuild with the current compiler"
    /// error.
    pub morloc_version: String,
    /// The prefix of the environment a managed build ran in (PKG-17); its
    /// `bin` comes first on the pools' PATH. None outside an environment.
    #[serde(default)]
    pub env_prefix: Option<String>,
}

/// Run-scope log templates resolved at compile time. Each subfield is
/// the user's template with compile-time placeholders already
/// substituted (`{module}`, `{version}`, `{morloc_version}`, color
/// codes). The nexus does the final pass to substitute runtime
/// placeholders before emission.
///
/// `prologue` fires at the nexus entrypoint immediately after argument
/// parsing; the appropriate `epilogue_ok` / `epilogue_fail` subfield
/// fires at end-of-run. `None` means "emit nothing for this event".
#[derive(Debug, Deserialize, Clone)]
#[allow(dead_code)]
pub struct RunLog {
    #[serde(default)]
    pub prologue: Option<String>,
    #[serde(default)]
    pub epilogue_ok: Option<String>,
    #[serde(default)]
    pub epilogue_fail: Option<String>,
    /// Row shape for the end-of-run benchmark summary. Present when any
    /// label carries `benchmark: true`; the nexus aggregates that
    /// label's timing records and renders one row per label through it.
    #[serde(default)]
    pub benchmark_summary: Option<String>,
}

/// A single language pool daemon. Each pool is one OS process that
/// hosts the language-specific implementations of source functions.
#[derive(Debug, Clone, Deserialize)]
#[allow(dead_code)]
pub struct Pool {
    /// Language tag (e.g. `"py"`, `"cpp"`, `"r"`, `"rust"`).
    pub lang: String,
    /// argv used to spawn the pool process (e.g. `["python3", "pool.py"]`).
    pub exec: Vec<String>,
    /// Unix domain socket basename (under tmpdir) for IPC.
    pub socket: String,
    /// Whether the pool's language can represent a Str value containing
    /// an interior NUL byte. When `false`, the runtime rejects any
    /// inbound or outbound Str carrying a NUL with a clear morloc-level
    /// error rather than letting it crash downstream (e.g. base R's
    /// `embedded nul in string`). Defaults to `true` so older manifests
    /// without the field stay permissive.
    #[serde(default = "default_allow_string_null")]
    pub allow_string_null: bool,
    /// XXH64 fingerprint of the pool's emitted source plus any files
    /// listed under the program YAML's `hash-include`. Stored as a
    /// 16-character lowercase hex string. The nexus exports this to
    /// the pool process via `_MORLOC_POOL_HASH` so the runtime cache
    /// key changes whenever the source (or a declared external
    /// dependency) changes. Empty string when absent (older manifests).
    #[serde(default)]
    pub pool_hash: String,
    /// Files the pool loads when it starts, each with the XXH64 (16-char
    /// lowercase hex) of the contents it was built from. The nexus refuses to
    /// start the pool if any differs (SRC-8). Empty for a compiled language
    /// and for older manifests.
    #[serde(default)]
    pub sources: Vec<SourceFile>,
    /// **Reserved.** Per-pool metadata. Future slots: `resource`
    /// (cpu/memory limits), `env` (environment variables),
    /// `startup_timeout`, `health_check`.
    #[serde(default)]
    pub metadata: Metadata,
}

fn default_allow_string_null() -> bool { true }

/// A file a pool sources, as recorded at build.
#[derive(Debug, Clone, Deserialize)]
pub struct SourceFile {
    /// Absolute path.
    pub path: String,
    /// XXH64 of the file's contents, as 16 lowercase hex characters.
    pub hash: String,
}

// -- Commands -----------------------------------------------------------------

/// Discriminator for the command kind. Closed enum so adding a new
/// variant requires explicit code changes everywhere it's matched.
#[derive(Debug, Deserialize, Clone, Copy, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
pub enum CmdType {
    /// Dispatched to a language pool process via IPC.
    Remote,
    /// Evaluated inline by the nexus from an embedded expression tree.
    Pure,
}

/// One exported morloc function the user can invoke as a CLI subcommand.
#[derive(Debug, Deserialize)]
#[allow(dead_code)]
pub struct Command {
    /// CLI subcommand name (defaults to the morloc function name; can
    /// be overridden via a `--' @name` docstring directive).
    pub name: String,
    /// Discriminator: [`CmdType::Remote`] (dispatch to a pool) or
    /// [`CmdType::Pure`] (evaluate inline via the manifest's `expr`
    /// tree).
    #[serde(rename = "type")]
    pub cmd_type: CmdType,

    // -- Remote-only dispatch info ----------------------------------------
    /// Manifold ID -- the integer key under which the pool's dispatch
    /// table contains this function's entry. Remote commands only.
    #[serde(default)]
    pub mid: u32,
    /// Index into [`Manifest::pools`] for the primary pool that hosts
    /// this command's top-level function. Remote commands only.
    #[serde(default, rename = "pool")]
    pub pool_index: usize,
    /// Indices of every pool transitively required to execute this
    /// command (the primary pool plus any pools called as foreign
    /// functions from inside it). Remote commands only.
    #[serde(default)]
    pub needed_pools: Vec<usize>,

    // -- Common fields ----------------------------------------------------
    /// Description lines shown in CLI help. The first line is the
    /// summary used in subcommand listings.
    #[serde(default)]
    pub desc: Vec<String>,
    /// Epilogue blocks shown at the foot of this command's help, after
    /// its argument and return blocks.
    #[serde(default)]
    pub epilogues: Vec<Vec<String>>,
    /// Argument list, in declaration order. Each entry is a
    /// discriminated union -- see [`Arg`].
    #[serde(default)]
    pub args: Vec<Arg>,
    /// Return-value descriptor. Always present, even for nullary
    /// returns (use a Nil schema in that case).
    #[serde(default, rename = "return")]
    pub ret: Return,
    /// Every named type the command's signature mentions, at any depth,
    /// in discovery order and deduplicated by name.
    ///
    /// The help prints a type by name and defines each name once
    /// beneath the argument list. A record reached through a list or a
    /// tuple is as opaque to a caller as one at the head, so the
    /// compiler walks the whole type rather than the nexus trying to
    /// recover the names from a wire schema, which cannot carry them.
    #[serde(default)]
    pub named_types: Vec<NamedType>,
    /// What this command writes to standard output when it streams.
    ///
    /// A `@collect` command returns `()` -- its data leaves through a
    /// sink rather than the return slot -- so `ret` describes the
    /// function while this describes the command line. Present only on
    /// streaming commands, and only when the compiler could determine
    /// the batch type; `None` means "not a stream, or not known",
    /// never "produces nothing".
    #[serde(default)]
    pub stream: Option<Stream>,
    /// **Reserved.** Command-level constraints -- invariants that span
    /// multiple arguments (e.g. `equal_length` of two list args).
    /// Empty in v2; populated when the constraint system rolls out.
    #[serde(default)]
    pub constraints: Vec<Constraint>,
    /// **Reserved.** Per-command metadata. Future slots: `effects`
    /// (declared I/O / network / filesystem effect set), `resource`
    /// (CPU/memory/time limits), `auth` (required capabilities),
    /// `version` (semantic version of the command's API),
    /// `deprecated` (migration notice).
    #[serde(default)]
    pub metadata: Metadata,

    // -- Pure-only evaluation info ----------------------------------------
    /// Embedded expression tree (NexusExpr JSON) for pure commands.
    /// Evaluated inline by the nexus instead of being dispatched to a
    /// pool. Absent on remote commands.
    #[serde(default)]
    pub expr: Option<serde_json::Value>,

    // -- Command group ----------------------------------------------------
    /// Optional name of the command group this command belongs to. Used
    /// to organize subcommands in help output. The Haskell emitter now
    /// writes a real JSON null for absent groups (see
    /// `Morloc.CodeGenerator.Nexus.cmdGroupField`), so no custom
    /// deserializer is needed.
    #[serde(default)]
    pub group: Option<String>,

    /// True for compiler-synthesized entry points (e.g. `--' @with`
    /// terminal-action wrappers). These are dispatchable by cmd_index
    /// but must be filtered out of top-level command listings.
    #[serde(default)]
    pub internal: bool,

    /// Terminal-action declarations attached to this command via
    /// `--' @with -x/--long=<term>` docstring atoms. Each entry
    /// registers a command-scoped short/long flag that dispatches to
    /// the compiler-synthesized `entry` (an internal command whose
    /// body composes the referenced term with this command's head
    /// manifold). Empty for internal entries and for commands with no
    /// `--' @with` atoms.
    #[serde(default)]
    pub terminals: Vec<Terminal>,

    /// The compiler-synthesized entry that reads `@parse` arguments before
    /// running this command. Present when any argument has formats.
    #[serde(default)]
    pub parse_entry: Option<String>,

    /// The arguments (1-based) the parse entry saves in a run that saves
    /// this command's output, in the order of the entry's trailing
    /// (flag, path) slots.
    #[serde(default)]
    pub parse_save_slots: Vec<usize>,
}

/// The `@parse` formats of one argument.
#[derive(Clone, Debug, Deserialize)]
pub struct ArgParse {
    /// Declared formats, in declaration order. A format's position is the
    /// index of its selector slot in the command's `parse_entry`.
    pub formats: Vec<ParseFormat>,
    /// True for an `IStream`/`IFile` argument: the parser writes the stream
    /// to a path the nexus supplies, and the entry reads it back.
    #[serde(default)]
    pub stage: bool,
}

/// One `@parse` format of an argument.
#[derive(Clone, Debug, Deserialize)]
pub struct ParseFormat {
    /// The name a value's `<name>:` prefix selects the format by.
    pub name: String,
    /// Lowercase extensions, each with its leading `.`, that select the
    /// format when the value has no prefix.
    #[serde(default)]
    pub exts: Vec<String>,
}

/// One terminal-action flag registered on a parent command.
#[derive(Clone, Debug, Deserialize)]
pub struct Terminal {
    /// Optional short-form flag character (e.g. `Some('l')` for `-l`).
    #[serde(default)]
    pub short: Option<char>,
    /// Long-form flag name in lowercase-kebab (e.g. `"lines"` for
    /// `--lines`). Always present.
    pub long: String,
    /// The synthesized internal command that carries out this action on a
    /// fresh run of the parent. Absent when the action runs only on the
    /// parent's saved output (`replay`): an action on a streaming command
    /// whose output is not one tail-position `@collect`.
    #[serde(default)]
    pub entry: Option<String>,
    /// Help-text description for this flag. Sourced from the
    /// referenced term's own docstring; empty when the term has no
    /// docstring.
    #[serde(default)]
    pub description: String,
    /// True for `@render` terminals: the handler emits the final bytes, so the
    /// nexus writes this flag's output `raw` (verbatim) whatever `-f` says.
    #[serde(default)]
    pub render: bool,
    /// True for a `@default` terminal: it fires when the user gives no formatter
    /// flag and no `-f`. At most one terminal per command is the default.
    #[serde(default)]
    pub default: bool,
    /// The internal command that applies the handler to the parent's staged
    /// output. It takes the parent arguments listed in `args`, then the staged
    /// value (a data packet) or stream (a stream packet of batches). Absent
    /// when the action cannot run on staged output.
    #[serde(default)]
    pub replay: Option<String>,
    /// When `replay` is absent: why the action cannot run on the saved
    /// output, phrased to follow "it cannot run on the saved output because".
    #[serde(default)]
    pub no_replay: Option<String>,
    /// The 1-based parent argument positions the handler refers to with `$N`,
    /// ascending: the leading arguments of `replay`.
    #[serde(default)]
    pub args: Vec<usize>,
    /// How the handler consumes the parent's output.
    #[serde(default)]
    pub kind: ActionKind,
}

/// How a terminal action's handler consumes its command's output.
#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
pub enum ActionKind {
    /// The value a non-streaming command returns.
    #[default]
    Value,
    /// Everything a streaming command streams, at once.
    Gather,
    /// Each batch, as the command streams it; the handler's own output is
    /// a stream.
    Stream,
    /// Each batch, into one accumulator.
    Fold,
}

impl ActionKind {
    /// Whether the command this action belongs to streams its output.
    pub fn of_streaming_command(self) -> bool {
        self != ActionKind::Value
    }
}


impl Command {
    pub fn is_pure(&self) -> bool {
        self.cmd_type == CmdType::Pure
    }
}

impl Arg {
    /// The argument's `@parse` formats, if it declares any.
    pub fn parse(&self) -> Option<&ArgParse> {
        match self {
            Arg::Positional { parse, .. } | Arg::Optional { parse, .. } => parse.as_ref(),
            _ => None,
        }
    }
}

impl Manifest {
    /// Look up a command by name (linear scan; manifests are small).
    pub fn command_by_name(&self, name: &str) -> Option<&Command> {
        self.commands.iter().find(|c| c.name == name)
    }

    /// Index of a command by name, for callers that need the position rather
    /// than the reference.
    pub fn command_index(&self, name: &str) -> Option<usize> {
        self.commands.iter().position(|c| c.name == name)
    }
}

impl Terminal {
    /// The command whose result is what this action writes: its entry, or
    /// else its replay entry, which writes the same thing from saved output.
    pub fn output_command<'a>(&self, m: &'a Manifest) -> Option<&'a Command> {
        self.entry.as_deref().and_then(|e| m.command_by_name(e))
            .or_else(|| self.replay.as_deref().and_then(|e| m.command_by_name(e)))
    }
}

/// A named type (record, object, or table) with its field layout, as
/// the help defines it beneath a command's argument list.
#[derive(Debug, Clone, Deserialize, Default)]
pub struct NamedType {
    /// The name as it appears in a rendered type, e.g. `"Hit"`.
    #[serde(default)]
    pub name: String,
    /// `"record"`, `"object"`, `"table"`, or `"packable"` -- which block
    /// the definition is printed under.
    #[serde(default)]
    pub kind: String,
    /// The constructor's parameters, in order. Empty for a type with
    /// none. A definition is stated generically in these names, so one
    /// entry serves every use of the constructor.
    #[serde(default)]
    pub parameters: Vec<String>,
    /// Fields in declaration order. A table's columns carry their
    /// element type, not the array that stores them. Empty for a
    /// `"packable"`, whose definition is [`equals`](Self::equals).
    #[serde(default)]
    pub fields: Vec<NamedField>,
    /// The wire form a `"packable"` serializes to, stated in
    /// [`parameters`](Self::parameters). Empty for other kinds, whose
    /// definition is their field list.
    #[serde(default)]
    pub equals: String,
    /// The type's own description lines. Written for a `"data"`; empty
    /// for the other kinds, which carry none.
    #[serde(default)]
    pub desc: Vec<String>,
    /// A `"data"` type's constructors in declaration order, which is
    /// also tag order. Empty for every other kind.
    #[serde(default)]
    pub constructors: Vec<NamedCtor>,
}

/// One constructor of a `"data"` [`NamedType`].
#[derive(Debug, Clone, Deserialize, Default)]
pub struct NamedCtor {
    #[serde(default)]
    pub name: String,
    /// The constructor's field types, rendered as the help shows a type.
    /// Empty for an argument-free constructor.
    #[serde(default)]
    pub fields: Vec<String>,
    /// The prose written above the constructor, if any.
    #[serde(default)]
    pub desc: Vec<String>,
}

/// One field of a [`NamedType`].
#[derive(Debug, Clone, Deserialize, Default)]
pub struct NamedField {
    #[serde(default)]
    pub key: String,
    #[serde(default, rename = "type")]
    pub type_desc: String,
}

/// The batch a streaming command writes to standard output, once per
/// call to its sink. See [`Command::stream`].
#[derive(Debug, Clone, Deserialize, Default)]
pub struct Stream {
    /// The batch type as a caller reads it (e.g. `"[Hit]"`).
    #[serde(default, rename = "type")]
    pub type_desc: String,
    /// The batch's general wire schema -- hints stripped, as with
    /// [`Arg::general_schema_str`].
    #[serde(default)]
    pub schema: String,
    /// The writer schema (WIRE-13) a JSON writer writes a batch's elements
    /// with, when an `@encoding` reaches them.
    #[serde(default)]
    pub writer_schema: Option<String>,
    /// `writer_schema`, read when the manifest is.
    #[serde(skip)]
    pub writer: Option<Arc<WriterSchema>>,
    /// This schema, read once (FMT-12).
    #[serde(skip)]
    pub root: SchemaCell,
}

/// Return-value descriptor. Structurally similar to a typed [`Arg`]
/// minus the CLI-specific fields (kind, metavar, quoted, short/long,
/// default). Always present on every command.
#[derive(Debug, Deserialize, Default)]
#[allow(dead_code)]
pub struct Return {
    /// Morloc serialization schema string for the return type. The
    /// nexus uses this to deserialize the bytes coming back from the
    /// pool process.
    #[serde(default)]
    pub schema: String,
    /// Hint-stripped form of `schema`; see the per-arg field of the
    /// same name. Empty on manifests written before the field existed,
    /// in which case fall back to `schema`.
    #[serde(default)]
    pub general_schema: String,
    /// User-facing type name as written in the morloc source (e.g.
    /// `"Int"`, `"Config"`, `"[Int]"`). Used in help output and error
    /// messages. JSON key is `type`; the Rust field is `type_desc`
    /// because `type` is a reserved keyword.
    #[serde(default, rename = "type")]
    pub type_desc: String,
    /// Description lines for the return value, parsed from `--' @return`
    /// docstrings.
    #[serde(default)]
    pub desc: Vec<String>,
    /// **Reserved.** Constraints on the return value. Currently used
    /// only for `kind: record|object|table` on named return types;
    /// future constraints (min/max/regex/...) will live here.
    #[serde(default)]
    pub constraints: Vec<Constraint>,
    /// **Reserved.** Per-return metadata; same forward-compatibility
    /// rationale as the per-arg slot.
    #[serde(default)]
    pub metadata: Metadata,
    /// Media type of the return value (RFC 6838 `type/subtype`, e.g.
    /// `image/png`), inherited from a `@mime`-annotated return type alias.
    /// Drives how the value's bytes are labeled downstream: an MCP `image`
    /// content block, an HTTP `Content-Type` header. `None` when the return
    /// type carries no media type.
    #[serde(default)]
    pub mime: Option<String>,
    /// The writer schema (WIRE-13) a JSON writer writes the value with, when
    /// an `@encoding` reaches it.
    #[serde(default)]
    pub writer_schema: Option<String>,
    /// `writer_schema`, read when the manifest is.
    #[serde(skip)]
    pub writer: Option<Arc<WriterSchema>>,
    /// This schema, read once (FMT-12).
    #[serde(skip)]
    pub root: SchemaCell,
}

// -- Constraints --------------------------------------------------------------

/// A single constraint entry attached to an arg, return value, or
/// command. Discriminated by `type`.
///
/// **Currently emitted constraint types**:
///
/// - `kind`: marks a named type as `record` / `object` / `table`. The
///   `value` payload is the lowercased name. The CLI help renderer
///   uses this to partition into Record Schemas / Table Schemas
///   sections.
///
/// **Reserved constraint types** (defined shapes, not yet emitted by
/// any compiler pass -- names and payloads chosen so the schema
/// doesn't need to bump when the constraint feature lands):
///
/// - `min`, `max`: numeric bounds with `value: <number>`.
/// - `length`: `value: <int>` for a fixed length, or `{min, max}` for
///   a bounded range.
/// - `non_empty`: list/string must be non-empty (no payload).
/// - `regex`: string must match `value: "<pcre>"`.
/// - `enum`: value must be one of `value: [...]`.
/// - `unique`: list elements must be pairwise distinct (no payload).
/// - `row_count`: fixed/bounded row count for `table`-tagged args.
/// - `sorted`: `value: "asc"|"desc"`.
///
/// **Extensibility rules**:
///
/// 1. Unknown `type` values MUST be silently ignored by readers.
/// 2. Adding a new constraint type does not bump the manifest version.
/// 3. Changing the payload shape of an existing type DOES bump.
/// 4. Constraints are unordered.
/// 5. Multiple constraints of the same type on the same entity are
///    allowed.
#[derive(Debug, Deserialize, Clone)]
#[allow(dead_code)]
pub struct Constraint {
    /// Constraint discriminator. JSON key is `type`; the Rust field is
    /// `ctype` because `type` is a reserved keyword.
    #[serde(rename = "type")]
    pub ctype: String,
    /// Constraint-specific payload. Shape depends on `ctype`. Some
    /// constraint types (`non_empty`, `unique`) carry no payload.
    #[serde(default)]
    pub value: Option<serde_json::Value>,
}

// -- Argument-shape vocabulary -----------------------------------------------

/// Where the bytes for an argument come from at dispatch time.
///
/// `Auto` is the runtime sentinel for "use the classifier"
/// (stdin-marker / JSON-shape sniff / file-exists). It is never
/// emitted by an explicit user-written `@source` field; the compiler
/// emits it only as the default for list / compound types where the
/// classifier handles inline-or-file dispatch. `Inline` takes the
/// argv string verbatim. `File` reads the argv string as a path
/// (with `-` / `/dev/stdin` honored as stdin).
#[derive(Debug, Deserialize, Clone, Copy, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
#[repr(u8)]
pub enum SourceAtom {
    Auto = 0,
    Inline = 1,
    File = 2,
}

impl SourceAtom {
    /// The atom whose `as u8` code, as it crosses the C ABI, is `code`.
    pub fn from_code(code: u8) -> Option<Self> {
        [SourceAtom::Auto, SourceAtom::Inline, SourceAtom::File].into_iter().find(|a| *a as u8 == code)
    }
}

/// How the resolved bytes are interpreted to produce the voidstar value.
///
/// `Auto` is the runtime sentinel for "use the structured-format
/// classifier" (JSON / packet / Arrow / Parquet). `List`
/// UTF-8-validates the bytes, splits on newlines, and runs each line
/// through the per-element pipeline. `Bytes` sniffs packet magic and
/// falls back to packed raw bytes; `BytesOnly` is raw bytes
/// unconditionally (the user's "I know what these bytes are; do not
/// sniff" guarantee); `Packet` accepts only a morloc packet.
#[derive(Debug, Deserialize, Clone, Copy, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
#[repr(u8)]
pub enum FormAtom {
    Auto = 0,
    Packet = 1,
    Bytes = 2,
    BytesOnly = 4,
    List = 3,
    /// A headed table (CLI-13).
    Table = 5,
}

impl FormAtom {
    /// The atom whose `as u8` code, as it crosses the C ABI, is `code`.
    pub fn from_code(code: u8) -> Option<Self> {
        use FormAtom::*;
        [Auto, Packet, Bytes, BytesOnly, List, Table].into_iter().find(|a| *a as u8 == code)
    }
}

/// A value-invariant check carried alongside the argument. The compiler
/// guarantees the (`kind`, value-shape) pair is consistent.
#[derive(Debug, Deserialize, Clone, PartialEq, Eq)]
#[serde(tag = "kind", content = "value")]
#[serde(rename_all = "lowercase")]
pub enum Check {
    /// Argv string must be a path satisfying the permission subset
    /// (`r`/`w`/`c` or combinations).
    Path(String),
}

fn default_source() -> SourceAtom {
    SourceAtom::Auto
}

fn default_form() -> FormAtom {
    FormAtom::Auto
}

fn default_list_source() -> SourceAtom {
    SourceAtom::Inline
}

fn default_list_form() -> FormAtom {
    FormAtom::Auto
}

// -- Arguments ----------------------------------------------------------------

/// CLI argument variants. Each command's argument list is a sequence
/// of these, in declaration order.
///
/// Three of the four variants (`Positional`, `Optional`, `Group`)
/// carry type/schema/constraints information because they represent
/// typed values that flow through to a pool. `Flag` is a pure boolean
/// toggle with no associated type -- and therefore no `schema`,
/// `type_desc`, or `constraints` slot.
///
/// `#[allow(dead_code)]` covers the `metadata` slots that are reserved
/// for future use and not read by any current consumer.
#[derive(Debug, Deserialize)]
#[serde(tag = "kind")]
#[allow(dead_code)]
pub enum Arg {
    /// A positional CLI argument.
    #[serde(rename = "pos")]
    Positional {
        /// The name this argument answers to wherever the interface is
        /// consumed by a program: the JSON help, the MCP tool schema, and
        /// the named form of an HTTP call. The compiler computes it once
        /// (see `argKey` in `CodeGenerator/Nexus.hs`) so no consumer has to
        /// invent one -- doing that independently is how `--json-help` and
        /// `--mcp-tools` came to publish different names for one argument.
        /// A positional is keyed by its explicit `@name`, else by its
        /// 1-based position (`_1`, `_2`, ...).
        key: String,
        /// Morloc serialization schema string. Used at dispatch time
        /// to parse the user's CLI input into a binary data packet.
        #[serde(default)]
        schema: Option<String>,
        /// The same wire schema with concrete-type hints stripped. A
        /// hint (`<dict>`, `<Point>`) names the container the *pool's*
        /// language builds, so it moves when the implementation
        /// language does while nothing a caller can observe changes.
        /// Dispatch uses `schema`; anything published as the program's
        /// data contract uses this. Absent on manifests written before
        /// the field existed, in which case fall back to `schema`.
        #[serde(default)]
        general_schema: Option<String>,
        /// User-facing type name (e.g. `"Int"`, `"Config"`). The Rust
        /// field is `type_desc` because `type` is a reserved keyword.
        #[serde(default, rename = "type")]
        type_desc: Option<String>,
        /// Explicit `@name` for this positional. When set it becomes the
        /// argument's property name in the MCP tool schema; absent, the
        /// schema falls back to the positional index (`_1`, `_2`, ...).
        #[serde(default)]
        name: Option<String>,
        /// Display placeholder shown in help (e.g. `"FILE"`), from the
        /// argument's `--' @metavar` directive. The help labels the slot
        /// `<index>: <metavar>`; with no metavar the label is the bare
        /// `<index>:`.
        #[serde(default)]
        metavar: Option<String>,
        /// If true, the user's CLI value is JSON-wrapped before being
        /// passed to the pool. Used for `Str`- and `IFile`-typed
        /// positionals not read from a file (`@source file`).
        #[serde(default)]
        quoted: bool,
        /// If true, the positional is variadic (`--' @many`):
        /// it consumes ALL remaining CLI tokens and the nexus assembles
        /// them into a single list value. Only legal as the last
        /// positional in a subcommand. Implies a `[a]`-typed argument
        /// in the morloc signature.
        #[serde(default)]
        many: bool,
        /// If true, the positional is optional (`--' @stdin`) and
        /// reads from stdin when omitted: the nexus injects the
        /// `/dev/stdin` sentinel as its value. At most one per command,
        /// must be the last positional.
        #[serde(default)]
        stdin: bool,
        /// Description lines from `--' desc:` docstrings.
        #[serde(default)]
        desc: Vec<String>,
        /// Per-argument enforceable invariants. Currently only the
        /// `kind` constraint is emitted (for named-type args). Future
        /// constraints (min/max/regex/length/...) will populate this.
        #[serde(default)]
        constraints: Vec<Constraint>,
        /// **Reserved.** Per-argument informational metadata. Always
        /// emitted as `{}` in v2; not yet read by any consumer.
        #[serde(default)]
        metadata: Metadata,
        /// Where the bytes come from. Defaults to `Auto` (classifier).
        #[serde(default = "default_source")]
        source: SourceAtom,
        /// How the bytes are interpreted. Defaults to `Auto`.
        #[serde(default = "default_form")]
        form: FormAtom,
        /// Per-argument value-invariant checks. Empty by default.
        #[serde(default)]
        checks: Vec<Check>,
        /// Per-element source (only consulted when `form == List`).
        /// Defaults to `Inline`.
        #[serde(default = "default_list_source")]
        list_source: SourceAtom,
        /// Per-element form (only consulted when `form == List`).
        /// Defaults to `Auto`.
        #[serde(default = "default_list_form")]
        list_form: FormAtom,
        /// Per-element value-invariant checks. Empty by default.
        #[serde(default)]
        list_checks: Vec<Check>,
        /// User-facing one-line "Format:" hint, populated only when
        /// the argument uses a non-default `@source` / `@form` /
        /// `@check.*` / `@list.*` configuration.
        #[serde(default)]
        format: Option<String>,
        /// `@parse` formats. A value with a format prefix or a declared
        /// extension is a path, read by that format's handler in the
        /// command's `parse_entry`.
        #[serde(default)]
        parse: Option<ArgParse>,
        /// This schema, read once (FMT-12).
        #[serde(skip)]
        root: SchemaCell,
    },
    /// An optional CLI argument with a long/short option name.
    #[serde(rename = "opt")]
    Optional {
        /// Published key -- see [`Arg::Positional`]'s `key`. An option is
        /// keyed by its long spelling, falling back to its short.
        key: String,
        /// Morloc serialization schema for the option's value type.
        #[serde(default)]
        schema: Option<String>,
        /// The same wire schema with concrete-type hints stripped. A
        /// hint (`<dict>`, `<Point>`) names the container the *pool's*
        /// language builds, so it moves when the implementation
        /// language does while nothing a caller can observe changes.
        /// Dispatch uses `schema`; anything published as the program's
        /// data contract uses this. Absent on manifests written before
        /// the field existed, in which case fall back to `schema`.
        #[serde(default)]
        general_schema: Option<String>,
        /// User-facing type name. JSON key is `type`.
        #[serde(default, rename = "type")]
        type_desc: Option<String>,
        /// Required display placeholder (e.g. `"FILE"`).
        #[serde(default)]
        metavar: Option<String>,
        /// JSON-wrap flag for `Str`-typed literal options.
        #[serde(default)]
        quoted: bool,
        /// If true, the option is variadic (`--' @many`): it
        /// accepts multiple values that the nexus assembles into a
        /// single list value. Implies a `[a]`-typed argument.
        #[serde(default)]
        many: bool,
        /// Single-character short option (e.g. `"f"` for `-f`).
        #[serde(default, rename = "short")]
        short_opt: Option<String>,
        /// Long option name (e.g. `"file"` for `--file`).
        #[serde(default, rename = "long")]
        long_opt: Option<String>,
        /// Default value used when the user does not pass the option.
        /// Always present (declared via `--' @default` docstring).
        #[serde(default, rename = "default")]
        default_val: Option<String>,
        /// Description lines.
        #[serde(default)]
        desc: Vec<String>,
        /// Per-argument constraints -- see [`Arg::Positional`]'s
        /// `constraints` field.
        #[serde(default)]
        constraints: Vec<Constraint>,
        /// **Reserved.** Per-argument metadata. Not read in v2.
        #[serde(default)]
        metadata: Metadata,
        /// Where the bytes come from. See the corresponding
        /// [`Arg::Positional`] field.
        #[serde(default = "default_source")]
        source: SourceAtom,
        /// How the bytes are interpreted. See the corresponding
        /// [`Arg::Positional`] field.
        #[serde(default = "default_form")]
        form: FormAtom,
        /// Value-invariant checks.
        #[serde(default)]
        checks: Vec<Check>,
        /// Per-element source (consulted when `form == List`).
        #[serde(default = "default_list_source")]
        list_source: SourceAtom,
        /// Per-element form (consulted when `form == List`).
        #[serde(default = "default_list_form")]
        list_form: FormAtom,
        /// Per-element value-invariant checks.
        #[serde(default)]
        list_checks: Vec<Check>,
        /// User-facing one-line "Format:" hint.
        #[serde(default)]
        format: Option<String>,
        /// `@parse` formats. See the corresponding [`Arg::Positional`] field.
        #[serde(default)]
        parse: Option<ArgParse>,
        /// This schema, read once (FMT-12).
        #[serde(skip)]
        root: SchemaCell,
    },
    /// A pure boolean flag toggle. Carries no type, schema, or
    /// constraints because it has no payload -- flipping the flag
    /// produces the value `true` or `false`.
    #[serde(rename = "flag")]
    Flag {
        /// Published key -- see [`Arg::Positional`]'s `key`. A flag is keyed
        /// by its long spelling, falling back to its short.
        key: String,
        /// Single-character short option (e.g. `"v"` for `-v`).
        #[serde(default, rename = "short")]
        short_opt: Option<String>,
        /// Long option name (e.g. `"verbose"` for `--verbose`).
        #[serde(default, rename = "long")]
        long_opt: Option<String>,
        /// Long option name that flips the flag in the opposite
        /// direction (e.g. `"no-verbose"` for `--no-verbose`).
        #[serde(default)]
        long_rev: Option<String>,
        /// Short option that flips the flag in the opposite direction
        /// (e.g. `"q"` for `-q`). Independent of `long_rev`: a reverse
        /// spelling may declare either name, or both.
        #[serde(default)]
        short_rev: Option<String>,
        /// Default value when the flag is not present on the CLI.
        /// String form: `"true"` or `"false"`.
        #[serde(default, rename = "default")]
        default_val: Option<String>,
        /// Description lines.
        #[serde(default)]
        desc: Vec<String>,
        /// **Reserved.** Per-flag metadata. Not read in v2.
        #[serde(default)]
        metadata: Metadata,
        /// The `b` schema a flag's value is read with, read once (FMT-12).
        #[serde(skip)]
        root: SchemaCell,
    },
    /// A record-typed argument that has been "unrolled" into a flat
    /// collection of CLI flags/options, one per record field. The
    /// group's top-level `schema` is the schema of the whole record;
    /// dispatch sends the assembled record to the pool, so individual
    /// entries never need their own schemas.
    #[serde(rename = "grp")]
    Group {
        /// Published key -- see [`Arg::Positional`]'s `key`. A group is keyed
        /// by its record type name, lowercased. It is addressed under that
        /// key only in the whole-object form (`group_opt` set); when the
        /// record is unrolled, each entry's `key` is what a caller names.
        key: String,
        /// Morloc schema for the whole record (a `Map` schema).
        #[serde(default)]
        schema: Option<String>,
        /// The same wire schema with concrete-type hints stripped. A
        /// hint (`<dict>`, `<Point>`) names the container the *pool's*
        /// language builds, so it moves when the implementation
        /// language does while nothing a caller can observe changes.
        /// Dispatch uses `schema`; anything published as the program's
        /// data contract uses this. Absent on manifests written before
        /// the field existed, in which case fall back to `schema`.
        #[serde(default)]
        general_schema: Option<String>,
        /// User-facing record type name (e.g. `"SysConfig"`).
        #[serde(default, rename = "type")]
        type_desc: Option<String>,
        /// Display placeholder for the group as a whole.
        #[serde(default)]
        metavar: Option<String>,
        /// Description lines for the group.
        #[serde(default)]
        desc: Vec<String>,
        /// Optional CLI option that accepts the entire record as a
        /// single JSON value (e.g. `--sys-config '{...}'`).
        #[serde(default)]
        group_opt: Option<GroupOpt>,
        /// Flattened per-field options/flags. Each entry's `arg` is a
        /// nested [`Arg`] (typically `Optional` or `Flag`) that has
        /// no schema of its own -- only the group's top-level schema
        /// matters at dispatch time.
        #[serde(default)]
        entries: Vec<GroupEntry>,
        /// Per-group constraints. Currently the `kind` constraint
        /// (almost always `record`) is emitted.
        #[serde(default)]
        constraints: Vec<Constraint>,
        /// **Reserved.** Per-group metadata. Not read in v2.
        #[serde(default)]
        metadata: Metadata,
        /// This schema, read once (FMT-12).
        #[serde(skip)]
        root: SchemaCell,
    },
    /// A `data`-typed argument unrolled into one option per constructor.
    /// The options exclude one another: an argument-free constructor's is
    /// a bare flag, a payload-bearing one's takes exactly its field count
    /// in values. The value dispatched is the JSON the type's wire form
    /// reads, assembled from the chosen arm.
    #[serde(rename = "alt")]
    Alt {
        /// Published key -- the type name, lowercased. Each arm is
        /// addressed by its own `long`.
        key: String,
        /// Morloc schema of the whole argument (the variant or enum, under
        /// an optional when the argument may be omitted).
        #[serde(default)]
        schema: Option<String>,
        /// Hint-stripped form of `schema`; see [`Arg::Group`].
        #[serde(default)]
        general_schema: Option<String>,
        /// User-facing type name (e.g. `"Shape"`, `"?Shape"`).
        #[serde(default, rename = "type")]
        type_desc: Option<String>,
        /// Display placeholder for the argument as a whole.
        #[serde(default)]
        metavar: Option<String>,
        /// Description lines for the argument.
        #[serde(default)]
        desc: Vec<String>,
        /// Exactly one arm must be given. False when the argument is
        /// optional (absent means null) or carries a default.
        #[serde(default)]
        required: bool,
        /// The value when no arm is given, as JSON. Absent for an
        /// optional argument, whose absence is null.
        #[serde(default, rename = "default")]
        default_val: Option<String>,
        /// One entry per constructor, in declaration order.
        #[serde(default)]
        arms: Vec<AltArm>,
        /// **Reserved.** Not read in v2.
        #[serde(default)]
        metadata: Metadata,
        /// This schema, read once (FMT-12).
        #[serde(skip)]
        root: SchemaCell,
    },
}

/// One constructor of an [`Arg::Alt`].
#[derive(Debug, Clone, Deserialize, Default)]
pub struct AltArm {
    /// The constructor's own name, as the wire form spells it.
    #[serde(default)]
    pub ctor: String,
    /// The option's long spelling, the constructor's name lowercased.
    #[serde(default)]
    pub long: String,
    /// The constructor's docstring.
    #[serde(default)]
    pub desc: Vec<String>,
    /// The constructor's fields, one value each on the command line.
    #[serde(default)]
    pub fields: Vec<AltField>,
}

/// One field of an [`AltArm`].
#[derive(Debug, Clone, Deserialize, Default)]
pub struct AltField {
    /// User-facing type name.
    #[serde(default, rename = "type")]
    pub type_desc: Option<String>,
    /// The field's own wire schema, self-contained: a field that refers
    /// back to the type it belongs to declares it.
    #[serde(default)]
    pub schema: Option<String>,
    /// This schema, read once (FMT-12).
    #[serde(skip)]
    pub root: SchemaCell,
}

/// Nested CLI option that accepts the entire record (associated with
/// an [`Arg::Group`]) as a single JSON value.
#[derive(Debug, Deserialize)]
#[allow(dead_code)]
pub struct GroupOpt {
    /// Short option char that accepts the whole record as one JSON value.
    #[serde(default, rename = "short")]
    pub short_opt: Option<String>,
    /// Long option name that accepts the whole record as one JSON value.
    #[serde(default, rename = "long")]
    pub long_opt: Option<String>,
}

/// One entry inside an [`Arg::Group`] -- pairs a record field name
/// with the CLI flag/option that backs it.
#[derive(Debug, Deserialize)]
#[allow(dead_code)]
pub struct GroupEntry {
    /// Record field name.
    pub key: String,
    /// CLI binding for this field. Always a [`Arg::Optional`] or
    /// [`Arg::Flag`] in practice; never carries its own schema (the
    /// containing group's schema covers all fields).
    pub arg: Arg,
}

impl GroupEntry {
    /// This entry's field in `record`, the schema of its group.
    pub fn field<'s>(&self, record: &'s Schema) -> Option<&'s Schema> {
        record.keys.iter().position(|k| k == &self.key).and_then(|i| record.parameters.get(i))
    }
}

/// CLI command group -- purely organizational metadata used to bucket
/// related subcommands together in the help output.
#[derive(Debug, Deserialize)]
#[allow(dead_code)]
pub struct CmdGroup {
    /// Group name; matches `Command::group` on member commands.
    pub name: String,
    /// Group description lines for the help output.
    #[serde(default)]
    pub desc: Vec<String>,
    /// **Reserved.** Per-group metadata. Not read in v2.
    #[serde(default)]
    pub metadata: Metadata,
}

/// Daemon-mode service configuration. Present only when the program
/// is configured to run as a long-lived service rather than a one-shot
/// CLI invocation.
#[derive(Debug, Deserialize)]
#[allow(dead_code)]
pub struct Service {
    /// Transport type: typically `"http"`, `"tcp"`, or `"unix"`.
    #[serde(rename = "type")]
    pub service_type: Option<String>,
    /// Listening host address (TCP/HTTP).
    pub host: Option<String>,
    /// Listening port (TCP/HTTP).
    pub port: Option<i32>,
    /// Unix socket path (when `service_type` is `"unix"`).
    pub socket: Option<String>,
    /// **Reserved.** Per-service metadata. Not read in v2.
    #[serde(default)]
    pub metadata: Metadata,
}

// -- I/O ----------------------------------------------------------------------

/// Read a standalone `manifest.json` file. Thin shell launchers point at
/// this file directly (they carry no embedded payload), so the whole file
/// is the JSON manifest.
pub fn read_manifest_payload(path: &str) -> Result<String, String> {
    std::fs::read_to_string(path)
        .map_err(|e| format!("Cannot open manifest file '{}': {}", path, e))
}

/// Parse a manifest JSON payload into a [`Manifest`]. Performs a
/// staleness check on `build.morloc_version` against this crate's own
/// `CARGO_PKG_VERSION` (ART-5). Mismatched versions return a clean
/// "rebuild with the current compiler" error rather than silently
/// misinterpreting the manifest.
pub fn parse_manifest(payload: &str) -> Result<Manifest, String> {
    let mut m: Manifest = serde_json::from_str(payload)
        .map_err(|e| format!("Failed to parse manifest JSON: {}", e))?;
    let crate_version = env!("CARGO_PKG_VERSION");
    if m.build.morloc_version != crate_version {
        return Err(format!(
            "manifest built with morloc {}, runtime is {}; rebuild with the current compiler",
            m.build.morloc_version, crate_version
        ));
    }
    for cmd in &mut m.commands {
        check_symbol_args(cmd)?;
        if let Some(text) = &cmd.ret.writer_schema {
            let w = read_writer(text, cmd.ret.root()?, &cmd.name)?;
            cmd.ret.writer = Some(w);
        }
        if let Some(st) = &mut cmd.stream {
            if let Some(text) = &st.writer_schema {
                let w = read_writer(text, st.root()?, &cmd.name)?;
                st.writer = Some(w);
            }
        }
    }
    Ok(m)
}

/// Refuses an argument whose reading at a symbol position is not CLI-22's:
/// a `@many` alphabet sequence, a symbol token given a `@form`, a default
/// that is not JSON, or symbol lines read from anywhere but inline.
fn check_symbol_args(cmd: &Command) -> Result<(), String> {
    let mut args: Vec<(&Arg, &Schema)> = Vec::new();
    for arg in &cmd.args {
        match arg {
            Arg::Positional { .. } | Arg::Optional { .. } => {
                if let Some(r) = arg.schema_root() {
                    args.push((arg, r.tree()));
                }
            }
            Arg::Group { entries, .. } => {
                if let Some(r) = arg.schema_root() {
                    args.extend(entries.iter().filter_map(|e| Some((&e.arg, e.field(r.tree())?))));
                }
            }
            Arg::Flag { .. } | Arg::Alt { .. } => {}
        }
    }
    for (arg, value) in args {
        let refuse = |why: &str| Err(format!("command '{}' argument '{}': {why}", cmd.name, arg.key()));
        let (Arg::Positional { form, list_source, checks, .. } | Arg::Optional { form, list_source, checks, .. }) = arg else {
            continue;
        };
        if arg.is_many() && cli_value::symbol_alphabet(value).is_some() {
            return refuse("@many does not apply to an alphabet sequence, which is one item");
        }
        if arg.reads_symbols(value) {
            if *form != FormAtom::Auto {
                return refuse("a token of symbols takes no @form");
            }
            if !checks.is_empty() {
                return refuse("a token of symbols takes no @check");
            }
            if let Some(d) = arg.default_val() {
                if serde_json::from_str::<serde_json::Value>(d).is_err() {
                    return refuse("the default of a symbol argument must be JSON");
                }
            }
        }
        let element = value.parameters.first().filter(|_| value.serial_type == morloc_runtime_types::schema::SerialType::Array);
        if *form == FormAtom::List
            && *list_source != SourceAtom::Inline
            && element.is_some_and(|e| cli_value::symbol_alphabet(e).is_some())
        {
            return refuse("a line of symbols is read only inline");
        }
    }
    Ok(())
}

fn read_writer(text: &str, root: &Arc<SchemaRoot>, cmd: &str) -> Result<Arc<WriterSchema>, String> {
    WriterSchema::parse(text, root.tree())
        .map(Arc::new)
        .map_err(|e| format!("command '{cmd}' has a writer schema that cannot be read: {e}"))
}

// -- Arg accessors ------------------------------------------------------------
//
// Variant-agnostic helpers for the fields that exist on multiple Arg
// variants. Callers in the nexus and runtime use these instead of
// pattern-matching at every site.

impl Arg {
    /// The name this argument answers to in every machine-readable view.
    /// Computed by the compiler and published, so a consumer reads it rather
    /// than deriving one of its own.
    pub fn key(&self) -> &str {
        match self {
            Arg::Positional { key, .. } => key,
            Arg::Optional { key, .. } => key,
            Arg::Flag { key, .. } => key,
            Arg::Group { key, .. } => key,
            Arg::Alt { key, .. } => key,
        }
    }

    /// Single-character short option (e.g. `'f'` for `-f`). Returns
    /// None for positional and group args.
    pub fn short_opt_char(&self) -> Option<char> {
        let s = match self {
            Arg::Optional { short_opt, .. } => short_opt.as_deref(),
            Arg::Flag { short_opt, .. } => short_opt.as_deref(),
            _ => None,
        };
        s.and_then(|s| s.chars().next())
    }

    /// Long option name (e.g. `"verbose"` for `--verbose`). Returns
    /// None for positional and group args.
    pub fn long_opt_str(&self) -> Option<&str> {
        match self {
            Arg::Optional { long_opt, .. } => long_opt.as_deref(),
            Arg::Flag { long_opt, .. } => long_opt.as_deref(),
            _ => None,
        }
    }

    /// True if this arg is a boolean flag toggle.
    pub fn is_flag(&self) -> bool {
        matches!(self, Arg::Flag { .. })
    }

    /// True if the user's CLI value should be JSON-wrapped before
    /// being passed to the pool. Used for `Str`- and `IFile`-typed
    /// arguments not read from a file. Always false for flags and
    /// groups.
    pub fn is_quoted(&self) -> bool {
        match self {
            Arg::Positional { quoted, .. } | Arg::Optional { quoted, .. } => *quoted,
            _ => false,
        }
    }

    /// True if this arg is variadic (`--' @many`): it accepts
    /// multiple CLI tokens that the nexus assembles into a single
    /// list value at dispatch time. Always false for flags and groups.
    pub fn is_many(&self) -> bool {
        match self {
            Arg::Positional { many, .. } | Arg::Optional { many, .. } => *many,
            _ => false,
        }
    }

    /// The schema one command-line token of this argument is read at, where
    /// `value` is the schema of the argument's value: a `@many` list's
    /// element, or the value itself.
    pub fn token_schema<'s>(&self, value: &'s Schema) -> &'s Schema {
        if self.is_many() {
            value.parameters.first().unwrap_or(value)
        } else {
            value
        }
    }

    /// Whether a command-line token of this argument, whose value has the
    /// schema `value`, is its symbols (CLI-22).
    pub fn reads_symbols(&self, value: &Schema) -> bool {
        match self {
            Arg::Positional { source, .. } | Arg::Optional { source, .. } => {
                *source == SourceAtom::Auto && cli_value::symbol_alphabet(self.token_schema(value)).is_some()
            }
            Arg::Flag { .. } | Arg::Group { .. } | Arg::Alt { .. } => false,
        }
    }

    /// Default CLI value when the user does not pass the argument.
    /// Returns None for positional args (which are always required)
    /// and groups.
    pub fn default_val(&self) -> Option<&str> {
        match self {
            Arg::Optional { default_val, .. } => default_val.as_deref(),
            Arg::Flag { default_val, .. } => default_val.as_deref(),
            Arg::Alt { default_val, .. } => default_val.as_deref(),
            _ => None,
        }
    }

    /// CLI display placeholder (e.g. `"FILE"`, `"INT"`). None for
    /// flags and for positional args without an explicit metavar.
    pub fn metavar_str(&self) -> Option<&str> {
        match self {
            Arg::Positional { metavar, .. } => metavar.as_deref(),
            Arg::Optional { metavar, .. } => metavar.as_deref(),
            Arg::Group { metavar, .. } => metavar.as_deref(),
            Arg::Alt { metavar, .. } => metavar.as_deref(),
            _ => None,
        }
    }

    /// Description lines from the source-level docstring. Always
    /// available regardless of variant.
    pub fn desc_lines(&self) -> &[String] {
        match self {
            Arg::Positional { desc, .. }
            | Arg::Optional { desc, .. }
            | Arg::Flag { desc, .. }
            | Arg::Group { desc, .. }
            | Arg::Alt { desc, .. } => desc,
        }
    }

    /// User-facing type name for typed args (e.g. `"Int"`,
    /// `"Config"`). Returns None for flags, which carry no type.
    pub fn type_desc_str(&self) -> Option<&str> {
        match self {
            Arg::Positional { type_desc, .. }
            | Arg::Optional { type_desc, .. }
            | Arg::Group { type_desc, .. }
            | Arg::Alt { type_desc, .. } => type_desc.as_deref(),
            Arg::Flag { .. } => None,
        }
    }

    /// Morloc serialization schema string for typed args. Returns
    /// None for flags. The schema drives both dispatch (how to encode
    /// the value into a packet) and help rendering (how to extract
    /// record field layouts for the Record/Table Schemas sections).
    pub fn schema_str(&self) -> Option<&str> {
        match self {
            Arg::Positional { schema, .. }
            | Arg::Optional { schema, .. }
            | Arg::Group { schema, .. }
            | Arg::Alt { schema, .. } => schema.as_deref(),
            Arg::Flag { .. } => None,
        }
    }

    /// The hint-stripped wire schema, falling back to the concrete one
    /// when a manifest predates the field. Use this wherever the schema
    /// is published as the program's interface rather than used to
    /// dispatch.
    pub fn general_schema_str(&self) -> Option<&str> {
        let general = match self {
            Arg::Positional { general_schema, .. }
            | Arg::Optional { general_schema, .. }
            | Arg::Group { general_schema, .. }
            | Arg::Alt { general_schema, .. } => general_schema.as_deref(),
            Arg::Flag { .. } => None,
        };
        general.or_else(|| self.schema_str())
    }

    /// The root a value of this argument is read and written with: its
    /// schema's, or `b` for a flag. An option of a group has none.
    pub fn root(&self) -> Result<&Arc<SchemaRoot>, String> {
        match self {
            Arg::Positional { root, schema, general_schema, .. }
            | Arg::Optional { root, schema, general_schema, .. }
            | Arg::Group { root, schema, general_schema, .. }
            | Arg::Alt { root, schema, general_schema, .. } => match schema {
                Some(c) => root.get(c, general_schema.as_deref()),
                None => Err(format!("argument '{}' has no schema", self.key())),
            },
            Arg::Flag { root, .. } => root.get("b", None),
        }
    }

    /// The root of this argument's schema, for a view of its type such as
    /// help; None for an argument without a schema or whose schema cannot
    /// be read, which [`Arg::root`] reports.
    pub fn schema_root(&self) -> Option<&Arc<SchemaRoot>> {
        self.schema_str()?;
        self.root().ok()
    }

    /// All constraints attached to this arg. Empty for flags. The
    /// caller is responsible for filtering by constraint type and
    /// silently ignoring unknown types (per the extensibility rules
    /// on [`Constraint`]).
    pub fn constraints(&self) -> &[Constraint] {
        match self {
            Arg::Positional { constraints, .. }
            | Arg::Optional { constraints, .. }
            | Arg::Group { constraints, .. } => constraints,
            Arg::Flag { .. } | Arg::Alt { .. } => &[],
        }
    }

    /// Convenience accessor: extract the `value` of the `kind`
    /// constraint as a string slice. Returns the lowercased
    /// `"record"`, `"object"`, or `"table"` for named-type args.
    /// None for everything else (including untagged primitive types).
    pub fn kind_constraint(&self) -> Option<&str> {
        self.constraints()
            .iter()
            .find(|c| c.ctype == "kind")
            .and_then(|c| c.value.as_ref().and_then(|v| v.as_str()))
    }
}

impl Return {
    /// The root the return value is read and written with.
    pub fn root(&self) -> Result<&Arc<SchemaRoot>, String> {
        self.root.get(&self.schema, Some(self.general_schema.as_str()).filter(|g| !g.is_empty()))
    }

    /// As [`Arg::schema_root`].
    pub fn schema_root(&self) -> Option<&Arc<SchemaRoot>> {
        if self.schema.is_empty() {
            return None;
        }
        self.root().ok()
    }
}

impl Stream {
    /// The root of the batch's schema.
    pub fn root(&self) -> Result<&Arc<SchemaRoot>, String> {
        self.root.get(&self.schema, None)
    }

    /// As [`Arg::schema_root`].
    pub fn schema_root(&self) -> Option<&Arc<SchemaRoot>> {
        if self.schema.is_empty() {
            return None;
        }
        self.root().ok()
    }
}

impl AltField {
    /// The root of the field's schema; None for a field without one.
    pub fn root(&self) -> Option<Result<&Arc<SchemaRoot>, String>> {
        self.schema.as_deref().map(|s| self.root.get(s, None))
    }
}

// -- Tests --------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    /// Wrap a v2 command body with the required top-level fields so
    /// each test fixture stays compact.
    fn wrap(commands_json: &str) -> String {
        let v = env!("CARGO_PKG_VERSION");
        format!(
            r#"{{
                "name": "main",
                "build": {{
                    "path": "/tmp/test",
                    "time": 0,
                    "morloc_version": "{}"
                }},
                "pools": [
                    {{"lang": "py", "exec": ["python3", "pool.py"], "socket": "pipe-py", "metadata": {{}}}}
                ],
                "commands": {},
                "groups": [],
                "metadata": {{}}
            }}"#,
            v, commands_json
        )
    }

    /// CLI-22: a symbol argument's reading is fixed when the manifest is
    /// read; one that cannot be read as symbols is refused.
    #[test]
    fn a_symbol_argument_that_cannot_be_its_symbols_is_refused() {
        let cmd = |arg: &str| {
            wrap(&format!(
                r#"[{{"name": "c", "type": "remote", "mid": 1, "pool": 0, "needed_pools": [0], "desc": [],
                    "args": [{arg}],
                    "return": {{"schema": "s", "type": "Str", "desc": [], "constraints": [], "metadata": {{}}}},
                    "constraints": [], "metadata": {{}}, "group": null}}]"#
            ))
        };
        let opt = |schema: &str, extra: &str| {
            cmd(&format!(
                r#"{{"kind": "opt", "key": "s", "schema": "{schema}", "type": "T", "metavar": "S", "quoted": false,
                    "long": "s", "desc": [], "constraints": [], "metadata": {{}}{extra}}}"#
            ))
        };
        let refused = |json: String, why: &str| {
            let e = parse_manifest(&json).err().unwrap_or_else(|| panic!("accepted: {json}"));
            assert!(e.contains(why), "{e}");
        };
        assert!(parse_manifest(&opt("aA4ACGT", r#", "default": "\"AC\"""#)).is_ok());
        assert!(parse_manifest(&opt("aaA4ACGT", r#", "many": true"#)).is_ok());
        assert!(parse_manifest(&opt("aaA4ACGT", r#", "form": "list""#)).is_ok());
        assert!(parse_manifest(&opt("aA4ACGT", r#", "source": "file", "form": "bytes""#)).is_ok());
        refused(opt("aA4ACGT", r#", "many": true"#), "@many");
        refused(opt("aA4ACGT", r#", "form": "bytes""#), "@form");
        refused(opt("aA4ACGT", r#", "checks": [{"kind": "path", "value": "r"}]"#), "@check");
        refused(opt("?aA4ACGT", r#", "default": "AC""#), "JSON");
        refused(opt("aaA4ACGT", r#", "form": "list", "list_source": "auto""#), "inline");
        let group = |entry: &str| {
            cmd(&format!(
                r#"{{"kind": "grp", "key": "g", "schema": "m21saA4ACGT1ni4", "type": "G", "metavar": "G", "desc": [],
                    "group_opt": null, "entries": [
                        {{"key": "n", "arg": {{"kind": "opt", "key": "n", "type": "Int", "metavar": "N", "quoted": false, "long": "n", "default": "5", "desc": [], "constraints": [], "metadata": {{}}}}}},
                        {{"key": "s", "arg": {{"kind": "opt", "key": "s", "type": "[DNA]", "metavar": "S", "quoted": false, "long": "s", "desc": [], "constraints": [], "metadata": {{}}{entry}}}}}
                    ], "constraints": [], "metadata": {{}}}}"#
            ))
        };
        assert!(parse_manifest(&group("")).is_ok());
        refused(group(r#", "default": "GATTACA""#), "JSON");
        refused(group(r#", "form": "bytes""#), "@form");
    }

    // PKG-17
    #[test]
    fn a_build_records_its_environment_prefix_or_none() {
        let without = wrap("[]");
        assert_eq!(parse_manifest(&without).unwrap().build.env_prefix, None);
        let with = without.replace(r#""time": 0,"#, r#""time": 0, "env_prefix": "/env/p","#);
        assert_eq!(parse_manifest(&with).unwrap().build.env_prefix.as_deref(), Some("/env/p"));
        let null = without.replace(r#""time": 0,"#, r#""time": 0, "env_prefix": null,"#);
        assert_eq!(parse_manifest(&null).unwrap().build.env_prefix, None);
    }

    #[test]
    fn test_parse_simple_manifest() {
        let json = wrap(
            r#"[
                {
                    "name": "f",
                    "type": "remote",
                    "mid": 1,
                    "pool": 0,
                    "needed_pools": [0],
                    "desc": [],
                    "args": [
                        {
                            "kind": "pos",
                            "key": "_1",
                            "schema": "s",
                            "type": "Str",
                            "metavar": null,
                            "quoted": false,
                            "desc": [],
                            "constraints": [],
                            "metadata": {}
                        }
                    ],
                    "return": {
                        "schema": "s",
                        "type": "Str",
                        "desc": [],
                        "constraints": [],
                        "metadata": {}
                    },
                    "constraints": [],
                    "metadata": {},
                    "group": null
                }
            ]"#,
        );
        let m = parse_manifest(&json).unwrap();
        assert_eq!(m.pools.len(), 1);
        assert_eq!(m.pools[0].lang, "py");
        assert_eq!(m.commands.len(), 1);
        assert_eq!(m.commands[0].name, "f");
        assert!(!m.commands[0].is_pure());
        assert_eq!(m.commands[0].mid, 1);
        assert!(m.commands[0].group.is_none());
        assert_eq!(m.commands[0].args.len(), 1);
        assert_eq!(m.commands[0].args[0].schema_str(), Some("s"));
        assert_eq!(m.commands[0].args[0].type_desc_str(), Some("Str"));
        assert_eq!(m.commands[0].ret.schema, "s");
        assert_eq!(m.commands[0].ret.type_desc, "Str");
    }

    #[test]
    fn test_parse_pure_command() {
        let json = wrap(
            r#"[
                {
                    "name": "greet",
                    "type": "pure",
                    "desc": ["Say hello"],
                    "args": [
                        {
                            "kind": "pos",
                            "key": "_1",
                            "schema": "s",
                            "type": "Str",
                            "metavar": "NAME",
                            "quoted": true,
                            "desc": ["name"],
                            "constraints": [],
                            "metadata": {}
                        }
                    ],
                    "return": {
                        "schema": "s",
                        "type": "Str",
                        "desc": [],
                        "constraints": [],
                        "metadata": {}
                    },
                    "expr": {"tag": "lit", "schema": "s", "lit_type": "str", "value": "hello"},
                    "constraints": [],
                    "metadata": {},
                    "group": null
                }
            ]"#,
        );
        let m = parse_manifest(&json).unwrap();
        assert!(m.commands[0].is_pure());
        assert!(m.commands[0].expr.is_some());
    }

    #[test]
    fn test_parse_kind_constraint() {
        let json = wrap(
            r#"[
                {
                    "name": "process",
                    "type": "remote",
                    "mid": 1,
                    "pool": 0,
                    "needed_pools": [0],
                    "desc": [],
                    "args": [
                        {
                            "kind": "pos",
                            "key": "_1",
                            "schema": "<dict>m24name<list>a<str>s3age<list>a<int>i4",
                            "type": "People",
                            "metavar": null,
                            "quoted": false,
                            "desc": [],
                            "constraints": [
                                {"type": "kind", "value": "table"}
                            ],
                            "metadata": {}
                        }
                    ],
                    "return": {
                        "schema": "i4",
                        "type": "Int",
                        "desc": [],
                        "constraints": [],
                        "metadata": {}
                    },
                    "constraints": [],
                    "metadata": {},
                    "group": null
                }
            ]"#,
        );
        let m = parse_manifest(&json).unwrap();
        assert_eq!(m.commands[0].args[0].kind_constraint(), Some("table"));
    }

    #[test]
    fn test_capabilities_default_when_absent() {
        // Manifests written by an older compiler that didn't know about
        // capabilities must still parse, defaulting to ["log"].
        let json = wrap("[]");
        let m = parse_manifest(&json).unwrap();
        assert_eq!(m.capabilities, vec!["log".to_string()]);
    }

    #[test]
    fn test_capabilities_round_trip() {
        let v = env!("CARGO_PKG_VERSION");
        let json = format!(
            r#"{{
                "name": "main",
                "build": {{
                    "path": "/tmp/test",
                    "time": 0,
                    "morloc_version": "{}"
                }},
                "pools": [],
                "commands": [],
                "groups": [],
                "capabilities": ["log", "debug_trace"],
                "metadata": {{}}
            }}"#,
            v
        );
        let m = parse_manifest(&json).unwrap();
        assert_eq!(
            m.capabilities,
            vec!["log".to_string(), "debug_trace".to_string()]
        );
    }

    // FMT-12
    #[test]
    fn a_manifest_schema_is_read_once_and_writes_its_hint_free_text() {
        let json = wrap(
            r#"[
                {
                    "name": "f", "type": "remote", "mid": 1, "pool": 0, "needed_pools": [0],
                    "args": [
                        {"kind": "pos", "key": "_1", "schema": "a<dict>m21xi41ys", "general_schema": "am21xi41ys"},
                        {"kind": "flag", "key": "v", "long": "v"},
                        {"kind": "pos", "key": "_2", "schema": "a<dict>m21xi41ys"},
                        {"kind": "alt", "key": "shape", "schema": "v14Rect1<dict>m11wf8",
                         "general_schema": "v14Rect1m11wf8",
                         "arms": [{"ctor": "Rect", "long": "rect",
                                   "fields": [{"type": "W", "schema": "<dict>m11wf8"}, {"type": "Real", "schema": "f8"}]}]}
                    ],
                    "return": {"schema": "a<dict>m21xi41ys", "general_schema": "am21xi41ys"},
                    "stream": {"type": "[Int]", "schema": "ai4"}
                }
            ]"#,
        );
        let m = parse_manifest(&json).unwrap();
        let c = &m.commands[0];
        let first = c.args[0].root().unwrap();
        assert!(std::sync::Arc::ptr_eq(first, c.args[0].root().unwrap()));
        assert_eq!(first.text(), "am21xi41ys");
        assert!(first.tree().parameters[0].hint.is_some());
        assert_eq!(c.args[1].root().unwrap().text(), "b");
        let refused = c.args[2].root().unwrap_err();
        assert!(refused.contains("a<dict>m21xi41ys") && refused.contains("hints"), "{refused}");
        let ret = c.ret.root().unwrap();
        assert!(std::sync::Arc::ptr_eq(ret, c.ret.root().unwrap()));
        assert_eq!(ret.text(), "am21xi41ys");
        assert_eq!(c.stream.as_ref().unwrap().root().unwrap().text(), "ai4");
        let Arg::Alt { arms, .. } = &c.args[3] else { panic!("not an alt") };
        assert!(arms[0].fields[0].root().unwrap().unwrap_err().contains("hints"));
        assert_eq!(arms[0].fields[1].root().unwrap().unwrap().text(), "f8");
    }

    #[test]
    fn test_version_mismatch_rejected() {
        let json = r#"{
            "name": "main",
            "build": {"path": "/tmp/x", "time": 0, "morloc_version": "0.0.1-stale"},
            "pools": [],
            "commands": [],
            "groups": [],
            "metadata": {}
        }"#;
        let err = parse_manifest(json).unwrap_err();
        assert!(
            err.contains("rebuild with the current compiler"),
            "got: {}",
            err
        );
    }
}
