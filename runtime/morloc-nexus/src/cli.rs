//! Top-level CLI parser for `morloc-nexus`, derived from `clap`.
//!
//! The nexus has three explicit roles -- `run`, `daemon`, `router` --
//! each a clap subcommand on the top-level `morloc-nexus` binary.
//!
//! ## Two-pass parse
//!
//! This module handles the top-level parse: select the mode and
//! consume the always-on flags (output formatting, log-dir, quiet,
//! ...) that the user may write before the wrapper target. The
//! trailing slice (`RunArgs::rest` / `DaemonArgs::rest`) then runs
//! through [`crate::phase2`], which builds a manifest-driven
//! `clap::Command` so the per-program subcommands and any flags
//! written after the wrapper target (e.g. `./prog --log-dir X
//! mycmd`) bind correctly. The split is required because the
//! wrapper script intercedes between the user's argv and
//! `morloc-nexus`, and only the manifest knows the user's exported
//! command surface.

use std::path::{Path, PathBuf};

use clap::{ArgGroup, Args, Parser, Subcommand, ValueEnum};

use crate::dispatch::{NexusConfig, OutputFormat};

/// Top-level CLI. Always parsed via clap-derive; phase-2 manifest
/// parsing happens after the mode is known.
#[derive(Parser, Debug)]
#[command(
    name = "morloc-nexus",
    bin_name = "morloc-nexus",
    term_width = 80,
    arg_required_else_help = true,
    disable_help_subcommand = true,
    about = "Morloc nexus: CLI dispatcher for compiled morloc programs.",
    long_about = "Morloc nexus binary.\n\n\
                  Programs compiled with `morloc make` ship a small shell wrapper that \
                  re-execs into `morloc-nexus run <manifest>`; users normally interact with \
                  the wrapper rather than this binary directly. Use `daemon` to serve a \
                  compiled program as a long-lived process and `router` to multiplex many \
                  installed programs from one process."
)]
pub struct Nexus {
    #[command(subcommand)]
    pub cmd: Mode,
}

/// The explicit roles of the nexus.
#[derive(Subcommand, Debug)]
pub enum Mode {
    /// Run one subcommand of a compiled morloc program (one-shot CLI).
    Run(RunArgs),
    /// Serve a compiled morloc program as a long-lived daemon.
    Daemon(DaemonArgs),
    /// Serve a compiled program as a native MCP server over stdio.
    Mcp(McpArgs),
    /// Multi-program router across installed modules.
    Router(RouterArgs),
    /// Classify morloc-compatible data files (UNIX file(1) style).
    File(FileArgs),
    /// Read a data file and re-emit it in a chosen output format.
    View(ViewArgs),
}

/// Output-formatting + run-scope log options shared by `run` and
/// `daemon`. Daemon-only listener options live on [`DaemonArgs`].
#[derive(Args, Debug, Clone, Default)]
pub struct DispatchOptions {
    /// Pretty-print result.
    #[arg(short, long)]
    pub print: bool,

    /// Output file (default: stdout).
    #[arg(short = 'o', long = "output-file", value_name = "FILE")]
    pub output_path: Option<String>,

    /// Output form for the result.
    #[arg(
        short = 'f',
        long = "output-form",
        value_name = "FORM",
        value_enum
    )]
    pub output_form: Option<OutputForm>,

    /// Print top-level () / None as "null" instead of suppressing it.
    #[arg(long = "keep-null")]
    pub keep_null: bool,

    /// Suppress morloc-emitted log lines on stderr.
    #[arg(short, long)]
    pub quiet: bool,

    /// Print a machine-readable JSON description of every command
    /// (arguments, types, CLI shape, return) and exit.
    #[arg(long = "json-help")]
    pub json_help: bool,

    /// Print an MCP tools/list definition for every command (name,
    /// description, JSON Schema inputSchema/outputSchema) and exit.
    #[arg(long = "mcp-tools")]
    pub mcp_tools: bool,

    /// Print a client MCP server config for this program (a `mcpServers`
    /// JSON entry, stdio transport) and exit. Pure JSON on stdout, so it
    /// pipes/redirects cleanly into a client config.
    #[arg(long = "mcp-config")]
    pub mcp_config: bool,

    /// Per-run output dir (logs, summary.json, debug dumps).
    #[arg(long = "log-dir", value_name = "DIR")]
    pub log_dir: Option<String>,

    /// Override the summary.json location.
    #[arg(long, value_name = "PATH")]
    pub summary: Option<String>,

    /// zstd compression preset for `-f packet` output. RPTR (shared
    /// memory) and FILE (temp file) result packets are always
    /// materialized to inline MESG form on disk regardless of this
    /// flag, so the on-disk packet is self-contained. When N > 0 the
    /// MESG payload is additionally zstd-compressed; the schema
    /// metadata block stays in the clear. 0 = no compression,
    /// 1 = fastest, 9 = maximum. A returned value defaults to 0. A
    /// stream written to stdout is compressed only for packet or voidstar
    /// output, at this level when given, else at its `@write` level; any
    /// other form receives it uncompressed.
    #[arg(short = 'z', long = "compression-level", value_name = "N",
          value_parser = clap::value_parser!(u8).range(0..=9))]
    pub compression_level: Option<u8>,
}

/// One-shot CLI invocation of a compiled morloc program.
///
/// The `--debug-*` flags inherited via `common: DispatchOptions`
/// only take effect when the target binary advertises the
/// `"debug_trace"` capability in its manifest. Passing one against
/// a binary built without `morloc make --debug` raises a clear
/// error after manifest load (see [`validate_capabilities`]).
#[derive(Args, Debug)]
pub struct RunArgs {
    /// Path to the program's wrapper script or .manifest file.
    pub target: String,

    #[command(flatten)]
    pub common: DispatchOptions,

    // ---- SLURM call-packet plumbing (internal) ----
    /// Internal: replay a pre-built call packet on a remote worker
    /// node. SLURM workers use this to invoke a single labeled call
    /// without re-entering the top-level CLI.
    #[arg(short = 'c', long = "call-packet", value_name = "FILE", hide = true)]
    pub call_packet: Option<String>,

    /// Internal: socket basename used by call-packet mode to locate
    /// the local pool listener.
    #[arg(short = 's', long = "socket-base", value_name = "NAME", hide = true)]
    pub socket_base: Option<String>,

    // ---- Multi-output plumbing (internal; see orchestrate.rs) ----
    /// Internal: run the parent command once as the stage of a multi-output
    /// run, saving its output under DIR for the actions to replay.
    #[arg(long = "mlc-stage", value_name = "DIR", hide = true)]
    pub mlc_stage: Option<String>,

    /// Internal: the 1-based parent arguments the actions refer to, saved
    /// under the stage directory.
    #[arg(long = "mlc-stage-args", value_name = "N", value_delimiter = ',', hide = true)]
    pub mlc_stage_args: Vec<usize>,

    /// Internal: the stage also writes the command's output to stdout.
    #[arg(long = "mlc-stage-tee", hide = true)]
    pub mlc_stage_tee: bool,

    /// Internal: run this internal command on the given inputs.
    #[arg(long = "mlc-internal", value_name = "CMD", hide = true)]
    pub mlc_internal: Option<String>,

    /// Internal: one positional input of `--mlc-internal`, in order.
    #[arg(long = "mlc-input", value_name = "PATH", hide = true)]
    pub mlc_input: Vec<String>,
}

/// Serve a compiled morloc program as a long-lived daemon.
///
/// The daemon surface carries only the options the RPC server honors:
/// the listener flags, the served-eval policy, run-scope logging, and
/// the `-f`/`-z` result-format pair (see [`DaemonOutputForm`]). Options
/// that only make sense for the one-shot CLI (`-p`/`-o`/`--keep-null`)
/// and the nexus-introspection flags (`--json-help`/`--mcp-tools`) are
/// intentionally absent -- they had no effect on a served program.
///
/// The `--debug-*` capability flags are injected at parse time when the
/// target binary advertises the `"debug_trace"` capability in its
/// manifest (see [`augment_with_capability_flags`]).
#[derive(Args, Debug)]
#[command(next_help_heading = "Daemon Options")]
pub struct DaemonArgs {
    /// Path to the program's wrapper script or .manifest file.
    pub target: String,

    /// Result form for `call` methods over the Unix socket / TCP
    /// transports. `json` (default) returns the `{status,result}`
    /// envelope; `packet` returns a raw morloc data packet (see `-z`).
    /// Control methods (discover/health/...) always return JSON, and the
    /// HTTP transport always returns JSON regardless of this flag.
    #[arg(short = 'f', long = "output-form", value_name = "FORM", value_enum)]
    pub output_form: Option<DaemonOutputForm>,

    /// zstd compression preset (0..=9) for `-f packet` output. A returned
    /// value defaults to 0. Ignored for `-f json`.
    #[arg(short = 'z', long = "compression-level", value_name = "N",
          value_parser = clap::value_parser!(u8).range(0..=9))]
    pub compression_level: Option<u8>,

    /// Suppress morloc-emitted log lines on stderr.
    #[arg(short, long)]
    pub quiet: bool,

    /// Per-run output dir (logs, summary.json, debug dumps). Scoped to
    /// the whole daemon lifetime.
    #[arg(long = "log-dir", value_name = "DIR")]
    pub log_dir: Option<String>,

    /// Override the summary.json location.
    #[arg(long, value_name = "PATH")]
    pub summary: Option<String>,

    /// Listen on a Unix domain socket at PATH.
    #[arg(long, value_name = "PATH")]
    pub socket: Option<String>,

    /// Listen on a TCP port (0 = ephemeral).
    #[arg(long, value_name = "PORT")]
    pub port: Option<u16>,

    /// Listen on an HTTP port.
    #[arg(long = "http-port", value_name = "PORT")]
    pub http_port: Option<u16>,

    /// IPv4 bind address for --http-port (default 127.0.0.1). Use 0.0.0.0 to
    /// accept connections from other hosts/containers; that needs a token.
    #[arg(long = "http-host", value_name = "ADDR")]
    pub http_host: Option<String>,

    /// Require this bearer token on every HTTP request (Authorization: Bearer
    /// <token>). Falls back to the MORLOC_MCP_TOKEN environment variable.
    #[arg(long = "auth-token", value_name = "TOKEN")]
    pub auth_token: Option<String>,

    /// Permit an HTTP bind other than loopback with no token. Without this,
    /// such a bind is refused (it would be an open, unauthenticated endpoint).
    #[arg(long = "allow-no-auth")]
    pub allow_no_auth: bool,

    /// Write bound ports to PATH as JSON.
    #[arg(long = "port-file", value_name = "PATH")]
    pub port_file: Option<String>,

    /// Expose eval, typecheck and bind (`/eval`, `/typecheck`, `/bind`, and
    /// their socket methods). Off by default.
    #[arg(long = "eval")]
    pub eval: bool,

    /// Serve eval over HTTP without a bearer token. Falls back to
    /// MORLOC_EVAL_AUTH=off.
    #[arg(long = "eval-allow-no-auth")]
    pub eval_allow_no_auth: bool,

    /// CPU budget for /eval and /typecheck in seconds.
    #[arg(long = "eval-timeout", value_name = "SECS", default_value_t = 30)]
    pub eval_timeout: u32,

    /// Comma-separated modules a served eval expression may import at top
    /// level. Served eval is ALWAYS sandboxed (directly-written IO intrinsics
    /// banned); an empty list grants no module imports, leaving only pure
    /// module-free expressions. Trusted unrestricted eval is the local
    /// `morloc eval` CLI, not a served endpoint.
    #[arg(long = "eval-allowed-modules", value_name = "M,...", default_value = "")]
    pub eval_allowed_modules: String,
}

/// Serve a compiled morloc program as a native MCP (Model Context
/// Protocol) server over stdio: its exported functions become MCP tools.
///
/// Deliberately minimal -- no `-o`/`-f`/`-z`/`--print`: the transport is
/// JSON-RPC on stdout, so those output-shaping options are meaningless
/// (and `-o` would fight the fd re-homing the server relies on). Reads
/// JSON-RPC requests on stdin and writes responses on stdout; all pool
/// and diagnostic output is routed to stderr.
#[derive(Args, Debug)]
#[command(next_help_heading = "MCP Options")]
pub struct McpArgs {
    /// Path to the program's wrapper script or .manifest file.
    pub target: String,

    /// Serve MCP over HTTP (Streamable HTTP transport) on PORT instead of
    /// stdio. 0 binds an OS-assigned port (printed to stderr).
    #[arg(long = "http-port", value_name = "PORT")]
    pub http_port: Option<u16>,

    /// Bind address for --http-port (default 127.0.0.1). Use 0.0.0.0 to
    /// accept connections from other hosts or containers.
    #[arg(long = "http-host", value_name = "ADDR")]
    pub http_host: Option<String>,

    /// Require this bearer token on every HTTP request (Authorization:
    /// Bearer <token>). Falls back to the MORLOC_MCP_TOKEN environment
    /// variable; if neither is set the endpoint is unauthenticated.
    #[arg(long = "auth-token", value_name = "TOKEN")]
    pub auth_token: Option<String>,

    /// Permit serving on a non-loopback address with no token. Without this,
    /// a non-loopback bind and no token is refused (it would be an open,
    /// unauthenticated network endpoint).
    #[arg(long = "allow-no-auth")]
    pub allow_no_auth: bool,
}

/// Multi-program router across installed programs.
#[derive(Args, Debug)]
pub struct RouterArgs {
    /// Path to the exe directory.
    #[arg(long, value_name = "PATH")]
    pub fdb: Option<String>,

    /// Listen on an HTTP port.
    #[arg(long = "http-port", value_name = "PORT")]
    pub http_port: Option<u16>,

    /// CPU budget for /eval and /typecheck in seconds.
    #[arg(long = "eval-timeout", value_name = "SECS", default_value_t = 30)]
    pub eval_timeout: u32,

    /// Comma-separated modules a served eval expression may import at top
    /// level. Served eval is ALWAYS sandboxed (directly-written IO intrinsics
    /// banned); an empty list grants no module imports, leaving only pure
    /// module-free expressions. Trusted unrestricted eval is the local
    /// `morloc eval` CLI, not a served endpoint.
    #[arg(long = "eval-allowed-modules", value_name = "M,...", default_value = "")]
    pub eval_allowed_modules: String,

    /// Expose the sandboxed eval CAPABILITY (an `eval` MCP tool + `/eval` route).
    /// Off by default; the allow-list comes from --eval-allowed-modules.
    #[arg(long = "eval")]
    pub eval: bool,

    /// Serve eval without a bearer token. Eval is the one exposed surface not
    /// bounded by what the author declared: it compiles and runs expressions the
    /// caller writes, which costs seconds to tens of seconds of the container's
    /// CPU each time. It therefore asks for a token even when the rest of the
    /// endpoint does not; this waives that. Falls back to
    /// MORLOC_EVAL_AUTH=off, which is the usable form inside a container.
    #[arg(long = "eval-allow-no-auth")]
    pub eval_allow_no_auth: bool,

    /// Serve exactly this program (repeatable) over BOTH adapters (MCP + API).
    /// Which modules are served is an explicit decision; a named program that is
    /// not installed is an error. For adapter-specific membership use
    /// --mcp/--api.
    #[arg(long = "program", value_name = "NAME")]
    pub programs: Vec<String>,

    /// Serve this module over the MCP adapter (POST /mcp) only. Repeatable.
    #[arg(long = "mcp", value_name = "NAME")]
    pub mcp_programs: Vec<String>,

    /// Serve this module over the JSON API adapter (/call/<module>/<command>)
    /// only. Repeatable.
    #[arg(long = "api", value_name = "NAME")]
    pub api_programs: Vec<String>,

    /// Bind address for --http-port (default 127.0.0.1). Use 0.0.0.0 to accept
    /// connections from other hosts/containers.
    #[arg(long = "http-host", value_name = "ADDR")]
    pub http_host: Option<String>,

    /// Require this bearer token on every HTTP request (both adapters). Falls
    /// back to MORLOC_MCP_TOKEN; if neither is set the endpoint is unauthenticated.
    #[arg(long = "auth-token", value_name = "TOKEN")]
    pub auth_token: Option<String>,

    /// Permit serving on a non-loopback address with no token. Without this, a
    /// non-loopback bind and no token is refused.
    #[arg(long = "allow-no-auth")]
    pub allow_no_auth: bool,
}

/// Classify morloc-compatible data files. Reads only header bytes
/// (and per-arg metadata for CALL packets), seeking past payloads, so
/// it is cheap even on multi-gigabyte files. Verifies the declared
/// header size matches the on-disk size by default; pass `--validate`
/// to additionally feed each file through the same loader `run` uses.
///
/// Default output is one line per file. Each line starts with the
/// path (suppressible with `-F`), then the type, then space-separated
/// `key=value` pairs (suppressible with `-D`). Combined `-FD` emits
/// just the type, so `morloc-nexus file -FD *` is a clean stream for
/// programmatic use.
#[derive(Args, Debug)]
pub struct FileArgs {
    /// One or more files to classify.
    #[arg(value_name = "FILE", num_args = 1..)]
    pub targets: Vec<String>,

    /// Suppress the leading `<path>:` prefix on each line.
    #[arg(short = 'F', long = "no-file")]
    pub no_file: bool,

    /// Suppress the description fields, leaving just the type.
    #[arg(short = 'D', long = "no-description")]
    pub no_description: bool,

    /// Emit one JSON object per file instead of plain text.
    #[arg(long)]
    pub json: bool,

    /// Break the one-line-per-file rule: emit one indented line per
    /// argument of a CALL packet, and one indented line per column
    /// of a CSV (with inferred type).
    #[arg(short, long)]
    pub verbose: bool,

    /// Maximum bytes to read for content-based detection (JSON / CSV /
    /// text probes). Accepts a K/M/G suffix (1024-based).
    /// Larger windows give CSV/text classifiers more rows to chew on
    /// at the cost of I/O. Default: 1k.
    #[arg(short = 'n', long = "bytes", value_name = "SIZE",
          default_value = "1k")]
    pub bytes: String,

    /// After classifying, fully load the data through the same code
    /// path `run` uses and report pass/fail. If `file --validate`
    /// passes, `run` (or `view`) reading the same file will not fail
    /// at the load stage.
    #[arg(long)]
    pub validate: bool,

    /// Morloc schema string used by `--validate` for inputs that
    /// don't embed one (raw .json/.csv/.arrow/.parquet).
    /// Ignored without `--validate`.
    #[arg(long, value_name = "STRING")]
    pub schema: Option<String>,

    /// Close a stream file its writer did not finish (no footer, a
    /// temporary one, or one that says FAILED): keep every complete batch
    /// and write a final footer marked REPAIRED, which readers accept.
    #[arg(long)]
    pub repair: bool,
}

/// Read a data file and re-emit it in a chosen output format. Uses
/// the same loader chain (`parse_cli_data_argument` ->
/// `load_morloc_data_file`) and the same output emitter
/// (`print_result_c`) as `run`, so format support and conversion
/// behavior cannot drift away from a real morloc program run.
#[derive(Args, Debug, Clone)]
#[command(group(
    ArgGroup::new("packet_out")
        .args(["stream_packet", "data_packet", "preserve_packet"])
        .multiple(false)
        .required(false)
))]
pub struct ViewArgs {
    /// Input data file (morloc packet, .json, .arrow, .parquet,
    /// or .csv). Pass `-` to read from stdin.
    pub target: String,

    /// Output format. Left unset, defaults to json when no
    /// packet-type flag (`-s`/`-d`/`-p`) is present, or to packet
    /// when one is.
    #[arg(
        short = 'f',
        long = "output-form",
        value_name = "FORM",
        value_enum,
    )]
    pub output_form: Option<OutputForm>,

    /// zstd compression preset for `-f packet` output (0..=9).
    /// 0 = no compression.
    #[arg(short = 'z', long = "compression-level",
          default_value_t = 0, value_name = "N")]
    pub compression_level: u8,

    /// Write to FILE instead of stdout.
    #[arg(short = 'o', long = "output-file", value_name = "FILE")]
    pub output_path: Option<String>,

    /// Morloc schema string (compact format, e.g. "as" for [String]).
    /// Resolution order: --schema, then schema embedded in a
    /// morloc-packet's metadata, else error.
    #[arg(long, value_name = "STRING")]
    pub schema: Option<String>,

    /// Emit the output as a MORLOC_STREAM_PACKET. Requires the value
    /// (or the pattern result, if `--pattern` is set) to be a list.
    /// Implies `-f packet`; mutually exclusive with `-d`/`-p` and
    /// with `-f <not packet>`.
    #[arg(short = 's', long = "stream-packet", group = "packet_out")]
    pub stream_packet: bool,

    /// Emit the output as a MORLOC_DATA_PACKET. Implies `-f packet`.
    /// Mutually exclusive with `-s`/`-p` and with `-f <not packet>`.
    #[arg(short = 'd', long = "data-packet", group = "packet_out")]
    pub data_packet: bool,

    /// Mirror the input's packet type on output (stream input ->
    /// stream output; data input -> data output). Implies `-f
    /// packet`. Errors when the input is not a morloc packet.
    /// Mutually exclusive with `-s`/`-d`.
    #[arg(short = 'p', long = "preserve-packet", group = "packet_out")]
    pub preserve_packet: bool,

    /// Bypass the safety guardrails: allow buffered output beyond
    /// the size threshold, and allow binary output to a tty. Use
    /// only when you know what you're doing.
    #[arg(long)]
    pub force: bool,

    /// Apply a morloc pattern chain (e.g. `.[101:200]`,
    /// `.foo.[i:j].(.a,.b)`) to the input before emission. The
    /// pattern is parsed and type-checked against the input's
    /// schema; the resulting value is emitted per `-f` /
    /// `-s`/`-d`/`-p`.
    #[arg(long, value_name = "STR")]
    pub pattern: Option<String>,
}

/// Output format choices exposed via `-f / --output-form`. The
/// mapping to the internal [`OutputFormat`] keeps the existing string
/// surface (`ipc`/`arrow`, ...) so help text and tests stay
/// aligned.
#[derive(ValueEnum, Debug, Clone, Copy, PartialEq, Eq)]
pub enum OutputForm {
    Json,
    /// JSON-lines: one element per line. Only meaningful for
    /// list-shaped inputs (or the list result of `--pattern`); on
    /// scalar values a single line is emitted.
    Jsonl,
    Voidstar,
    Packet,
    Arrow,
    Parquet,
    Csv,
    /// Tab-separated values. Same writer as `csv` with a tab delimiter;
    /// only valid where the return type is a Table. TSV is already
    /// recognised on stdin, so this makes the two directions symmetric.
    Tsv,
    /// A Str, a fixed-width integer list (little-endian) or an alphabet
    /// sequence as its bytes, with nothing added (CLI-5).
    Raw,
}

impl OutputForm {
    pub fn to_internal(self) -> OutputFormat {
        match self {
            OutputForm::Json => OutputFormat::Json,
            OutputForm::Jsonl => OutputFormat::Jsonl,
            OutputForm::Voidstar => OutputFormat::VoidStar,
            OutputForm::Packet => OutputFormat::Packet,
            OutputForm::Arrow => OutputFormat::Arrow,
            OutputForm::Parquet => OutputFormat::Parquet,
            OutputForm::Csv => OutputFormat::Csv,
            OutputForm::Tsv => OutputFormat::Tsv,
            OutputForm::Raw => OutputFormat::RawValue,
        }
    }
}

/// Result-form choices for the `daemon` transport. Deliberately a
/// narrower set than [`OutputForm`]: the served RPC path only
/// materializes `json` (the envelope) and `packet` (a raw morloc data
/// packet). Restricting the value-enum here makes clap reject
/// `arrow`/`csv`/... with a clear "possible values" error instead of a
/// flag that silently no-ops. Other formats are a future extension of
/// the daemon dispatch serializer.
#[derive(ValueEnum, Debug, Clone, Copy, PartialEq, Eq)]
pub enum DaemonOutputForm {
    Json,
    Packet,
}

impl DaemonOutputForm {
    pub fn to_internal(self) -> OutputFormat {
        match self {
            DaemonOutputForm::Json => OutputFormat::Json,
            DaemonOutputForm::Packet => OutputFormat::Packet,
        }
    }
}

/// Merge a [`DispatchOptions`] block into a [`NexusConfig`]. Used by
/// both `run` and `daemon` so the shared option surface stays in one
/// place.
fn apply_dispatch_options(cfg: &mut NexusConfig, opts: &DispatchOptions) {
    cfg.print_flag = opts.print;
    cfg.output_path = opts.output_path.clone();
    if let Some(form) = opts.output_form {
        cfg.output_format = form.to_internal();
    }
    cfg.keep_null = opts.keep_null;
    cfg.quiet = opts.quiet;
    cfg.log_dir = opts.log_dir.clone();
    cfg.summary_path = opts.summary.clone();
    cfg.compression_level = opts.compression_level.unwrap_or(0);
    cfg.stdout_compression = opts.compression_level;
}

// ============================================================
// Capability-gated nexus options
// ============================================================
//
// Some nexus options only make sense against binaries compiled
// with a specific `morloc make` flag (e.g. `--debug-cache-depth`
// requires `morloc make --debug`). The compiler advertises which
// such feature sets are present by populating
// `manifest.capabilities` with capability tokens (e.g.
// `"debug_trace"`); the nexus filters its accepted-and-displayed
// flag set per-manifest based on those tokens.
//
// The static [`CAPABILITY_FLAGS`] table is the single source of
// truth for which flag belongs to which capability. Adding a new
// gated flag is one entry; adding a new capability with N flags
// is N entries with the same `capability` tag.

/// Value kind for a capability-gated flag. Determines how the flag
/// is registered with clap (value parser) and how its value is
/// extracted from [`clap::ArgMatches`].
#[derive(Debug, Clone, Copy)]
pub enum FlagKind {
    /// `--flag N` where N is a u64.
    U64,
    /// `--flag N` where N is a u32.
    U32,
    /// `--flag VALUE` where VALUE is an arbitrary string (e.g.
    /// `--debug-cache-max 4k`); semantic parsing happens later.
    Str,
}

/// Static definition for one capability-gated nexus flag.
#[derive(Debug, Clone, Copy)]
pub struct CapabilityFlagSpec {
    /// Capability token the manifest must advertise for this flag
    /// to be accepted (and shown in `--help`). Future strings live
    /// here alongside today's `"debug_trace"`.
    pub capability: &'static str,
    /// The long form (without leading `--`).
    pub long: &'static str,
    /// Optional short form character (without leading `-`).
    pub short: Option<char>,
    /// Display value placeholder (`N`, `BYTES`, `PATH`, ...).
    pub value_name: &'static str,
    /// One-line help shown in `--help`.
    pub help: &'static str,
    /// What the user must do at compile time to enable this flag.
    /// Used in both `--help` and the unsupported-flag error.
    pub requires_msg: &'static str,
    /// Value type accepted by the flag.
    pub kind: FlagKind,
}

/// Static table of every capability-gated nexus option. Order is
/// the order they appear in `--help`. Both `run` and `daemon`
/// modes consume this same table; the compiler-side capability
/// emission decides which flags are advertised per binary.
pub const CAPABILITY_FLAGS: &[CapabilityFlagSpec] = &[
    CapabilityFlagSpec {
        capability: "debug_trace",
        long: "debug-cache-depth",
        short: None,
        value_name: "N",
        help: "Max arg dumps per dispatch (default 1; 0 = unlimited)",
        requires_msg: "morloc make --debug",
        kind: FlagKind::U64,
    },
    CapabilityFlagSpec {
        capability: "debug_trace",
        long: "debug-cache-max",
        short: None,
        value_name: "BYTES",
        help: "Per-arg byte cap on recorded values (k/m/g suffix accepted)",
        requires_msg: "morloc make --debug",
        kind: FlagKind::Str,
    },
    CapabilityFlagSpec {
        capability: "debug_trace",
        long: "debug-recursion-cap",
        short: None,
        value_name: "N",
        help: "Max trace frames per midx (default 3; 0 = unlimited)",
        requires_msg: "morloc make --debug",
        kind: FlagKind::U32,
    },
];

impl CapabilityFlagSpec {
    /// True iff this flag consumes the next argv token as its value.
    /// All current kinds do; included for future boolean flags.
    pub fn takes_value(&self) -> bool {
        matches!(self.kind, FlagKind::U64 | FlagKind::U32 | FlagKind::Str)
    }

    /// Build a [`clap::Arg`] from the static spec, suitable for
    /// attaching to a runtime-built clap command. The `enabled`
    /// flag controls whether the arg appears in `--help`: when
    /// `false`, the arg is `hide(true)` (still accepted from argv
    /// for the friendlier-error path below to trigger, but not
    /// listed in help against this manifest).
    pub fn to_clap_arg(&self, enabled: bool) -> clap::Arg {
        let mut a = clap::Arg::new(self.long)
            .long(self.long)
            .value_name(self.value_name)
            .action(clap::ArgAction::Set)
            .hide(!enabled);
        if let Some(c) = self.short {
            a = a.short(c);
        }
        let help_text: &'static str = if enabled {
            self.help
        } else {
            self.help
        };
        // Append the "requires" suffix so users always know how to
        // enable a flag they can see in the help.
        let with_requires: &'static str = Box::leak(
            format!("{} [requires {}]", help_text, self.requires_msg).into_boxed_str(),
        );
        a = a.help(with_requires);
        match self.kind {
            FlagKind::U64 => a.value_parser(clap::value_parser!(u64)),
            FlagKind::U32 => a.value_parser(clap::value_parser!(u32)),
            FlagKind::Str => a,
        }
    }
}

/// Augment a clap command with capability-gated flags. Flags
/// whose capability is in `capabilities` are attached visible;
/// those whose capability isn't are attached *hidden*, so clap
/// accepts them from argv (letting [`check_unsupported_flags`]
/// produce a friendly error) but doesn't list them in `--help`.
///
/// When `capabilities` is `None`, all capability flags are
/// attached visible. Used for the no-manifest `--help` path so
/// `morloc-nexus run --help` discloses the entire surface.
pub fn augment_with_capability_flags(
    mut cmd: clap::Command,
    capabilities: Option<&[String]>,
) -> clap::Command {
    for spec in CAPABILITY_FLAGS {
        let enabled = match capabilities {
            None => true,
            Some(caps) => caps.iter().any(|c| c == spec.capability),
        };
        cmd = cmd.arg(spec.to_clap_arg(enabled));
    }
    cmd
}

/// Pre-check the nexus zone for any capability-gated flag whose
/// capability is not advertised by the manifest. If found, exit
/// with a clear "requires X" message; otherwise return without
/// effect. Runs before the augmented clap parse so the user sees
/// a domain-specific error rather than clap's generic "unknown
/// argument" / "unexpected value" wording.
pub fn check_unsupported_capability_flags(
    nexus_zone: &[String],
    capabilities: &[String],
) {
    for tok in nexus_zone {
        // Match long forms (`--name` or `--name=value`); short
        // forms aren't used by today's capability flags but the
        // check stays single-pass for them too.
        let long_name = if let Some(rest) = tok.strip_prefix("--") {
            Some(rest.split('=').next().unwrap_or(rest))
        } else {
            None
        };
        let short_char = if !tok.starts_with("--") && looks_like_flag(tok) {
            tok.chars().nth(1)
        } else {
            None
        };
        for spec in CAPABILITY_FLAGS {
            let matches_long = long_name.map_or(false, |n| n == spec.long);
            let matches_short =
                short_char.is_some() && spec.short == short_char;
            if !matches_long && !matches_short {
                continue;
            }
            let advertised =
                capabilities.iter().any(|c| c == spec.capability);
            if !advertised {
                eprintln!(
                    "Error: --{} is supported only on binaries built with `{}` \
                     (the manifest does not advertise the '{}' capability).",
                    spec.long, spec.requires_msg, spec.capability
                );
                std::process::exit(1);
            }
        }
    }
}

/// Parse a byte-count string with optional k/m/g suffix (1024-based).
pub fn parse_byte_size(flag: &str, raw: &str) -> u64 {
    let (num_str, mult): (&str, u64) = match raw.chars().last() {
        Some('k') | Some('K') => (&raw[..raw.len() - 1], 1024),
        Some('m') | Some('M') => (&raw[..raw.len() - 1], 1024 * 1024),
        Some('g') | Some('G') => (&raw[..raw.len() - 1], 1024 * 1024 * 1024),
        _ => (raw, 1),
    };
    match num_str.parse::<u64>() {
        Ok(n) => n.saturating_mul(mult),
        Err(_) => {
            eprintln!(
                "error: {} expects a byte count (k/m/g suffix allowed), got '{}'",
                flag, raw
            );
            std::process::exit(2);
        }
    }
}

/// Apply the eval sandbox policy to a serve config. Served eval is ALWAYS
/// sandboxed: directly-written IO intrinsics are banned and imports are limited
/// to `allowed` (an empty list grants no imports, leaving only pure module-free
/// expressions). There is no unsandboxed served-eval mode -- trusted,
/// unrestricted eval is the local `morloc eval` CLI, not a served endpoint.
fn apply_eval_policy(cfg: &mut NexusConfig, allowed: &str) {
    cfg.eval_sandbox = true;
    let modules: Vec<&str> = allowed
        .split(',')
        .map(|m| m.trim())
        .filter(|m| !m.is_empty())
        .collect();
    cfg.eval_allowed_modules = if modules.is_empty() {
        None
    } else {
        Some(modules.join(","))
    };
}

/// Translate a parsed [`RunArgs`] block into a [`NexusConfig`]. The
/// `target` field is returned separately so the caller can resolve
/// it to a manifest path.
pub fn run_args_to_config(args: &RunArgs) -> (NexusConfig, String) {
    let mut cfg = NexusConfig::default();
    apply_dispatch_options(&mut cfg, &args.common);
    cfg.packet_path = args.call_packet.clone();
    cfg.socket_base = args.socket_base.clone();
    cfg.child = if let Some(dir) = &args.mlc_stage {
        crate::dispatch::ChildMode::Stage {
            dir: dir.clone(),
            args: args.mlc_stage_args.clone(),
            tee: args.mlc_stage_tee,
        }
    } else if let Some(cmd) = &args.mlc_internal {
        crate::dispatch::ChildMode::Replay { cmd: cmd.clone(), inputs: args.mlc_input.clone() }
    } else {
        crate::dispatch::ChildMode::None
    };
    (cfg, args.target.clone())
}

/// The eval waiver's environment form, usable where a container cannot pass
/// a flag without restating its whole command.
fn eval_waived_by_environment() -> bool {
    !morloc_runtime_types::env::EVAL_AUTH.get().unwrap_or_else(|e| morloc_runtime_types::env::exit_on(e))
}

/// What the nexus takes from its environment before it removes it (ENV-9).
pub struct Inherited {
    prog_name: Option<String>,
    mcp_token: Option<String>,
}

pub fn inherited() -> &'static Inherited {
    use morloc_runtime_types::env;
    static TAKEN: morloc_runtime_types::publish_once::PublishOnce<Inherited> =
        morloc_runtime_types::publish_once::PublishOnce::new();
    TAKEN.get_or_init(|| Inherited {
        prog_name: env::PROG_NAME.get().unwrap_or_else(|e| env::exit_on(e)),
        mcp_token: env::MCP_TOKEN.get().unwrap_or_else(|e| env::exit_on(e)),
    })
}

/// The bearer token from MORLOC_MCP_TOKEN, which keeps it off the process
/// argv (invisible to `ps`).
fn token_from_environment() -> Option<String> {
    inherited().mcp_token.clone()
}

/// Translate a parsed [`DaemonArgs`] block into a [`NexusConfig`].
/// Returns the resolved config and the target path.
pub fn daemon_args_to_config(args: &DaemonArgs) -> (NexusConfig, String) {
    let mut cfg = NexusConfig::default();
    // The daemon honors only a subset of the CLI dispatch options; apply
    // them directly rather than through `apply_dispatch_options`.
    cfg.quiet = args.quiet;
    cfg.log_dir = args.log_dir.clone();
    cfg.summary_path = args.summary.clone();
    cfg.compression_level = args.compression_level.unwrap_or(0);
    cfg.stdout_compression = args.compression_level;
    if let Some(form) = args.output_form {
        cfg.output_format = form.to_internal();
    }
    cfg.daemon_flag = true;
    cfg.unix_socket_path = args.socket.clone();
    cfg.tcp_port = args.port.map(|p| p as i32);
    cfg.http_port = args.http_port.map(|p| p as i32);
    cfg.mcp_http_host = args.http_host.clone();
    cfg.mcp_auth_token = args.auth_token.clone().or_else(token_from_environment);
    cfg.mcp_allow_no_auth = args.allow_no_auth;
    cfg.port_file_path = args.port_file.clone();
    cfg.eval_timeout = args.eval_timeout as i32;
    cfg.eval_enabled = args.eval;
    cfg.eval_allow_no_auth = args.eval_allow_no_auth || eval_waived_by_environment();
    apply_eval_policy(&mut cfg, &args.eval_allowed_modules);
    (cfg, args.target.clone())
}

/// Translate a parsed [`McpArgs`] block into a [`NexusConfig`]. The MCP
/// server needs none of the dispatch/output options; only the target and
/// the `mcp_flag` gate matter.
pub fn mcp_args_to_config(args: &McpArgs) -> (NexusConfig, String) {
    let mut cfg = NexusConfig::default();
    cfg.mcp_flag = true;
    cfg.http_port = args.http_port.map(|p| p as i32);
    cfg.mcp_http_host = args.http_host.clone();
    // Explicit --auth-token wins; else the environment variable, which keeps
    // the token off the process argv (invisible to `ps`).
    cfg.mcp_auth_token = args.auth_token.clone().or_else(token_from_environment);
    cfg.mcp_allow_no_auth = args.allow_no_auth;
    (cfg, args.target.clone())
}

/// Translate a parsed [`RouterArgs`] block into a [`NexusConfig`].
pub fn router_args_to_config(args: &RouterArgs) -> NexusConfig {
    let mut cfg = NexusConfig::default();
    cfg.router_flag = true;
    cfg.fdb_path = args.fdb.clone();
    // The serving front-end is HTTP-only; the unix-socket / raw-TCP / port-file
    // transports of the other nexus modes do not apply here.
    cfg.http_port = args.http_port.map(|p| p as i32);
    cfg.eval_timeout = args.eval_timeout as i32;
    // Adapter membership: --program means "both adapters"; --mcp/--api are
    // adapter-specific. The supervisor's set (`programs`) is the union.
    let mut mcp = args.mcp_programs.clone();
    let mut api = args.api_programs.clone();
    for p in &args.programs {
        if !mcp.contains(p) { mcp.push(p.clone()); }
        if !api.contains(p) { api.push(p.clone()); }
    }
    let mut union = mcp.clone();
    for p in &api {
        if !union.contains(p) { union.push(p.clone()); }
    }
    cfg.mcp_programs = mcp;
    cfg.api_programs = api;
    cfg.programs = union;
    // Serving auth/host (reused NexusConfig fields; the front-end applies them
    // to BOTH adapters). Explicit --auth-token wins; else MORLOC_MCP_TOKEN
    // (keeps the token off argv, matching the mcp mode).
    cfg.mcp_http_host = args.http_host.clone();
    cfg.mcp_auth_token = args.auth_token.clone().or_else(token_from_environment);
    cfg.mcp_allow_no_auth = args.allow_no_auth;
    apply_eval_policy(&mut cfg, &args.eval_allowed_modules);
    cfg.eval_enabled = args.eval;
    // An image cannot take a command-line flag from `docker run` without the
    // operator restating the whole command, so the waiver has an env form too,
    // exactly as the token does.
    cfg.eval_allow_no_auth = args.eval_allow_no_auth || eval_waived_by_environment();
    cfg
}

/// The program name to show in Usage/help lines: the launcher's own `$0`, or
/// the name an executable that embeds its program was started by,
/// else `fallback` (the module name) for a direct `morloc-nexus <mode>
/// <manifest>` invocation with no wrapper.
pub fn program_display_name(fallback: &str) -> String {
    crate::program::embedded_name()
        .or_else(|| inherited().prog_name.clone())
        .unwrap_or_else(|| fallback.to_string())
}

/// True when the argv slice requests help. Lets the daemon/mcp help
/// decoration skip building the exported-commands block -- which parses every
/// command's arg schemas -- on a normal serve boot, where clap never renders
/// it. Matches `--help` and any short-flag cluster containing `h` (`-h`,
/// `-hq`, `-qh`), mirroring how clap fires the help action; over-matching a
/// stray `h` only builds a block that is never shown, so a permissive test is
/// safe.
fn wants_help(tokens: &[String]) -> bool {
    tokens.iter().any(|t| {
        t == "--help"
            || (t.starts_with('-')
                && !t.starts_with("--")
                && t[1..].contains('h'))
    })
}

/// Resolve a manifest target argument to a path that
/// [`crate::manifest::read_manifest_payload`] can ingest. A generated
/// program is a standalone `manifest.json` plus one or more thin shell
/// launchers that exec `morloc-nexus <mode> <manifest.json>`. This
/// resolver accepts either shape:
///
/// 1. A thin wrapper (a `#!` shell script mentioning `morloc-nexus`):
///    the manifest path is extracted from its exec line, so
///    `morloc-nexus daemon ./mycli` keeps working.
/// 2. Anything else is returned as-is and treated as a `manifest.json`
///    file; [`crate::manifest::parse_manifest`] fails cleanly if it is
///    not valid manifest JSON.
///
/// Errors are caller-friendly strings ready to print.
pub fn resolve_manifest_target(target: &str) -> Result<String, String> {
    use std::io::Read;

    if crate::program::embedded_manifest(target).is_some() {
        return Ok(target.to_string());
    }

    let mut buf = [0u8; 8192];
    let n = match std::fs::File::open(target).and_then(|mut f| f.read(&mut buf)) {
        // Let read_manifest_payload report a clean open error.
        Err(_) => return Ok(target.to_string()),
        Ok(n) => n,
    };
    let head = match std::str::from_utf8(&buf[..n]) {
        Ok(s) => s,
        // Not UTF-8: not a wrapper; hand it to the manifest reader as-is.
        Err(_) => return Ok(target.to_string()),
    };

    if head.starts_with("#!") && head.contains("morloc-nexus") {
        // Preferred: the launcher declares its manifest outright. Fall back to
        // reading the exec line when it carries no declaration.
        if let Some(p) = manifest_from_marker(head, target) {
            return Ok(p);
        }
        match extract_manifest_from_wrapper(head, target) {
            Some(p) => Ok(p),
            None => Err(format!(
                "'{}' looks like a morloc wrapper but declares no manifest path. \
                 Rebuild it with `morloc make`.",
                target
            )),
        }
    } else {
        Ok(target.to_string())
    }
}

/// The launcher line that declares the manifest, byte-identical to
/// `manifestMarkerPrefix` in the compiler
/// (`library/Morloc/CodeGenerator/Nexus.hs`). Reading a declared fact is what
/// keeps this side from being a second, informal implementation of the
/// launcher format: nothing here interprets shell.
const MANIFEST_MARKER: &str = "# morloc-manifest: ";

/// Recover the manifest from a launcher's declaration line. A relative path is
/// resolved against the directory holding the launcher, which is what lets a
/// build tree be moved or bind-mounted at another path.
fn manifest_from_marker(content: &str, target: &str) -> Option<String> {
    let declared = content
        .lines()
        .find_map(|l| l.strip_prefix(MANIFEST_MARKER))?
        .trim();
    if declared.is_empty() {
        return None;
    }
    Some(resolve_against_launcher(declared, target))
}

/// Join a launcher-relative path to the launcher's own directory, passing an
/// absolute path through unchanged. A target reached through links is the
/// launcher they name, so its directory is that file's.
fn resolve_against_launcher(path: &str, target: &str) -> String {
    let p = Path::new(path);
    if p.is_absolute() {
        return path.to_string();
    }
    let launcher = std::fs::canonicalize(target).unwrap_or_else(|_| PathBuf::from(target));
    launcher
        .parent()
        .unwrap_or_else(|| Path::new(""))
        .join(p)
        .to_string_lossy()
        .into_owned()
}

/// Recover the manifest from a launcher that carries no declaration, by
/// reading its `exec` line. Two such shapes exist, and both must be read
/// because a build tree outlives the compiler that wrote it:
///
/// - `exec morloc-nexus <mode> '<abs path>' "$@"` -- POSIX single-quoted,
///   reversing `Morloc.CodeGenerator.Nexus.shellQuote`.
/// - `exec morloc-nexus <mode> "$d/<rel path>" "$@"` -- double-quoted and
///   relative to the launcher's directory, which the launcher computes into
///   `$d` at run time; reversing `Nexus.dquoteEsc`.
///
/// Interpreting shell is exactly what the declaration line exists to avoid, so
/// nothing new should be added here; new launchers carry the declaration.
fn extract_manifest_from_wrapper(content: &str, target: &str) -> Option<String> {
    let line = content.lines().find(|l| {
        let t = l.trim_start();
        t.starts_with("exec morloc-nexus") || t.starts_with("morloc-nexus")
    })?;
    if let Some(first) = line.find('\'') {
        let rest = &line[first + 1..];
        let last = rest.rfind('\'')?;
        return Some(rest[..last].replace("'\\''", "'"));
    }
    // Double-quoted, launcher-relative form. Take the argument between the
    // quotes, drop the `$d/` the launcher expands to its own directory, and
    // resolve what remains against that directory ourselves.
    let first = line.find('"')?;
    let rest = &line[first + 1..];
    let last = rest.find('"')?;
    let arg = &rest[..last];
    let rel = arg.strip_prefix("$d/")?;
    Some(resolve_against_launcher(&undquote_esc(rel), target))
}

/// Reverse `Morloc.CodeGenerator.Nexus.dquoteEsc`: inside a double-quoted
/// shell word, a backslash escapes the four characters the shell would
/// otherwise interpret.
fn undquote_esc(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut chars = s.chars();
    while let Some(c) = chars.next() {
        if c == '\\' {
            match chars.next() {
                Some(n @ ('\\' | '"' | '$' | '`')) => out.push(n),
                Some(n) => {
                    out.push('\\');
                    out.push(n);
                }
                None => out.push('\\'),
            }
        } else {
            out.push(c);
        }
    }
    out
}

// ============================================================
// `@` separator between nexus zone and user zone
// ============================================================
//
// `morloc-nexus run` splits its argv into two zones at the first
// unconsumed `@` token. The nexus zone (everything up to and
// including the target, plus pre-target nexus options) is parsed
// against [`RunArgs`]; the user zone is handed to
// [`crate::phase2::parse_run`] for manifest-driven parsing against
// the user's exported command surface.
//
// The split is required because the wrapper script execs
// `morloc-nexus run "$0" "$@"`, so users always pass their morloc
// program's argv *after* the wrapper target. Without a syntactic
// boundary, a flag like `-o` could belong to the nexus or to the
// user's exported function -- and morloc lets users declare
// arbitrary `-x` / `--xxx` flags on their functions, so the
// collision is unavoidable.
//
// `@` was chosen because morloc's docstring grammar restricts user
// flags to POSIX UNIX form (`-x` and `--xxx`), making `@` a
// syntactically impossible spelling for any user-declared flag.

/// Build the union of every value-taking nexus flag the scanner
/// might encounter: the always-on flags declared on the derived
/// [`Nexus`] command (clap introspection) plus every capability-
/// gated flag in [`CAPABILITY_FLAGS`] whose kind takes a value.
/// The union is independent of which capabilities a particular
/// manifest advertises -- a flag's value-taking-ness doesn't
/// change with the manifest, only its acceptance does. Capability
/// filtering happens later in [`augment_with_capability_flags`].
fn value_taking_run_flags() -> ValueTakingFlags {
    use clap::CommandFactory;
    let nexus_cmd = crate::help::strip_styles_recursively(Nexus::command());
    let run_cmd = nexus_cmd
        .find_subcommand("run")
        .expect("Nexus declares a 'run' subcommand");
    with_capability_flags(collect_value_taking(run_cmd))
}

/// The daemon's own value-taking flags, and the capability flags it also takes.
fn value_taking_daemon_flags() -> ValueTakingFlags {
    with_capability_flags(value_taking_flags_of("daemon"))
}

// Capability flags are advertised per-manifest, but a flag's
// value-taking-ness is manifest-independent, so fold them all in.
fn with_capability_flags(mut flags: ValueTakingFlags) -> ValueTakingFlags {
    for spec in CAPABILITY_FLAGS {
        if spec.takes_value() {
            flags.longs.insert(format!("--{}", spec.long));
            if let Some(c) = spec.short {
                flags.shorts.insert(c);
            }
        }
    }
    flags
}

/// Value-taking flags declared directly on a named subcommand (e.g. `mcp`).
/// Unlike [`value_taking_run_flags`], this consults the subcommand's own
/// arguments and adds no capability flags -- used by the `mcp` pre-scan so
/// `--http-port N` (and friends) don't get mistaken for the manifest target.
fn value_taking_flags_of(sub: &str) -> ValueTakingFlags {
    use clap::CommandFactory;
    let nexus_cmd = crate::help::strip_styles_recursively(Nexus::command());
    let cmd = nexus_cmd
        .find_subcommand(sub)
        .expect("named subcommand declared on Nexus");
    collect_value_taking(cmd)
}

/// Scan a clap command's own arguments for those that consume the next argv
/// token as their value (`--long`/`-x`), rendered into a [`ValueTakingFlags`].
fn collect_value_taking(cmd: &clap::Command) -> ValueTakingFlags {
    let mut longs: std::collections::HashSet<String> = std::collections::HashSet::new();
    let mut shorts: std::collections::HashSet<char> = std::collections::HashSet::new();
    for arg in cmd.get_arguments() {
        if arg.get_action().takes_values() {
            if let Some(l) = arg.get_long() {
                longs.insert(format!("--{}", l));
            }
            if let Some(c) = arg.get_short() {
                shorts.insert(c);
            }
        }
    }
    ValueTakingFlags { longs, shorts }
}

/// The set of `run`-subcommand flags that consume the next argv
/// token as their value. Used by [`split_run_argv_at_separator`].
#[derive(Debug, Clone)]
pub struct ValueTakingFlags {
    longs: std::collections::HashSet<String>,
    shorts: std::collections::HashSet<char>,
}

/// Every long nexus flag declared on the `run` subcommand plus every
/// capability flag, rendered as `--name`. Distinct from
/// [`ValueTakingFlags`], which stores only flags that consume a
/// value; this set includes boolean flags too.
pub fn all_long_nexus_flags() -> std::collections::HashSet<String> {
    use clap::CommandFactory;
    let nexus_cmd = crate::help::strip_styles_recursively(Nexus::command());
    let run_cmd = nexus_cmd
        .find_subcommand("run")
        .expect("Nexus declares a 'run' subcommand");
    let mut longs: std::collections::HashSet<String> =
        std::collections::HashSet::new();
    for arg in run_cmd.get_arguments() {
        if let Some(l) = arg.get_long() {
            longs.insert(format!("--{}", l));
        }
    }
    for spec in CAPABILITY_FLAGS {
        longs.insert(format!("--{}", spec.long));
    }
    longs
}

impl ValueTakingFlags {
    /// Build the table from the static `Nexus` command tree.
    pub fn from_nexus() -> Self {
        value_taking_run_flags()
    }

    /// True when the token names a flag that consumes the next argv
    /// token as its value. Recognizes `--long`, `-x`, and `-xVALUE`
    /// shorthand; rejects `--long=VALUE` (which is self-contained
    /// and handled separately by the scanner) and tokens like `-5`
    /// (negative numbers; short flags must begin with a letter).
    fn token_takes_next(&self, tok: &str) -> bool {
        if !looks_like_flag(tok) {
            return false;
        }
        if let Some(name) = tok.strip_prefix("--") {
            if name.contains('=') {
                return false;
            }
            return self.longs.contains(tok);
        }
        if let Some(rest) = tok.strip_prefix('-') {
            // `-x` (single char) or `-xVALUE` (concatenated form).
            // The concatenated form embeds the value in the same
            // token, so it doesn't consume the next one.
            if rest.len() == 1 {
                return self.shorts.contains(&rest.chars().next().unwrap());
            }
            return false;
        }
        false
    }
}

/// True when `tok` looks like a POSIX-style option flag (either
/// `--long`, `--long=value`, or `-X` where `X` is a letter).
/// Returns `false` for tokens that look like negative numbers
/// (`-5`, `-3.14`) so the scanner routes them to the positional
/// stream instead of consuming them as flags. Short flags are
/// required to begin with a letter; the compiler is expected to
/// reject digit-prefixed short flags in user docstrings so this
/// rule never conflicts with a user-declared option.
pub fn looks_like_flag(tok: &str) -> bool {
    let bytes = tok.as_bytes();
    if bytes.len() < 2 || bytes[0] != b'-' {
        return false;
    }
    if bytes[1] == b'-' {
        // Long form (`--foo` / `--foo=value`). Anything beyond the
        // leading `--` is treated as the option name regardless of
        // its first character; user-defined long names are forbidden
        // by morloc syntax from leading with a digit, so this is a
        // safe relaxation.
        return true;
    }
    // Short form: the leading char after `-` decides. Letters are
    // option chars; digits are negative-number indicators.
    bytes[1].is_ascii_alphabetic()
}

/// Split a `morloc-nexus run` argv tail (everything after `run`)
/// into a nexus zone (parsed by clap-derive against [`RunArgs`]) and
/// a command zone (parsed by [`crate::phase2`] against the manifest).
///
/// The rules are:
///
/// - **Pre-target**: nexus flags are consumed left-to-right; a known
///   value-taking flag like `--log-dir` consumes its next token as
///   its value even if that next token is `@`, `-h`, or `--help`.
///   The wrapper target is the first non-flag, non-`@` positional.
/// - **Post-target boundary search**: scan for the first unconsumed
///   `@` (which is consumed as an explicit split) or, in
///   multi-export mode only, a declared subcommand/group name (which
///   is the first token of the command zone).
/// - **Default fallthrough**: if the boundary search reaches
///   end-of-tail or a non-boundary positional without finding a
///   split, the split lands IMMEDIATELY after the wrapper target.
///   Everything after the target becomes the command zone. This is
///   how `./prog -h` and `./prog arg` both put their post-target
///   content into the command zone: to reach the nexus zone you
///   must place tokens before the target (direct invocation only) or
///   left of `@`.
///
/// `-h` and `--help` receive no special treatment. Their help scope
/// falls out of the position rules above: in the nexus zone they
/// render run-subcommand help (via clap-derive); in the command zone
/// they render manifest-driven command help (via clap-manifest).
pub fn split_run_argv_at_separator(
    tail: &[String],
    flags: &ValueTakingFlags,
    subcmd_names: Option<&std::collections::HashSet<String>>,
) -> (Vec<String>, Vec<String>) {
    // Phase 1: find the wrapper target position, consuming any
    // pre-target nexus flags. A pre-target unconsumed `@` (unusual;
    // only reachable via direct `morloc-nexus run @ ...` invocation)
    // is treated as an explicit split point.
    let mut i = 0;
    let target_pos = loop {
        if i >= tail.len() {
            // No target in the tail. This is legal for pure help
            // invocations (`morloc-nexus run --help`); everything is
            // in the nexus zone.
            return (tail.to_vec(), Vec::new());
        }
        let tok = &tail[i];
        if flags.token_takes_next(tok) {
            i += 2;
            continue;
        }
        if tok == "@" {
            return (tail[..i].to_vec(), tail[i + 1..].to_vec());
        }
        if looks_like_flag(tok) {
            i += 1;
            continue;
        }
        break i;
    };

    // Phase 2: scan post-target for the split boundary. A boundary
    // is either an unconsumed `@` or (in multi-export mode) a
    // declared subcommand/group name. If we walk off the end or
    // encounter a non-boundary positional first, we fall through to
    // the default: split immediately after the target so that all
    // post-target tokens land in the command zone.
    let post_target_start = target_pos + 1;
    let mut j = post_target_start;
    while j < tail.len() {
        let tok = &tail[j];
        // Value-taking flag consumes its next token even if it's
        // `@`, `-h`, or a subcommand name.
        if flags.token_takes_next(tok) {
            j += 2;
            continue;
        }
        if tok == "@" {
            return (tail[..j].to_vec(), tail[j + 1..].to_vec());
        }
        if looks_like_flag(tok) {
            j += 1;
            continue;
        }
        match subcmd_names {
            // Single-export mode: any non-flag positional means the
            // fallthrough split fires (all post-target is command
            // zone).
            None => break,
            // Multi-export mode: the split lands at the subcommand
            // token, which belongs to the command zone. An unknown
            // positional is a hard error with a `did_you_mean` hint.
            Some(set) => {
                if set.contains(tok.as_str()) {
                    return (tail[..j].to_vec(), tail[j..].to_vec());
                }
                let suggestion = did_you_mean(tok, set);
                match suggestion {
                    Some(hint) => eprintln!(
                        "Error: no such command '{}'. Did you mean '{}'?",
                        tok, hint
                    ),
                    None => eprintln!(
                        "Error: no such command '{}'.", tok
                    ),
                }
                std::process::exit(2);
            }
        }
    }
    // Default fallthrough: split immediately after the wrapper
    // target. Everything post-target becomes the command zone.
    (
        tail[..post_target_start].to_vec(),
        tail[post_target_start..].to_vec(),
    )
}

/// Suggest the closest declared subcommand name for a
/// mistyped/unknown token. Returns `Some(name)` when a candidate is
/// within a small edit distance (Levenshtein via `strsim`), else
/// `None`. Used to preserve clap-style "did you mean" hints when
/// the pre-split scanner rejects an unknown subcommand.
fn did_you_mean<'a, I>(query: &str, candidates: I) -> Option<String>
where
    I: IntoIterator<Item = &'a String>,
{
    // Threshold picked to match clap's own suggestion tolerance:
    // roughly one edit per three characters of query, minimum 1.
    let max_distance = (query.chars().count() / 3).max(1);
    let mut best: Option<(&str, usize)> = None;
    for cand in candidates {
        let d = strsim::levenshtein(query, cand.as_str());
        if d <= max_distance && best.map_or(true, |(_, bd)| d < bd) {
            best = Some((cand.as_str(), d));
        }
    }
    best.map(|(s, _)| s.to_string())
}

/// Outcome of the top-level parse, after capability augmentation
/// and manifest loading (when a target is present).
pub struct ParsedInvocation {
    pub nexus: Nexus,
    /// Manifest loaded from the target. `None` for router mode and
    /// for help-style invocations without a target.
    pub manifest: Option<morloc_manifest::Manifest>,
    /// Canonicalized manifest path. Empty when no target was loaded.
    pub manifest_path: String,
    /// User zone from the `@` split (populated only for `run`).
    pub user_zone: Vec<String>,
    /// Capability flag values extracted from the augmented parse.
    pub capability_values: CapabilityValues,
}

/// Container for values of capability-gated nexus flags resolved
/// from the augmented clap parse. Fields correspond 1:1 with
/// entries in [`CAPABILITY_FLAGS`].
#[derive(Default, Debug, Clone)]
pub struct CapabilityValues {
    pub debug_cache_depth: Option<u64>,
    pub debug_cache_max: Option<u64>,
    pub debug_recursion_cap: Option<u32>,
}

/// Collect the set of declared subcommand and group names from a
/// manifest, filtered to those the splitter should recognize as a
/// zone boundary in multi-export mode. Compiler-synthesized internal
/// commands (`--' @with` terminal-action wrappers) are excluded --
/// they participate in dispatch only via terminal-flag redirect and
/// must never appear directly on argv. Returns `None` in
/// single-export mode (one visible command, no groups) so the
/// splitter takes the no-name-check path.
pub fn build_subcmd_names(
    manifest: &morloc_manifest::Manifest,
) -> Option<std::collections::HashSet<String>> {
    let visible_count = manifest.commands.iter().filter(|c| !c.internal).count();
    if visible_count <= 1 && manifest.groups.is_empty() {
        return None;
    }
    let mut set: std::collections::HashSet<String> = std::collections::HashSet::new();
    for c in &manifest.commands {
        if !c.internal {
            set.insert(c.name.clone());
        }
    }
    for g in &manifest.groups {
        set.insert(g.name.clone());
    }
    Some(set)
}

/// Find the wrapper target in the RAW argv tail (everything after
/// `run` / `daemon` in argv), consuming pre-target nexus flags and
/// their values. Used to extract the target before the manifest can
/// be loaded and before the zone split runs (the split needs the
/// manifest to know which subcommand names to recognize in
/// multi-export mode).
///
/// The target must appear LEFT of any unconsumed `@` -- an
/// unconsumed `@` terminates the target search and yields `None`.
/// This keeps the target-resolution and split-boundary rules
/// consistent: `morloc-nexus run @ ./prog` places `./prog` in the
/// command zone, and clap-derive then reports the missing target
/// against the (empty) nexus zone rather than silently loading a
/// manifest for a target the split isn't going to see.
///
/// A `@` consumed as the value of a preceding value-taking flag
/// (e.g. `--log-dir @`) is not a separator and does not terminate
/// the search; the subsequent positional is still the target.
fn find_wrapper_target<'a>(
    tail: &'a [String],
    flags: &ValueTakingFlags,
) -> Option<&'a str> {
    let mut i = 0;
    while i < tail.len() {
        let tok = &tail[i];
        if flags.token_takes_next(tok) {
            i += 2;
            continue;
        }
        if tok == "@" {
            return None;
        }
        if looks_like_flag(tok) {
            i += 1;
            continue;
        }
        return Some(tok.as_str());
    }
    None
}

/// Top-level argv parse. Routes through one of three paths:
///
/// 1. **Router or top-level help.** Standard clap-derive parse via
///    [`Nexus::parse`]. No manifest is loaded; no capability flags
///    apply.
/// 2. **Run mode.** Pre-scans argv to split nexus / user zones at
///    the `@` separator (or the implicit second-positional
///    terminator). Loads the manifest from the wrapper target,
///    checks the nexus zone for any capability-gated flag whose
///    capability isn't advertised (friendly error), then parses
///    the nexus zone against the `run` subcommand augmented with
///    the advertised capability flags. The augmented help shows
///    only the supported capability flags; top-level
///    `morloc-nexus run --help` (no target) shows all of them.
/// 3. **Daemon mode.** Same as run minus the `@` split (daemon
///    mode has no user zone).
pub fn parse_invocation() -> ParsedInvocation {
    let argv = crate::program::args();
    let mode_str = argv.get(1).map(|s| s.as_str());
    match mode_str {
        Some("run") => parse_run_or_daemon(argv, true),
        Some("daemon") => parse_run_or_daemon(argv, false),
        Some("mcp") => parse_mcp(argv),
        _ => {
            use clap::{CommandFactory, FromArgMatches};
            let cmd = crate::help::strip_styles_recursively(Nexus::command());
            let matches = cmd.get_matches_from(argv);
            let nexus = Nexus::from_arg_matches(&matches)
                .unwrap_or_else(|e| e.exit());
            ParsedInvocation {
                nexus,
                manifest: None,
                manifest_path: String::new(),
                user_zone: Vec::new(),
                capability_values: CapabilityValues::default(),
            }
        }
    }
}

/// Parse an `mcp` invocation. The manifest is loaded from the wrapper
/// target BEFORE the clap parse so `-h`/`--help` can render manifest-aware
/// help (headline, Usage, exported commands) via [`crate::serve_help`],
/// the same shape the daemon help uses. Kept off [`parse_run_or_daemon`]
/// so the MCP surface inherits none of the dispatch/output options.
fn parse_mcp(argv: &[String]) -> ParsedInvocation {
    use clap::{CommandFactory, FromArgMatches};

    // Resolve target -> Manifest, exiting with a clean message on failure.
    // A nested `fn` (not a closure) so it can be reused for both the
    // pre-scan load and the post-parse fallback.
    fn load_manifest(target: &str) -> (morloc_manifest::Manifest, String) {
        let resolved = match resolve_manifest_target(target) {
            Ok(p) => p,
            Err(e) => {
                eprintln!("Error: {}", e);
                std::process::exit(1);
            }
        };
        let payload = match crate::manifest::read_manifest_payload(&resolved) {
            Ok(p) => p,
            Err(e) => {
                eprintln!("Failed to load manifest '{}': {}", resolved, e);
                std::process::exit(1);
            }
        };
        match crate::manifest::parse_manifest(&payload) {
            Ok(m) => (m, resolved),
            Err(e) => {
                eprintln!("Failed to parse manifest '{}': {}", resolved, e);
                std::process::exit(1);
            }
        }
    }

    // Pre-resolve the target from raw argv (mcp has no value-taking flags,
    // so the first non-flag positional is the target) and load its
    // manifest up front, so the help decoration below has it. A target-less
    // help invocation (`mcp -h`) yields None and keeps the generic help.
    let flags = value_taking_flags_of("mcp");
    let pre_target = find_wrapper_target(&argv[2..], &flags);
    let loaded: Option<(morloc_manifest::Manifest, String)> =
        pre_target.map(load_manifest);

    let mut nexus_cmd = crate::help::strip_styles_recursively(Nexus::command());
    if let Some((m, _)) = loaded.as_ref() {
        let sub = nexus_cmd
            .find_subcommand_mut("mcp")
            .expect("Nexus declares an 'mcp' subcommand");
        let prog = program_display_name(&m.name);
        let about =
            format!("Serve module \"{}\" as a native MCP server over stdio.", m.name);
        // Only parse command schemas for the block when help is requested.
        let block = if wants_help(argv) {
            crate::serve_help::commands_block(m)
        } else {
            String::new()
        };
        let decorated =
            crate::serve_help::decorate(sub.clone(), &prog, &about, "MCP Options", block);
        *sub = decorated;
    }

    let matches = nexus_cmd.try_get_matches_from(argv).unwrap_or_else(|e| e.exit());
    let nexus = Nexus::from_arg_matches(&matches).unwrap_or_else(|e| e.exit());

    let target = match &nexus.cmd {
        Mode::Mcp(m) => m.target.clone(),
        _ => unreachable!("parse_mcp only reached for the mcp subcommand"),
    };

    // Reuse the pre-loaded manifest; fall back to loading from the
    // clap-bound target for any argv shape the pre-scan missed.
    let (manifest, manifest_path) = loaded.unwrap_or_else(|| load_manifest(&target));

    ParsedInvocation {
        nexus,
        manifest: Some(manifest),
        manifest_path,
        user_zone: Vec::new(),
        capability_values: CapabilityValues::default(),
    }
}

fn parse_run_or_daemon(argv: &[String], is_run: bool) -> ParsedInvocation {
    use clap::{CommandFactory, FromArgMatches};
    let argv0 = argv
        .first()
        .cloned()
        .unwrap_or_else(|| "morloc-nexus".to_string());
    let mode_token = if is_run { "run" } else { "daemon" };
    let flags = if is_run { ValueTakingFlags::from_nexus() } else { value_taking_daemon_flags() };
    let raw_tail: &[String] = &argv[2..];

    // Resolve the wrapper target from the raw tail so we can load
    // the manifest before running the zone split. A missing target
    // is legal for help-style invocations (`morloc-nexus run --help`);
    // we fall back to "all capabilities visible" in that case.
    let target_str = find_wrapper_target(raw_tail, &flags);
    let (manifest, manifest_path) = match target_str {
        Some(target) => {
            // Both run and daemon accept either a manifest.json path or a
            // thin wrapper; the wrapper's own exec line passes manifest.json
            // to `run`, so this is a no-op there but lets an explicit
            // `morloc-nexus run ./mycli` work too.
            let resolved = match resolve_manifest_target(target) {
                Ok(p) => p,
                Err(e) => {
                    eprintln!("Error: {}", e);
                    std::process::exit(1);
                }
            };
            let payload = match crate::manifest::read_manifest_payload(&resolved) {
                Ok(p) => p,
                Err(e) => {
                    eprintln!("Failed to load manifest '{}': {}", resolved, e);
                    std::process::exit(1);
                }
            };
            let manifest = match crate::manifest::parse_manifest(&payload) {
                Ok(m) => m,
                Err(e) => {
                    eprintln!("Failed to parse manifest '{}': {}", resolved, e);
                    std::process::exit(1);
                }
            };
            (Some(manifest), resolved)
        }
        None => (None, String::new()),
    };

    // Split the raw tail into nexus / command zones. Multi-export
    // mode needs the set of declared subcommand and group names so
    // the splitter can recognize the boundary and reject typos with
    // a suggestion; single-export mode passes None so the first user
    // positional after the target starts the command zone.
    let subcmd_names: Option<std::collections::HashSet<String>> =
        manifest.as_ref().and_then(|m| build_subcmd_names(m));
    let (nexus_tail, user_zone): (Vec<String>, Vec<String>) = if is_run {
        split_run_argv_at_separator(raw_tail, &flags, subcmd_names.as_ref())
    } else {
        (raw_tail.to_vec(), Vec::new())
    };

    // Friendly error for capability-gated flags the manifest doesn't
    // advertise. Runs against the nexus zone (post-split) so a
    // capability flag written to the right of the separator is
    // treated as a manifest error, not a capability error.
    if let Some(m) = manifest.as_ref() {
        check_unsupported_capability_flags(&nexus_tail, &m.capabilities);
    }

    let caps_for_augment: Option<&[String]> = manifest
        .as_ref()
        .map(|m| m.capabilities.as_slice());

    // Build the augmented Nexus command tree: take the static
    // clap-derive command and inject capability flags into the
    // chosen subcommand based on `caps_for_augment`.
    let mut nexus_cmd = crate::help::strip_styles_recursively(Nexus::command());
    {
        let sub = nexus_cmd
            .find_subcommand_mut(mode_token)
            .expect("Nexus declares this subcommand");
        let mut augmented = augment_with_capability_flags(sub.clone(), caps_for_augment);
        // Daemon mode: decorate `-h`/`--help` with the manifest's own
        // identity and exported-command surface (the run path gets its
        // manifest-aware help from phase2 instead). Requires a loaded
        // manifest; a target-less help invocation keeps the generic help.
        if !is_run {
            if let Some(m) = manifest.as_ref() {
                let prog = program_display_name(&m.name);
                let about =
                    format!("Serve module \"{}\" as a long-lived daemon.", m.name);
                // Only parse command schemas for the block when help is
                // actually being requested; a plain serve boot never shows it.
                let block = if wants_help(&nexus_tail) {
                    crate::serve_help::commands_block(m)
                } else {
                    String::new()
                };
                augmented = crate::serve_help::decorate(
                    augmented, &prog, &about, "Daemon Options", block,
                );
            }
        }
        if is_run && crate::program::is_embedded() {
            augmented = standalone_options(augmented, &argv0);
        }
        *sub = augmented;
    }

    // Synthesize argv for the augmented command and parse.
    let mut full_argv = Vec::with_capacity(2 + nexus_tail.len());
    full_argv.push(argv0);
    full_argv.push(mode_token.to_string());
    full_argv.extend(nexus_tail);

    let matches = nexus_cmd
        .try_get_matches_from(full_argv)
        .unwrap_or_else(|e| e.exit());
    let nexus = Nexus::from_arg_matches(&matches).unwrap_or_else(|e| {
        eprintln!("Internal parse error: {}", e);
        std::process::exit(1);
    });

    // Extract capability values from the augmented matches.
    let mut capability_values = CapabilityValues::default();
    if let Some(sub_matches) = matches.subcommand_matches(mode_token) {
        capability_values =
            extract_capability_values_from(sub_matches);
    }

    ParsedInvocation {
        nexus,
        manifest,
        manifest_path,
        user_zone,
        capability_values,
    }
}

/// The `run` options as a standalone executable shows them (ALONE-9): it is
/// its own target, and it serves nothing.
fn standalone_options(cmd: clap::Command, exe: &str) -> clap::Command {
    let prog = std::path::Path::new(exe)
        .file_name()
        .map_or_else(|| exe.to_string(), |n| n.to_string_lossy().into_owned());
    ["target", "mcp_tools", "mcp_config"]
        .into_iter()
        .fold(cmd, |c, id| c.mut_arg(id, |a| a.hide(true)))
        .about("Options for every command of this program, given before @")
        .long_about(None)
        .override_usage(format!("{prog} <nexus_options> @ <command> <command_options>"))
}

/// Read every capability-gated flag's value out of one subcommand's
/// `ArgMatches`. Hidden flags whose capability isn't advertised
/// have already been intercepted by
/// [`check_unsupported_capability_flags`]; whatever's present here
/// is supported.
fn extract_capability_values_from(matches: &clap::ArgMatches) -> CapabilityValues {
    let mut out = CapabilityValues::default();
    for spec in CAPABILITY_FLAGS {
        // `contains_id` will panic if the id isn't declared. Use
        // `try_contains_id` via `get_one` patterns that gracefully
        // skip unrecognized ids.
        match spec.long {
            "debug-cache-depth" => {
                out.debug_cache_depth =
                    matches.get_one::<u64>(spec.long).copied();
            }
            "debug-recursion-cap" => {
                out.debug_recursion_cap =
                    matches.get_one::<u32>(spec.long).copied();
            }
            "debug-cache-max" => {
                if let Some(s) = matches.get_one::<String>(spec.long) {
                    out.debug_cache_max =
                        Some(parse_byte_size("--debug-cache-max", s));
                }
            }
            _ => {
                panic!(
                    "capability flag --{} has no extractor; \
                     update extract_capability_values_from",
                    spec.long
                );
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use clap::Parser;

    /// Parse a Nexus invocation from a vector of args (including
    /// argv[0]) so tests don't depend on the environment.
    fn parse(args: &[&str]) -> Result<Nexus, clap::Error> {
        Nexus::try_parse_from(args.iter().copied())
    }

    #[test]
    fn standalone_options_name_no_target_and_no_server() {
        use clap::CommandFactory;
        let run = Nexus::command().find_subcommand("run").unwrap().clone();
        let help = standalone_options(run, "/some/where/prog").render_long_help().to_string();
        assert!(help.contains("Usage: prog <nexus_options> @"), "{help}");
        assert!(help.contains("--json-help") && help.contains("--output-form"), "{help}");
        for absent in ["morloc-nexus", "TARGET", "mcp", "MCP", "manifest"] {
            assert!(!help.contains(absent), "{absent} in: {help}");
        }
    }

    #[test]
    fn run_minimal() {
        let n = parse(&["morloc-nexus", "run", "main.manifest"]).unwrap();
        match n.cmd {
            Mode::Run(r) => {
                assert_eq!(r.target, "main.manifest");
                assert!(!r.common.print);
                assert!(r.common.output_path.is_none());
            }
            _ => panic!("expected Run mode"),
        }
    }

    #[test]
    fn run_with_dispatch_options_before_target() {
        // Nexus options before the target are absorbed by clap-derive
        // into `RunArgs::common`.
        let n = parse(&[
            "morloc-nexus", "run", "-o", "out.json", "-p", "main.manifest",
        ])
        .unwrap();
        match n.cmd {
            Mode::Run(r) => {
                assert_eq!(r.target, "main.manifest");
                assert_eq!(r.common.output_path.as_deref(), Some("out.json"));
                assert!(r.common.print);
            }
            _ => panic!("expected Run mode"),
        }
    }

    // ------------------------------------------------------------
    // Pre-scan: the `@` separator, subcommand-name recognition,
    // value-taking-flag handling, and `-h`/`--help` positional
    // semantics.
    //
    // Under the current grammar `-h` and `--help` receive NO special
    // treatment from the splitter -- their help scope emerges from
    // which zone they land in (nexus vs command). Tests below cover
    // both zones explicitly.
    // ------------------------------------------------------------

    fn s(s: &str) -> String {
        s.to_string()
    }

    /// Build a subcommand-name set for multi-export tests.
    fn subs(names: &[&str]) -> std::collections::HashSet<String> {
        names.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn split_single_no_at_no_command_zone_after_target() {
        // Single-export: `run ./prog` -> nexus ["./prog"], command [].
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) =
            split_run_argv_at_separator(&[s("./prog")], &flags, None);
        assert_eq!(nx, vec![s("./prog")]);
        assert!(uz.is_empty());
    }

    #[test]
    fn split_single_first_user_positional_starts_command_zone() {
        // Single-export: the first non-flag positional after the
        // target starts the command zone.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("7"), s("8")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("7"), s("8")]);
    }

    #[test]
    fn split_single_at_separates_zones() {
        // `run ./prog @ 7 8` -> nexus ["./prog"], command ["7", "8"].
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("@"), s("7"), s("8")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("7"), s("8")]);
    }

    #[test]
    fn split_at_with_pre_target_nexus_opts() {
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("--log-dir"), s("L"), s("./prog"), s("@"), s("7")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("--log-dir"), s("L"), s("./prog")]);
        assert_eq!(uz, vec![s("7")]);
    }

    #[test]
    fn split_at_consumed_by_flag_is_value_not_separator() {
        // `--log-dir @` binds `@` as the log-dir value; the split
        // happens at the SECOND `@`. Documents that value-taking
        // flag handling wins over separator detection.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[
                s("--log-dir"), s("@"),
                s("./prog"), s("@"), s("7"),
            ],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("--log-dir"), s("@"), s("./prog")]);
        assert_eq!(uz, vec![s("7")]);
    }

    #[test]
    fn split_short_value_taking_flag_consumes_next() {
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("-o"), s("file"), s("./prog"), s("@"), s("7")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("-o"), s("file"), s("./prog")]);
        assert_eq!(uz, vec![s("7")]);
    }

    #[test]
    fn split_long_equals_form_is_self_contained() {
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("--log-dir=L"), s("./prog"), s("@"), s("7")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("--log-dir=L"), s("./prog")]);
        assert_eq!(uz, vec![s("7")]);
    }

    #[test]
    fn split_at_at_end_leaves_empty_command_zone() {
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("-p"), s("@")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog"), s("-p")]);
        assert!(uz.is_empty());
    }

    #[test]
    fn split_post_target_at_separates_correctly() {
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("--log-dir"), s("L"), s("@"), s("7")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog"), s("--log-dir"), s("L")]);
        assert_eq!(uz, vec![s("7")]);
    }

    #[test]
    fn split_command_zone_at_is_literal() {
        // Once we're past the separator, additional `@` tokens are
        // command-zone literals.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("@"), s("@"), s("7")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("@"), s("7")]);
    }

    #[test]
    fn split_multi_subcmd_name_starts_command_zone() {
        // Multi-export: `run ./prog cmd 7` -> nexus ["./prog"],
        // command ["cmd", "7"]. The subcommand token belongs to the
        // command zone.
        let flags = ValueTakingFlags::from_nexus();
        let names = subs(&["cmd", "other"]);
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("cmd"), s("7")],
            &flags,
            Some(&names),
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("cmd"), s("7")]);
    }

    #[test]
    fn split_multi_at_overrides_subcmd_lookup() {
        // Multi-export: `@` splits at its position even when a
        // subcommand name is present later.
        let flags = ValueTakingFlags::from_nexus();
        let names = subs(&["cmd"]);
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("@"), s("cmd"), s("7")],
            &flags,
            Some(&names),
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("cmd"), s("7")]);
    }

    #[test]
    fn split_multi_nexus_opts_before_subcmd() {
        // `run ./prog --log-dir L cmd 7 8` in multi mode -> the
        // nexus zone holds the target plus value-taking flag; the
        // subcommand token starts the command zone.
        let flags = ValueTakingFlags::from_nexus();
        let names = subs(&["cmd"]);
        let (nx, uz) = split_run_argv_at_separator(
            &[
                s("./prog"), s("--log-dir"), s("L"),
                s("cmd"), s("7"), s("8"),
            ],
            &flags,
            Some(&names),
        );
        assert_eq!(nx, vec![s("./prog"), s("--log-dir"), s("L")]);
        assert_eq!(uz, vec![s("cmd"), s("7"), s("8")]);
    }

    #[test]
    fn split_multi_boolean_flag_before_subcmd() {
        let flags = ValueTakingFlags::from_nexus();
        let names = subs(&["cmd"]);
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("-p"), s("cmd"), s("7")],
            &flags,
            Some(&names),
        );
        assert_eq!(nx, vec![s("./prog"), s("-p")]);
        assert_eq!(uz, vec![s("cmd"), s("7")]);
    }

    #[test]
    fn split_single_help_lands_in_command_zone_by_default() {
        // Under the current grammar, single-export with no `@` puts
        // EVERYTHING post-target in the command zone -- including
        // `-h` / `--help`. So `./prog -h` renders the manifest-
        // driven command help, not the nexus run help. This is the
        // behavior a user typing `./prog -h` at their shell
        // expects: help about their program, not about
        // `morloc-nexus`.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("-h")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("-h")]);

        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("--help")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("--help")]);
    }

    #[test]
    fn split_single_help_left_of_at_renders_nexus_help() {
        // To reach the nexus zone's help in single-export mode, the
        // user places `-h` (or `--help`) LEFT of an explicit `@`.
        // The nexus zone renders run-subcommand help via
        // clap-derive.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("-h"), s("@")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog"), s("-h")]);
        assert!(uz.is_empty());
    }

    #[test]
    fn split_single_nexus_flag_without_at_lands_in_command_zone() {
        // A nexus flag written after the target WITHOUT an `@`
        // sits in the command zone under the strict user rule
        // ("no @ = all is command args"). clap-manifest will then
        // reject the unknown flag, prompting the user to add `@`.
        // This test locks in that intentional strictness so a
        // future refactor doesn't silently start absorbing nexus
        // flags in the post-target scan.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("--log-dir"), s("L"), s("arg")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("--log-dir"), s("L"), s("arg")]);
    }

    #[test]
    fn split_multi_help_lands_in_command_zone_when_no_subcmd() {
        // Multi-export with `-h` and no subcommand: falls through
        // to the default split (immediately post-target) so `-h`
        // reaches clap-manifest, which renders top-level program
        // help (list of subcommands + descriptions).
        let flags = ValueTakingFlags::from_nexus();
        let names = subs(&["cmd", "other"]);
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("-h")],
            &flags,
            Some(&names),
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("-h")]);
    }

    #[test]
    fn split_help_moves_into_command_zone_when_positioned_after_at() {
        // With an explicit `@`, `-h` on the right renders command
        // help via clap-manifest.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("@"), s("-h")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("-h")]);
    }

    #[test]
    fn split_help_after_positional_in_single_mode() {
        // `./prog 5 -h`: `5` is the first user positional, splits
        // there; `-h` is in the command zone.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("5"), s("-h")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("5"), s("-h")]);
    }

    #[test]
    fn split_help_as_flag_value_is_not_help() {
        // `--log-dir -h @ arg`: `-h` is the value of `--log-dir`,
        // NOT a help request. The `@` is the separator; `arg` is
        // command-zone content. This is a corner case worth
        // asserting explicitly so a future refactor doesn't
        // accidentally special-case `-h` early.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[
                s("--log-dir"), s("-h"),
                s("./prog"), s("@"), s("arg"),
            ],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("--log-dir"), s("-h"), s("./prog")]);
        assert_eq!(uz, vec![s("arg")]);
    }

    #[test]
    fn split_negative_number_after_positional_in_command_zone() {
        // `./prog cmd -5`: single mode, `cmd` is the first user
        // positional, splits there; `-5` is a negative number in
        // the command zone (POSIX short flags start with a letter).
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("cmd"), s("-5")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("cmd"), s("-5")]);
    }

    #[test]
    fn split_negative_decimal_is_not_a_flag() {
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("cmd"), s("-3.14")],
            &flags,
            None,
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("cmd"), s("-3.14")]);
    }

    #[test]
    fn looks_like_flag_letter_vs_digit() {
        assert!(looks_like_flag("-h"));
        assert!(looks_like_flag("-A"));
        assert!(looks_like_flag("--help"));
        assert!(looks_like_flag("--log-dir"));
        assert!(looks_like_flag("--key=value"));
        assert!(!looks_like_flag("-5"));
        assert!(!looks_like_flag("-3.14"));
        assert!(!looks_like_flag("-"));
        assert!(!looks_like_flag(""));
        assert!(!looks_like_flag("abc"));
        assert!(!looks_like_flag("@"));
    }

    #[test]
    fn split_pre_target_help_stays_in_nexus_zone() {
        // `morloc-nexus run -h` (no target yet) -> nexus zone
        // handles the help request. Empty command zone.
        let flags = ValueTakingFlags::from_nexus();
        let (nx, uz) = split_run_argv_at_separator(&[s("-h")], &flags, None);
        assert_eq!(nx, vec![s("-h")]);
        assert!(uz.is_empty());
    }

    #[test]
    fn split_explicit_at_ahead_of_subcmd_name() {
        // `run ./prog @ 7 cmd 8`: `@` splits before any subcommand
        // lookup can happen; `cmd` in the command zone is just
        // another argv token.
        let flags = ValueTakingFlags::from_nexus();
        let names = subs(&["cmd"]);
        let (nx, uz) = split_run_argv_at_separator(
            &[s("./prog"), s("@"), s("7"), s("cmd"), s("8")],
            &flags,
            Some(&names),
        );
        assert_eq!(nx, vec![s("./prog")]);
        assert_eq!(uz, vec![s("7"), s("cmd"), s("8")]);
    }

    // ------------------------------------------------------------
    // did_you_mean helper: preserves clap-style typo hints when the
    // pre-split scanner rejects an unknown subcommand in multi-mode.
    // ------------------------------------------------------------

    #[test]
    fn did_you_mean_finds_close_match() {
        let cands = vec![s("fhead"), s("describe")];
        assert_eq!(
            did_you_mean("fheed", &cands),
            Some(s("fhead"))
        );
    }

    #[test]
    fn did_you_mean_returns_none_for_far_match() {
        let cands = vec![s("fhead"), s("describe")];
        assert_eq!(did_you_mean("xyz", &cands), None);
    }

    #[test]
    fn did_you_mean_prefers_smaller_distance() {
        let cands = vec![s("foobar"), s("foo")];
        // "fo" is 1 edit from "foo", 4 edits from "foobar".
        assert_eq!(did_you_mean("fo", &cands), Some(s("foo")));
    }

    // ------------------------------------------------------------
    // find_wrapper_target: pre-split target resolution on the raw
    // argv tail. Must handle `@` as a value or as an unconsumed
    // separator token (skipped when looking for the target).
    // ------------------------------------------------------------

    #[test]
    fn find_target_basic() {
        let flags = ValueTakingFlags::from_nexus();
        assert_eq!(
            find_wrapper_target(&[s("./prog"), s("arg")], &flags),
            Some("./prog")
        );
    }

    #[test]
    fn find_target_skips_nexus_opts() {
        let flags = ValueTakingFlags::from_nexus();
        assert_eq!(
            find_wrapper_target(
                &[s("--log-dir"), s("L"), s("-p"), s("./prog")],
                &flags,
            ),
            Some("./prog"),
        );
    }

    #[test]
    fn find_target_consumes_at_as_flag_value_but_stops_at_separator_at() {
        // `--log-dir @ ./prog @ 7`: the first `@` is the log-dir
        // value; `./prog` is the target (left of any unconsumed
        // `@`); the second `@` is a separator and lies past the
        // target.
        let flags = ValueTakingFlags::from_nexus();
        assert_eq!(
            find_wrapper_target(
                &[
                    s("--log-dir"), s("@"),
                    s("./prog"), s("@"), s("7"),
                ],
                &flags,
            ),
            Some("./prog"),
        );
    }

    #[test]
    fn find_target_stops_at_unconsumed_at() {
        // `@ ./prog`: the unconsumed `@` terminates the search
        // before `./prog` is reached. Consistent with the splitter,
        // which places `./prog` in the command zone under the same
        // invocation.
        let flags = ValueTakingFlags::from_nexus();
        assert_eq!(
            find_wrapper_target(&[s("@"), s("./prog")], &flags),
            None,
        );
    }

    #[test]
    fn find_target_none_when_absent() {
        let flags = ValueTakingFlags::from_nexus();
        assert_eq!(
            find_wrapper_target(&[s("-h")], &flags),
            None
        );
    }

    /// The target is found past the daemon's own value-taking options,
    /// whose values are not the program.
    #[test]
    fn find_target_past_daemon_listener_options() {
        let flags = value_taking_daemon_flags();
        for opt in ["--http-port", "--port", "--socket", "--debug-cache-depth"] {
            assert_eq!(
                find_wrapper_target(&[s(opt), s("18731"), s("./prog")], &flags),
                Some("./prog"),
                "{opt}"
            );
        }
    }

    #[test]
    fn daemon_listener_options() {
        let n = parse(&[
            "morloc-nexus",
            "daemon",
            "--http-port",
            "8888",
            "main.manifest",
        ])
        .unwrap();
        match n.cmd {
            Mode::Daemon(d) => {
                let (cfg, target) = daemon_args_to_config(&d);
                assert_eq!(target, "main.manifest");
                assert!(cfg.daemon_flag);
                assert_eq!(cfg.http_port, Some(8888));
                assert_eq!(cfg.eval_timeout, 30);
            }
            _ => panic!("expected Daemon mode"),
        }
    }

    #[test]
    fn daemon_output_form_packet() {
        // `-f packet` on the daemon selects raw-packet output; `-z`
        // carries the compression preset.
        let n = parse(&[
            "morloc-nexus",
            "daemon",
            "-f",
            "packet",
            "-z",
            "3",
            "main.manifest",
        ])
        .unwrap();
        match n.cmd {
            Mode::Daemon(d) => {
                let (cfg, _) = daemon_args_to_config(&d);
                assert_eq!(cfg.output_format, OutputFormat::Packet);
                assert_eq!(cfg.compression_level, 3);
                assert_eq!(cfg.stdout_compression, Some(3));
            }
            _ => panic!("expected Daemon mode"),
        }
    }

    #[test]
    fn daemon_output_form_defaults_json() {
        let n = parse(&["morloc-nexus", "daemon", "main.manifest"]).unwrap();
        match n.cmd {
            Mode::Daemon(d) => {
                let (cfg, _) = daemon_args_to_config(&d);
                assert_eq!(cfg.output_format, OutputFormat::Json);
            }
            _ => panic!("expected Daemon mode"),
        }
    }

    #[test]
    fn daemon_rejects_unsupported_output_form() {
        // The daemon `-f` value-enum only accepts json/packet; other CLI
        // formats are rejected up front rather than silently no-oping.
        assert!(parse(&[
            "morloc-nexus", "daemon", "-f", "arrow", "main.manifest",
        ])
        .is_err());
    }

    #[test]
    fn daemon_rejects_removed_dispatch_flags() {
        // The CLI-only output-shaping flags are gone from the daemon
        // surface; clap rejects them as unknown. Boolean flags use a single
        // positional so the ONLY error source is the removed flag -- a
        // re-added boolean would parse `main.manifest` as the sole target and
        // the assert would (correctly) fail.
        for flag in ["-p", "--keep-null", "--json-help", "--mcp-tools", "--mcp-config"] {
            let argv = vec!["morloc-nexus", "daemon", flag, "main.manifest"];
            assert!(parse(&argv).is_err(), "expected error for {}", flag);
        }
        // `-o` takes a value: were it re-added it would consume `out.txt`,
        // leaving `main.manifest` as the sole target and parsing cleanly, so
        // this value+positional form still isolates the removal.
        assert!(parse(&["morloc-nexus", "daemon", "-o", "out.txt", "main.manifest"]).is_err());
    }

    #[test]
    fn eval_allowed_modules_sets_list() {
        // The allow-list is normalized (trimmed, empty entries dropped);
        // served eval is sandboxed regardless.
        let n = parse(&[
            "morloc-nexus",
            "daemon",
            "--eval-allowed-modules",
            "root-py, bits ,",
            "main.manifest",
        ])
        .unwrap();
        match n.cmd {
            Mode::Daemon(d) => {
                let (cfg, _) = daemon_args_to_config(&d);
                assert!(cfg.eval_sandbox);
                assert_eq!(cfg.eval_allowed_modules.as_deref(), Some("root-py,bits"));
            }
            _ => panic!("expected Daemon mode"),
        }
    }

    #[test]
    fn eval_always_sandboxed() {
        // Served eval is always sandboxed; no flags => empty allow-list
        // (no module imports, IO intrinsics banned).
        let n = parse(&["morloc-nexus", "daemon", "main.manifest"]).unwrap();
        match n.cmd {
            Mode::Daemon(d) => {
                let (cfg, _) = daemon_args_to_config(&d);
                assert!(cfg.eval_sandbox);
                assert_eq!(cfg.eval_allowed_modules, None);
            }
            _ => panic!("expected Daemon mode"),
        }
    }

    #[test]
    fn router_default_eval_timeout() {
        let n = parse(&["morloc-nexus", "router", "--fdb", "/tmp/fdb"]).unwrap();
        match n.cmd {
            Mode::Router(r) => {
                let cfg = router_args_to_config(&r);
                assert!(cfg.router_flag);
                assert_eq!(cfg.fdb_path.as_deref(), Some("/tmp/fdb"));
                assert_eq!(cfg.eval_timeout, 30);
            }
            _ => panic!("expected Router mode"),
        }
    }

    #[test]
    fn router_explicit_program_list() {
        let n = parse(&[
            "morloc-nexus", "router", "--program", "dna", "--program", "align",
        ]).unwrap();
        match n.cmd {
            Mode::Router(r) => {
                let cfg = router_args_to_config(&r);
                assert_eq!(cfg.programs, vec!["dna".to_string(), "align".to_string()]);
            }
            _ => panic!("expected Router mode"),
        }
    }

    #[test]
    fn router_adapter_membership() {
        // --mcp X, --api Y, --program Z: Z on both adapters, X mcp-only, Y api-only;
        // the supervisor union has all three.
        let n = parse(&[
            "morloc-nexus", "router",
            "--mcp", "dna", "--api", "align", "--program", "util",
        ]).unwrap();
        match n.cmd {
            Mode::Router(r) => {
                let cfg = router_args_to_config(&r);
                assert!(cfg.mcp_programs.contains(&"dna".to_string()));
                assert!(cfg.mcp_programs.contains(&"util".to_string()));
                assert!(!cfg.mcp_programs.contains(&"align".to_string()));
                assert!(cfg.api_programs.contains(&"align".to_string()));
                assert!(cfg.api_programs.contains(&"util".to_string()));
                assert!(!cfg.api_programs.contains(&"dna".to_string()));
                assert_eq!(cfg.programs.len(), 3); // union
            }
            _ => panic!("expected Router mode"),
        }
    }

    #[test]
    fn output_form_value_enum() {
        // `--output-form` before the target is consumed by
        // clap-derive into `RunArgs::common`.
        let n = parse(&[
            "morloc-nexus",
            "run",
            "--output-form",
            "voidstar",
            "main.manifest",
        ])
        .unwrap();
        match n.cmd {
            Mode::Run(r) => {
                let (cfg, target) = run_args_to_config(&r);
                assert_eq!(target, "main.manifest");
                assert_eq!(cfg.output_format, OutputFormat::VoidStar);
            }
            _ => panic!("expected Run mode"),
        }
    }

    #[test]
    fn no_subcommand_is_an_error() {
        // arg_required_else_help means the empty invocation errors
        // and clap returns a non-zero exit with the auto-generated
        // help text.
        let err = parse(&["morloc-nexus"]).unwrap_err();
        assert_eq!(
            err.kind(),
            clap::error::ErrorKind::DisplayHelpOnMissingArgumentOrSubcommand
        );
    }

    #[test]
    fn unknown_subcommand_is_an_error() {
        let err = parse(&["morloc-nexus", "frobnicate"]).unwrap_err();
        // clap reports this as InvalidSubcommand.
        assert_eq!(
            err.kind(),
            clap::error::ErrorKind::InvalidSubcommand
        );
    }

    // ----------------------------------------------------------------
    // Daemon target resolution
    // ----------------------------------------------------------------

    use std::io::Write;

    /// Write a file under a temp dir and return its path. Caller
    /// owns the `tempfile::TempDir` so the file outlives the test.
    fn write_tmp(dir: &std::path::Path, name: &str, content: &[u8]) -> String {
        let p = dir.join(name);
        let mut f = std::fs::File::create(&p).unwrap();
        f.write_all(content).unwrap();
        p.to_string_lossy().into_owned()
    }

    // The launcher shapes the compiler actually emits, reproduced verbatim
    // from `Morloc.CodeGenerator.Nexus.makeWrapperScript`. These must stay
    // byte-identical to it: a helper that invents its own shape validates the
    // reader against a fiction, which is how the launcher format and this
    // reader drifted apart once already.

    /// `morloc make`: travels with its build tree, so the manifest is declared
    /// relative to the launcher and the exec line resolves it through `$d`.
    fn wrapper_self_relative(rel_manifest: &str) -> Vec<u8> {
        format!(
            "#!/bin/sh\n\
             # morloc-manifest: {rel}\n\
             export _MORLOC_PROG_NAME=\"$0\"\n\
             self=\"$0\"\n\
             case \"$self\" in */*) : ;; *) self=$(command -v -- \"$0\") || self=./$0 ;; esac\n\
             while [ -L \"$self\" ]; do l=$(readlink -- \"$self\"); case \"$l\" in /*) self=$l ;; *) self=${{self%/*}}/$l ;; esac; done\n\
             case \"$self\" in */*) d=${{self%/*}} ;; *) d=. ;; esac\n\
             d=$(CDPATH= cd -P -- \"${{d:-/}}\" && pwd)\n\
             exec morloc-nexus run \"$d/{rel}\" \"$@\"\n",
            rel = rel_manifest
        )
        .into_bytes()
    }

    /// The self-relative shape as earlier compilers wrote it, computing `$d`
    /// with `dirname`. Build trees outlive the compiler that wrote them, so
    /// this must still resolve.
    fn wrapper_self_relative_dirname(rel_manifest: &str) -> Vec<u8> {
        format!(
            "#!/bin/sh\n\
             # morloc-manifest: {rel}\n\
             export _MORLOC_PROG_NAME=\"$0\"\n\
             self=\"$0\"\n\
             case \"$self\" in */*) : ;; *) self=$(command -v -- \"$self\") ;; esac\n\
             d=$(CDPATH= cd -- \"$(dirname -- \"$self\")\" && pwd)\n\
             exec morloc-nexus run \"$d/{rel}\" \"$@\"\n",
            rel = rel_manifest
        )
        .into_bytes()
    }

    /// `morloc make --install`: anchored at a fixed `exe/<key>`, so the
    /// manifest is declared and quoted absolutely.
    fn wrapper_absolute(manifest_path: &str) -> Vec<u8> {
        format!(
            "#!/bin/sh\n\
             # morloc-manifest: {p}\n\
             export _MORLOC_PROG_NAME=\"$0\"\n\
             exec morloc-nexus run '{p}' \"$@\"\n",
            p = manifest_path
        )
        .into_bytes()
    }

    /// A launcher carrying no declaration, in the self-relative shape. Build
    /// trees outlive the compiler that wrote them, so this must still resolve.
    fn undeclared_wrapper_self_relative(rel_manifest: &str) -> Vec<u8> {
        format!(
            "#!/bin/sh\n\
             export _MORLOC_PROG_NAME=\"$0\"\n\
             self=\"$0\"\n\
             case \"$self\" in */*) : ;; *) self=$(command -v -- \"$self\") ;; esac\n\
             d=$(CDPATH= cd -- \"$(dirname -- \"$self\")\" && pwd)\n\
             exec morloc-nexus run \"$d/{rel}\" \"$@\"\n",
            rel = rel_manifest
        )
        .into_bytes()
    }

    /// A launcher carrying no declaration, in the absolute shape.
    fn undeclared_wrapper_absolute(manifest_path: &str) -> Vec<u8> {
        format!(
            "#!/bin/sh\nexport _MORLOC_PROG_NAME=\"$0\"\nexec morloc-nexus run '{}' \"$@\"\n",
            manifest_path
        )
        .into_bytes()
    }

    /// Write `bytes` as a launcher in a fresh temp dir and resolve it.
    fn resolve_launcher(tag: &str, name: &str, bytes: &[u8]) -> (String, std::path::PathBuf) {
        let tmp = std::env::temp_dir().join(format!(
            "morloc-nexus-{}-{}",
            tag,
            std::process::id()
        ));
        std::fs::create_dir_all(&tmp).unwrap();
        let path = write_tmp(&tmp, name, bytes);
        let resolved = resolve_manifest_target(&path).unwrap();
        (resolved, tmp)
    }

    #[test]
    fn resolves_absolute_wrapper_to_manifest_path() {
        let manifest = "/abs/path/foo-build/manifest.json";
        let (resolved, tmp) =
            resolve_launcher("abs", "morloc-prog", &wrapper_absolute(manifest));
        assert_eq!(resolved, manifest);
        std::fs::remove_dir_all(&tmp).ok();
    }

    #[test]
    fn resolves_self_relative_wrapper_against_its_own_directory() {
        // The shape `morloc make` emits. The declared path is relative, so it
        // resolves beside the launcher wherever the tree has been moved to.
        let (resolved, tmp) = resolve_launcher(
            "selfrel",
            "nexus",
            &wrapper_self_relative("nexus-build/manifest.json"),
        );
        assert_eq!(resolved, tmp.canonicalize().unwrap().join("nexus-build/manifest.json").to_string_lossy());
        std::fs::remove_dir_all(&tmp).ok();
    }

    #[cfg(unix)]
    #[test]
    fn resolves_a_launcher_through_file_links_against_the_launchers_directory() {
        // A link elsewhere, and a relative chain of two, name the launcher
        // itself; its manifest is beside the launcher, not beside a link.
        let (_, tmp) = resolve_launcher(
            "filelink",
            "nexus",
            &wrapper_self_relative("nexus-build/manifest.json"),
        );
        let real = tmp.canonicalize().unwrap();
        let want = real.join("nexus-build/manifest.json").to_string_lossy().into_owned();
        let other = tmp.join("elsewhere");
        std::fs::create_dir_all(&other).unwrap();
        std::os::unix::fs::symlink("../nexus", other.join("one")).unwrap();
        std::os::unix::fs::symlink("one", other.join("two")).unwrap();
        std::os::unix::fs::symlink(tmp.join("nexus"), other.join("abs")).unwrap();
        for link in ["one", "two", "abs"] {
            let resolved = resolve_manifest_target(&other.join(link).to_string_lossy()).unwrap();
            assert_eq!(resolved, want, "through link {}", link);
        }
        std::fs::remove_dir_all(&tmp).ok();
    }

    #[test]
    fn resolves_a_self_relative_wrapper_written_with_dirname() {
        let (resolved, tmp) = resolve_launcher(
            "selfreldirname",
            "nexus",
            &wrapper_self_relative_dirname("nexus-build/manifest.json"),
        );
        assert_eq!(resolved, tmp.canonicalize().unwrap().join("nexus-build/manifest.json").to_string_lossy());
        std::fs::remove_dir_all(&tmp).ok();
    }

    #[test]
    fn resolves_a_second_launcher_beside_the_first() {
        // `--daemon-out` writes another launcher into the same directory
        // pointing at the same build tree, so resolution must key on the
        // launcher's directory rather than its name.
        let (resolved, tmp) = resolve_launcher(
            "daemonout",
            "mydaemon",
            &wrapper_self_relative("nexus-build/manifest.json"),
        );
        assert_eq!(resolved, tmp.canonicalize().unwrap().join("nexus-build/manifest.json").to_string_lossy());
        std::fs::remove_dir_all(&tmp).ok();
    }

    #[test]
    fn reads_launchers_that_declare_no_manifest() {
        // Build trees outlive the compiler that wrote them, so both
        // pre-declaration shapes must still resolve.
        let manifest = "/abs/path/foo-build/manifest.json";
        let (resolved, tmp) =
            resolve_launcher("undeclabs", "prog", &undeclared_wrapper_absolute(manifest));
        assert_eq!(resolved, manifest);
        std::fs::remove_dir_all(&tmp).ok();

        let (resolved, tmp) = resolve_launcher(
            "undeclrel",
            "nexus",
            &undeclared_wrapper_self_relative("nexus-build/manifest.json"),
        );
        assert_eq!(resolved, tmp.canonicalize().unwrap().join("nexus-build/manifest.json").to_string_lossy());
        std::fs::remove_dir_all(&tmp).ok();
    }

    #[test]
    fn a_wrapper_declaring_nothing_readable_is_an_error() {
        let tmp = std::env::temp_dir().join(format!(
            "morloc-nexus-nodecl-{}",
            std::process::id()
        ));
        std::fs::create_dir_all(&tmp).unwrap();
        let path = write_tmp(
            &tmp,
            "prog",
            b"#!/bin/sh\nexec morloc-nexus run $SOMETHING_ELSE \"$@\"\n",
        );
        let err = resolve_manifest_target(&path).unwrap_err();
        assert!(err.contains("declares no manifest path"), "got: {err}");
        std::fs::remove_dir_all(&tmp).ok();
    }

    #[test]
    fn resolves_bare_manifest_to_itself() {
        // A non-wrapper file (a manifest.json, or anything else) is
        // returned unchanged; parse_manifest later reports any shape
        // problem cleanly.
        let tmp = std::env::temp_dir().join(format!(
            "morloc-nexus-bare-{}",
            std::process::id()
        ));
        std::fs::create_dir_all(&tmp).unwrap();
        let path = write_tmp(&tmp, "manifest.json", b"{\"name\":\"x\"}\n");
        let result = resolve_manifest_target(&path).unwrap();
        assert_eq!(result, path);
        std::fs::remove_dir_all(&tmp).ok();
    }

    #[test]
    fn missing_file_deferred_to_reader() {
        // An unreadable target is returned as-is so the manifest reader
        // reports a single clean "cannot open" error.
        let result = resolve_manifest_target("/definitely/does/not/exist");
        assert_eq!(result.as_deref(), Ok("/definitely/does/not/exist"));
    }

    #[test]
    fn unquotes_escaped_single_quote_in_path() {
        let extracted = extract_manifest_from_wrapper(
            "#!/bin/sh\nexec morloc-nexus daemon 'a'\\''b/manifest.json' \"$@\"\n",
            "/tmp/prog",
        );
        assert_eq!(extracted.as_deref(), Some("a'b/manifest.json"));
    }

    #[test]
    fn unescapes_a_double_quoted_launcher_relative_path() {
        // `dquoteEsc` escapes the four characters a double-quoted shell word
        // would otherwise interpret; an undeclared launcher must be unescaped.
        let extracted = extract_manifest_from_wrapper(
            "#!/bin/sh\nexec morloc-nexus daemon \"$d/a\\$b-build/manifest.json\" \"$@\"\n",
            "/tmp/dir/prog",
        );
        assert_eq!(extracted.as_deref(), Some("/tmp/dir/a$b-build/manifest.json"));
    }

    #[test]
    fn a_declared_absolute_path_ignores_the_launcher_directory() {
        assert_eq!(
            manifest_from_marker(
                "#!/bin/sh\n# morloc-manifest: /elsewhere/m.json\n",
                "/tmp/dir/prog"
            )
            .as_deref(),
            Some("/elsewhere/m.json")
        );
    }
}
