//! Morloc Nexus: CLI dispatcher for multi-language pool orchestration.
//!
//! Replaces data/nexus.c. Entry point for all morloc programs.
//! Reads a program's manifest.json, spawns language pool daemons, and
//! routes function calls to them over Unix sockets.

#[cfg(not(panic = "unwind"))]
compile_error!("morloc needs panic = \"unwind\" (model/runtime/panic.md PANIC-8)");
mod cli;
mod convert;
mod dims;
mod dispatch;
mod file;
mod help;
mod json_help;
mod loader;
mod manifest;
#[cfg(all(target_arch = "x86_64", target_os = "linux", any(test, all(feature = "standalone", target_env = "musl"))))]
mod mem;
pub mod program;
mod mcp;
mod phase2;
mod process;
mod runlog;
mod schemas;
mod sources;
mod serve_help;
mod parse_arg;
mod env_path;
mod sigrm;
mod stdio_bridge;
mod stdio_server;
mod view;
mod stage;
mod sys;
mod orchestrate;
#[cfg(test)]
mod panic_tests;

use dispatch::NexusConfig;

/// The mutable-state root (ENV-6).
fn morloc_state() -> String {
    match morloc_runtime_types::env::morloc_state() {
        Some(p) => p.to_string_lossy().into_owned(),
        None => {
            eprintln!("Error: no morloc state directory: set MORLOC_STATE, MORLOC_HOME or HOME");
            std::process::exit(2);
        }
    }
}

/// Watch the lifeline adopted at start from a thread of its own; called once
/// the environment is written (FORK-11).
fn watch_lifeline() {
    use crate::sys::morloc_lifeline_guard;
    unsafe { morloc_lifeline_guard() };
}

use crate::sys::{
    morloc_custody_finish_all, morloc_custody_finish_stdio, morloc_custody_host_start,
    morloc_custody_stop_all,
};

/// Make the nexus the writer of every written stream (SLOT-10).
pub(crate) fn custody_host_start() {
    unsafe { morloc_custody_host_start() };
}

/// End the written streams still open: stdout and stderr only, or all.
pub(crate) fn custody_finish(stdio_only: bool) {
    let paused = morloc_runtime_types::packet::FOOTER_STATUS_PAUSED;
    unsafe {
        if stdio_only {
            morloc_custody_finish_stdio(paused)
        } else {
            morloc_custody_finish_all(paused)
        }
    }
}

/// Stop every stream writer, finishing each file with `status`.
pub(crate) fn custody_stop(status: u8) {
    unsafe { morloc_custody_stop_all(status) };
}

// LIFE-6: before anything else reaches libmorloc, refuse one of another build
// than this nexus; then `--build-id` prints its id, which the installed
// bindings record at init, and the pools are told it, replacing any inherited.
fn require_build() {
    use crate::sys::morloc_build_id;
    let loaded = unsafe { morloc_build_id() };
    if let Some(why) = morloc_runtime_types::build_skew(loaded, Some(morloc_runtime_types::BUILD_ID), None) {
        eprintln!("Error: {why}");
        std::process::exit(morloc_runtime_types::EXIT_BUILD_SKEW);
    }
    if program::args().get(1).map(String::as_str) == Some("--build-id") {
        println!("{loaded:016x}");
        std::process::exit(0);
    }
}

// ENV-9: every user setting is checked before anything reads one, then the
// inherited plumbing and secrets are taken out of the environment children
// inherit; the run this process may join is left for run init to check.
fn take_environment() {
    use crate::sys::{morloc_build_id, morloc_lifeline_adopt};
    use morloc_runtime_types::env;
    if let Err(e) = env::check_user_settings() {
        eprintln!("Error: {e}");
        std::process::exit(2);
    }
    unsafe { morloc_lifeline_adopt() };
    cli::inherited();
    let keep = [env::RUN_DIR.name, env::RUN_PARENT_PID.name];
    for (k, _) in std::env::vars_os() {
        if !env::inheritable(&k) && !keep.iter().any(|n| k == *n) {
            crate::process::remove_startup_env(&k);
        }
    }
    let loaded = unsafe { morloc_build_id() };
    crate::process::set_startup_env(env::BUILD_ID.name, format!("{loaded:016x}"));
}

fn refuse_embedded(options: &str) -> ! {
    eprintln!("Error: {options} are not options of this program");
    std::process::exit(2)
}

/// Run the nexus: the program and mode its command line names, or the one
/// embedded in this executable.
pub fn nexus_main() {
    // Ignore SIGPIPE process-wide so a reader that closes early (e.g.
    // `morloc view | head`, `... | less` quit before EOF) surfaces as an EPIPE
    // the I/O code already handles, instead of killing the nexus with signal 13.
    // The pool-dispatch path installs this again later (stdio_server::start), but
    // `file`/`view` and the early-exit flags short-circuit before that, so it
    // must be set up front to cover them too.
    unsafe { libc::signal(libc::SIGPIPE, libc::SIG_IGN); }
    orchestrate::startup_umask();

    // A command-line argument is text (BASE-5); `std::env::args` panics on
    // one that is not, so every argument is checked once, here.
    for arg in std::env::args_os().skip(1) {
        if arg.to_str().is_none() {
            eprintln!("Error: an argument is not valid UTF-8: {:?}", arg);
            std::process::exit(2);
        }
    }

    // `morloc-nexus --abi-version`: print the ABI/wire-format contract version
    // and exit. Checked as the first argument (a real program runs through the
    // `run <target>` wrapper, so arg[1] is never a bare flag) so provisioning
    // can query a prebuilt nexus cheaply, before any setup.
    if program::args().get(1).map(String::as_str) == Some("--abi-version") {
        println!("{}", morloc_runtime_types::MORLOC_ABI_VERSION);
        std::process::exit(0);
    }
    // `morloc-nexus --version`: the semver of the nexus/runtime lane (tracks the
    // morloc compiler version), so `doctor` can detect a nexus that is stale
    // relative to the env's recorded version. Distinct from `--abi-version` (the
    // coarse wire-format integer). Same early-arg rationale as above.
    if program::args().get(1).map(String::as_str) == Some("--version") {
        println!("morloc-nexus {}", env!("CARGO_PKG_VERSION"));
        std::process::exit(0);
    }
    require_build();
    take_environment();

    // PANIC-1
    process::record_nexus_process();
    morloc_runtime_types::panic::install_hook(process::panic_exit);
    {
        use crate::sys::morloc_install_panic_hook;
        extern "C" fn libmorloc_panic_exit() -> ! {
            process::panic_exit()
        }
        unsafe { morloc_install_panic_hook(Some(libmorloc_panic_exit)) };
    }
    if program::is_embedded() {
        process::become_standalone();
    }

    // `morloc-nexus sweep-run <target> <nexus pid> <nexus start>`: started
    // by a pool's teardown (model/runtime/daemon.md DAEMON-13), never by a user.
    if program::args().get(1).map(String::as_str) == Some("sweep-run") {
        let args = &program::args()[2..];
        let (Some(target), Some(pid), Some(start)) = (
            args.first().and_then(|a| a.parse::<libc::pid_t>().ok()),
            args.get(1).and_then(|a| a.parse::<u32>().ok()),
            args.get(2).and_then(|a| a.parse::<u64>().ok()),
        ) else {
            eprintln!("usage: morloc-nexus sweep-run <target> <nexus pid> <nexus start>");
            std::process::exit(2);
        };
        unsafe { libc::signal(libc::SIGHUP, libc::SIG_IGN) };
        process::sweep_after(target, process::run_dir_of(pid, start).as_deref());
        std::process::exit(0);
    }

    // Top-level argv parse. [`cli::parse_invocation`] handles the
    // pre-scan for `@` separator (run mode), loads the manifest from
    // the wrapper target, and runs the augmented clap parse with
    // capability flags filtered by the manifest's advertised
    // capabilities. Routes through the static `Nexus` derive for
    // router mode and top-level help.
    let mut config: NexusConfig;
    let manifest_path: String;
    let user_zone: Vec<String>;
    // Whether the user gave an explicit `-f`/`--output-form`. An explicit
    // format suppresses a command's `@default` formatter (so `-f json` always
    // recovers the typed output). Only meaningful in Run mode.
    let mut format_explicit = false;

    let invocation = cli::parse_invocation();

    // `file` and `view` need no manifest, no pool spawning, no signal
    // handlers. Dispatch them before the manifest-mode plumbing below.
    // `view` and `file --validate` do need SHM because the loader may
    // produce SHM-backed voidstar values.
    match invocation.nexus.cmd {
        cli::Mode::File(ref fargs) => {
            // Validating loads each value, which takes shared memory.
            if fargs.validate {
                process::init_shm();
            }
            watch_lifeline();
            file::run(fargs)
        }
        cli::Mode::View(ref vargs) => {
            process::init_shm();
            custody_host_start();
            watch_lifeline();
            view::run(vargs);
        }
        _ => {}
    }

    // Machine-readable help: `--json-help` / `--mcp-tools` describe the whole
    // program and short-circuit before any pool/SHM/signal setup, reading the
    // loaded manifest only. They are nexus-global, not per-command: there is
    // deliberately no `./prog cmd --json-help` -- callers dump the full JSON
    // and extract the command they want.
    //
    // The flag is honored in the nexus zone (`morloc-nexus run --json-help
    // ./prog`, or `./prog --json-help @`) or as the *leading* command-zone
    // token (`./prog --json-help`, which the argv splitter routes into the
    // command zone the same way it routes `-h`). A flag written *after* a
    // subcommand (`./prog cmd --json-help`) is not leading, so it falls
    // through to clap and is rejected as an unexpected argument -- keeping the
    // "no per-command form" rule consistent rather than silently ignoring the
    // subcommand.
    if let cli::Mode::Run(ref rargs) = invocation.nexus.cmd {
        let leading = invocation.user_zone.first().map(|s| s.as_str());
        let want_json = rargs.common.json_help || leading == Some("--json-help");
        let want_mcp = rargs.common.mcp_tools || leading == Some("--mcp-tools");
        let want_config = rargs.common.mcp_config || leading == Some("--mcp-config");
        if want_json || want_mcp || want_config {
            // ALONE-9
            if program::is_embedded() && !want_json {
                refuse_embedded("--mcp-tools and --mcp-config");
            }
            match invocation.manifest.as_ref() {
                Some(m) => {
                    if want_json {
                        json_help::print_json_help(m);
                    } else if want_mcp {
                        json_help::print_mcp_tools(m);
                    } else {
                        // stdio client config: the nexus's own absolute path
                        // (current_exe) as `command`, the canonical manifest
                        // path as its `mcp` argument. Pure JSON on stdout.
                        let nexus = std::env::current_exe()
                            .map(|p| p.to_string_lossy().into_owned())
                            .unwrap_or_else(|_| "morloc-nexus".to_string());
                        let manifest_abs = std::fs::canonicalize(&invocation.manifest_path)
                            .map(|p| p.to_string_lossy().into_owned())
                            .unwrap_or_else(|_| invocation.manifest_path.clone());
                        json_help::print_mcp_config(m, &nexus, &manifest_abs);
                    }
                    std::process::exit(0);
                }
                None => {
                    eprintln!(
                        "Error: --json-help/--mcp-tools/--mcp-config require a program target"
                    );
                    std::process::exit(2);
                }
            }
        }
    }

    if let cli::Mode::Router(rargs) = &invocation.nexus.cmd {
        let cfg = cli::router_args_to_config(rargs);
        watch_lifeline();
        run_router(&cfg);
        std::process::exit(0);
    }

    let mut manifest = match invocation.manifest {
        Some(m) => m,
        None => {
            // Help paths exited inside parse_invocation, so this mode needs
            // a manifest and none was given.
            eprintln!("Error: missing required target argument");
            std::process::exit(2);
        }
    };

    match invocation.nexus.cmd {
        cli::Mode::Router(_) => unreachable!("router mode exits above"),
        cli::Mode::Run(rargs) => {
            format_explicit = rargs.common.output_form.is_some();
            let (mut cfg, _target) = cli::run_args_to_config(&rargs);
            cfg.debug_cache_depth = invocation.capability_values.debug_cache_depth;
            cfg.debug_cache_max = invocation.capability_values.debug_cache_max;
            cfg.debug_recursion_cap = invocation.capability_values.debug_recursion_cap;
            // SOLO-5
            let child = !program::is_child() && !matches!(cfg.child, dispatch::ChildMode::None);
            if program::is_embedded() && (child || rargs.call_packet.is_some() || rargs.socket_base.is_some()) {
                refuse_embedded("--mlc-stage, --mlc-internal, --call-packet and --socket-base");
            }
            config = cfg;
            manifest_path = invocation.manifest_path.clone();
            user_zone = invocation.user_zone;
        }
        cli::Mode::Daemon(dargs) => {
            let (mut cfg, _target) = cli::daemon_args_to_config(&dargs);
            cfg.debug_cache_depth = invocation.capability_values.debug_cache_depth;
            cfg.debug_cache_max = invocation.capability_values.debug_cache_max;
            cfg.debug_recursion_cap = invocation.capability_values.debug_recursion_cap;
            config = cfg;
            manifest_path = invocation.manifest_path.clone();
            user_zone = Vec::new();
        }
        cli::Mode::Mcp(margs) => {
            let (cfg, _target) = cli::mcp_args_to_config(&margs);
            config = cfg;
            manifest_path = invocation.manifest_path.clone();
            user_zone = Vec::new();
        }
        cli::Mode::File(_) | cli::Mode::View(_) => unreachable!(
            "File/View dispatched before manifest setup"
        ),
    }

    // MCP mode owns the stdout stream for JSON-RPC. Re-home fd 1 NOW, before
    // any pool is forked or any in-process command is evaluated: pools inherit
    // fd 0/1/2 unchanged, and a pure command's in-process `morloc_eval` can
    // write to the nexus's own fd 1. Saving the real stdout to a private fd and
    // aliasing fd 1 -> fd 2 guarantees every stray write lands on stderr, never
    // the protocol stream. See `mcp::rehome_stdout_for_protocol`.
    let mcp_protocol_fd: Option<i32> = if config.mcp_flag {
        Some(mcp::rehome_stdout_for_protocol())
    } else {
        None
    };
    // DAEMON-15: a served call cannot reach the server's own stdin; MCP over
    // stdio keeps it, privately, as its request stream.
    let mcp_protocol_in: Option<i32> = if config.mcp_flag || config.daemon_flag {
        let saved = process::detach_stdin();
        if config.mcp_flag && config.http_port.is_none() {
            Some(saved)
        } else {
            unsafe { libc::close(saved) };
            None
        }
    } else {
        None
    };

    // The name to show in Usage lines: the launcher's own `$0` (via
    // _MORLOC_PROG_NAME) when invoked through the generated wrapper, else the
    // module name (the manifest filename is always "manifest.json", so it
    // cannot serve as the program identity).
    let prog_name = cli::program_display_name(&manifest.name);

    // Route through the manifest-driven parser. `user_zone`
    // is the command zone from the pre-scan split -- everything
    // to the right of `@` (or, in multi-export mode, to the
    // right of the subcommand-name boundary). clap-manifest
    // applies auto-help and unknown-flag rejection against the
    // manifest's command surface. Nexus flags placed in the
    // command zone are rejected here as unknown; users must
    // place them left of `@` or left of the subcommand.
    //
    // LIFE-4: help and a refused command line end the process here, before
    // the run has a directory to remove.
    let names_a_command = !config.mcp_flag
        && !config.daemon_flag
        && config.packet_path.is_none()
        && !matches!(config.child, dispatch::ChildMode::Replay { .. });
    let parsed = names_a_command.then(|| {
        phase2::parse_run(&manifest, &user_zone, &prog_name, format_explicit, config.output_path.as_deref())
    });

    // Re-read the raw manifest payload string from disk. The
    // structured manifest was already loaded and validated inside
    // parse_invocation; the payload is used downstream by
    // `daemon_run` (which parses the JSON via libmorloc.so for its
    // C-layout Manifest type).
    //
    // INVARIANT: this payload carries pool exec paths RELATIVE to the
    // manifest directory (they are absolutized below only on the Rust
    // `manifest` struct, not on this text). Pools are therefore always
    // spawned Rust-side (`process::start_daemons` from `sockets`, with
    // crash recovery via `install_recovery_context`). `daemon_run`'s
    // C-layout manifest must be used for command dispatch only, never to
    // (re)spawn a pool -- doing so would exec a build-dir-relative path
    // against the daemon's CWD. If that ever changes, resolve this payload
    // (see `morloc_runtime`'s `resolve_pool_paths`) before passing it in.
    let payload = match manifest::read_manifest_payload(&manifest_path) {
        Ok(p) => p,
        Err(e) => {
            eprintln!("Failed to load manifest '{}': {}", manifest_path, e);
            std::process::exit(1);
        }
    };

    // Forward the per-program inline-vs-shm routing knobs to libmorloc.
    // Env vars are inherited by every pool process the nexus later
    // execvp's, and libmorloc reads them once on first packet operation
    // (via packet::ensure_config_loaded). Setting both before the
    // shinit call below guarantees the nexus's own libmorloc.so sees
    // them too (its first read of the atomics will trip the Once and
    // pull these values in).
    if let Some(n) = manifest.inline_size {
        crate::process::set_startup_env(morloc_runtime_types::env::INLINE_BYTES.name, n.to_string());
    }
    if manifest.no_shm {
        crate::process::set_startup_env(morloc_runtime_types::env::SHM.name, "off");
    }
    if let Some(ref dir) = manifest.tmpdir {
        crate::process::set_startup_env(morloc_runtime_types::env::TMPDIR.name, dir);
    }
    // The environment the program was built in supplies its pools'
    // interpreters and tools, whatever PATH it was started with (PKG-17).
    // An embedded program holds what it needs of it (ALONE-12).
    if let Some(ref prefix) = manifest.build.env_prefix.as_ref().filter(|_| !program::is_embedded()) {
        match env_path::with_env_bin_first(std::env::var_os("PATH"), std::path::Path::new(prefix)) {
            Some(path) => crate::process::set_startup_env("PATH", path),
            None => {
                eprintln!("The environment prefix '{}' recorded in this program cannot be put on PATH", prefix);
                std::process::exit(1);
            }
        }
    }

    // Canonicalize once; reused below to resolve relative pool exec paths
    // and the build directory's staged libraries.
    let abs_manifest = std::fs::canonicalize(&manifest_path).ok();
    let manifest_dir = abs_manifest
        .as_ref()
        .and_then(|p| p.parent().map(|d| d.to_path_buf()))
        .unwrap_or_else(|| std::path::PathBuf::from("."));

    // Propagate nexus + manifest absolute paths to pools. SLURM remote
    // dispatch (libmorloc.so::remote_call) needs _MORLOC_NEXUS_PATH to
    // wrap a sbatch invocation of `<nexus> --call-packet ...`. Both
    // paths are also useful handles for any future per-program tooling
    // that needs to re-enter the same nexus from a worker.
    // Resolved through symlinks: macOS reports the path the binary was
    // started by, which for a PATH lookup is often a link such as
    // ~/.local/bin/morloc-nexus, whose directory is not this install's.
    // An embedded program starts no pool.
    let exe = if program::is_embedded() { None } else { std::env::current_exe().ok() };
    if let Some(exe) = exe.map(|e| std::fs::canonicalize(&e).unwrap_or(e)) {
        crate::process::set_startup_env(morloc_runtime_types::env::NEXUS_PATH.name, &exe);
        // Point pools at this nexus's sibling lib dir so they load the SAME
        // libmorloc.so the nexus resolved, wherever the build tree lives (pools
        // carry no absolute rpath). Append, never prepend, so a conda-provided
        // library of the same soname is never shadowed. macOS uses
        // DYLD_LIBRARY_PATH; every other platform uses LD_LIBRARY_PATH.
        if let Some(prefix) = exe.parent().and_then(|d| d.parent()) {
            let var = if cfg!(target_os = "macos") {
                "DYLD_LIBRARY_PATH"
            } else {
                "LD_LIBRARY_PATH"
            };
            let mut entries: Vec<std::path::PathBuf> = std::env::var_os(var)
                .map(|v| std::env::split_paths(&v).collect())
                .unwrap_or_default();
            // libmorloc + morloc-shipped libs live under the nexus's own prefix.
            // The shared libraries the program's packages provide are staged in
            // the build directory's expose/lib (PKG-23). This runtime search path
            // is what makes such a .so LOAD; resolving it from the build
            // directory (rather than a baked rpath) keeps the pool relocatable.
            let mut dirs: Vec<std::path::PathBuf> = vec![
                prefix.join("lib"),
                prefix.join("share/morloc/lib"),
            ];
            let staged = manifest_dir.join("expose").join("lib");
            if staged.is_dir() {
                dirs.push(staged);
            }
            for dir in dirs {
                if !entries.contains(&dir) {
                    entries.push(dir);
                }
            }
            if let Ok(joined) = std::env::join_paths(&entries) {
                crate::process::set_startup_env(var, joined);
            }
        }
        // On macOS, the Python pool forks workers after numpy (via pymorloc)
        // may have initialized an Apple framework in the parent; disable the
        // Objective-C fork-safety abort in the pools we spawn. libobjc reads
        // this variable once at process startup, so it must be present in the
        // child's environment BEFORE exec -- setting it from inside the
        // already-running interpreter is too late to take effect.
        #[cfg(target_os = "macos")]
        crate::process::set_startup_env("OBJC_DISABLE_INITIALIZE_FORK_SAFETY", "YES");
    }
    match &abs_manifest {
        _ if program::is_embedded() => {}
        Some(p) => crate::process::set_startup_env(morloc_runtime_types::env::MANIFEST_PATH.name, p),
        None => crate::process::set_startup_env(morloc_runtime_types::env::MANIFEST_PATH.name, &manifest_path),
    }

    // Publish the run-scope activation env vars NOW (after both option
    // passes) so the runtime sees the final config when morloc_run_init
    // performs its env::var reads. Each flag/var is only set when
    // explicitly requested:
    //
    //   * --log-dir / MORLOC_LOG_DIR -- activates rundir, log tee,
    //     summary.json (under rundir unless --summary overrides).
    //   * --summary / MORLOC_SUMMARY -- writes summary.json to a
    //     specific path; works even without a rundir.
    //   * --quiet  / MORLOC_QUIET   -- suppresses ALL morloc-emitted
    //     log lines (prologue, epilogue, per-label).
    //
    // CLI flags win over env vars. Env vars that pre-existed without
    // a matching flag are left untouched so pools inherit them.
    if let Some(ref d) = config.log_dir {
        crate::process::set_startup_env(morloc_runtime_types::env::LOG_DIR.name, d);
    }
    if let Some(ref p) = config.summary_path {
        crate::process::set_startup_env(morloc_runtime_types::env::SUMMARY.name, p);
    }
    if config.quiet {
        crate::process::set_startup_env(morloc_runtime_types::env::QUIET.name, "1");
    }
    if let Some(n) = config.debug_cache_depth {
        crate::process::set_startup_env(morloc_runtime_types::env::DEBUG_CACHE_DEPTH.name, n.to_string());
    }
    if let Some(n) = config.debug_cache_max {
        crate::process::set_startup_env(morloc_runtime_types::env::DEBUG_CACHE_MAX_BYTES.name, n.to_string());
    }
    if let Some(n) = config.debug_recursion_cap {
        crate::process::set_startup_env(morloc_runtime_types::env::DEBUG_RECURSION_CAP.name, n.to_string());
    }
    // A debug build checks the values the program builds, in the nexus and
    // in every pool it starts; a release build does not, whatever it
    // inherits.
    if manifest.capabilities.iter().any(|c| c == "code_checks") {
        crate::process::set_startup_env(morloc_runtime_types::env::CODE_CHECKS.name, "on");
    }
    // FMT-10: a program built to skip the UTF-8 check skips it in every pool,
    // and a program run inside it does not inherit that.
    if manifest.unsafe_skip_utf8_check {
        crate::process::set_startup_env(morloc_runtime_types::env::PROGRAM_UTF8_CHECK.name, "off");
    }

    use crate::sys::morloc_run_init;
    unsafe { morloc_run_init() };

    // Capture run-scope log templates from the manifest. emit_prologue
    // / emit_epilogue read this; clean_exit triggers emit_epilogue
    // before morloc_run_finalize writes summary.json.
    runlog::install(manifest.run_log.clone());

    // Pool exec paths in the manifest are relative to the manifest's own
    // directory (the build dir). Resolve the pool executable (the last exec
    // element) to an absolute path here so pools spawn correctly regardless
    // of the caller's CWD, and so the build directory stays relocatable. The
    // interpreter token (e.g. "python3") is left untouched. No chdir is done,
    // so user programs still resolve their own file arguments relative to the
    // caller's CWD; source imports in pools resolve via __file__-relative
    // paths (Python sys.path) or script-relative paths (R .morloc.source).
    {
        for pool in manifest.pools.iter_mut() {
            if let Some(last) = pool.exec.last_mut() {
                if std::path::Path::new(last).is_relative() {
                    *last = manifest_dir.join(&*last).to_string_lossy().into_owned();
                }
            }
        }
    }

    if program::is_embedded() {
        // SOLO-13
        if let Some(pool) = manifest.pools.first() {
            crate::process::set_startup_env(morloc_runtime_types::env::POOL_HASH.name, &pool.pool_hash);
        }
    } else if let Err(e) = process::validate_pools(&manifest.pools) {
        eprintln!("Error: {}", e);
        std::process::exit(1);
    }

    // Initialize shared memory. The nexus no longer statically links
    // morloc-runtime as an rlib, so the `shinit` FFI symbol resolves at
    // load time via DT_NEEDED against the single process-shared copy in
    // libmorloc.so. The dlsym workaround that used to live here is gone
    // -- it existed only to bypass symbol shadowing by the rlib's static
    // copy of shinit, which is now absent.
    let (tmpdir, shm_basename) = process::init_shm();

    // Start the stdio RPC server. Pools reach @stdin / @stdout /
    // @stderr through this dedicated socket; the fork-side child fd
    // hygiene installed in start_language_server takes fd 0/1 away
    // from the pool so the nexus keeps its bytes clean.
    if matches!(config.child, dispatch::ChildMode::Stage { .. }) {
        crate::process::set_startup_env(morloc_runtime_types::env::STDOUT.name, "stage");
    }
    // DAEMON-15
    if config.daemon_flag || config.mcp_flag {
        crate::process::set_startup_env(morloc_runtime_types::env::STDOUT.name, "refused");
    }
    stdio_server::start(&tmpdir, config.output_format, config.daemon_flag);
    watch_lifeline();

    // Become subreaper for orphaned grandchildren (SOLO-5: not when the
    // children are the program's own)
    if !program::is_embedded() {
        process::set_child_subreaper();
    }

    // Install signal handlers
    process::install_signal_handlers();

    // Setup sockets
    let mut sockets = process::setup_sockets(&manifest.pools, &tmpdir, &shm_basename);

    // MCP mode: spawn every pool eagerly (paid once, before the JSON-RPC loop
    // starts, so `initialize` stays prompt), install the recovery context so a
    // pool crash mid-call can be recovered, then run the stdio JSON-RPC loop.
    // fd 1 was already re-homed above, so pools respawned by recovery also
    // inherit the safe (stderr-aliased) fd 1.
    if config.mcp_flag {
        let all_indices: Vec<usize> = (0..manifest.pools.len()).collect();
        if let Err(e) = process::start_daemons(&mut sockets, &all_indices) {
            process::exit_after_start_failure(&e);
        }
        process::install_recovery_context(
            sockets.clone(),
            manifest.pools.clone(),
            tmpdir.clone(),
            shm_basename.clone(),
        );
        // `--http-port` selects the Streamable-HTTP transport (remote/shared
        // serving); otherwise the stdio JSON-RPC loop. Both wrap the same
        // message core, tool shapes, and daemon_dispatch backend.
        if let Some(port) = config.http_port {
            let host = config
                .mcp_http_host
                .clone()
                .unwrap_or_else(|| "127.0.0.1".to_string());
            mcp::serve_http(
                &mut sockets,
                &shm_basename,
                &payload,
                &manifest,
                &host,
                config.mcp_auth_token.clone(),
                config.mcp_allow_no_auth,
                port as u16,
            );
            // serve_http never returns.
        }
        let protocol_fd = mcp_protocol_fd
            .expect("mcp mode always re-homes stdout and sets the protocol fd");
        mcp::serve(
            &mut sockets,
            &shm_basename,
            &payload,
            &manifest,
            protocol_fd,
            mcp_protocol_in.expect("stdio mcp keeps its request stream"),
        );
        // mcp::serve never returns.
    }

    // Daemon mode
    if config.daemon_flag {
        if config.mcp_auth_token.as_ref().is_some_and(|t| t.contains('\0')) {
            eprintln!("Error: the auth token contains a NUL byte");
            process::clean_exit(1);
        }
        if config.http_port.is_some() {
            let host = config.mcp_http_host.as_deref().unwrap_or("127.0.0.1");
            if let Err(e) = daemon_http_address(host) {
                eprintln!("Error: {e}");
                process::clean_exit(1);
            }
            // NET-1
            if mcp::open_bind_refused(host, config.mcp_auth_token.is_some(), config.mcp_allow_no_auth) {
                eprintln!(
                    "morloc-daemon: refusing to serve HTTP on {host} with no auth token (bind is not \
                     loopback). Set --auth-token / MORLOC_MCP_TOKEN, or pass --allow-no-auth to override."
                );
                process::clean_exit(1);
            }
            if config.mcp_auth_token.is_none() && !mcp::is_loopback(host) {
                eprintln!(
                    "morloc-daemon: no auth token set. Every caller that can reach {host} can call every \
                     exported function. Set MORLOC_MCP_TOKEN to require a bearer token."
                );
            }
        }
        let all_indices: Vec<usize> = (0..manifest.pools.len()).collect();
        if let Err(e) = process::start_daemons(&mut sockets, &all_indices) {
            process::exit_after_start_failure(&e);
        }

        // Install the recovery context so the pool_check_fn callback can
        // rebuild syscmds with a fresh basename and respawn pools after a
        // pool crash. Done before daemon_run so the callback (invoked from
        // the daemon's main loop) sees a populated context.
        process::install_recovery_context(
            sockets.clone(),
            manifest.pools.clone(),
            tmpdir.clone(),
            shm_basename.clone(),
        );

        // Build DaemonConfig and call daemon_run in libmorloc.so
        run_daemon(&config, &mut sockets, &shm_basename, &payload);
        // DAEMON-6: stdio server threads may still be copying into shared memory.
        process::exit_leaving_threads(daemon_exit_code());
    }

    // Normal CLI mode
    if config.packet_path.is_none() {
        if let dispatch::ChildMode::Replay { cmd, inputs } = config.child.clone() {
            // One action on a staged output: the inputs are packet files,
            // in the entry's argument order.
            let idx = manifest.command_index(&cmd).unwrap_or_else(|| {
                eprintln!("Error: no internal command `{}`", cmd);
                process::clean_exit(1);
            });
            let term = manifest.commands.iter()
                .flat_map(|c| c.terminals.iter())
                .find(|t| t.replay.as_deref() == Some(cmd.as_str()));
            if let Some(t) = term.filter(|t| t.render) {
                set_render_output(&mut config, t.kind);
            } else {
                apply_value_form(&mut config, &manifest.commands[idx], &manifest.commands[idx], format_explicit);
            }
            apply_stream_writer(&manifest.commands[idx]);
            // FMT-10: the last input of this hidden command, which is not a
            // user interface, is the output the stage saved, read as the
            // program's own when it lies where a stage saves it; the
            // arguments before it stay data from outside.
            if let Some(Ok(saved)) = inputs.last().map(|p| std::ffi::CString::new(p.as_str())) {
                use crate::sys::mlc_trust_stage_file;
                unsafe { mlc_trust_stage_file(saved.as_ptr()) };
            }
            // Each input is a file the stage wrote, read as the manifest
            // says its argument is read (see `stageReplayArgs` in the
            // compiler), exactly as a command-line argument would be.
            let values = manifest.commands[idx].args.iter().zip(inputs).map(|(arg, input)| {
                let value = match arg {
                    manifest::Arg::Positional { checks, source, quoted, .. } => {
                        dispatch::preprocess_cli_value(input, checks, *source, *quoted, arg.schema_root().map(|r| r.tree()), &cmd)
                    }
                    _ => input,
                };
                dispatch::ArgValue::Value(value)
            }).collect();
            dispatch::dispatch_command_parsed(
                values,
                &config,
                &manifest,
                &manifest.commands[idx],
                &mut sockets,
            );
            process::clean_exit(0);
        }

        let mut parsed = parsed.expect("a command line that names a command is parsed at startup");
        parsed.values = phase2::read_arms(parsed.values);

        // Opened only once the arguments parse, so a rejected command line
        // leaves the file untouched. Call-packet mode writes its own output
        // file; a child of a multi-output run already holds the `-o` file
        // (if any) as fd 1, or was pointed elsewhere by its parent.
        if matches!(config.child, dispatch::ChildMode::None) {
            process::redirect_stdout_to(config.output_path.as_deref());
        }

        if let dispatch::ChildMode::Stage { dir, args, tee } = config.child.clone() {
            // The stage of a multi-output run: the parent command, once.
            let parent = &manifest.commands[parsed.parent_index];
            stage::init(&dir, &args, tee, &parent.name);
            // A streaming command's stream is its output: saved for the
            // actions when its type is known, and on stdout only with tee.
            if parent.terminals.iter().any(|t| t.kind.of_streaming_command()) {
                let (fd, schema) = match &parent.stream {
                    Some(stream) => {
                        let path = stage::stream_path(&dir);
                        let file = stage::create_private(&path).unwrap_or_else(|e| {
                            eprintln!("Error: {}: {}", path, e);
                            process::clean_exit(1);
                        });
                        use std::os::unix::io::IntoRawFd;
                        (file.into_raw_fd(), Some(crate::dispatch::manifest_root("the stream schema", stream.root()).clone()))
                    }
                    None => (-1, None),
                };
                stdio_server::save_stdout_stream(fd, schema);
            }
            let (idx, values) =
                parse_arg::redirect(&manifest, parsed.parent_index, parsed.values);
            apply_value_form(&mut config, &manifest.commands[idx], parent, format_explicit);
            apply_stream_writer(&manifest.commands[idx]);
            dispatch::dispatch_command_parsed(
                values,
                &config,
                &manifest,
                &manifest.commands[idx],
                &mut sockets,
            );
            process::clean_exit(0);
        }

        if parsed.staged {
            orchestrate::run(&manifest, &config, &parsed, format_explicit);
        }

        if parsed.render {
            let kind = parsed.stdout_terminal
                .map(|t| manifest.commands[parsed.parent_index].terminals[t].kind)
                .unwrap_or_default();
            set_render_output(&mut config, kind);
        }
        let (cmd_index, values) = parse_arg::redirect(&manifest, parsed.cmd_index, parsed.values);
        let cmd = &manifest.commands[cmd_index];
        if !parsed.render {
            apply_value_form(&mut config, cmd, &manifest.commands[parsed.parent_index], format_explicit);
        }
        apply_stream_writer(cmd);
        dispatch::dispatch_command_parsed(
            values,
            &config,
            &manifest,
            cmd,
            &mut sockets,
        );
    } else {
        // Call-packet mode: read a pre-built call packet from file,
        // send to the appropriate pool, write the result packet.
        // Used by SLURM workers on remote compute nodes.
        //
        // Compute-node nexuses come up cold, so every manifest-declared
        // pool has to be started here. Pool sockets live under this
        // process's own temporary directory, which is created fresh at
        // startup and inherited by nobody, so no pool of anyone else's is
        // ever reachable at these paths -- not even a parent that
        // fork-exec'd this process. Pools started here end through their
        // lifeline when this process ends.
        let to_start: Vec<usize> = (0..manifest.pools.len()).collect();
        if !to_start.is_empty() {
            if let Err(e) = process::start_daemons(&mut sockets, &to_start) {
                process::exit_after_start_failure(&format!("failed to start pools for call-packet dispatch: {e}"));
            }
        }
        run_call_packet(&config, &tmpdir);
    }

    process::clean_exit(0);
}

/// A `@render` action's output is its handler's bytes, written verbatim.
/// That output is the returned value, or for a per-batch action the stream
/// it writes; anything else the command streams keeps the run's format.
fn set_render_output(config: &mut dispatch::NexusConfig, kind: manifest::ActionKind) {
    config.output_format = dispatch::OutputFormat::Raw;
    if kind == manifest::ActionKind::Stream {
        stdio_server::set_output_format(dispatch::OutputFormat::Raw);
    }
}

/// A value whose type carries `@mime` is written as its bytes, as on every
/// other interface, unless `-f` or `-p` asks for another form.
/// `parent` is the command the user named, which `cmd` may be an action of.
fn apply_value_form(
    config: &mut dispatch::NexusConfig,
    cmd: &manifest::Command,
    parent: &manifest::Command,
    format_explicit: bool,
) {
    if !format_explicit && !config.print_flag && cmd.ret.mime.is_some() {
        set_render_output(config, manifest::ActionKind::Value);
    }
    if format_explicit && config.output_format == dispatch::OutputFormat::RawValue && stage::stdout_on() {
        let streams = cmd.stream.is_some()
            || (std::ptr::eq(cmd, parent) && parent.terminals.iter().any(|t| t.kind.of_streaming_command()));
        let streamed = streams.then(|| cmd.stream.as_ref().map_or("a stream", |s| s.type_desc.as_str()));
        let root = dispatch::manifest_root("the return schema", cmd.ret.root());
        if let Some(why) = dispatch::raw_form_refusal(root.tree(), &cmd.ret.type_desc, streamed) {
            eprintln!("Error: {}", why);
            process::clean_exit(1);
        }
    }
}

/// A stream's batches are written with its writer schema (WIRE-13),
/// whatever form the command's value takes.
fn apply_stream_writer(cmd: &manifest::Command) {
    if let Err(e) = stdio_server::set_stream_writer(cmd.stream.as_ref().and_then(|s| s.writer_schema.as_deref())) {
        eprintln!("Error: {}", e);
        process::clean_exit(1);
    }
}

use morloc_runtime_types::daemon_socket::{DaemonConfig, MorlocSocket};

/// Run the daemon event loop by calling daemon_run in libmorloc.so.
fn run_daemon(
    config: &dispatch::NexusConfig,
    sockets: &mut [process::PoolSocket],
    shm_basename: &str,
    manifest_payload: &str,
) {
    use std::ffi::{c_char, c_void, CString};
    use std::ptr;

    // daemon_run and parse_manifest signatures from libmorloc.so
    use crate::sys::{
        daemon_run, daemon_set_eval_exposure, daemon_set_eval_policy, daemon_set_http_access,
        parse_manifest,
    };

    let n_pools = sockets.len();
    let mut c_sockets: Vec<MorlocSocket> = Vec::with_capacity(n_pools);
    // Keep CStrings alive for the duration
    let mut _keepalive: Vec<Vec<CString>> = Vec::new();

    for sock in sockets.iter() {
        let lang_c = CString::new(sock.lang.as_str()).unwrap();
        let socket_c = CString::new(sock.socket_path.as_str()).unwrap();

        // Build NULL-terminated syscmd array
        let mut cmd_ptrs: Vec<*mut c_char> = Vec::new();
        let mut cmd_strs: Vec<CString> = Vec::new();
        for arg in &sock.syscmd {
            let c = CString::new(arg.to_bytes()).unwrap();
            cmd_ptrs.push(c.as_ptr() as *mut c_char);
            cmd_strs.push(c);
        }
        cmd_ptrs.push(ptr::null_mut());

        c_sockets.push(MorlocSocket {
            lang: lang_c.as_ptr() as *mut c_char,
            syscmd: cmd_ptrs.as_ptr() as *mut *mut c_char,
            socket_filename: socket_c.as_ptr() as *mut c_char,
            pid: sock.pid,
        });

        // Keep everything alive
        _keepalive.push(cmd_strs);
        _keepalive.push(vec![lang_c, socket_c]);
    }

    let unix_socket_cstr = config.unix_socket_path.as_ref()
        .map(|p| CString::new(p.as_str()).unwrap());
    let port_file_cstr = config.port_file_path.as_ref()
        .map(|p| CString::new(p.as_str()).unwrap());

    let mut daemon_config = DaemonConfig {
        unix_socket_path: unix_socket_cstr.as_ref()
            .map_or(ptr::null(), |c| c.as_ptr()),
        tcp_port: config.tcp_port.unwrap_or(-1),
        http_port: config.http_port.unwrap_or(-1),
        port_file_path: port_file_cstr.as_ref()
            .map_or(ptr::null(), |c| c.as_ptr()),
        pool_check_fn: Some(process::pool_check_and_recover_ptr()),
        pool_alive_fn: Some(process::pool_is_alive_ptr()),
        n_pools,
        eval_timeout: config.eval_timeout,
        // `-f packet` result form over the Unix socket / TCP transports,
        // with the zstd preset from `-z`. HTTP results stay JSON.
        output_packet: config.output_format == dispatch::OutputFormat::Packet,
        compression_level: config.compression_level,
        stop_pools_fn: Some(process::stop_pools_ptr()),
        emergency_exit_fn: Some(process::emergency_exit_ptr()),
    };

    // Parse manifest via the C FFI (so daemon_run gets the C-layout manifest).
    // The payload was already extracted from the wrapper script by the main flow.
    let manifest_c_str = CString::new(manifest_payload).unwrap();
    let mut errmsg: *mut c_char = ptr::null_mut();
    let c_manifest = unsafe { parse_manifest(manifest_c_str.as_ptr(), &mut errmsg) };
    if c_manifest.is_null() {
        let msg = if !errmsg.is_null() {
            let s = unsafe { std::ffi::CStr::from_ptr(errmsg) }.to_string_lossy().into_owned();
            unsafe { libc::free(errmsg as *mut c_void) };
            s
        } else {
            "unknown error".into()
        };
        eprintln!("Error: failed to parse manifest for daemon: {}", msg);
        process::clean_exit(1);
    }

    let shm_c = CString::new(shm_basename).unwrap();

    // Set the eval sandbox policy before serving so every forked `morloc eval`
    // /`--save` inherits it (the runtime global is process-wide).
    let eval_allowed_cstr = config.eval_allowed_modules.as_ref()
        .map(|s| CString::new(s.as_str()).unwrap());
    unsafe {
        daemon_set_eval_policy(
            config.eval_sandbox,
            eval_allowed_cstr.as_ref().map_or(ptr::null(), |c| c.as_ptr()),
        );
        daemon_set_eval_exposure(config.eval_enabled, config.eval_allow_no_auth);
    }
    if config.eval_enabled && !config.eval_allow_no_auth {
        let http_locked = config.http_port.is_some() && config.mcp_auth_token.is_none();
        if http_locked || config.tcp_port.is_some() {
            eprintln!(
                "morloc-daemon: eval is exposed but LOCKED on {}. {}",
                match (http_locked, config.tcp_port.is_some()) {
                    (true, true) => "HTTP and TCP",
                    (true, false) => "HTTP",
                    _ => "TCP",
                },
                morloc_runtime_types::daemon_error::EVAL_NEEDS_TOKEN
            );
        }
    }
    let http_host = config.mcp_http_host.as_deref().unwrap_or("127.0.0.1");
    let http_token = config.mcp_auth_token.as_ref().map(|t| CString::new(t.as_str()).unwrap());
    unsafe {
        daemon_set_http_access(
            daemon_http_address(http_host).unwrap_or(u32::from(std::net::Ipv4Addr::LOCALHOST)),
            http_token.as_ref().map_or(ptr::null(), |c| c.as_ptr()),
        );
    }

    let all_returned = unsafe {
        daemon_run(
            &mut daemon_config,
            c_manifest,
            c_sockets.as_mut_ptr(),
            n_pools,
            shm_c.as_ptr(),
        )
    };
    if !all_returned {
        // DAEMON-6: a request still running reads these and shared memory.
        process::exit_leaving_threads(daemon_exit_code());
    }
}

/// The internal-error status once a request panicked (DAEMON-7), so a
/// supervisor restarts the daemon; 0 otherwise.
fn daemon_exit_code() -> i32 {
    use crate::sys::morloc_daemon_worker_panicked;
    if unsafe { morloc_daemon_worker_panicked() } { morloc_runtime_types::panic::PANIC_EXIT_STATUS } else { 0 }
}

/// Run the multi-program router daemon.
fn run_router(config: &dispatch::NexusConfig) {
    use std::ffi::{c_char, c_void, CString};
    use std::ptr;

    use crate::sys::router_init_explicit;

    let exe_path = config.fdb_path.clone().unwrap_or_else(|| {
        format!("{}/exe", morloc_state())
    });
    let fdb_c = CString::new(exe_path.as_str()).unwrap();

    // What to serve is always an EXPLICIT decision -- named modules and/or the
    // eval capability. Serving nothing is an error (there is no serve-everything
    // mode, so an accidental serve never publishes whatever happens to be
    // installed). The supervisor still spawns a child per named module even when
    // only eval is exposed (its program list may be empty then).
    if config.programs.is_empty() && !config.eval_enabled {
        eprintln!(
            "Error: nothing to serve. Expose modules (--mcp/--api/--program) \
             and/or the eval capability (--eval)."
        );
        std::process::exit(1);
    }

    let mut errmsg: *mut c_char = ptr::null_mut();
    let name_cstrs: Vec<CString> = config
        .programs
        .iter()
        .map(|s| CString::new(s.as_str()).unwrap())
        .collect();
    let name_ptrs: Vec<*const c_char> = name_cstrs.iter().map(|c| c.as_ptr()).collect();
    let router = unsafe {
        router_init_explicit(fdb_c.as_ptr(), name_ptrs.as_ptr(), name_ptrs.len(), &mut errmsg)
    };
    if router.is_null() {
        let msg = if !errmsg.is_null() {
            let s = unsafe { std::ffi::CStr::from_ptr(errmsg) }.to_string_lossy().into_owned();
            unsafe { libc::free(errmsg as *mut c_void) };
            s
        } else {
            "unknown error".into()
        };
        eprintln!("Error: failed to initialize router: {}", msg);
        std::process::exit(1);
    }

    // The front-end's serve loop never returns, so shutdown is signal-driven:
    // on SIGTERM/SIGINT, propagate SIGTERM to the per-module child daemons (so
    // each cleans up its own pools + SHM) and exit promptly, instead of ignoring
    // the signal as PID 1 and being SIGKILLed after the grace period (which would
    // orphan the children and leak /dev/shm/morloc-*).
    FRONTEND_ROUTER.store(router, std::sync::atomic::Ordering::Relaxed);
    // Every signal is masked while the handler runs, so it never interrupts itself.
    unsafe {
        let mut sa: libc::sigaction = std::mem::zeroed();
        sa.sa_sigaction = frontend_shutdown_handler as *const () as usize;
        libc::sigfillset(&mut sa.sa_mask);
        libc::sigaction(libc::SIGTERM, &sa, std::ptr::null_mut());
        libc::sigaction(libc::SIGINT, &sa, std::ptr::null_mut());
    }

    // The unified front-end owns the supervisor for the process lifetime and
    // serves both adapters (MCP + API) over one HTTP listener, forwarding each
    // call to the module's child daemon. The eval capability (when exposed) is a
    // forked, sandboxed `morloc eval` inside the front-end, so no process-global
    // eval policy is set here. Never returns.
    crate::mcp::serve_frontend(router, &exe_path, config);
}

/// The live router, published for `frontend_shutdown_handler` to reach from the
/// signal context (the serve loop never returns, so there is no other handle).
static FRONTEND_ROUTER: std::sync::atomic::AtomicPtr<std::ffi::c_void> =
    std::sync::atomic::AtomicPtr::new(std::ptr::null_mut());

/// SIGTERM/SIGINT handler for the serving front-end: async-signal-safe. Tells
/// each child daemon to shut down (SIGTERM, so it sweeps its own SHM) and exits.
extern "C" fn frontend_shutdown_handler(_sig: libc::c_int) {
    // PANIC-1
    morloc_runtime_types::panic::signal_frame(|| {
        stop_frontend_children();
        unsafe { libc::_exit(0) };
    })
}

/// Async-signal-safe; does nothing outside the serving front-end.
fn stop_frontend_children() {
    use crate::sys::router_terminate_children;
    crate::mcp::FRONTEND_EVALS.stop_all();
    let r = FRONTEND_ROUTER.load(std::sync::atomic::Ordering::Relaxed);
    if !r.is_null() {
        unsafe { router_terminate_children(r) };
    }
}

/// A failed conversion between languages, which no `@try` catches, is left in a
/// remote job's output file for the caller. The file holding it is written before
/// the call runs, so that a full disk cannot hide the failure.
struct ConversionFailure {
    output: String,
    reserved: String,
}

impl ConversionFailure {
    fn reserve(output: &str) -> std::io::Result<Self> {
        use std::io::Write;
        let reserved = format!("{output}.reserved");
        let text = "a value could not be converted between languages";
        let mut f = std::fs::File::create(&reserved)?;
        f.write_all(&morloc_runtime_types::packet::make_conversion_failure_packet_bytes(text))?;
        f.sync_all()?;
        Ok(ConversionFailure { output: output.into(), reserved })
    }

    fn settle(self, failure: Option<&str>) -> std::io::Result<()> {
        let Some(text) = failure else { return std::fs::remove_file(&self.reserved) };
        let named = format!("{}.part", self.output);
        let packet = morloc_runtime_types::packet::make_conversion_failure_packet_bytes(text);
        if std::fs::write(&named, packet).and_then(|()| std::fs::rename(&named, &self.output)).is_ok() {
            return std::fs::remove_file(&self.reserved);
        }
        std::fs::rename(&self.reserved, &self.output)
    }
}

/// Run a pre-built call packet on a remote worker node (SLURM mode).
///
/// Reads a call packet from file, sends it to the local pool, and
/// writes the result back to `--output-file`. The output form is the
/// raw morloc packet: a 32-byte header plus `header.offset +
/// header.length` payload bytes. The driver-side `slurm_ffi::remote_call`
/// reads this file with `read_binary_file` and feeds the bytes back up
/// the call chain as the result of the labeled call.
fn run_call_packet(config: &dispatch::NexusConfig, tmpdir: &str) {
    use std::ffi::{c_char, c_void, CString};
    use std::ptr;
    dispatch::publish_stdout_level(config);

    use crate::sys::{
        get_morloc_data_packet_error_message, morloc_packet_size, normalize_data_packet_to_fd,
        read_binary_file, send_and_receive_over_socket,
    };

    let packet_path = config.packet_path.as_ref().unwrap();
    let socket_base = match &config.socket_base {
        Some(s) => s.clone(),
        None => {
            eprintln!("Error: --socket-base required for call-packet mode");
            process::clean_exit(1);
        }
    };
    let socket_path = format!("{}/{}", tmpdir, socket_base);

    let packet_c = CString::new(packet_path.as_str()).unwrap();
    let socket_c = CString::new(socket_path.as_str()).unwrap();
    let mut errmsg: *mut c_char = ptr::null_mut();

    // Read call packet from file
    let mut packet_size: usize = 0;
    let raw_packet = unsafe { read_binary_file(packet_c.as_ptr(), &mut packet_size, &mut errmsg) };
    if raw_packet.is_null() || !errmsg.is_null() {
        let msg = if !errmsg.is_null() {
            let s = unsafe { std::ffi::CStr::from_ptr(errmsg) }.to_string_lossy().into_owned();
            unsafe { libc::free(errmsg as *mut c_void) };
            s
        } else {
            "unknown error".into()
        };
        eprintln!("Error: failed to read call packet '{}': {}", packet_path, msg);
        process::clean_exit(1);
    }

    // If the on-disk packet was written with -z, transparently
    // decompress before validating + forwarding. decompress_packet_if_needed
    // returns Cow::Borrowed for plain packets, so the common case keeps
    // the original read_binary_file buffer with zero extra copies.
    let (call_packet, packet_size): (*mut u8, usize) = {
        let raw_slice = unsafe { std::slice::from_raw_parts(raw_packet, packet_size) };
        match morloc_runtime_types::compression::decompress_packet_if_needed(raw_slice) {
            Ok(std::borrow::Cow::Borrowed(_)) => (raw_packet, packet_size),
            Ok(std::borrow::Cow::Owned(bytes)) => {
                let buf = unsafe { libc::malloc(bytes.len()) as *mut u8 };
                if buf.is_null() {
                    unsafe { libc::free(raw_packet as *mut c_void) };
                    eprintln!("Error: malloc failed for call packet");
                    process::clean_exit(1);
                }
                unsafe {
                    std::ptr::copy_nonoverlapping(bytes.as_ptr(), buf, bytes.len());
                    libc::free(raw_packet as *mut c_void);
                }
                (buf, bytes.len())
            }
            Err(e) => {
                eprintln!(
                    "Error: failed to decompress call packet '{}': {}",
                    packet_path, e
                );
                unsafe { libc::free(raw_packet as *mut c_void) };
                process::clean_exit(1);
            }
        }
    };

    // Structural check on the bytes we just read from the shared FS. A
    // torn or corrupted call packet would otherwise propagate into the
    // pool dispatch as garbage offsets / lengths and crash the worker.
    // FMT-10: the file could have been written by anyone, so every argument
    // is rewritten to be read as data from outside; an inline one goes by a
    // file of this process's own.
    let admitted = {
        let slice = unsafe { std::slice::from_raw_parts(call_packet, packet_size) };
        let mut spill = |i: usize, arg: &[u8]| -> Result<String, morloc_runtime_types::error::MorlocError> {
            use std::io::Write;
            let path = format!("{}/call-arg-{}.pkt", tmpdir.trim_end_matches('/'), i);
            stage::create_private(&path)
                .and_then(|mut f| f.write_all(arg))
                .map_err(|e| morloc_runtime_types::error::MorlocError::Other(format!("{}: {}", path, e)))?;
            Ok(path)
        };
        let admitted = morloc_runtime_types::packet::call_as_outside(slice, &mut spill);
        unsafe { libc::free(call_packet as *mut c_void) };
        admitted.unwrap_or_else(|e| {
            eprintln!(
                "Error: call packet '{}' is malformed: {}",
                packet_path, e
            );
            process::clean_exit(1);
        })
    };

    let failure = match (config.output_format, &config.output_path) {
        (dispatch::OutputFormat::Packet, Some(path)) => match ConversionFailure::reserve(path) {
            Ok(f) => Some(f),
            Err(e) => {
                eprintln!("Error: cannot write beside '{}': {}", path, e);
                process::clean_exit(1);
            }
        },
        _ => None,
    };
    let settle = |text: Option<&str>| {
        if let Some(Err(e)) = failure.map(|f| f.settle(text)) {
            eprintln!("Error: cannot settle the output of this call: {}", e);
        }
    };

    // Send to pool and receive response
    let mut result_packet = unsafe {
        send_and_receive_over_socket(socket_c.as_ptr(), admitted.as_ptr(), &mut errmsg)
    };
    drop(admitted);
    if result_packet.is_null() || !errmsg.is_null() {
        let msg = if !errmsg.is_null() {
            let s = unsafe { std::ffi::CStr::from_ptr(errmsg) }.to_string_lossy().into_owned();
            unsafe { libc::free(errmsg as *mut c_void) };
            s
        } else {
            "unknown error".into()
        };
        eprintln!("Error: run failed: {}", msg);
        settle(None);
        process::report_dead_pools(true);
        process::clean_exit(1);
    }

    // Check for error in response
    if crate::dispatch::reply_is_pipe_closed(unsafe { std::slice::from_raw_parts(result_packet, morloc_runtime_types::packet::PKT_HEADER_SIZE) }) {
        process::exit_broken_pipe();
    }
    let run_err = unsafe { get_morloc_data_packet_error_message(result_packet, &mut errmsg) };
    if !run_err.is_null() {
        let s = unsafe { std::ffi::CStr::from_ptr(run_err) }.to_string_lossy().into_owned();
        unsafe { libc::free(run_err as *mut c_void) };
        eprintln!("Error: run failed: {}", s);
        let header = unsafe { std::slice::from_raw_parts(result_packet, morloc_runtime_types::packet::PKT_HEADER_SIZE) };
        settle(dispatch::reply_is_conversion_failure(header).then_some(s.as_str()));
        process::report_dead_pools(crate::dispatch::reply_is_peer_died(unsafe { std::slice::from_raw_parts(result_packet, morloc_runtime_types::packet::PKT_HEADER_SIZE) }));
        process::clean_exit(1);
    }

    settle(None);

    // Cross-nexus return egress: rewrite any TAG_HANDLE stream-handle
    // field in the pool's voidstar return payload to TAG_PATH so the
    // parent nexus (which doesn't share our SHM registry) can open it
    // locally. No-op for non-voidstar returns; a null out_ptr signals
    // the packet was left unchanged and we keep our existing buffer.
    {
        use crate::sys::mlc_rewrite_packet_for_persistence;
        let packet_size = unsafe { morloc_packet_size(result_packet, &mut errmsg) };
        if errmsg.is_null() && packet_size > 0 {
            let mut rewritten_ptr: *mut u8 = std::ptr::null_mut();
            let mut rewritten_len: usize = 0;
            let mut rerr: *mut c_char = std::ptr::null_mut();
            let rc = unsafe {
                mlc_rewrite_packet_for_persistence(
                    result_packet,
                    packet_size,
                    &mut rewritten_ptr,
                    &mut rewritten_len,
                    &mut rerr,
                )
            };
            if rc != 0 {
                let msg = if !rerr.is_null() {
                    let s = unsafe {
                        std::ffi::CStr::from_ptr(rerr).to_string_lossy().into_owned()
                    };
                    unsafe { libc::free(rerr as *mut c_void) };
                    s
                } else {
                    "unknown error".into()
                };
                eprintln!("Error: return-egress rewrite failed: {}", msg);
                unsafe { libc::free(result_packet as *mut c_void) };
                process::clean_exit(1);
            }
            if !rewritten_ptr.is_null() {
                unsafe { libc::free(result_packet as *mut c_void) };
                result_packet = rewritten_ptr;
            }
        }
        if !errmsg.is_null() {
            unsafe { libc::free(errmsg as *mut c_void) };
            errmsg = std::ptr::null_mut();
        }
    }

    // Write the morloc result packet to --output-file. The driver-side
    // `slurm_ffi::remote_call` (libmorloc.so) reads exactly this file
    // via `read_binary_file` and feeds the bytes back up the call
    // chain. The fd-based normalizer streams the payload straight to
    // disk when the result is large enough; for atomicity we stream
    // into a sibling temp file and rename on success.
    if config.output_format == dispatch::OutputFormat::Packet {
        if let Some(ref output_path) = config.output_path {
            let packet_size = unsafe { morloc_packet_size(result_packet, &mut errmsg) };
            if !errmsg.is_null() {
                let msg = unsafe { std::ffi::CStr::from_ptr(errmsg) }.to_string_lossy().into_owned();
                unsafe { libc::free(errmsg as *mut c_void) };
                eprintln!("Error: morloc_packet_size failed: {}", msg);
                unsafe { libc::free(result_packet as *mut c_void) };
                process::clean_exit(1);
            }

            let output_path_buf = std::path::PathBuf::from(output_path);
            let parent = output_path_buf
                .parent()
                .filter(|p| !p.as_os_str().is_empty())
                .map(std::path::Path::to_path_buf)
                .unwrap_or_else(|| std::path::PathBuf::from("."));
            let basename = output_path_buf
                .file_name()
                .map(|s| s.to_string_lossy().into_owned())
                .unwrap_or_else(|| "out".to_string());
            let tmp_path = parent.join(format!(
                ".{}.tmp.{}",
                basename,
                std::process::id()
            ));

            let tmp_file = match std::fs::File::create(&tmp_path) {
                Ok(f) => f,
                Err(e) => {
                    eprintln!(
                        "Error: failed to open temp file '{}': {}",
                        tmp_path.display(), e
                    );
                    unsafe { libc::free(result_packet as *mut c_void) };
                    process::clean_exit(1);
                }
            };
            let fd = {
                use std::os::unix::io::AsRawFd;
                tmp_file.as_raw_fd()
            };

            let mut nerr: *mut c_char = std::ptr::null_mut();
            let n = unsafe {
                normalize_data_packet_to_fd(
                    result_packet,
                    packet_size,
                    config.compression_level,
                    fd,
                    &mut nerr,
                )
            };
            // sync_all before rename so a crash between rename and
            // fsync doesn't yield a zero-length result file the
            // driver would treat as success.
            let sync_result = tmp_file.sync_all();
            drop(tmp_file);

            if n < 0 || sync_result.is_err() {
                let _ = std::fs::remove_file(&tmp_path);
                let msg = if !nerr.is_null() {
                    let s = unsafe { std::ffi::CStr::from_ptr(nerr) }.to_string_lossy().into_owned();
                    unsafe { libc::free(nerr as *mut c_void) };
                    s
                } else if let Err(e) = sync_result {
                    format!("sync_all failed: {}", e)
                } else {
                    "unknown error".into()
                };
                eprintln!("Error: packet normalization failed: {}", msg);
                unsafe { libc::free(result_packet as *mut c_void) };
                process::clean_exit(1);
            }

            if let Err(e) = std::fs::rename(&tmp_path, &output_path_buf) {
                let _ = std::fs::remove_file(&tmp_path);
                eprintln!(
                    "Error: failed to rename '{}' to '{}': {}",
                    tmp_path.display(), output_path, e
                );
                unsafe { libc::free(result_packet as *mut c_void) };
                process::clean_exit(1);
            }
        }
    }

    unsafe { libc::free(result_packet as *mut c_void) };
}

/// The daemon's HTTP listener is IPv4; its bind address in host order.
fn daemon_http_address(host: &str) -> Result<u32, String> {
    if host == "localhost" {
        return Ok(u32::from(std::net::Ipv4Addr::LOCALHOST));
    }
    host.parse::<std::net::Ipv4Addr>()
        .map(u32::from)
        .map_err(|_| format!("--http-host {host}: the daemon listens on an IPv4 address"))
}

#[cfg(test)]
mod conversion_failure_tests {
    use super::ConversionFailure;
    use crate::dispatch::reply_is_conversion_failure;

    #[test]
    fn a_failed_conversion_is_left_for_the_caller_when_its_text_cannot_be_written() {
        let dir = std::env::temp_dir().join(format!("mlc-unconverted-{}", std::process::id()));
        std::fs::create_dir(&dir).unwrap();
        let output = dir.join("result.dat").to_string_lossy().into_owned();
        let files = || std::fs::read_dir(&dir).unwrap().count();

        ConversionFailure::reserve(&output).unwrap().settle(None).unwrap();
        assert_eq!(files(), 0);

        ConversionFailure::reserve(&output).unwrap().settle(Some("too big")).unwrap();
        let reply = std::fs::read(&output).unwrap();
        assert!(reply_is_conversion_failure(&reply) && reply.ends_with(b"too big"));
        assert_eq!(files(), 1);
        std::fs::remove_file(&output).unwrap();

        std::fs::create_dir(format!("{output}.part")).unwrap();
        ConversionFailure::reserve(&output).unwrap().settle(Some("too big")).unwrap();
        assert!(reply_is_conversion_failure(&std::fs::read(&output).unwrap()));
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
