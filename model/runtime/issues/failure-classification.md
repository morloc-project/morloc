# Failure classification and waits

Runtime library errors are a bare message with no class; each binding
decides at the call site whether a failure is infrastructure
(`*_TRY_INFRA`, `PROPAGATE_INFRA_ERROR`: the worker ends) or the call's own
failure (a fail packet). An argument decoded from a file or an inline
packet is an input check (PANIC-13); one another pool built and passed by
reference is not (PANIC-14).

- **A reply wait checks the listener, not the worker.** [read] NET-5
  applies to a reply wait through the connected socket's peer, which is
  the process that listened. In a Python or R fork pool that is the
  coordinator or listener, not the worker serving the call, so a worker
  that dies while a process it forked holds the connection open still
  hangs its caller. The kernel offers no way to name the accepting
  process; the callee would have to say who it is.
- **Malformed argument exits 1, unknown command 2.** Gap in LIFE-3: is a
  malformed value a usage error? (`./prog cmd notanint` -> 1.)
- **Top-level `Err` keyed by arm name.** Gap: morloc-runtime/src/daemon_ffi/reply.rs
  `top_level_err` (its tag test), called by morloc-nexus
  dispatch.rs `die_on_top_level_err` (:1281), fails the run for any variant
  arm named `Err`, not only `Try`. Open: should only `Try`'s `Err` fail the
  run?
- **Other C++ runtime failures still throw `std::runtime_error`.** [read,
  2026-10-21] A relptr that does not resolve with a reason
  (cppmorloc.hpp:383, :397), `parse_schema_cpp`, `shmalloc_cpp` and
  `frame_init`'s `bad_alloc` throw catchable exceptions. A pool that runs
  out of shared memory ends (SHM-17); a `bad_alloc` from the C++ heap
  is still catchable.
- **Requests queued at daemon shutdown are closed unanswered.** [read,
  2026-10-21] Violates DAEMON-6 (refusals answered 503). daemon_run pops
  every queued job and `close`s it (daemon_ffi/server.rs `daemon_run`); workers stop
  popping once SHUTDOWN_REQUESTED is set (`daemon_worker_fn`). Only a popped
  request gets "Daemon shutting down." (daemon_ffi/dispatch.rs
  `dispatch_request`).
- **Rules with no answer.** [read, 2026-10-21]
  - NET-5 bounds a reply wait to an unnamed callee at 30 s; the code waits
    forever (ipc_ffi.rs:722-727 `reply_wait`), as DAEMON-6 (no call
    deadline) requires.
    Candidates: the wait ends only at end of file; or the callee names
    itself.
  - A 503 refusal's class: NET-3's busy refusal is `{"error":"too many
    connections"}` with no `status`/`class`; shutdown reuses `recovering`
    (meant for restarting a crashed pool). deploy-serving.asc:143-152 lists
    neither, nor 401/403.
  - PANIC-4 says a thread finding a poisoned lock never uses the data;
    rustmorloc fv.rs:69/113/160 (STATE-4), voidstar.rs:991/1002/1022,
    runtime-types compression.rs:739/765, shm/alloc.rs `grow`,
    stream/ahead.rs (`AheadJob.blocks`) take it by design. State the exception
    or route them through `poisoned_lock()`.
  - Which user catches may hold morloc failures: a Rust `catch_unwind`, a
    Python bare `except:`, a C++ `catch (...)` all can. A dead peer and a
    closed pipe now fail the dispatch whatever its user code caught
    (LIFE-5); other failures still need the guarantee stated.
  - [speculative] The panic hook ignores `can_unwind`: a panic in an
    `extern "C"` callback inside a runtime catch scope (e.g. Arrow
    `get_next` inside `decode`, arrow_ffi.rs:143-144) aborts unless wrapped in
    `outside_scope`; no source rule checks the wrapping.
- **Untested C++ failure sites.** [read, 2026-10-21] No test covers a
  failed `shfree_cpp`, or an unresolved result, release or Arrow pointer,
  ending the C++ pool: reaching them needs corrupted shared memory, and
  the runtime has no fault-injection hook.
- **A dead-peer reply from another thread's dispatch is generic.** [read,
  2026-10-29] LIFE-5 counts peer deaths per process but keeps the message
  per thread, so a dispatch whose call died on a worker thread (a parallel
  map, a stream producer), or a concurrent dispatch in the same pool,
  replies "a pool this call depended on ended during the call" without
  naming the pool or the cause. Keeping the last message process-wide
  needs a fork-safe slot (FORK-14).
- **SHM-17 is tested only at the exit decision.** [read, 2026-10-29] The
  unit tests call the exhaustion handler directly; nothing runs a pool out
  of space to check that the allocator reaches it and that the run and
  daemon then end every pool. A full tmpfs spills to file-backed volumes,
  so a real test needs a full disk or a fault-injection hook.
- **A reference into a skipped volume reads as lost shared memory.**
  [read, 2026-10-29] The allocator counts a volume slot it had to skip
  (SHM-12: a name left by a creator that died), so a corrupt reference into
  that slot is tagged lost shared memory (exit 71) where PANIC-14 calls it
  a defect (70). Every pool ends either way; only the report is wrong.
- **PANIC-14 in the C++, Python and R pools has no end-to-end test.**
  [read, 2026-10-29] Their by-reference flag is checked only by reading the
  code: a test needs a by-reference value with a corrupt inner reference,
  and the runtime has no fault-injection hook.
- **PANIC-14 does not yet cover every value a pool did not build.**
  [read, 2026-10-29] A failed structural check stays a catchable error, not
  the end of the pool, in: a table passed by reference (the Arrow
  validation in the Rust and Python pools); the variant-tag check that
  generated C++ and Rust read code makes (C++ throws, Rust panics as a user
  call failure); and stream frames and `@read` or `@load` results in the
  C++, Python and R pools, which only the Rust pool reads as runtime-built.
- **`@unpack` refusing by-reference bytes has no test.** [read,
  2026-10-29] `@unpack` is generated only for `@parse` commands, so a test
  needs a parser that emits a crafted by-reference header. The R check
  reads the header's source byte by position (byte 14, value 2) rather
  than from morloc.h.
- **A runtime panic inside a user generic reads as the user's in a release
  build.** [reproduced, 2026-10-30] Violates PANIC-9. The rustmorloc test
  `a_std_panic_raised_by_runtime_code_inside_a_user_generic_is_the_runtimes`
  passes under `cargo test` and fails under `cargo test --release` (exit 10,
  the user's verdict, where 11 is expected): with optimization the panic's
  location is the user's file. Pools are built in release. Repro:
  `cargo test --release --manifest-path binders/rust/rustmorloc/Cargo.toml
  --target-dir runtime/target --lib a_std_panic_raised` with
  `LD_LIBRARY_PATH=/opt/morloc/lib` (without the pool flags `test-suite/run
  rust` passes).
- **A panic located in libmorloc's own source is not attributed by path.**
  [read 2026-11-26] Gap in PANIC-9. libmorloc is built from the snapshot
  `$MORLOC_HOME/runtime.staging` (install.sh), so its panic locations name that
  directory, which no rule claims for the runtime (rustmorloc's `side_of`
  knows its own crate, runtime-types and the pool's files). Such a location
  falls to the backtrace walk, where a frame under a registered user
  directory (say `/opt/` with MORLOC_HOME=/opt/morloc) could be judged the
  user's. Fix candidates: build libmorloc with `--remap-path-prefix` to a
  fixed spelling runtime-types exports, and claim it.

- **A daemon response that fails to allocate is written through null.**
  [read 2026-11-29] Gap in daemon.md: no item says how a request is
  answered when its response cannot be allocated. dispatch_request (daemon_ffi/dispatch.rs) and fork_morloc_command
  (daemon_ffi/eval.rs) take their DaemonResponse from `calloc` without a null
  check, so an allocation failure is undefined behaviour instead of the
  refusal daemon_parse_response and router_ffi give for the same failure.
- **The daemon's busy refusal differs from its other refusals.** [read
  2026-11-29] Against NET-3. refuse_busy in daemon_ffi/server.rs answers an HTTP
  connection past the cap 503 without `Retry-After`, while the daemon's
  other 503s send `Retry-After: 1`; a remote length-prefixed connection
  past the cap is closed with no reply at all.
- **A relayed reply with an undecodable media result reports the wrong
  error and leaks.** [read 2026-11-29] Gap in daemon.md: no item covers
  validating a reply relayed from a program's daemon. In
  daemon_parse_response, a reply whose `result_b64` fails to decode is
  marked failed with the decode error, but an `error` field in the same
  reply then overwrites `resp.error`, leaking the decode-error string and
  reporting the peer's error instead.
