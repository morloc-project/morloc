# Process lifecycle (LIFE)

How a run starts its pools, decides they are ready, and reports its exit
status.

### LIFE-1 A pool is started with three trailing arguments
Status: draft

The manifest's `exec` command, then the socket path, the run directory and
the shared-memory base name. Environment adds `_MORLOC_POOL_HASH` and
`_MORLOC_LIFELINE`. Standard streams are inherited unchanged.

### LIFE-2 A pool is ready when it answers a ping
Status: implemented
Checked by: a_pool_is_seen_ready_as_soon_as_it_answers, a_pool_that_dies_while_starting_is_reported_at_once

The nexus connects to the pool's socket, retrying every few milliseconds
while it does not yet exist, sends one ping and waits on that connection
for the answer. The pool is ready the moment it answers. The wait ends
early, with an error, when the pool's process exits or shutdown is
requested; it has no other limit (DAEMON-6), since a pool may spend long
loading its libraries. A probe the pool closes unanswered is sent again.

### LIFE-3 Exit status of a one-shot run
Status: draft

0 success; 1 call failure (user error, pool death, unreadable argument,
runtime error); 2 usage error (unknown command or option); 70 panic only
(PANIC); 128+N signal N; 141 broken stdout pipe. A pool exits 71 when
shared memory runs out (SHM-17); the run still exits 1. A pool or nexus
that refuses another build of morloc exits 75, and so does the run
(LIFE-6). A pool reply that reports
the closed pipe ends the run with 141 and nothing on stderr, the same as
the nexus finding the pipe closed itself, whichever comes first.
A pool reply that reports a dead peer (LIFE-5) ends the run with 1 and
its message.

### LIFE-5 A call during which a peer died reports the death, whatever user code did
Status: implemented
Checked by: golden:spec-fail-6-1, golden:cpp-catch-cannot-hold-pool-death

A pool process counts the peer deaths it sees: a call it makes whose
connection is lost before the whole reply (the connect fails, a send on a
new connection fails, the read fails), and a reply that itself reports a
dead peer. The failed call fails in the caller's language like any failed
call, so user code unwinds and may catch it, but when the count moved
while a dispatch ran, that dispatch replies with a dead-peer packet
(status 3) instead of its value (FAIL-6). A closed downstream pipe is
counted the same way and answers with the closed-pipe status (PANIC-13).
The count is per process, so another dispatch running in the same pool at
the time also reports the death.

### LIFE-4 The run directory is under /tmp with an owner record
Status: draft

`/tmp/morloc.XXXXXX` (mode 0700), owner record `pid start_time boot_id
pidns`, written by rename before anything else lands there. Fixed under
/tmp so a later run's startup sweep finds dead runs. A standalone
executable's is SOLO-4's. It is made after the command line is parsed, so
help and a refused command line make none. An argument's value is read after
that, in shared memory; a run refused for one removes the directory.

### LIFE-6 A process runs only on the build of morloc it was made with
Status: implemented
Checked by: a_process_runs_only_on_the_build_it_was_made_with, the_build_id_is_the_hash_of_the_runtime_source_wherever_it_lies, a_pool_refuses_another_build, every_binding_checks_the_build_it_was_made_with

The build id is per run: it catches an install changing under a run. A
program built by another morloc version is refused by ART-5. The id is a hash of the runtime source (the Rust workspace's
runtime, types and manifest crates, the lock file and the workspace's
`include/morloc.h`), so a build and its persisted copy agree; only Rust
sources, the Cargo files and that header count.
libmorloc reports it as `morloc_build_id()`; the runtime's install.sh
checks the nexus it built against the libmorloc it built before installing
either, and fails when the nexus refuses it. The
nexus, installed with libmorloc, refuses a libmorloc whose id differs from
its own, and passes the id to its pools as `_MORLOC_BUILD_ID`, replacing any
it inherited. A pool calls `morloc_require_build` before anything else
reaches libmorloc and refuses when the libmorloc it loaded differs from
the nexus's id; the nexus checks itself the same way first. The bindings installed beside libmorloc and loaded at run
time, pymorloc and rmorloc, record at init (`morloc-nexus --build-id`) the
id they were built against and refuse a loaded libmorloc of another.
Code compiled into a program (libcppmorloc in a C++ pool, the runtime
crates in a Rust pool) records no id. A refusing process prints "morloc
was upgraded while this program was starting; run it again" and exits 75.
A run whose pool exits 75 while starting ends with 75 and adds nothing to
the lines its refusing pools print. A daemon whose respawned pool exits 75
says that morloc was upgraded and that it must be restarted, and exits 75
rather than retrying. `morloc_require_build`'s signature never
changes. Init writes each binding, header and archive beside its
destination and renames it onto it, file by file, since the include
directory also holds module headers.

### LIFE-7 A pool keeps freed heap for reuse, and returns it once quiet
Status: draft

On glibc, unless `MORLOC_MALLOC_TUNING` is off, every pool sets mmap
threshold 32 MiB, trim threshold 64 MiB and top pad 64 MiB when it starts,
a fork-pool worker the same with `MORLOC_FORK_HEAP_PAD_BYTES` for trim and
pad; and once no call has run in the pool (in a fork pool, in the worker)
for `MORLOC_HEAP_TRIM_IDLE_MS`, it calls `malloc_trim(0)` once, until a
call runs again; 0 never trims. glibc's own `MALLOC_*_` variables still
win. A thread pool trims on the thread that accepts connections, so a call
arriving during a trim waits for it.

### LIFE-8 A run that is cut short removes what it made
Status: implemented
Checked by: golden:run-directory-removed, an_interrupt_during_the_teardown_still_removes_the_run, a_stack_overflow_is_reported_and_removes_the_run, a_panic_in_a_forked_child_leaves_the_parents_run_alone

SIGTERM, SIGINT, SIGHUP, a panic or a fatal signal in the nexus ends the
pools and removes the volumes, the run directory and the temporary files
beside the outputs, also while the normal teardown is under way: the teardown
does not go on. A second interrupt during that ends the process at once. A
fatal signal, a stack overflow on any thread included, is first reported by
name. A forked child removes nothing. SIGKILL leaves everything to the sweeps
(DAEMON-13, LIFE-4).
