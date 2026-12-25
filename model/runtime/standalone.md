# Standalone executables (SOLO)

How a program built by `morloc compile` runs (`../language/standalone.md`,
ALONE). It is the nexus, the runtime and, when the program has Rust code, its
Rust pool, linked into one executable and run as one process.

Items of the other chapters hold here unless an item below says otherwise.
Where they say "the pool ends", read that the program ends. What concerns
several pools, a pool's process group, its socket or its start (LIFE-1,
LIFE-2, LIFE-5, LIFE-6, DAEMON) has no subject here.

### SOLO-1 A run is one process
Status: implemented

The nexus calls the Rust code directly: the call packet that a pool would
receive on its socket is passed to the pool's dispatch in the same process,
and the reply packet is returned from it. The call runs on a thread of its
own with a pool worker's stack (STATE-7) and signal stack. Threads are not
limited by this: parallel helpers (WPOOL), stream writers and threads that
user code starts run as they do in a pool.

The call is a request as a pool's is, with everything a pool does around one:
failures noted while it runs replace its reply (FMT-15, LIFE-5), a cached call
is not stored when one was noted, and what the dispatch holds is released once
the reply holds its own reference. A reply that names a shared-memory block
carries a reference (SHM-8), counted as handed on and taken on in the one
process.

A command that calls no Rust code is evaluated without a dispatch, as the
nexus evaluates a pure command.

Checked by: a_call_in_process_replies_with_a_swallowed_conversion_failure, standalone:shared-memory

### SOLO-2 Volumes have no name in any file system
Status: implemented

Volumes and companion segments are anonymous kernel files (`memfd_create`),
found by name in a table private to the process. Nothing is made in /dev/shm,
no marker is written (DAEMON-13), and
the kernel frees them when the process ends, however it ends. Relative
pointers, references and volume growth are otherwise SHM's.

Memory reserved this way stops at half of the machine's memory, or of the
smallest memory limit of the process's cgroup where that is less, as a tmpfs
stops at its size. A volume past that is a file in the run directory, removed
from it as soon as it is open, with the warning the fallback directory gives.
So data larger than memory runs as it does in a run of several processes.

A forked child of user code shares the volumes that existed at the fork.

Checked by: a_standalone_run_names_no_object, a_volume_past_the_share_of_memory_is_an_unlinked_file, standalone:shared-memory

### SOLO-3 A forked child never makes a volume
Status: implemented

A child forked by user code has its own table (SOLO-2), but the count of
volumes is in shared memory (SHM-12). A volume the child made would be
counted where its parent cannot map it, and the parent would end as one that
lost shared memory (SHM-17). So in a child an allocation that no existing
volume can hold fails there as running out of shared memory, and counts
nothing. The same holds for a companion segment and for a large volume
(SHM-18): the refusal is where every segment is made.

Checked by: a_forked_child_makes_no_volume, standalone:forked-work

### SOLO-4 The run directory is made in the first directory that can hold it
Status: implemented

The run directory (LIFE-4) is made in the first of `MORLOC_TMPDIR`, `TMPDIR`,
`/tmp` and `/dev/shm` that exists and can be written. A setting that names a
directory which cannot be used is an error naming it, not a reason to try the
next. When none can be used, the error names all that were tried. The startup
sweep of dead runs looks in the directory chosen.

Where /proc is missing, the owner record cannot tell a dead run from a live
one, and the sweep leaves every run it cannot judge.

Checked by: the_run_directory_goes_to_the_first_base_that_can_hold_it, standalone:bad-tmpdir, standalone:long-tmpdir, standalone:killed

### SOLO-5 No helper program is started
Status: implemented

No shell and no other program is started for the runtime's own purposes: there
is no group pin (DAEMON-11), no sweeper (DAEMON-13) and no teardown shell. The
stage and replay children of a command with several outputs are the executable
itself, found through /proc; without /proc such a command fails with an error
that says so.

A child is told what it is through a channel no command line can express, so
no argument a user types, and no command a program exports, is read as a
request to be one. No first argument has a meaning of its own (`--version`,
`--build-id`, `sweep-run`): the command line is read once, as the program's.

The nexus takes no signal for the end of a child and adopts no orphans, so a
program that user code starts is waited for by the user code alone. A child of
the runtime's ends itself, and removes what it made, when its parent dies.

Checked by: a_child_reads_the_line_its_parent_made, standalone:own-children, standalone:child-options, standalone:outputs

### SOLO-6 A crash in user code ends the program
Status: implemented

A panic in user Rust code is the call's failure (PANIC-6), told from a
runtime panic by PANIC-9. There is no process boundary for anything worse: a
fatal signal, an abort, a stack overflow, or user code that exits ends the
whole run. `@try` does not catch it, as it does not catch a pool's death
(FAIL-6). A stream being written is left without its final footer (SLOT-28).

- A fatal signal, a stack overflow on any thread included, is reported with a
  backtrace and ends the process with that signal.
- User code that exits, with any status, ends the run with status 1 and an
  error saying so: the command it belonged to gave no result. An `_exit` made
  directly cannot be seen, and keeps its status.
- Running out of shared memory (SHM-17) writes the size and the reason and
  ends the run with status 1, the status it gives a run of several processes.
- A defect that ends a pool (PANIC-13, PANIC-14) ends the run with status 70.

Every one of these but the direct `_exit` removes the run directory and the
temporary files beside the outputs (LIFE-8); a file named by `-o`
keeps what it held. Only a kill that cannot be caught leaves them, the run
directory to a later run's sweep (SOLO-4). A forked child that crashes or
exits removes nothing.

Checked by: what_ends_a_pool_ends_a_standalone_run_through_its_exit, standalone:segfault, standalone:overflow, standalone:exit-zero, standalone:exit-three, standalone:out-of-memory, standalone:forked-exit, standalone:interrupted, standalone:crashed-output, standalone:failed-output

### SOLO-7 The backtrace of a crash starts from the registers of the fault
Status: implemented

The C library has no backtrace function, and an unwind started in the handler
stops at the signal frame. The handler starts the unwinder from the registers
the kernel saved, and allocates nothing. Each frame is written as an offset
into the executable, which `addr2line -e` turns into a source line.

A fault in a routine of SOLO-15 leads to its caller too. The C library's other
routines carry no unwind tables, so a trace that starts in one ends there.

Checked by: standalone:trace

### SOLO-8 Memory is freed by the allocator that made it
Status: implemented

Rust values come from the executable's own allocator (mimalloc), and memory
from C's `malloc` from the C library's. They are different, so a pointer made
by one is never freed by the other, in either direction, in the runtime, the
binding or a crate.

Why: the C library's allocator holds one lock. Measured 2026-12-23, a parallel
map making small allocations took 2265 ms with it, 160 ms with mimalloc and
140 ms in the ordinary build.

Checked by: standalone:shared-memory, standalone:forked-work, standalone:outputs

### SOLO-9 The process holds one copy of the runtime
Status: draft

The nexus, the runtime and the Rust binding are built as one dependency graph,
so every process-wide value of STATE exists once. Linking a second copy of the
runtime, or the shared libmorloc, fails the build.

### SOLO-10 The line tables ship with the executable
Status: implemented

PANIC-9 needs them to tell whose a panic is, and PANIC-12 keeps them wherever
a Rust pool runs. The executable holds them in itself, compressed.

Why: measured 2026-12-23 on the program of golden rust-panic-sites, a panic
raised in the standard library for user code was the call's failure with the
tables, compressed or not, and ended the run with status 70, past `@try`,
without them. The file is 129 MB with them, 52 MB compressed, 25 MB without.

Checked by: golden:rust-panic-sites

### SOLO-11 A spawned call runs on a thread
Status: implemented

`@spawn` starts its call on a thread of its own as SOLO-1's calls run, in
place of sending it to a pool's socket. The run waits for it, or is ended by
its failure, as a run of several processes is.

Checked by: golden:multi-output-stream

### SOLO-12 A command that runs Rust code needs /proc
Status: implemented

PANIC-9 reads the executable's line tables through /proc. Without it a panic of
user code would count as the runtime's, past `@try`. So where /proc is missing
a command that calls Rust code is refused before it starts, with an error that
says so. Help and pure commands run.

A run needs no /dev. A child or a closed standard descriptor that would get
/dev/null gets the end of a pipe that nothing writes when there is none, which
reads as empty and refuses writes as a closed descriptor does. Closed standard
descriptors are filled before `main`, since Rust's startup would abort on them.

Checked by: standalone:no-proc, standalone:no-proc-help, standalone:empty-root-outputs, standalone:empty-root-closed

### SOLO-13 The cache key holds the program's identity
Status: implemented

The fingerprint a pool is told at its start (ANN-5) is taken from the manifest
in the executable. Two programs, or two builds of one, that share a cache
directory never share an entry.

Checked by: standalone:cached-one, standalone:cached-two, standalone:cached-again

### SOLO-14 The process is not a pool and not only a nexus
Status: implemented

Code that asks which kind of process it runs in gets one of three answers:
nexus, pool or standalone. What the runtime does for a pool because a pool may
end alone (SHM-17, PANIC-13, PANIC-14) ends the whole run here, by SOLO-6.

Checked by: what_ends_a_pool_ends_a_standalone_run_through_its_exit

### SOLO-15 Memory is copied and compared by the runtime's own routines
Status: implemented

`memcpy`, `memmove`, `memcmp` and `bcmp` are LLVM libc's, compiled for
baseline x86_64 and linked in place of the C library's under every `rust:lto`
setting. They are replaced together: the C library's `memmove` jumps into its
`memcpy`, so with one left the link would hold both. They carry unwind tables.
`memset` stays the C library's, which is faster from 4 KB up and slower below.

Why: the C library's `memcpy` is slow to start and its `memcmp` reads one byte
at a time. Measured 2026-12-24 on a Zen 3 laptop: a parallel map making small
allocations took 1386 ms with the C library's and 1090 ms with these, against
1069 ms under `make`; comparing 256 equal bytes took 74 ns and 10 ns. The cost
is in blocks larger than the cache: reading 200 MB as 10 MB byte vectors went
from 42 ms to 52 ms, against 68 ms under `make`.

Checked by: memcpy_copies_what_a_loop_does_and_touches_nothing_else, memmove_copies_what_a_loop_does_and_touches_nothing_else, memmove_copies_blocks_that_overlap_by_any_amount, large_blocks_are_copied, memcmp_orders_by_the_first_bytes_that_differ, standalone:linked

### SOLO-16 Rust code is built for baseline x86_64
Status: implemented

Rust code is compiled for the x86_64 baseline, under `make` and `compile`
alike, so a compiled program runs on any x86_64 processor. A function that gains from newer ones chooses by the processor it runs on, with
a fallback for the rest, once per buffer and not per element: the check takes
about 1 ns and the chosen function cannot be inlined. The routines of SOLO-15
make no such choice: the C library calls them before thread-local storage
exists.

Checked by: every_vector_width_finds_the_first_byte_outside_an_alphabet
