# Flaky tests

- **A Nat decision property failed once.** [reproduced once, 2026-12-08]
  Possibly violates DIM-7. NatDecideTests.hs `prop_int_holds_sound`
  ("with Int variables, a holds verdict is satisfied") failed in one
  `test-suite/run unit` run; its counterexample and seed were not kept.
  Five reruns and one run of 20000 cases passed. Either the decision
  procedure answers holds for an unsatisfied constraint on rare inputs, or
  the property's generator or evaluator is wrong there. Next step: run it
  with a large `--quickcheck-tests` and varying `--quickcheck-replay`
  seeds until it fails, and keep the shrunk counterexample.
- **A closed pipe reader's fd is reused by another test.** [reproduced once,
  2026-12-08; read] packet_ffi.rs `a_closed_reader_is_reported_without_an_error_message`
  closes the pipe's read end and expects the next write to report
  `PACKET_TO_FD_PIPE_CLOSED`. In the parallel `cargo test` run another
  thread can be given the same fd number in between, so the write
  succeeds (assert at packet_ffi.rs:2123). Five isolated runs passed. The
  test needs a check that does not depend on fd numbers staying free, or
  serialization with the fd-opening tests.
- **Sweeper test spawn fails.** [reproduced once, 1 in ~7 runs] Spec gap:
  no item covers spawning a process group. `cargo test --workspace` on
  2026-10-10 failed
  `process::tests::the_sweeper_waits_for_a_group_to_end_then_sweeps_its_dead_run`
  at the `.unwrap()` on `Spawn::run` in its helper `start_group`
  (morloc-nexus/src/process.rs:2235); five isolated reruns and one workspace rerun passed. The
  error value was not captured; cause unknown.
- **Reader slot test fails under the gate.** [reproduced once] Against
  SLOT-9. The full gate on 2026-10-11 failed
  `stream::tests::a_readers_slot_for_a_stream_another_process_closed_is_released`
  (morloc-runtime/src/stream/tests.rs, the final `assert!` of the forked child's
  result). 40 isolated runs and 4 full `cargo test -p morloc-runtime --lib`
  runs passed. The child's diagnostic line ("slot before ..., released ...,
  references held ...") is not kept by the gate's filter, so which of the
  three conditions failed is unknown; a rerun should keep the full test
  output.
- **A test process aborts on a thread-local destructor.** [reproduced
  2026-11-22 and 2026-11-23, both `cargo test --workspace` runs] Against
  PANIC-1. The morloc-runtime lib run prints `fatal runtime error: thread
  local panicked on drop, aborting` right after the `lifeline::tests`
  lines; no test fails, so the process is likely a forked or re-executed
  child. Which test, and which thread-local, is unknown; a run with
  `--test-threads=1` would place it.
- **The integration suite deletes every morloc run's resources on the
  machine.** [reproduced 2026-10-14] Gap: no item says what a test may
  remove. `cleanupMorlocResources`
  (test-suite/integration/Morloc/Test/Common.hs:456) runs `rm -f
  /dev/shm/mlc-*` and `rm -rf /tmp/morloc.*` at the start of each stress
  and shm test. The suite defaults to one thread for this reason, but a
  bare `stack test` given `--ta '-j 6'` passes it to both test suites
  and overrides that: the stress groups delete each other's live pool
  directories, every group reports leaks, and a `cpp-py` nexus (`run ...
  foo 2`) sleeps forever with its pools alive and idle. The same deletion
  hits any morloc program the user runs during the suite. Scope the
  cleanup and the counts to the test's own run (its pids or workDir).
  Seen again 2026-12-11 [read, timing]: a bare `stack build` runs both
  test suites (stack.yaml `test: true`); its integration SHM group ran
  while a `test-suite/run haskell` golden run reached
  types/vector-comprehensive, whose nexus failed in shinit with "cannot
  record shared-memory object ... at '/tmp/morloc.XXXXXX/...shm': No such
  file or directory". The nexus's own startup sweep (process.rs
  cleanup_stale_shm, DAEMON-13) removes a run dir only when its owner
  record names a dead process, and reading found no other deleter.
- **A nexus whose run directory is deleted waits forever.** [observed
  twice, under the deletion above] The nexus sat in `hrtimer_nanosleep`
  for 55 and 22 minutes while its Python pools polled. The second time it
  woke about 470 times a second, which fits only the 2 ms connect retry in
  `wait_for_daemon` (process.rs): the pool had bound its socket, the file
  was deleted before the nexus connected, and the pool lives. LIFE-2 gives
  that wait no limit, since a pool may load slowly. Fix direction: end it
  with an error when the socket's directory no longer exists.
- **Two unit suites at once break each other.** [reproduced, 3 copies in
  parallel] The Haskell unit tests use fixed paths,
  `/tmp/morloc-package-tests-remotes` (PackageTests.hs) and
  `/tmp/morloc-cargolock-concurrent` (RustPoolBuildTests.hs), so a second
  run deletes the first one's repositories: `spec-pkg-*` fail in `git
  clone`. Fix direction: a fresh temporary directory for each run.
- **Block-count tests see another test's frees.** [reproduced, ~1 in 20
  full lib runs] Spec gap: no item says which threads may touch the shared
  test arena outside a guard.
  `stream::tests::a_value_handed_to_a_pool_is_one_block` ("46 live blocks
  -> 45 over 8 calls") and
  `stream::tests::a_failed_publish_frees_the_blocks_the_slot_never_took`
  count live blocks process-wide under the exclusive guard while a
  custodian thread of an earlier test was still freeing (seen: a
  `morloc-custody` thread in `free_uncounted` while another test held the
  guard). Releasing an exclusive guard now waits for every stream writer
  to finish, which should end this; not yet confirmed over enough runs.
- **A forked test child blocks on a lock held at fork.** [reproduced
  2026-10-15, about 1 in 40 full lib runs] Against FORK-11 (a recorded
  deviation). A child of `exits_cleanly_in_a_forked_child` runs until its
  5 s alarm (exit 114), e.g.
  `stream::channel_tests::a_settled_channel_leaves_no_reference_counted_to_its_process`.
  The child is forked from a process with dozens of test threads; a std
  lock one of them holds at that instant stays held in the child. Which
  lock is not yet known (the environment lock is ruled out:
  `set_test_env` refuses to run with other threads).
- **A full lib run hung.** [observed once, 2026-10-15; none in about 80
  clean runs since, 55 under gdb] `cargo test -p morloc-runtime --lib` ran
  24 min (normally 85 s); 11 `stream::tests::*` threads, three
  `stream::channel*` threads, write-behind and custodian threads sat in
  futex waits. The `ipc_ffi::reuse_*` and `arrow_ipc_reade*` threads in
  socket reads were listener threads of finished tests, not stuck tests.
  Unconfirmed guess: a channel test holding the exclusive guard waits
  forever. gdb cannot attach in the container (no CAP_SYS_PTRACE); run the
  test binary as gdb's inferior and interrupt it to see every stack.
- **Bare-forked test children hold other tests' descriptors.** [read,
  one failure reproduced 2026-10-15] Spec gap: FORK-3 covers exec, not a
  fork without one. Tests fork without exec (`exits_cleanly_in_a_forked_child`,
  fork_pool coordinators and workers, `as_pid_one`), and the child gets
  every descriptor the test process holds at that instant, close-on-exec
  or not: other tests' listeners, pipes and socket ends. A test that waits
  for end of file or for a refused connection then waits on a copy held by
  an unrelated child. Seen once: the router refusal test's dropped listener
  still accepted (fixed in d9b97d00 by binding a socket that never listens).
  Other tests that rely on a close being seen are exposed the same way;
  none is known to fail. A child could close every descriptor it was not
  handed (`close_range` with a keep-list) right after the fork.
- **Reuse tests leave their listener threads running.** [read]
  morloc-runtime/src/ipc_ffi.rs `reuse_tests::callee` spawns an accept
  loop on `listener.incoming()` that never ends; every reuse test leaves
  one blocked thread (and its socket) for the rest of the run. Harmless so
  far, but they were mistaken for stuck tests in a hang's thread list.

- **`compaction_gives_the_same_bytes_whichever_side_moves` fails
  intermittently.** [reproduced once, 2026-11-08, b55a76cd9 plus uncommitted
  UTF-8 work] In a full `cargo test --workspace`, write_behind.rs:424
  panicked with `Shm("Failed to find absptr 0x7f9db8d80110 in shared
  memory")`. It passed alone and in the next full run. Likely another
  test's registry teardown or volume reset racing it; unconfirmed.
- **A typechecker timing test times out under a parallel run.**
  [reproduced 2026-10-14 and 2026-11-20] The unit test "long non-tuple composition
  chain stays linear" hit its 1 s timeout in a full `-j 6` suite run
  (1.03 s); alone it takes 0.14 s, three runs of three. A wall-clock bound
  in a suite that runs beside builds measures load as much as growth; a
  step count, or a ratio between two sizes, would not.
- **Complexity timing tests time out under load.** [reproduced,
  2026-11-23] At `-j 6` under load 15, three wall-clock tests in the
  Complexity group timed out (1 s and 10 s budgets, and the deep
  singly-used-parameter chain at k=4000, then at 20 s). Each passes alone.
  Same cause as the entry above: a wall-clock bound measures load.
  Again 2026-12-13 in a plain `test-suite/run unit`: "long non-tuple
  composition chain stays linear" (1 s) and "many uses of a shared
  constructor name stay linear" (3 s) timed out; alone they take 0.9 s and
  2.7 s, so even unloaded they sit at 90% of their budgets.
- **A panic in a bare-forked test child is not caught.** [read
  2026-11-29] These children run test code with no `catch_unwind`:
  stream_bench.rs `in_child`, par_pool.rs ~966, ~1143, ~1344 and
  arrow_shm.rs ~2092, ipc_ffi.rs `connecting_child`. A panic unwinds into libtest in a child without its
  runner thread, and drops the parent's values it copied, a TempDir among
  them, which removes the parent's directory.
- **A test override toggled by hand leaks on a panic.** [read 2026-11-29]
  shm/poison_tests.rs `poison_tests` sets `set_poison_on_free(true)` and clears it by
  hand; a failing assertion between the two leaves poisoning on for later
  tests in the process.
- **The stdio sink a test installs stays for the process.** [read
  2026-11-28] `custody::set_stdio_sink` is first-set-wins (custody.rs:625);
  eight write-behind stdout tests install `recording_sink` (stream/write_behind_tests.rs), so any other stdio test sees the recording sink or the
  test-socket path depending on test order. No failure known.
- [observed once, 2026-12-07] `test-suite/run unit` run right after
  `test-suite/run setup` (chained in one command) reported "failed: unit";
  its output was not kept, and four later runs passed. Cause unknown. Keep
  the output if it recurs.

- **"init empties the shared caches only when its settings changed" fails
  intermittently.** [reproduced twice, 2026-12-26 and 2026-12-27; cause
  speculative] Failed in two full unit runs ("emptied for nothing",
  RustPoolBuildTests.hs:328): two calls of `recordSettings` in a row saw
  different settings. Reruns, alone and in full, passed. PackageTests.hs:60-63
  calls `setEnv` meanwhile, but only on `GIT_` names, which are not compared,
  and 200 reads of the environment beside 18000 `setEnv` calls lost nothing.
  Other suspect: `findTools` (ProgramBuilder/RustCache.hs) takes a compiler
  that could not be run as one with an empty version, so one failure to start
  `rustc` or `cc` reads as a changed setting; in an init that would silently
  empty the cache and record the empty version. Next step: make that failure
  an error that names the program, and have the test print both records when
  they differ.
