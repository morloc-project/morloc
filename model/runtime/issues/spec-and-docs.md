# Runtime spec text and manual drift

Runtime items whose text, cited tests or manual pages no longer match the
code. Found by the 2026-10-21 audit [read unless marked].

- **SHM-6 does not say who zeroes a new block under poison.** Under
  MORLOC_SHM_POISON=1 a released block holds 0xDB; shcalloc relies on a new
  block reading zero (shm/alloc.rs `shcalloc`), which holds because
  shmalloc_unlocked (shm/alloc.rs) zeroes when poisoning. The rule states
  only the release side. Its test zeroes the freed block itself before checking that a new
  block reads zero, so that half proves nothing.
- **Cited tests that do not test their rule.** SHM-1 cites
  `threads_allocating_together_never_share_a_block`, which never reads a
  count; `a_donated_reference_survives_the_sender_release`
  (packet_ffi.rs:2396) asserts a count of 1 after shmalloc. STATE-3 cites
  golden placement-representability, whose `rustCaptured` calls the
  capturing closure once on one thread. FORK-7 cites
  `a_fork_from_a_thread_holding_a_reset_lock_aborts`, a FORK-8 test
  (FORK-7's other two tests cover it).
- **FORK-9 does not cover once primitives in the binders.** cppmorloc.cpp
  `frame_init` uses `pthread_once(&frames_key_once_, ...)`; a child forked
  by user code while another thread is inside `frames_key_make` waits
  forever at its first frame (`arm_jobs_key_once_` is the same). The window is one `pthread_key_create`.
  FORK-11 covers only std stream/env locks.
- **More cited tests that miss their rule.** [read, 2026-10-21] NET-3:
  `every_header_constant_matches_its_rust_value` and
  `a_reply_is_refused_before_it_is_built_only_when_its_payload_is_past_the_frame`
  test other rules. PANIC-10: the cited test asserts only that REPLY is
  restored, not that the built packet is freed. SLOT-16: no test of a pool
  finishing stdio streams before replying. SLOT-24: cited tests check
  frame cutting, not that a block outlives a running job. DAEMON-14: the
  tests miss the swallowed-infra case (failure-classification.md).
  `a_request_trickling_in_ends_at_its_deadline` (NET-2) is defined in both
  morloc-runtime-types net_limits.rs:91 and mcp.rs, so deleting one leaves the citation green.
- **README's model list is incomplete.** runtime/README.md lists 10 TLA
  models; items also cite RunSweep, DaemonShutdown, CrossingConn,
  ForkPool, PanicExit, SlotSeqlock, LocalSweep, QueueHandoff,
  SlotRelease, ChannelWait, QueueWake, AheadJob.
- **Two registry rows classed `startup` are written after threads may
  exist.** [read 2026-11-28] Against STATE-1 (state.md: `startup` is set
  once before threads start). `shm_companion.rs::-::MORLOC_COMPANION_NAMES`
  is CAS-written whenever a companion opens or closes, lazily (INIT-2);
  `shm_stats.rs::-::COUNTERS` is stored by `shm_stats::init` inside
  `shinit` (shm_stats.rs:59). `lazy` or `counter` looks right.
- **stdlib-experimental `save` calls a function the Python binder lacks.**
  [read, 2026-11-28] lib/stdlib-experimental/runtime-py/runtime.py:89
  `morloc_rt_save` calls `_m.mlc_save`; pymorloc exports only
  `mlc_save_voidstar` and `mlc_save_json`, so `save` fails at run time.
  Its docstring (runtime/main.loc:108) names a format the runtime no
  longer has. Either `save` goes or it becomes
  `saveVoidstar`.
