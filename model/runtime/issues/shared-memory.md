# Shared memory and the stream registry

Changes here touch locks and ownership: model first.

- **C++ trackers on helper threads never flush.** [read] Per-thread
  trackers in the C++ pool (binders/cpp/pool.cpp, `thread_local`
  ShmTracker) are flushed at dispatch end or thread exit; a persistent
  thread that is not a dispatch worker (OpenMP, TBB, a user pool) never
  flushes, so a long-lived daemon leaks the blocks it allocates there.
  Spec gap against SHM-8 (who releases a helper thread's references).
- [speculative] The robust error-checking mutex in `RecoverableLock`
  (which the volume lock is built on) compares the owner's thread id with the caller's; two
  processes in different pid namespaces sharing a volume could match and
  get EDEADLK instead of waiting.
- [read] When FORK-15 lease staging fails, a forked child's view
  references stay counted for the rest of the run (logged, not leaked
  beyond the run). A fix would have the child release them as it exits,
  which changes the fork protocol (FORK-15): model first.
- Not a bug, recorded so it is not re-reported: arrow_shm.rs
  `release_arena` reads a freed arena if a consumer calls a root's release
  twice; each root's release is cleared after its first call, and the
  Arrow C data interface forbids calling it again.
- Open (eval arena vs call sweep): a stream opened through a stream field
  (intrinsics.rs `mlc_read_stream_field`, eval_arena.rs `record_slot_if_active`) is also recorded in the eval
  arena, which closes it at a failed `@catch` body's rollback and at the
  arena's end; other opens rely on the call sweep alone. Should every open
  be recorded, or none?

- **The block census counts only volumes this process has mapped.**
  [reproduced 2026-10-15] Gap in SHM-12 (a process uses volumes others
  made, mapping them when it needs them). `shm::live_block_stats` walks the
  volumes in this process's table, so blocks in a volume another process
  made, or one this process has not mapped since its arena was reopened,
  are not counted until an allocation maps it. The census test saw 32,770
  blocks, then 6,105,936 after two allocations mapped the rest. The leak
  behind that size is fixed (d9b97d00); the census can still undercount,
  which matters to anything reading it as the process's holdings.

- **An allocation that misses its cursor walks the volume.** [read; measured
  2026-10-15] Gap: no item bounds allocation cost. `shm/alloc.rs`
  `find_free_block_in_volume` / `scan_volume` is next-fit over block headers
  in shared memory: one cursor per volume, no free list; a free never moves
  the cursor, adjacent free blocks merge only during a scan, and a split
  whose remainder cannot hold a header resets the cursor to the volume's
  start. A miss reads every header from there (a cache line, often a page,
  each), and `find_in_published` repeats that over every published volume
  when the hinted one misses. With 160,000 small live blocks and holes, 4 KiB
  allocations averaged about 7 us against 33-190 ns otherwise. Free lists by
  size with coalescing on free would bound it; the allocator is shared across
  processes, so model first (tla/AllocWait).

- **Argument blocks outside an eval arena are never freed.** [read
  2026-10-20] Gap in SHM-15 (who releases an argument's blocks after it is
  sent). The nexus remote path (morloc-nexus dispatch.rs
  `run_remote_command`) opens no eval arena, so an argument the nexus
  reads stays allocated until the run ends; a record unrolled from flags
  or an `@many` list, which SHM-15 copies into one block before sending,
  is held twice for that time. A failed `@many` element leaves the
  elements read before it (cli.rs `parse_cli_data_argument_list`), and
  `cli_token_to_json` never frees its scratch root or the value it read.

- **SHM-15 is checked only for arguments the nexus and daemon build.**
  [read 2026-10-20] A pool sends its results and its calls to other pools
  through `make_data_packet_auto` without the check; the C++, Python, R
  and Rust writers lay a value out in one block by construction, which no
  test covers.

- **A pure command cannot `@load` a table.** [read 2026-10-20] A
  table's value is a whole Arrow block, not a slot of its schema's width,
  so the eval refuses to place it in a slot ("a table cannot be copied
  into a slot", eval_ffi.rs `take_value`, voidstar.rs `deep_copy`). A
  `@load` of an `.arrow` or `.parquet` file typed as a table in a command
  with no pool fails. No golden covers it. Gap: what a table value is
  inside the eval.

- Not a bug, recorded so it is not re-reported: an eval scope keeps every
  intermediate until it ends (SHM-14; eval_ffi.rs `take_value`), but the
  nexus never evaluates a loop. A recursive function compiles to a pool
  command (checked 2026-10-20: a pure recursive `@next` drain built as
  `"type":"remote"`), so a scope's memory is bounded by the program text
  times the size of each value, not by the length of a stream.
- **A view registered while another thread forks keeps its references
  for the run.** [read, 2026-10-21] Violates FORK-15. fork_policy.rs
  `prepare_fork_body` decides whether to stage a lease from
  `arrow_shm::any_views()`, a Relaxed read of VIEW_COUNT (arrow_shm.rs:
  1506), before it takes BORROWABLE. A view registered (borrow_register,
  :1510) in that gap leaves `staged == None` with `rels` non-empty: the
  child's references are taken, "could not record a forked child's view
  references" is printed, and they are never released. Reachable where
  user code forks a multithreaded process holding Arrow/NumPy views. Fix
  direction: stage speculatively and discard. tla/Lease.tla does not model
  the pre-check. Status stays `implemented` until fixed, since the Rust
  model check forbids a deviation that names tests.

- **Some header lookups in shm/ bypass `header_at`.** [read,
  2026-11-09] `shincref` and `incref_held` (shm/refs.rs) and
  `shfree_unlocked` (shm/alloc.rs) find a block header themselves; `shfree_unlocked` has no alignment,
  volume or wrap check.
- **An arena entry recorded without a generation is never released.**
  [read, 2026-11-09] SHM-14. `record` (eval_arena.rs) stores generation 0
  when the block's header cannot be read; claimed generations skip 0, so
  release reports the entry as stale and leaks the arena's reference.
- **A value holding the block magic at an interior offset forges a header.**
  [read, 2026-11-09] SHM-13. A header is recognised by its magic word
  (`header_at`, shm/refs.rs); data that happens to hold that word just before
  an interior address reads as a block there, so the check (and the
  builder's refusal of interior addresses) can accept an address no
  block begins at. Distinguishing a real header needs more than the magic
  (e.g. a check that the header lies on the block chain).
- **A late release can drop a later tracker entry for the same block.**
  [read, 2026-11-09] SHM-4. Binding trackers (C++ `_shm_tracker_release_one`,
  Python and R `shm_tracker_release_one`, rustmorloc `release_tracked`)
  release by address. A packet released after its dispatch's flush already
  gave its reference back, whose block another holder kept alive (same
  generation), passes the SHM-13 check and removes the entry the current
  dispatch holds for that block, so that reference is dropped early. A
  generation tells allocations apart, not holders; a late release needs to
  be told apart from the current entry (an entry per packet, or a dispatch
  epoch on each entry).
- **Generations restart in a volume made again under the same name.**
  [read, 2026-11-09] SHM-13. A volume's first block starts at generation
  0 whatever the volume held before (shm/volume.rs `init_volume`), so a reference
  packet that outlived a namespace recovery (DAEMON-1) checks against
  low, colliding generations. Whether any packet can outlive a recovery
  is unsettled. A seed is not a cheap fix: a merge keeps the larger
  generation without regard to wrapping, so a seeded volume can hand a
  recently used generation out again after a few claims.
- **A SLURM worker's result block is never released.** [read, 2026-11-09]
  SHM-4. The worker's return-egress rewrite (morloc-nexus main.rs:1259-1305)
  frees the pool's reply and sends an inline copy, without releasing the
  block the pool donated with it; only the process's exit cleans it up.
- **Persisting a stream-bearing value by reference copies it whole.**
  [read, 2026-11-09] Cost. To rewrite handles to paths, a reference
  packet whose type can hold a stream field is flattened in portable form
  into an inline packet in memory (handle_scan.rs
  `rewrite_data_packet_for_persistence`) and copied once more by its C
  wrapper, about three times the value at peak counting the block,
  where a value without stream fields streams to its file. A portable
  flatten during the streamed write would bound it.
- **Every resolve into a large volume takes the runtime's slow path.**
  [read, 2026-11-10] Cost. SHM-18 publishes a large volume with no size
  so that a resolve is bounded by the block's committed bytes, which the
  inline table cannot know; so a C, C++, Python or R pool reading a large
  value with many nested relptrs (a big list of strings) makes one FFI
  call per relptr. A per-process cached bound was tried and dropped: the
  owner's removals and other processes' releases leave it stale. Bounding
  inline by the block, safely, needs a bound that only the holder's
  reference keeps valid.

- **A release that lands after its block was claimed again is invisible.**
  [read, 2026-11-13] SHM-19 ends the process on a release that finds its
  block free, but a stale release that arrives after the block was claimed
  again drops the new holder's reference and nothing notices. The
  generation (SHM-13) and the count are separate words, so no release can
  check both atomically; eval_arena.rs `release_entry` checks the
  generation and then releases, and the block can change hands between.
  Option: count and generation in one 64-bit word, decremented together
  (a block-header change: rides the cycle's ABI bump); u16 generations
  wrap, so it is a detector, not a guarantee.
- **`free_rel` drops a reference that does not resolve.** [read,
  2026-11-13] stream/write.rs `free_rel` ignores a `rel2abs` failure. That is
  right for a namespace a recovery discarded (SHM-10) and wrong for a
  corrupt reference, which should end the process as SHM-19 does; the two
  are not told apart.
- **A borrowed packet release still returns the packet's SHM block.**
  [read, 2026-11-23] The borrowed form keeps a packet's malloc'd bytes for
  a closure that captured the packet, but still gives back the shared
  memory block it points into (binders/cpp/pool.cpp:266-271, rustmorloc
  lib.rs:926-931), so the closure would read a freed block. STATE-3 gives
  such a packet the enclosing call's lifetime: keep the bytes and the
  tracker entry until the dispatch-end flush. Reachable only when a closure
  manifold captures a let-bound packet in serial form (Imperative.hs
  capturedPackets); no program reaching that was found (8 shapes tried).
- **An owner's `shclose` unlinks every possible volume name.** [read
  2026-11-28] Against SHM-12's bound. `shclose_locked` (shm/volume.rs)
  unpublishes every volume before `retire_names`, so
  `remove_program_volumes` (shm/volume.rs), with no fallback dir, cannot read
  the primary's `next_index` through `published_header` and walks to
  `MAX_VOLUME_NUMBER - 1`: 32767 `shm_unlink` calls per owner close. Only
  the `shretire`/atexit path uses the bound.
- **A volume whose init fails is left mapped and named.** [read
  2026-11-28] `create_and_register` (shm/volume.rs) returns
  `init_volume`'s error with `?` without unmapping or unlinking, so
  `shinit(name, size < 16)` leaves a mapping and an uninitialised
  /dev/shm object no owner removes, and a later `shinit` reports "not
  initialised". `grow_large` (shm/large.rs) cleans up the same case.
- **The fallback dir and basename are truncated silently.** [read
  2026-11-28] `set_cstr` (shm/table.rs) cuts at 127 bytes. A cut inside
  a UTF-8 character makes `get_cstr` return "" (disabling the fallback);
  a cut basename makes `volume_name(shm_basename, 1)` and later
  `get_common_basename()` names disagree. Reachable through the C ABI
  `shm_set_fallback_dir` / `shinit` (ffi.rs:102, :696).
- **The C and Rust resolvers disagree on an empty region.** [read
  2026-11-28] Gap in shm.md: no item says the two agree. morloc.h `resolve_region`
  (:1356-1359) accepts `off <= data_size` with extent 0; shm/resolve.rs
  `region_fits` requires `offset < size`. For a large volume
  (published size 0) C returns the data base for `off 0, extent 0`, which
  `large_region` refuses. Nothing is read through it.
- **A companion name may be freed under the nexus's signal handler.**
  [speculative 2026-11-28] `deregister_companion` (shm_companion.rs
  ~281-301) frees the CString right after its CAS, while the nexus's exit
  handler (morloc-nexus process.rs ~695-700) may have loaded that pointer
  and be inside `shm_unlink(p)`. Leaking on deregister, as
  `SHM_BASENAME_PREFIX` does (process.rs ~490), closes it.

- **General growth takes from a large volume it opens by name.** [read,
  2026-11-29] SHM-18 (general volumes neither serve nor size themselves by
  large ones). In shm/alloc.rs `find_free_block`, the take passed to `grow`
  runs `find_free_block_in_volume` on whatever volume `grow`
  opened at the next number, with no `is_large` guard, so a large volume
  another creator left uncounted is scanned as a general one. The scan
  finds no block header at the data start and returns nothing, but it
  takes the volume's lock and relies on the first page reading as zero.

- **NamespaceGrow orders the count before initialisation; the code does
  not.** [read, 2026-11-29] Spec gap between SHM-12 and
  tla/NamespaceGrow.tla: the model bumps the next number as soon as the
  create succeeds and initialises afterwards; shm/alloc.rs `grow` bumps only
  after `create_and_register` has initialised the volume. The model's
  bump_after_init bug variant also creates over existing names, which the
  code never does, so the code's order is not that bug; the model should
  model the code's order, or the spec should rule which is required.
- **A transient shm_open failure lets two creators claim one name.**
  [read 2026-11-29] Against the single-creator rule of `create_segment`
  (shm/segment.rs). On any non-EEXIST error (EMFILE, ENFILE) `make_segment`
  falls back to a file segment that claims the name only in the fallback
  directory; another process can then create the tmpfs object of the same
  name, and readers attach to the tmpfs one. Numbered volumes are covered
  by the growth lock; companion segments (shm_companion.rs) are not.
- **A `@many` argument holds a scratch block per element.** [read,
  2026-12-07] SHM-7: `parse_cli_data_argument_list` (morloc-runtime
  cli.rs ~3020) reads each element into a fresh `shcalloc` block, copies
  its top-level bytes into the list, and never frees the block, so a
  list of n elements keeps n blocks until the process or its arena ends.
  The same shape leaked in `cli_token_to_json`, fixed by a scope that
  rolls the thread's arena back (`ScratchScope`).
