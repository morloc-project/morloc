# Result cache and run logs

There is no cache spec yet; these are gaps until one is written.

- **Unverified 64-bit keys.** [read] Neither key nor data hash is checked on
  a hit; a data-hash collision skips the write (cache.rs:559-563); an empty
  pool hash is 0, so programs sharing a label share keys (cache.rs:109-118).
- **Padding hashed.** [read] cache.rs ~800, ~817 hash all `width` bytes;
  padding is not zero (shared-memory.md). Spurious misses, never wrong hits.
- **Absolute path in the key file.** [read] A cache shared under another
  mount path (Docker, SLURM) misses or reads another cache's file.
- **Nested program writes the outer summary.json.** [reproduced] A program
  run from a pool inherits `MORLOC_SUMMARY` / `_MORLOC_RUN_DIR`;
  morloc-nexus/src/orchestrate.rs:360 strips them only for replay children.
- [read] morloc-nexus/src/main.rs:455-457: relative `--log-dir` stays relative
  for nested programs.
- [observed] Violates NET-4: cache dir and log run dirs are 0755, and
  `.morloc-debug` lands in the CWD.
- [observed] Benchmark records count cache hits as calls.
- [read] Dead hit/miss counters with a false comment (cache.rs:209-253);
  `start.json` described in run.rs:20-21, never written (golden
  `workdir-basics` skipped).
- [read, 2026-12-07] Gap: no spec item governs how a cached value's
  content file (`<cache_base>/data/<hash>.dat`) is named. The code names it
  by the value's hash (INTR-8) seeded into a hash of the root's hint-free
  text (cache.rs `morloc_cache_store`), so values of two types that hash
  alike keep separate files (test
  equal_hashes_of_two_types_keep_their_own_cache_entries); nothing says
  that is required, or whether one type's text spelled two ways may share
  a file.
- **An unwritable `--log-dir` or `--summary` is ignored in silence.**
  [reproduced, 2026-12-26] `./main --log-dir /proc/x --summary /proc/y f 1`
  prints the result and exits 0 with no warning; a wrapper that waits for
  the summary file waits forever. run.rs `write_summary_json` drops the
  write error. No spec item covers it.
- **An empty `NO_COLOR` turns color off.** [reproduced, 2026-12-26]
  Violates ENV-3 (an empty value is an unset one). log.rs:46 tests
  `var_os("NO_COLOR").is_none()`.
