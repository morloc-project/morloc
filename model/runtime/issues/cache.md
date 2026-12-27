# Result cache and run logs

There is no cache spec yet; these are gaps until one is written.

- **A Python or R pool finds a sourced file by searching, not by the path
  that was hashed.** [read] The Python pool searches `_mlc_source_roots`
  (binders/py/lang.yaml:45, walked in pool.py:116-122): the program dir,
  then `.`, then `{{lib}}`; the R pool's `.morloc.source`
  (binders/r/lang.yaml:42) does the same. SRC-8 checks the absolute path recorded at build, which refuses
  the run when that file is missing; but if the recorded path is not the
  first match of the search (a build run from another directory), the pool
  can load a file that was never hashed.
- **An installed program built from outside its package directory cannot
  find its own sourced files.** [reproduced 2026-11-01 for the run from the
  parent; read for the run elsewhere] `morloc make
  --install -f prog/main.loc` run from prog's parent names a sourced
  `prog/own.py` by the dotted path `prog.own`, relative to the working
  directory, but mirrors the package into `exe/prog/` as `exe/prog/own.py`.
  The pool looks for `exe/prog/prog/own.py`, misses, and falls through to
  `./prog/own.py`: run from the parent it loads the project file rather than
  the installed copy (and SRC-8 checks the copy), and run from anywhere else
  it fails to import. Built from inside `prog/`, the paths agree
  (golden spec-src-8-3).
- **A stream handle argument is keyed by its path, not its file.** [read]
  cache.rs ~730 folds the path bytes of an `IFile`/`IStream` argument into
  the key, so a file rewritten in place at the same path returns the
  result computed from its old contents. Gap in model/runtime/cache.md:
  no item says what a handle contributes to a key (path, content hash, or
  path plus size and mtime).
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
