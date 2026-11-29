# CLAUDE.md

Guidance for Claude Code when working with this repository.

## Project Overview

Morloc is a multi-lingual typed workflow language enabling function composition
across Python, C++, and R under a unified type system.

## General Rules

See @../../../CONVENTIONS.md for the workspace-wide rules (git, bug reporting,
correctness, test-first, comments, ASCII-only). Repo-specific rules follow.

- Performance is critical
  - Morloc programs may run for days or nanoseconds
  - All between process communication must be as fast as possible (a
    cross-language round trip targets about 20 us; the floor is about 13 us,
    see model/performance/cross-language.md XL-1), and yet the processes must accommodate very large
    packets and programs that run for a very long time. 

## Checking code

Every test, check and benchmark runs through one entry point,
`test-suite/run` (`test-suite/run list` shows every suite, its cost and what
it needs). See `test-suite/CLAUDE.md`.

After making a substantial change to the Haskell code, run:

$ test-suite/run setup           # stack install + morloc init -f from this tree
$ test-suite/run unit            # unit tests: the usual check
$ test-suite/run golden/<group>  # the goldens near the change

To run the full golden suite (EXPENSIVE; only at the very end of a session):

$ test-suite/run haskell -j 6

If you make any change to the non-haskell code in binders/ or runtime/, then you MUST run

$ MORLOC_RUNTIME_DIR=$PWD/runtime morloc init -f   # what `test-suite/run setup` does

from the repo root. This rebuilds shared libraries, the nexus executable, and
language bindings. `MORLOC_RUNTIME_DIR` is required: a bare `morloc init -f`
rebuilds from the installed copy of the runtime sources, not your working tree,
so your edit is silently absent from the library under test and the change
appears to have no effect.

The Rust language binding (`binders/rust/rustmorloc`) is embedded in the
compiler like the other bindings, so an edit to it needs `test-suite/run
setup` (stack install, then init) before it reaches a Rust pool.

After changing anything under `runtime/` or the Rust binding, run:

$ test-suite/run rust            # cargo test over runtime and the Rust binding

- `test-suite/run haskell` runs unit tests and golden tests
- Golden tests are full morloc programs
  - Each golden test is in the path @test-suite/golden/<group>/<testname>
    (spec tests in @test-suite/golden/spec/<prefix>/); names are unique
  - Every test directory there is discovered and run; nothing needs registering
  - These tests produce build errors in `build.err` and runtime errors in
    `obs.err`. These outputs are VITAL to debugging errors.

If the required morloc libraries may have changed, you may run:

$ morloc install --force <remote-model-name>

## Specification

`model/` holds the spec the code is held to, in three parts that share the
format in `model/README.md`: `model/language/` (what programs mean),
`model/compiler/` (internal contracts) and `model/runtime/` (below).
`bash model/check.sh` checks the items and their test citations. A spec
test is named for its item (`spec-alias-3-1`): a case in
`test-suite/unit/Spec/<Chapter>.hs` (or another `test-suite/unit/` module,
for a compiler item), or a golden `test-suite/golden/spec/<prefix>/spec-*/`.
Before changing behavior a spec item governs, read the item; a `ruled`
item outranks the code.

## Issues

`model/runtime/issues/` is where every known issue in morloc is recorded,
so that none is lost between sessions. Record an issue there the moment you
find it, before working on it and whether or not you fix it. It replaces
loose findings files under `/work/plans`; GitHub issues remain for what the
user chooses to publish.

- Frame every issue against the model: either the code violates a named
  spec item, or the spec is incomplete (it says nothing, or something the
  user has not ruled on). Name the item, or the file whose gap it is.
- Keep entries minimal: what is wrong, the evidence level (reproduced,
  read, speculative), a reproduction or file:line, and any open design
  question. Cached state that helps the next session (a reproduction
  program, a narrowed cause, a partial ruling) belongs in the entry.
- Related issues share a file in `issues/`; `issues/LIST.md` lists every
  file with a one-line description. Add a line when you add a file.
- When an issue is solved, delete its entry completely, and delete a file
  (and its LIST.md line) once it is empty. The fix's commit and the spec
  item it now satisfies are the record; no solved or archived issues are
  kept here.
- Issue files are read by the model checks: keep them ASCII, and never
  start a heading with an item ID (`### SHM-6 ...`), which would define a
  duplicate item. Cite IDs in the text.

## Thread and memory model

`model/runtime/` holds the spec of threads, processes, locks and shared-memory
ownership. Every process-wide mutable value (lock, atomic, once-cell,
thread-local, lock field, binder or emitted static) needs a row in
`model/runtime/registry.tsv` with its fork class; a test fails until it has one, and
prints the row to fill in. It describes the system as it is; where code breaks it, the
break is listed in its deviations section. Read the relevant section before
changing that code, and change the spec in the same commit as any protocol
change.

In these files the only comments allowed are spec references:

- morloc-runtime/src: stream.rs and every file under stream/, write_behind.rs,
  handle_scan.rs, pins.rs, cache.rs, shm.rs and every file under shm/,
  shm_companion.rs, eval_arena.rs, fold.rs, fork_side.rs, crash.rs,
  daemon_ffi.rs and every file under daemon_ffi/, pool_ffi.rs, ipc_ffi.rs,
  router_ffi.rs, arrow_shm.rs, lifeline.rs, fork_policy.rs, panic_ffi.rs,
  custody.rs, par_pool.rs, cpus.rs
- morloc-runtime-types/src: recoverable_lock.rs, shm_lock.rs,
  owner_word.rs, stream_handle.rs, dispatch_guard.rs, fd.rs, panic.rs,
  wait_word.rs
- morloc-nexus/src: process.rs

The form is `// <ID>: <how this line applies it>`, with `// SAFETY: <ID>: ...`
on unsafe blocks. The ID must name a spec item; the clause after it is
optional and says only why this line is written as it is. Format, parsing
and walk code in these files is exempt until it is split out. Each file
moves to this form only once its spec sections exist; until then, do not add
new comments to it that assert behaviour.

## Haskell Coding Style
- comments explain complex code; they never assert threading or ownership
  behaviour (see Thread and memory model)
- avoid non-total functions when possible
- an unused pattern binding becomes bare `_`, never `_oldname`; if it is truly
  unused, drop the name rather than leaving it visible
- pair lists through `Morloc.Data.Zip`, not a plain `zip`: `zipSame` where the
  lengths are equal by construction, `zipPrefix` where truncation is intended

## ChangeLog

Do not edit `ChangeLog.md`, here or in any other repo, unless asked. Release
note wording and grouping are written by hand. When a change would normally
merit an entry, skip it and say so in the summary.

## Testing Conventions
- tests should be written for all new features
- tests may be unit tests or integrated golden tests
- test strategies, and justification for why they cover the new feature, should be provided

## Development Commands

```bash
# Typecheck only
morloc typecheck script.loc

# Dump intermediate representations
morloc dump script.loc

# Run specific tests (any tasty pattern; quotes and $ are passed intact)
test-suite/run -p native-morloc haskell
```

## Code Style

- Haskell (GHC 9.6.7, LTS 22.44)
- Build tool: Stack
- Module naming: `Morloc.CodeGenerator.Generate`
- Morloc syntax: Functional, ML-style
