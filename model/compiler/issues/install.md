# Install

The gap these share: no spec says that installing a commit from its remote
and installing a clone of it at that commit give the same result.

- **A local git repo installed without a selector copies the working
  tree.** [read, 2026-11-13] library/Morloc/Module.hs:2054
  `installLocalGitRepoIO` with `LatestDefaultBranch` runs
  `copyAllFiltered` on the source, so uncommitted and untracked files are
  installed, and the record names the snapshot or pin hash although no
  commit was fetched (Module.hs `recordedHash`); recording nothing instead
  would make every later install reinstall it.
- **The two install filters differ.** [read, 2026-11-13]
  library/Morloc/ProgramBuilder/Install.hs: `copyAllFiltered` (local
  sources) drops morloc build directories, `cleanIgnoredFiles` (after a
  clone) does not, so a committed `*-build/` directory is installed from a
  remote but not from a local copy.
- **A dependency installed during `morloc make` is always fetched over
  HTTPS.** [read, 2026-11-15] library/Morloc/Module.hs:788 `autoInstallDep`
  passes `HttpsProtocol`, so a private dependency reachable only over ssh
  fails there although `morloc install --ssh` succeeds.
- **Pins are passed only down the dependency walk.** [read, 2026-11-15]
  library/Morloc/Module.hs:1577 passes `pinMap'` to each child, so sibling
  subtrees never see each other's pins: two pins of one module to
  different hashes meet only at the coherence check, and under `--force`
  the last one visited is kept silently (speculative, not reproduced).
- **A build can read a module while `--force` replaces it.** [read,
  2026-11-19] PKG-11. Imports check the module's record and then read its
  files without a lock, so a `morloc make` running during a forced
  reinstall may read part of the old or new tree. A shared lock taken by
  the frontend for the parse would close it.
- **A setup script's effects survive a failed install.** [gap, 2026-11-19]
  PKG-11. Rollback restores the module tree, exposures and record, but not
  what a `setup` script did (pip installs, built libraries).
- **A file's lack of a header is decided by a text scan.** [read,
  2026-11-19] MOD-1. `keyFileModules` (Frontend/API.hs) treats a lone
  `module main` as anonymous only when no line starts with `module`, so a
  file that parses header-less but has such a line in a comment block is
  read as named `main`.
- **C++ library headers are searched at a path the plane never has.**
  [read, 2026-11-15] CodeGenerator/Pools/CAbi/Members/Cpp.hs
  `getHeaderPaths` tries `<state>/src/<base>/<base>`; installed modules
  live at `<state>/src/morloc/plane/<library>/<name>`.
- **Misspelled package.yaml keys are ignored.** [read, 2026-11-15] PKG-1.
  The PackageMeta parser (Namespace/State.hs) ignores unknown keys, so
  `libary: weena` installs as if no library were given and fails with
  "gives no library" rather than naming the typo; `name` is not validated
  where it is read. [read, 2026-12-04] Wider: `morloc_version` misspelled
  skips the version gate; DepSpec, ExposeSet (State.hs ~715, ~1468), the
  module yaml (ModuleConfig, Expr.hs ~1310-1349), ManifoldConfig and the
  generic instances (`rejectUnknownFields` off) ignore unknown keys too,
  while cpp-deps, tool-deps and `generated_types` use `onlyKeys`.
- **Imports and module headers are read by a second, text-based scanner.**
  [read, 2026-11-30] Module.hs stripLocComments (~1763-1775) enters comment
  mode on a line starting with `{-` without checking for `-}` on the same
  line, never sees a `{-` opened mid-line, and does not nest (the lexer
  does, Lexer.hs ~259-262). A file whose first line is `{- my library -}`
  loses every following line until the next `-}`: validateModuleNameMatches
  (~1453) then refuses the install ("no named morloc module found") and
  extractMorlocDeps (~1729) misses its imports; it also drops, without a
  word, an import name that does not parse as a module key (~1744). Module-name-to-path
  resolution is also written five times (findLocalModuleAt ~674,
  systemModulePaths ~693, bareLocalMatch ~724, extractMorlocDeps.localFile
  ~1751, findMainLocFile ~1652); they agree today.
- **A rollback's failure to restore exposed files is swallowed.** [read,
  2026-12-04] PKG-11. Module.hs (~1504) catches every exception from
  `runExpose` while restoring the old module, so headers or scripts may be
  missing with no message (the yaml branch beside it warns).
- **An unreadable program manifest counts as not stale.** [read,
  2026-12-04] SRC-8. executable/Subcommands.hs findStalePrograms (~1229)
  reads a manifest that fails to decode, or a `sources` entry of another
  shape, as no stale sources, so `install --force` skips the rebuild,
  reports success, and the program later refuses to run.
- **Include problems are dropped.** [read, 2026-12-04]
  ProgramBuilder/Install.hs copyIncludePattern (~256-290) ignores a
  literal `include:` entry that names nothing (a typo'd data file), and
  validateIncludeCoverage (~425-441) skips a sourced file outside the
  package root, which is never mirrored.
- **The reverse-dependency warning on uninstall is lost.** [read,
  2026-12-04] executable/Subcommands.hs checkReverseDeps (~1433-1465)
  swallows read and decode errors and compares a `lib/name` key against
  bare dependency names, so it never matches a library module.
