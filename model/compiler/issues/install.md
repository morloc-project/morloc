# Install

The gap these share: no spec says that installing a commit from its remote
and installing a clone of it at that commit give the same result.

- **A local git repo installed without a selector copies the working
  tree.** [read, 2026-11-13] library/Morloc/Module.hs:2054
  `installLocalGitRepoIO` with `LatestDefaultBranch` runs
  `copyAllFiltered` on the source, so uncommitted and untracked files are
  installed. The record gives no commit (PKG-24), but the tree still
  differs from a clone's.
- **A local install copies files .gitignore names.** [observed 2026-12-22]
  Gap beside PKG-4. `copyAllFiltered` reads only `.morlocignore`, so
  `morloc install --build ./mosm` copied 5.2 GB of ignored data into the
  plane, and the program build mirrored it again into `exe/mosm`; the
  repository tracks 680 KB. A clone would hold none of it. Open: whether
  local installs follow .gitignore.
- **The two install filters differ.** [read, 2026-11-13]
  library/Morloc/ProgramBuilder/Install.hs: `copyAllFiltered` (local
  sources) drops morloc build directories, `cleanIgnoredFiles` (after a
  clone) does not, so a committed `*-build/` directory is installed from a
  remote but not from a local copy.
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
- **A setup script's effects outside the module survive a failed
  install.** [gap, 2026-12-05] PKG-11. Rollback restores the module tree,
  its record and its exposure directories, with the headers and libraries
  a `setup` script built there, but not what the script changed elsewhere
  (a pip install into the environment).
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
- **`morloc install --build` always fails in a managed environment.**
  [reproduced by a review agent and read, 2026-12-22] The module's
  registration mark (Module.hs `registrationMark`) and a program's
  registration (Build.hs `registrationFile`) are both
  `.morloc-registration.json`. The library install writes the mark into the
  module directory, then `mirrorInstall` takes that directory as the project
  root and refuses it for holding the reserved name: the module is
  installed, its program is not. Repro: `_MORLOC_ENV` set with the hook of
  the golden build-hook-install, `morloc install --build ./hooklib`.
- **`morloc uninstall --recursive` goes on after the environment keeps a
  module.** [reproduced by a review agent and read, 2026-12-22]
  Subcommands.hs `cmdUninstall` maps `uninstallOne` over the closure,
  dependents first, whatever each returns, so when the hook refuses to
  release a dependent the module it imports is removed all the same.
- **`morloc uninstall m.x` removes module `m` without the check for
  importers.** [reproduced by a review agent and read, 2026-12-22]
  `dependentsOf` compares the name as typed with the recorded dependencies,
  while `uninstallOne` drops the submodule part.
