# Packages

- **Installed programs of two libraries may share a name.** [gap,
  2026-11-18] PKG-9. `morloc install --build` names the program after the
  module (executable/Subcommands.hs `buildInstalledModules`); nothing
  refuses a second library's program of the same name.
- **No package server.** [gap, 2026-11-18] PKG-10. The HTTP registry route
  was removed; nothing serves (library, name, hash) tarballs yet.
- **Freezes write no source column.** [gap, 2026-11-25] PKG-7. Since meco
  b6354ef a freeze writes `library/name hash`, but no source column, and
  it does not refuse a locally installed module (tooling/meco
  lib/mcfrz.rs).
- **The layout file records no plane.** [read, 2026-11-18] PLANE-1. The
  plane's `LAYOUT` file holds only the layout version; the plane's id,
  which PLANE-3 and PLANE-5 would check, is not recorded anywhere.
- [reproduced, 2026-11-30] Violates DIAG-1. A project whose package.yaml
  declares `local-deps` cannot import its own submodules: with `name: proj`
  and `local-deps: {py: {mylib: {path: vendor/mylib}}}`, a main.loc doing
  `import .a (g)` is refused with an uncaught `morloc: user error (module
  'proj' declares local-deps, ... not by an imported module)`. API.hs (~254)
  loads metadata for every imported file, and Module.hs findModuleMetadata
  (~909-947) reads the package.yaml in that file's directory as an imported
  module's. The same reload appends the project's metadata to
  statePackageMeta again for every sibling import.
- [read, 2026-12-04] GEN-4 and SRC-9 depend on a module's package, but
  Frontend/TypeNames.hs packageOf (~219-251) reads a package.yaml that
  fails to parse as no package (the loader reads only the yaml beside each
  module's main file), moving its generated types under `_local`.
- [read, 2026-12-04] Spec gap: `morloc install --build` of a module with
  neither `main.loc` nor `<name>.loc` warns "skipping build" and exits 0
  (executable/Subcommands.hs ~223-226); no executable is produced.
