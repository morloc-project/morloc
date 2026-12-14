# Packages

- [speculative] Files a dependency's setup builds against another
  package's exposed headers are not rebuilt when that package is
  reinstalled.
- **A source's shared library is linked without being declared.** [read,
  2026-12-05] PKG-12. For every C++ source `foo.hpp`, Cpp.hs `lookupLib`
  (Pools/CAbi/Members/Cpp.hs, `getLibraryPaths`) links a `libfoo.so` it
  finds in the working directory, `lib/`, `foo/`, the runtime's `lib/` or
  the build's `expose/lib`, with no `cpp-deps` entry naming it. A file
  that happens to share a source's name changes how the pool links.
- **The plane is on every Python pool's import path.** [read, 2026-12-05]
  PKG-23. binders/py/lang.yaml (the `sys.path` preamble line) puts
  `{{lib}}`, the plane root, ahead of the standard library, so a sourced
  file can `import <library>.<package>...` from any installed package,
  in the closure or not. Libraries are directories without `__init__.py`,
  so they load only as namespace portions; whether anything relies on
  this route for sourced files (`_mlc_source_roots` lists the plane too)
  is not established.

- **A package.yaml that roots no package is ignored without a word.**
  [read, 2026-12-05] PKG-19. A `package.yaml` in a directory that holds
  neither `main.loc` nor `<name>.loc` is not a morloc package's, so an
  entry below it (dungeon/template: `package.yaml` beside `src/main.loc`)
  is a program in no package, and the file's dependencies leave the build
  silently. Such a file may be another tool's (hpack also reads
  `package.yaml`); whether a build should name the file it passed over is
  not ruled.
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
