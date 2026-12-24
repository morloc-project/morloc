# Packages

Installable packages: their identity, where they are installed, where they
come from, and how dependencies are pinned. Prefix: PKG.

## Identity

### PKG-1 A package is named by its library and its name
Intent: ruled 2026-12-05
Tests: spec-pkg-1-1, spec-pkg-1-2, spec-pkg-1-3, spec-pkg-1-4, spec-pkg-1-5
Code: conforms 2026-12-05

`package.yaml` gives `name` and `library`. Installing a package requires a
name. Standard library packages declare `library: std`. A package that
gives no `library`, or gives `library: local`, is of the library `local`
(PKG-5), however it is installed. A program whose entry file lies in a
package (PKG-19) is that package (MOD-23); a program whose entry file lies
in no package is the package `local/m`, `m` its root module.

Why: 2026-12-05, a package with no `library` once took the library of the
origin or clone it came from; one rule for every route keeps a package's
identity, and so its type names (GEN-4), a function of its own files.

### PKG-2 Library and module names are lower-case words
Intent: ruled 2026-12-05
Tests: spec-pkg-2-1, spec-pkg-2-2, spec-pkg-2-3
Code: conforms 2026-11-18

A library or installed module name matches `[a-z][a-z0-9-]*`. `std` is
reserved for the standard library's packages, and `local` for packages
that are installed only from a directory (PKG-5). Names of program-local
modules are not restricted by this item.

### PKG-3 A package is installed at `<plane>/<library>/<name>`
Intent: ruled 2026-11-15
Tests: spec-pkg-3-1, spec-pkg-3-2, spec-pkg-3-3
Code: conforms 2026-11-18

The install path is taken from the installed package's own `library` and
`name`, never from the install string, the repository name or a directory
name. `morloc install` refuses a package whose name differs from the
repository it was fetched from. Its entry file is `main.loc`, else
`<name>.loc`. Every per-module store (module record,
lock, pins, exposed resources) is keyed by library and name.

### PKG-4 Installing a commit gives one result, whatever the route
Intent: ruled 2026-11-14
Tests: spec-pkg-4-1, spec-pkg-4-2
Code: deviates (../compiler/issues/install.md)

For any commit H of repository R, `morloc install <location>@H` and
cloning R, checking out H and running `morloc install ./R` give the same
installed tree, exposed files and module record, except the fields that
record the source, time and reason of the install. A ref on a directory that
is not the root of a git repository is refused.

## Origins

### PKG-5 Every library has one origin
Intent: ruled 2026-12-05
Tests: spec-pkg-5-1, spec-pkg-5-2, spec-pkg-5-3, spec-pkg-5-4, spec-pkg-5-5, spec-pkg-5-6, spec-pkg-5-7, spec-pkg-5-8
Code: conforms 2026-12-05

An origin is `host:owner`; module `name` of a library with origin
`host:owner` lives at `host:owner/name`. `std` (`github:morloclib`) and
`bio` (`github:morloc-bio`) ship with every environment and cannot be
changed. Other libraries are recorded in the environment's origins file.
First come, first served: `morloc install host:owner/name` of a package
whose library is unrecorded records it when the library equals the owner
(compared without case); any other pairing is recorded only by `morloc
library add`. A package fetched from anywhere but its library's origin is
refused. A local install (`morloc install ./x`) is always accepted,
records nothing, and installs the package under its own library. The
library `local` has no origin: `morloc library add local`, an origins file
naming it, and a fetch of a package of it are refused, so its packages are
installed only from a directory.

### PKG-6 A dependency may name its exact source
Intent: ruled 2026-12-05
Tests: spec-pkg-6-1, spec-pkg-6-2, spec-pkg-6-3, spec-pkg-6-4
Code: conforms 2026-12-05

A `morloc-deps` entry has `name`, `library` (default `std`), a quoted
`git-hash`, and an optional `source: host:owner/name`. `library` is
required when `source` is given. The fetched package's library and name
must equal the entry's. A `source` never records an origin; one that
disagrees with a recorded origin is an error. A dependency with no
`source` whose library has no origin is a load error that names the
command to record one. An entry may not name the library `local`, which
nothing can fetch (PKG-5).

### PKG-7 A snapshot line names the library and, if needed, the source
Intent: ruled 2026-12-05
Tests: spec-pkg-7-1, spec-pkg-7-2, spec-pkg-7-3, spec-pkg-7-4
Code: deviates (issues/packages.md)

A snapshot line is `name hash` for a standard library module and `library/name hash
[host:owner/name]` otherwise; the source is required for a library that
does not ship with the environment. A snapshot pin outranks a package's
pin, and an install of a snapshot-pinned module fetches from the
snapshot's source, unless PKG-24 keeps a local one. A freeze refuses a
locally installed module. No line
may name the library `local`.

### PKG-8 Imports of a package's dependencies are found in all its files
Intent: ruled 2026-12-05
Tests: spec-pkg-8-1, spec-pkg-8-2
Code: conforms 2026-12-05

The modules a package needs are the installed modules imported by its
entry file and by every local module the entry file reaches, directly or
through other local modules; files nothing imports (tests, examples) add
none. Installing a package locally warns
about each imported module whose library does not ship with the
environment, is not `local`, and that has no `source` entry, since others
could not fetch it. An import of `local/m` asks for a module that must be
installed where the package is used (MOD-7); a package may make it in any
library.

### PKG-9 Installed programs of two libraries may not share a name
Intent: ruled 2026-11-14
Code: deviates (issues/packages.md)

Installing a program whose name an installed program of another library
already holds is refused, naming both.

### PKG-10 The package server is a transport, not an identity
Intent: ruled 2026-11-15
Code: deviates (issues/packages.md)

A package server answers a request for (library, name, git hash) with the
tree of that commit, so PKG-4 covers it. The identity is still read from
the fetched `package.yaml` and checked against the library's origin.

### PKG-11 An install commits a whole module or nothing
Intent: proposed
Tests: spec-pkg-11-1, spec-pkg-11-2, spec-pkg-11-3, spec-pkg-11-4
Code: conforms 2026-11-18

A module is installed once its record is written, after its dependencies,
exposed files, setup script and typecheck have succeeded. A module
directory without a record is not installed: imports do not see it, and
the next install replaces it. An install that fails leaves the module as it
was before (a replaced module is put back) and records no origin;
dependencies it installed stay installed. Installs and origin changes in one
environment run one at a time.

## Native dependencies

A package lives in the environment's prefix P (`CONDA_PREFIX` of a managed
build, one where `_MORLOC_ENV` is set): headers in P/include, libraries in
P/lib, programs in P/bin. A build outside a managed environment has no P.

### PKG-12 A cpp-deps entry declares a package, its headers and its link names
Intent: ruled 2026-11-19
Tests: spec-pkg-12-1, spec-pkg-12-2, spec-pkg-12-3, spec-pkg-12-4, spec-pkg-12-5, spec-pkg-12-6
Code: conforms 2026-11-19

A `cpp-deps` entry names a package the environment provides, with keys
`version`, `source`, `channel`, `namespace` (GEN-7), `import` (its headers)
and `libs` (its link names, each one `-l<name>` on a C++ pool's link line);
any other key is refused. A link name is a bare name: no leading `-`, no
`lib` prefix, no library suffix, no whitespace. A header is ASCII without
`<`, `>`, `"` or whitespace. `libs` reaches C++ pools only; Rust names its
links in its own source. The `dependencies` key is refused, empty or not,
naming its replacements: a package's `libs`, `tool-deps` for a program, and
`cxx-flags` for a library the environment does not provide.

Why: one field meant both a link name and a package to install, so a link
name that is not a package name (`hts`, `boost_filesystem`) failed the
solve.

### PKG-13 A native pool build sees the environment, whatever the compiler
Intent: ruled 2026-11-19
Tests: spec-pkg-13-1, spec-pkg-13-2
Code: conforms 2026-11-19

In a managed build every native compile (a C++ pool, a Rust pool, a guest's
C) searches P/include for headers and P/lib for libraries, after morloc's
own directories, and the pool records P/lib as a run path (DT_RPATH on
Linux, so a caller's `LD_LIBRARY_PATH` does not replace the environment's
libraries). A managed build whose `CONDA_PREFIX` is unset, empty or not a
directory, or whose P/lib holds a libmorloc, is refused. A pool built this
way runs only where P exists at the same path, as in serve and frozen
images.

### PKG-14 A declared header that does not resolve is refused by name
Intent: ruled 2026-11-19
Tests: spec-pkg-14-1
Code: conforms 2026-11-19

A C++ pool build checks every `import` header of every cpp-deps entry of
the program, managed or not, and a header that does not resolve is refused
naming the dependency and the header. Only headers are checked: a missing
library is the linker's `cannot find -l<name>`, versions are not checked,
and a header found outside P passes.

### PKG-15 Each cxx-flags entry is one argument
Intent: ruled 2026-11-19
Tests: spec-pkg-15-1
Code: conforms 2026-11-19

Each entry of `cxx-flags` and of `-X cpp:flags` reaches the compiler as
exactly one argument, never split or expanded by a shell.

### PKG-16 A tool's declared executables must resolve at build
Intent: ruled 2026-11-19
Tests: spec-pkg-16-1, spec-pkg-16-2
Code: conforms 2026-11-19

A `tool-deps` entry may name its executables under `bin`, as plain names
without `/` or whitespace; any key other than `version`, `source`,
`channel` and `bin` is refused. Each executable must resolve at build, in
P/bin when managed and on `PATH` otherwise, or the build is refused naming
the dependency and the executable. An entry without `bin` is not checked: a
package name is not an executable name (`star` installs `STAR`).

### PKG-17 A pool finds the environment's programs first
Intent: ruled 2026-11-19
Tests: spec-pkg-17-1
Code: conforms 2026-11-19

A program built in a managed environment records P, and the nexus starts
every pool with P/bin first on `PATH`, so declared tools resolve to the
environment's whatever `PATH` the program was started from. A program built
outside one records nothing, and its pools inherit `PATH` unchanged.

## Builds

### PKG-18 A build holds one copy of each package
Intent: ruled 2026-12-05
Tests: spec-pkg-18-1, spec-pkg-18-2, spec-pkg-18-3, spec-pkg-18-4
Code: conforms 2026-12-05

Every module of a package that a build reads comes from one directory: the
package's working tree when the build reads it from one (PKG-19), else its
installed copy (PKG-3). An import that names a module of the program's own
package reaches the program's own files, so a package that imports itself
is an import cycle, and two workspace members that are one package are
refused (PKG-20).

Why: 2026-12-05, two copies of one package in a build give one name to two
definitions of each of its types (GEN-4), and a build that read a package
from its tree but its dependencies' view of it from the installed copy
tested code that was not the code being changed.

### PKG-19 A build reads some packages from their working trees
Intent: ruled 2026-12-05
Tests: spec-pkg-19-1, spec-pkg-19-2, spec-pkg-19-3, spec-pkg-19-4, spec-pkg-19-5, spec-pkg-19-6
Code: conforms 2026-12-05

A directory is a package root when its `package.yaml` gives a string `name`
and it holds `main.loc` or `<name>.loc`; an accepted root's `package.yaml`
is then read strictly. The package that holds the entry file is the
innermost package root among the entry's directory and its ancestors,
searched up to `/` or the state root. A build reads that package, and each
member of its workspace (PKG-20), from its directory, its working tree; an
entry under the state root, and `morloc eval`, read no working tree. A
module of a package read from its tree resolves only there: it is never
installed and never falls back to an installed copy, and a refusal names
the tree and why the build reads it. A module of a package may not be
loaded from a file that lies below another `package.yaml` inside the
package's tree. `import local/m` reaches a member tree of that package
when there is one.

Why: 2026-12-05, a change to a package and to a package that depends on it
is tested before either is installed, as Cargo, Go and cabal workspaces do.

### PKG-20 A workspace file names the packages read from their trees
Intent: ruled 2026-12-05
Tests: spec-pkg-20-1, spec-pkg-20-2, spec-pkg-20-3, spec-pkg-20-4, spec-pkg-20-5, spec-pkg-20-6, spec-pkg-20-7, spec-pkg-20-8
Code: conforms 2026-12-05

A workspace is a file `morloc-workspace.yaml` that holds a list `members`
and may hold a list `exclude`, and no other key. Each entry is a path
relative to the file; a path may hold `*`, `?` and `[...]` in any
component, a component matches a name that starts with `.` only if it
starts with `.` itself, and there is no `**`. A
literal path must be a package root (PKG-19). A directory a glob matches is
a member when it is a package root, is skipped when it has no
`package.yaml`, and is refused otherwise; `exclude` leaves a directory
out. Each `members` entry yields a package, no member lies under the state
root, and two members may not be one package. A build's workspace is the
nearest such file in the directory of the entry file, after resolving
symbolic links, or in one of its ancestors. `MORLOC_WORKSPACE` names
another file, which must exist, or is `off` for none; the `--workspace
FILE|off` option of `make`, `typecheck`, `dump` and `types` overrides it.
Turning the workspace off leaves the entry's own package read from its tree.
A `make` that read a member from its tree says so on one line, naming the
workspace and the members, and the program's manifest records the
workspace and each tree it read.

### PKG-21 A package's test dependencies are declared beside its own
Intent: ruled 2026-12-05
Tests: spec-pkg-21-1, spec-pkg-21-2, spec-pkg-21-3, spec-pkg-21-4
Code: conforms 2026-12-05

A package's suite is `test/main.loc`, the module `k.test` of package `k`
(MOD-23). `package.yaml` may hold a section `test-deps` with the keys
`morloc-deps`, `py-deps`, `r-deps`, `cpp-deps`, `rust-deps` and
`tool-deps`, and no other. A build whose closure holds `k.test`, or a
module below it, adds those dependencies to the package's own, from the
moment it reaches the suite, so the pins and sources of the `morloc-deps`
there govern the installs of the suite's imports as an imported package's
pins would; no other build adds them.

### PKG-22 An installed program reads only its own package from a tree
Intent: ruled 2026-12-05
Tests: spec-pkg-22-1, spec-pkg-22-2
Code: conforms 2026-12-05

`morloc make --install` reads the package that holds the entry file from
its working tree and every other package from its installed copy, and
notes each workspace member it imports, saying its installed copy is read.
`morloc install` and `morloc install --build` read no working tree and no
workspace.

Why: 2026-12-05, an installed program outlives the trees it was built
beside; it depends only on what is installed, as `go install pkg@version`
and `uv build --no-sources` do.

### PKG-23 A build sees the exposed files of its own packages only
Intent: ruled 2026-12-05
Tests: spec-pkg-23-1, spec-pkg-23-2
Code: conforms 2026-12-05

A build stages in its build directory's `expose/` the exposed files of
exactly the packages in its closure, each from the copy the build reads
(PKG-18): a working tree's files as its `expose` patterns match them, an
installed package's exposed files and the shared libraries its setup
script built (`MORLOC_EXPOSE_LIB_DIR`). The program's pools find exposed
headers, Python modules, R packages and shared libraries only there. An
installed program copies its own package's files there. A build refuses a
package read from its working tree that declares a setup script, which
runs only at install, two packages that provide one shared library, and
two that expose one R package name.

Why: 2026-12-05, searching the environment's exposed files let a build
include a stale installed copy of a package it read from its tree, or a
package it never imported; putting the trees first instead would still
let a file removed from a tree resolve to the installed copy.

### PKG-24 A local install records no commit and yields to a pin only by force
Intent: ruled 2026-12-24
Tests: spec-pkg-24-1, spec-pkg-24-2, spec-pkg-24-3, spec-pkg-24-4, spec-pkg-24-5, spec-pkg-24-6, spec-pkg-24-7
Code: conforms 2026-12-24

An install that copies a working tree (`morloc install ./x`, no ref)
records no commit, for the module or in its dependents' records, whatever
pins it; a record that names such a source is of a local install even if it
gives a commit. When an install needs a module that is installed locally
and a pin names a commit of it:

- a directory of that module given in the same command wins over every
  pin, and `--force` copies it anew before the modules that import it;
- else a snapshot's pin leaves the local install in place;
- else a package's pin refuses the install, or under `--force` replaces the
  local install with the pinned commit.

Each pin so overridden is warned of once a command.

Why: 2026-12-24, a local copy once recorded the pin as its commit, so a
later install trusted files that were never at that commit, and a pin
replaced a local copy without a word. A snapshot pins the whole standard
library, so refusing there would stop work on any of its modules.

### PKG-25 An install says where each module comes from
Intent: ruled 2026-12-24
Tests: spec-pkg-25-1
Code: conforms 2026-12-24

Before it reads a module's files, an install names their source: a working
tree by its absolute directory, a commit by its repository, the commit and
what pins it. It says so when a pinned commit takes the place of a local
install or of another commit.
