# Standalone executables

`morloc compile`: a program built into one file that runs with no morloc
installed. How that file runs is `../runtime/standalone.md`'s (SOLO).
Prefix: ALONE.

`morloc make` builds a program that runs in a morloc environment, in every
language and on every interface. `morloc compile` builds fewer programs, for
one interface, and what it builds can be copied anywhere.

## Command

### ALONE-1 `morloc compile` builds one static executable
Intent: ruled 2026-12-22
Code: conforms 2026-12-24

`morloc compile prog.loc -o prog` typechecks and builds the program and
writes one file, a static executable. It writes nothing else that `prog`
needs. It is a command of its own, not an option of `make`.

### ALONE-2 The target is x86_64 Linux
Intent: ruled 2026-12-22
Code: conforms 2026-12-24

`--target x86_64-linux` names the platform the executable runs on, and is the
default and the only accepted value. Any other value is refused, listing the
accepted ones.

Why: macOS and arm are deferred, not rejected.

### ALONE-3 The options are those of `make` that apply
Intent: proposed
Code: conforms 2026-12-24

`compile` takes `-o`, `-X`, `--config`, `-v`, `--workspace` and the
`--unsafe-skip-*` family with the meaning `make` gives them, and `--target`
(ALONE-2). Options about where a program is installed or registered, about
serving, and about remote jobs are not offered.

## Accepted programs

### ALONE-4 A program is pure morloc or needs only Rust
Intent: ruled 2026-12-22
Code: conforms 2026-12-24

`compile` accepts a program in which every command, with everything it
reaches, can be realized by morloc definitions and Rust implementations
alone. A program that needs no foreign code at all is accepted. Any other
program is refused (ALONE-6).

Only what a command reaches counts. Importing a module that holds code in
another language refuses nothing.

### ALONE-5 Placement chooses among morloc and Rust implementations only
Intent: proposed
Code: conforms 2026-12-24

The limit of ALONE-4 applies before COST-1 compares placements, as one more
condition beside COST-15's, not as a check of the placement `make` would
choose. So a term with a Python and a Rust implementation uses the Rust one,
wherever `make` would have placed it. REAL-1 permits this. The limit comes
from the command and cannot be written in a program, so it does not answer
REAL-4. An implementation that ALONE-7 or ALONE-15 refuses is left out the same
way, so it refuses the program only when no other is left. Implementations
left out must still agree with the rest (REAL-5).

### ALONE-6 A refusal names every term that stands in the way
Intent: proposed
Code: conforms 2026-12-24

A program outside ALONE-4 is refused before anything is built. The error
names each term that has implementations but none in morloc or Rust, the
languages it does have, its source location (DIAG-2) and the commands that
reach it. All such terms are reported together. A bracket step whose instance
has no Rust source is reported the same way. A term with no implementation
in any language is reported as `make` reports it (REAL-3).

A function that calls itself needs a language to run in even when it calls
nothing sourced. With no Rust module in scope it is refused by an error of
its own, which says to import one. No error of `compile` suggests a module of
another language.

### ALONE-7 What a standalone executable cannot do is refused at build
Intent: proposed
Code: conforms 2026-12-24

Also refused before anything is built, each naming its term, module or
package:

- a label that sends a call to a remote job;
- a package whose setup script built a shared library, or has one and is read
  from its working tree, where it has not run (PKG-23);
- a package that declares executables it runs (PKG-16).

A package counts only where a command reaches its code (ALONE-4), the
conversions of a type the command uses included. A Rust crate
that sets the process's allocator, which SOLO-8 sets, is found by the Rust
compiler, so it is refused during the build, with an error that says why.

A sourced function that starts a program its package does not declare cannot
be seen, and fails when it runs on a machine without that program.

### ALONE-8 A failed build leaves an existing output file as it was
Intent: proposed
Code: conforms 2026-12-24

The executable is written beside its destination and renamed onto it once it
is complete.

## The executable

### ALONE-9 It has the command line `make` gives, and no other interface
Intent: ruled 2026-12-22
Code: conforms 2026-12-24

Every command, option, output form, output action and help tier of the
program's command line (CLI, CMD) is present, `--json-help` included. The
executable serves nothing: no MCP, no HTTP or socket daemon, no `eval`,
`typecheck` or `bind`. Options that only concern those are absent, and are
refused like any unknown option.

### ALONE-10 It runs on a machine that holds nothing else
Intent: ruled 2026-12-22
Code: conforms 2026-12-24

The executable needs the kernel with /proc mounted, a directory it may write
temporary files in (SOLO-4), and what the program's own code opens or starts.
It needs no morloc installation, shared library, shell, home directory or
shared-memory file system. It runs in a container image that holds only the
executable and a writable directory; container engines mount /proc. A missing
thing that it does need is named in the error (SOLO-12).

### ALONE-11 It gives the results the program gives under `make`
Intent: proposed
Code: conforms 2026-12-24

For the same placement, a command writes the same output, the same errors
naming the same calls (DIAG-3, DIAG-5), and ends with the same status as in
the program `make` builds. Packets and stream files written by either are
read by the other. Results may differ only where ALONE-5 chose an
implementation that disagrees with the one `make` chose (REAL-1), and where
sourced code itself brings the program down (SOLO-6) or relies on what its
language leaves undefined: a copy between overlapping blocks with `memcpy` may
happen to work with one C library and not with the other.

### ALONE-12 It does not depend on the machine that built it
Intent: proposed
Code: conforms 2026-12-24

The executable reads no file of the build: its manifest is inside it, and no
source file, build directory or environment of the building machine is looked
for when it runs. Paths of the building machine may appear in it only as
source names for traces.

### ALONE-13 Two versions of one program do not interfere
Intent: proposed
Code: conforms 2026-12-24

An executable carries its own runtime, so it is never refused for the morloc
version installed beside it (ART-5, LIFE-6 have nothing to compare), and
executables of different morloc versions run side by side. A `MORLOC_*`
variable the executable does not read, one of another version included, is
ignored.

## Refusals about the build

### ALONE-14 A missing build tool is refused before anything is built
Intent: ruled 2026-12-24
Code: conforms 2026-12-24

The build needs the Rust standard library for the target, which holds the C
library, and a compiler for the C code of crates: one named in
`CC_x86_64_unknown_linux_musl`, a musl gcc, or any gcc, which is given the C
library's headers that come with morloc and searches no others of the
building machine. `compile` first builds, links and runs a small static
program with them. When that fails, the error names what is missing and the
command that installs it. `morloc init` installs neither.

Checked by: standalone:c-crate, standalone:c-links, standalone:c-other-library, standalone:c-no-compiler

### ALONE-15 `@datafile` is refused
Intent: ruled 2026-12-24
Code: conforms 2026-12-24

The path it stands for (INTR-5) is on the building machine. A program in which
a command reaches `@datafile` is refused, naming the term that uses it.

Why: carrying the files in the executable is deferred, not rejected.

### ALONE-16 C++ and load-time choices in a crate are refused
Intent: ruled 2026-12-24
Code: conforms 2026-12-24

A crate that holds C++ code is refused, unless the user names a compiler in
`CXX_x86_64_unknown_linux_musl`: a compiler for the building machine's C
library would build it to something else without an error. C code whose
functions are chosen when a program is loaded (`ifunc`, `target_clones`) is
refused after the link, since nothing in a static executable makes the choice.

Checked by: standalone:c-refused
