# Sources

`source` declarations: files, names, signatures, the claims a source makes. Prefix: SRC.

### SRC-1 A sourced name is a foreign symbol, checked against the language's name patterns
Intent: proposed
Code: conforms 2026-10-21

The name in a `source` declaration must match the language's identifier or
operator pattern. Anything else, such as raw code (`lambda x: x`), is
rejected. The patterns are per-language data, not knowledge built into the
compiler.

### SRC-2 `as` and `--' name:` rename a sourced term, and are equivalent
Intent: proposed
Tests: spec-src-2-1, spec-src-2-2, spec-src-2-3
Code: conforms 2026-10-21

The parenthesized form with `as` and the block form with a `--' name:`
docstring declare the same thing. Without either, the morloc name is the
foreign name. An item of the parenthesized form names its foreign function
itself, as does a backtick-quoted item, so a `--' name:` above either is
an error.

### SRC-3 A sourced signature is a claim the compiler does not check
Intent: proposed
Code: conforms 2026-10-21

The general type of a sourced term, including its effect row, is the
author's assertion about the foreign code. Effect rows are required there and
never inferred (see `EFF`).

### SRC-4 Whether a backtick name is checked
Intent: open
Code: unaudited

A backtick name (`` `and` as (&&) ``) is emitted as infix text between the
two arguments; the manual says verbatim, for any infix operator. That admits
raw code, which SRC-1 rejects. Either (a) backtick text must match a
per-language list of keyword operators; or (b) it is verbatim, as an
exception to SRC-1.

### SRC-5 When a sourced name that does not exist is reported
Intent: open
Code: unaudited

A Python source naming a builtin or a missing function builds and fails when
called. Either (a) the build checks that each sourced name exists, where the
language allows; or (b) the failure is a run-time error naming the term.

### SRC-6 A source cannot take a name the pool reserves for itself
Intent: proposed
Code: deviates (../runtime/issues/binder-names.md)

A language reserves name prefixes for what its pool defines (lang.yaml
`ldReservedPrefixes`: Python `__mm_`, `__morloc`; R `.__mm_`, `.__morloc`,
`.morloc_`; Rust `__mm_`, `__morloc`, `__Morloc`, `__MORLOC`) and exact names
(`ldReservedNames`: Rust `main`). A sourced name, or any `::` segment of
one, that has a reserved prefix or is a reserved name is a compile error. The
R pool keeps its runtime in one environment, `.__morloc`, and its
manifolds and its names for sourced functions as global `.__mm_<id>` and
`.__mm_src<file>_<name>`; an R source that defines, replaces or
removes one of these fails to load, and so does a call that assigns one.
The helpers user R files call, `.morloc.source`, `.morloc.pooldir` and
`.morloc.libdir`, are bound globally. A source with no file names the
language's builtin of that name, never a name the pool defines (lang.yaml
`ldBuiltinQualifier`; Python reaches it through its `builtins` module), so
sourcing a pool function such as Python's `dispatch` fails at the call.

### SRC-7 A language may declare build steps for each file it sources
Intent: proposed
Code: conforms 2026-11-01
Tests: spec-src-7-1

A language's `lang.yaml` may list steps under `build: per_source:`, which
`morloc make` runs for every file the pool sources, after the pool is
written and before the program is swapped in. A step is `remove: PATTERN`,
which deletes the files matching the pattern (`*` only in its last path
component), or `check: COMMAND`, a shell command run only under
`-X <lang>:check=on` that fails the build on a non-zero exit with its
error output. `{{path}}`, `{{dir}}` and `{{stem}}` name the sourced file,
its directory and its name without extension; in a `check` command they are
shell-quoted. A `<lang>:check` value other than `on` or `off` is a build
error. A file that matches a `remove` pattern but cannot be removed fails
the build.

### SRC-8 A program refuses to run a sourced file that changed after its build
Intent: ruled 2026-11-01
Code: conforms 2026-12-27
Tests: spec-src-8-1, spec-src-8-2, spec-src-8-3

A pool of a language that loads its sources when it starts (Python, R)
records in the manifest each file it sources, by absolute path, with a
hash of its contents at build. Before the nexus starts any pool, it checks
every pool it is about to start; if a file is missing or its contents
differ, nothing starts and the run fails with exit status 1, naming the
file and saying to rebuild. A result is then never computed, or cached,
from code other than what was built. A compiled language's sources are
fixed into its build and are not checked. Files that a sourced file loads
in turn are not covered (../runtime/issues/cache.md).

An installed program records the copies of its package's files mirrored
into its install root, which are what it runs, so editing the package does
not stop it. Its manifest also records how to repeat its build. After
`morloc install --force`, every installed program whose recorded files no
longer match is rebuilt that way; the install fails if one cannot be
rebuilt. `--no-rebuild` names those programs instead.

### SRC-9 A program's own source of a term shadows an imported one
Intent: ruled 2026-11-20
Tests: spec-src-9-1
Code: conforms 2026-11-20

When the program's own modules (those of the root module's package, or
the modules of no package for a script) source a term in a language, a
source of the same term in that language from an imported module is not
an implementation of it, anywhere in the program: the imported modules'
own uses of the term call the program's implementation too. So a root
module that gains a function does not break a program that implemented it. Two imported modules sourcing one
term in one language remain ambiguous.

### SRC-10 `morloc stubs` writes the missing source files of a program
Intent: proposed
Tests: spec-src-10-1, spec-src-10-2, spec-src-10-3, spec-src-10-4
Code: conforms 2026-12-13

`morloc stubs FILE.loc` writes, for each source file the program's `morloc
make` demands and that does not exist, a file declaring every name the
program sources from it in that language, with a body that fails when
called, naming the function and the file. It never overwrites a file: an
existing file is skipped with a note. It writes only under the entry
program's directory or a workspace working tree (PKG-19, PKG-20), never under
the library home. `-o DIR` writes a stub for every such source file, whether
or not it exists, under `DIR` at its path relative to that root; a path
outside the root, and two sources that land on one output path, are refused.
`--lang L` writes one language, `--dry-run` writes nothing and lists what it
would write, and `--print PATH` writes the declarations expected of `PATH`
to stdout whether or not it exists. Two spellings of one path are one file.

A declaration is spelled as the pool spells the types (GEN-4, GEN-6), in the
form CPP-1, RUST-1, RUST-5, CPP-7 and HOST-8 accept: a C++ parameter is `T`
for a scalar and `const T&` otherwise, a function parameter a template
`const F&`; a C++ type variable that only a function argument's result
fixes defaults to that result's type; a qualified C++ name is declared in
its namespace; a Rust parameter is `T` for a `Copy` type and `&T`, `&str` or
`&[A]` otherwise, `&A` for a type variable or class variable, and a generic
`F: Fn(&A..) -> B` for a function; a returned Rust function is an `impl Fn`.
The effect on the result of the source, and of every function it takes or
returns, is absorbed into the call (HOST-5); `rsize` splits the declaration
into call groups (HOST-3). Instances of one class method that source one
name are one declaration: generic over the class variables, or at the
instance's types when one instance uses it. Declarations of one name whose
code is identical are one. A Python or R declaration takes the arguments the
pool applies, untyped when its type has no form in the language. A source
with no file, an operator source, a source with no signature, a C++ or Rust
type with no form in the language or declared only inside the pool (GEN-10),
one name at several types the language cannot declare under one name, and a
guest language are skipped with a note. No type is defined by a stub: a
mapped type is named, and its definition is the user's.

Each stub carries, as comments, the language's rules for sourced code, the
morloc definition and native form of every type it names, and for each
declaration its docstrings, morloc signature, argument and return types,
and examples, so that the body can be written from the file alone.

### SRC-11 Each sourced R file keeps its own names
Intent: ruled 2026-12-26
Tests: spec-src-11-1
Code: conforms 2026-12-26

An R file a program sources is loaded into an environment of its own, below
the global one. A sourced name means what that file calls it: its own
definition, else one a package it attached or R itself gives; a name the file
lacks fails when it is first used, naming the file. R's own operators
(`+`, `%%`, `<`) are always R's: a file that defines one the program sources
from it is refused, though a method for one (`+.money`) is not. So two files may define the
same name, and a helper or a counter belongs to the file that defines it.

A file that a sourced file loads at its top level, with `.morloc.source` or
`source`, is loaded into the file that asks for it, and the two share their
names. A file loaded by two sourced files is loaded twice. Code that needs
another file's function loads that file.

`setClass`, `setGeneric`, `setMethod` and `setRefClass` define in the file. An
S3 method a file defines for a generic of R or of an attached package is found
wherever that generic is called. Two files that define one S4 class name, or an
S3 method for one class and generic, still clash: R keeps one of them for code
outside the files.

### SRC-12 A program loads the source files its build recorded
Intent: ruled 2026-12-26
Tests: spec-src-12-1
Code: conforms 2026-12-27

A Python or R pool loads each file it sources from the absolute path its
manifest records (SRC-8): the file built from, or, for an installed program's
own files, the copy in its install root. Nothing is searched for, so a file
of the same name where the program is run is never loaded, and a copied build
runs the files of the original.

A Python source file imports the program's other files by their names from
the directory the build ran in or the program file's own directory; for an
installed program, from its install root. `.morloc.source` in an R file names
a file from that file's directory, or else from the exposed R files
(PKG-23), also when it is called after the file was loaded.

### SRC-13 Each sourced Rust file is a module of its own
Intent: ruled 2026-12-27
Tests: spec-src-13-1, spec-src-13-2, spec-src-13-3, spec-src-13-4
Code: conforms 2026-12-27

A Rust file a program sources is a module of the pool's crate, so it is
written as any module is: it may open with `//!` or `#![allow(...)]`, load a
module beside it (`mod util;`), and use, define or import any name without
regard to other files. Two files may define one name.

What morloc names in a file is visible to the crate, `pub` or `pub(crate)`: a
sourced function, a type a `type`, `record` or `data` declaration maps to, and
the fields of a mapped record. A private one is refused by the Rust compiler,
naming it. A sourced function is always the one of the file it is sourced
from.

A file reaches a public item of another sourced file as `crate::Name`, or
`use crate::Name;`, and a generated type by its path (GEN-4). A
`macro_rules!` macro is seen by other files only if it is exported. A mapped
type is written by its name alone, so when two files each have a public type
of one name, a program that maps that name does not build. A mapped type
named like an item of Rust's prelude (`Vec`, `Option`) means Rust's.

Why: 2026-12-27, a file included in the crate root broke others by a `use`, a
helper or a type alias of its own.
