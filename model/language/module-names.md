# Module names

Modules, imports, exports, and which declaration a name refers to across modules. Prefix: MOD.

## Modules

### MOD-1 A file holds one or more modules
Intent: ruled 2026-12-25
Tests: spec-mod-1-1, spec-mod-1-2, spec-mod-1-3, spec-mod-1-4, spec-mod-1-5, spec-mod-1-6, spec-mod-1-7, spec-mod-1-8, spec-mod-1-9, spec-mod-1-10, spec-mod-1-11, spec-mod-1-12, spec-mod-1-13, spec-mod-1-14, spec-mod-1-15, spec-mod-1-16, spec-mod-1-17, spec-mod-1-18, spec-mod-1-19, spec-mod-1-20, spec-mod-1-21, spec-mod-1-22, spec-mod-1-23, spec-mod-1-24, spec-mod-1-25, spec-mod-1-26, spec-mod-1-27, spec-mod-1-28
Code: conforms 2026-12-25

Each `module` keyword starts a new module, which runs until the next
`module` keyword or the end of the file. A module body may be empty. Code
before the first header is the module `main`, exporting everything.

Exactly one module of a file is imported by no other module of the file:
the file's root. Every other module is a local module of the file's package
with a one-part name. Another module of the file imports it as `.foo`
(inside package `k`, its key is `k.foo`), and the root reaches it through
such imports. A module of another file cannot import it. The root is the program when the file is the entry, and is the
module an import of the file reaches: its name is the import's last
component, or it is anonymous. The root of a file below the package's top
directory has a key of two or more parts, so `.foo` is never that root. Any
other two modules of a file have different last components, and no module imports a module named `main` of its own file. Any
other file is a load error that names the modules at fault, whether it is
the entry or is imported. A sibling module and a local file of the same name
are a load error.

Why: 2026-12-25, a module that a build left out took its errors and its
instances with it. A program whose instance module was not imported used the
derived instance in its place, silently.

### MOD-2 An export list names exactly what a module exports
Intent: proposed
Code: conforms 2026-10-21

`module m (a, b)` exports `a` and `b`. `module m ()` exports no terms.
Exporting a name the module has no definition for is a load error.

### MOD-3 `(*)` exports every term defined in the module, imported ones included
Intent: ruled 2026-10-04
Tests: spec-mod-3-1, spec-mod-3-2, spec-mod-3-3
Code: conforms 2026-10-07

A term is defined in a module if it is declared there or imported into it
without a namespace (MOD-21). A module that imports `foo` and `bar` and
exports `(*)` is their union.

Why: limiting `*` to terms written in the module was rejected; a module that
should expose only some terms uses an explicit list.

### MOD-4 An anonymous module takes its name from the import that reaches it
Intent: proposed
Code: conforms 2026-10-21

`module (*)` in `utils.loc`, reached by `import .utils`, is named `utils`.

### MOD-5 Two imports name one module iff their canonical keys are equal
Intent: ruled 2026-11-15
Tests: spec-mod-5-1, spec-mod-5-2, spec-mod-5-3, spec-mod-5-4, spec-mod-5-5
Code: conforms 2026-11-18

Every module has one canonical key: `x` or `x.s` for a standard library module and
its submodules, `l/x` or `l/x.s` for a module of library `l` (PKG-1), `k.a`
for the local module `.a` of a package with key `k`, the program's own
package among them (MOD-23), and `.a` for a local module of a program in
no package. Two imports name the same module iff their keys are equal. A module's header never becomes its key: a header
that does not match the key the import gives is a load error, and so is
one file reached under two keys.

Why: keying a module by its header let a local file declaring `module
root` replace the stdlib `root`.

## Imports

### MOD-6 A dotted import resolves from its package's root
Intent: ruled 2026-10-19
Tests: spec-mod-6-1, spec-mod-6-2, spec-mod-6-3
Code: conforms 2026-10-19

A module belongs to a package: the program's (MOD-23), whose root is its
package root (PKG-19), or the directory of the entry file for a program in
no package; or a package reached by a dotless import, whose root is the
directory of that package's file. A local module belongs to the package of
the module that imports it. `import .a.b` names
`a/b.loc` or `a/b/main.loc` under the root of the importing module's
package, so a package's local imports mean the same wherever it is
imported. In a package `p` other than the program, the module it names is
`p.a.b`, distinct from any other package's `.a.b`.

Why: a package's own files are relative to it; resolving them from the
program that imports it made an installed package with submodules
unloadable.

### MOD-7 A dotless import is an installed module
Intent: ruled 2026-12-05
Tests: spec-mod-7-1, spec-mod-7-2, spec-mod-7-3, spec-mod-7-4, spec-mod-7-5, spec-mod-7-6, spec-mod-7-7, spec-mod-7-8, spec-mod-7-9, spec-mod-7-10
Code: conforms 2026-12-05

`import m` names the standard library module `m`, `import l/m` names module `m` of
library `l` (PKG-1), and `import .m` names a local one. Each resolves to
exactly one place: the package's working tree when the build reads it
from one (PKG-19), else the plane (PKG-3); there is no fallback to any
other path, and a package read from its tree is never installed. `import std/m` is a load error: standard library modules have one
spelling.
A local module and an installed module never collide: a dotless import
never reaches a local file. `morloc make` installs a missing module,
unless the importing module's package has a local module of that name. A
dotless import with no installed module is then a load error; when a
local module of that name exists, the error names it and says to import it
as `.m`. `import local/m`, legal in any package, names a module that must
be installed where the program is built: `morloc make` never installs one
(PKG-5), and when it is missing the error says to install it from its
directory.

### MOD-8 A module in both file and directory form is a load error
Intent: ruled 2026-12-05
Tests: spec-mod-8-1
Code: conforms 2026-12-05

If both `a/b.loc` and `a/b/main.loc` exist, loading the module `.a.b` is
a load error naming both files; so is a package root holding both
`main.loc` and `<name>.loc`.

Why: 2026-12-05, the shadowed form was silently ignored, so an edit to it
had no effect.

### MOD-9 Selectors limit what an import brings into scope
Intent: proposed
Tests: spec-mod-9-1
Code: conforms 2026-10-21

Without a selector, `import m` brings every term `m` exports into scope.
`import m (a, b)` brings only `a` and `b`, and naming a term that `m`
does not export is a load error. `import m hiding (a)` brings every term
but `a` (MOD-22).

### MOD-10 Methods are not imported by name
Intent: proposed
Code: conforms 2026-10-21

A typeclass method has no identity apart from its class. If `x` is a method,
`import m (x)` is a load error, and the message names the class.

### MOD-11 Instances follow the module, not the export list
Intent: open
Code: unaudited

Importing a module brings all of its instances into scope, whatever the
selector, and an export list of `()` still exports them. Open: are instances
visible transitively? If `a` imports `b` and `b` imports `c`, does `a` see
`c`'s instances?

### MOD-12 One term name imported from two modules
Intent: ruled 2026-11-20
Tests: spec-mod-12-1, spec-mod-12-2, spec-mod-12-3
Code: conforms 2026-12-12

Two imported terms with different signatures cannot both be imported
unqualified under the same name: the importing module is refused, whether
or not it uses the name. Import one of them under a namespace
(`import map as Map`), select names (`import map (Map)`) or hide the name
(`import map hiding (lookup)`). Imports of one term, as from a
module and its language implementations (`root`, `root-py`), are not a
clash, and neither are constructors of different types that share a name
(SUM-2).

### MOD-13 A `source` path resolves against the file that names it
Intent: proposed
Code: conforms 2026-10-21

A module moves together with the native files it sources.

## Types

### MOD-14 A type name refers to the declaration in scope where it is written
Intent: ruled 2026-10-04
Tests: spec-mod-14-1, spec-mod-14-2
Code: conforms 2026-10-07

A type name in a signature keeps the meaning it has in the module that
wrote the signature. Importing the term does not rebind the name in the
importer's scope. Nothing resolves a type name in a global scope.

### MOD-15 An undeclared type name is a load error
Intent: ruled 2026-10-04
Tests: spec-mod-15-1, spec-mod-15-2
Code: conforms 2026-10-07

A type that exists only as native types in some languages still needs a
general declaration (`newtype X`).

### MOD-16 Importing a type and declaring the same name is a load error
Intent: ruled 2026-10-04
Tests: spec-mod-16-1, spec-mod-16-2
Code: conforms 2026-10-07

`import m (P)` together with a local declaration of `P` is rejected. Without
the import, the local `P` is legal and shadows nothing.

### MOD-17 Same-named types are told apart by module only where they overlap
Intent: ruled 2026-10-04
Code: deviates #147

Several types with one name may coexist in a program. Help text, error
messages and schemas qualify a type with its module (`lib.P`) exactly where
two types in the program share the name, and nowhere else.

### MOD-18 Built-in type names are ordinary declarations
Intent: ruled 2026-10-04
Code: conforms 2026-10-21

`Int`, `Str` and the other base names have no reserved meaning to the name
system. A module other than the standard library may declare them, which
allows an alternative prelude.

## Namespaces

### MOD-19 A namespace alias is a capitalized name
Intent: ruled 2026-11-29
Tests: spec-mod-19-1, spec-mod-19-2, spec-mod-19-3, spec-mod-19-4, spec-mod-19-5
Code: conforms 2026-11-30

`import m as M` imports `m` under the namespace `M`, an uppercase name
other than `True`, `False`, `Null`, `Inf` and `NaN`. `M.x`, `M.X` and
`M.<op>`, written without spaces, are qualified names. A qualifier that no
import of the module names is a load error, in a term and in a type, and
the message shows the spaced spelling of a composition.

Why: a lowercase alias shared its name space with variables and fields,
and `f.g` read as a qualified name.

### MOD-20 A namespace qualifies every name it imports
Intent: ruled 2026-11-29
Tests: spec-mod-20-1, spec-mod-20-2, spec-mod-20-3, spec-mod-20-4, spec-mod-20-5, spec-mod-20-6, spec-mod-20-7, spec-mod-20-8, spec-mod-20-9, spec-mod-20-10, spec-mod-20-11, spec-mod-20-12, spec-mod-20-13, spec-mod-20-14
Code: conforms 2026-11-30

Under `import m as M`, every term, constructor, type, class and operator
`m` exports is in scope only as `M.name`: in expressions, patterns,
signatures, declarations, constraints, instance heads and deriving
clauses. A method follows its class: `M.show` when the class arrives
under `M`, `show` when the class is imported plainly
(`import m (Show)`). The name a declaration declares is never qualified,
and the method bindings of an instance are bare. A qualified constructor
in a pattern names that constructor of that type; it matches only a
scrutinee of its type. Instances (MOD-11) and effects are not names and
are unaffected. A plain import beside the namespaced one
(`import m (Map)`) brings its names in bare.

### MOD-21 `(*)` does not re-export a namespaced import
Intent: proposed
Tests: spec-mod-21-1, spec-mod-21-2
Code: conforms 2026-11-30

A namespace is the importing module's spelling. A module exporting `(*)`
exports nothing it imports under a namespace, and an explicit export list
cannot name such a term.

### MOD-22 `hiding` imports everything but the names listed
Intent: ruled 2026-11-29
Tests: spec-mod-22-1, spec-mod-22-2, spec-mod-22-3, spec-mod-22-4, spec-mod-22-5, spec-mod-22-6, spec-mod-22-7, spec-mod-22-8, spec-mod-22-9, spec-mod-22-10, spec-mod-22-11, spec-mod-22-12, spec-mod-22-13, spec-mod-22-14, spec-mod-22-15, spec-mod-22-16, spec-mod-22-17, spec-mod-22-18, spec-mod-22-19, spec-mod-22-20, spec-mod-22-21, spec-mod-22-22, spec-mod-22-23
Code: conforms 2026-12-12

`import m hiding (a, T, C)` and `import m as M hiding (a, T, C)` import
what the same import without `hiding` would, except the names listed:
under `import m as M hiding (a)`, `M.a` is not in scope, as `a` is not
under `import m hiding (a)`.
The list names terms, operators, types, constructors and classes, bare
and without `as`. Hiding a type hides its constructors; hiding a
constructor name hides every constructor of that name `m` exports, and
nothing else. Hiding a class hides its methods, and its
instances still arrive (MOD-11). Hiding a method alone, a name `m` does
not export, an empty list, or a `hiding` list on an import that also has
a selector, is a load error. A hidden name is not imported: it takes no
part in MOD-12, and a module exporting `(*)` does not export it.
`hiding` is a keyword only in an import.

## Programs

### MOD-23 An entry file in a package is a module of that package
Intent: ruled 2026-12-05
Tests: spec-mod-23-1, spec-mod-23-2, spec-mod-23-3, spec-mod-23-4, spec-mod-23-5, spec-mod-23-6, spec-mod-23-7, spec-mod-23-8, spec-mod-23-9, spec-mod-23-10, spec-mod-23-11, spec-mod-23-12, spec-mod-23-13
Code: conforms 2026-12-06

An entry file inside package `k` (PKG-19) is the module of its position
below `k`'s root: `main.loc` and `<name>.loc` are the package's own module,
`a/b.loc` and `a/b/main.loc` are `a.b`. The program is the package `k`:
its local imports resolve from `k`'s root (MOD-6) and its types are named
as `k`'s (GEN-4). Its header, if it names a module, names that position, as
`n.a.b` (`n` the package's name) or a dotted suffix of it (`a.b`, `b`), as
the header of an imported file must (MOD-5); any other name is a load
error, and so is a position that is not a module path. An entry file in no
package is the package `local/<header>`; without a header, or with one that
gives no name, it is the module `main` of the package `local/main`. A dotted
header there is a load error.

Why: 2026-12-05, a package's suite in `test/main.loc` and its other
entry files must reach the package's own modules as the package does; a
header alone, which a file may get wrong, does not decide where a file
belongs. A header that named a program of its own once made the file one,
outside its package: the package's dependencies then silently left the
build, and a typo in a header did the same. A program of its own lies
outside every package's tree; one that lives with a package, such as a
benchmark or a demo, is a module of it, as Cargo's examples and benches
share their package's dependencies.
