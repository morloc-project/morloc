# Listing

`morloc list`: the interface of installed modules and programs, printed as
rows for `grep`, `cut` and `awk`, as one term's detail, or as JSON.
Prefix: LIST.

Notation: in a row form, `<x>` is a slot, `[x]` is present only when it
applies, and `TAB` is one tab character.

## Rows

### LIST-1 A listing is one row per entry
Intent: ruled 2026-12-14
Tests: spec-list-1-1
Code: conforms 2026-12-16

`morloc list` writes to standard output one line per entry and nothing
else: no header, no blank line, no section title. A line is

    <module> TAB <kind> TAB <name> TAB <declaration>

and with `-v`, one more field, `TAB <description>` (LIST-12). `-v` is the
only verbosity level. Every line of one listing has the same number of
fields, and no field holds a tab or a newline: a docstring cannot hold a
tab (DOC-8), and any other tab, newline or carriage return in a field is
written as a space. Warnings and refusals go to standard error.

Why: 2026-12-14, a full dump filtered by `grep` and `awk` replaces search
flags; one entry per line and a kind field keep each filter one command.

### LIST-2 A name selects exactly the rows of that module or program
Intent: ruled 2026-12-14
Tests: spec-list-2-1
Code: conforms 2026-12-16

`morloc list` with no argument lists every installed module and program.
`morloc list NAME` lists exactly the rows whose first field is NAME, and
refuses, naming NAME, when no installed module or program is named NAME.
NAME is matched whole, never as a pattern, and the modules that implement
a module (`root-py` for `root`) are other modules, so they are not
selected with it. A term is found across modules by its name field
(LIST-3), not by a flag.

Why: 2026-12-14, `morloc list root` printed every module whose name holds
the letters r, o, o, t in order, implementations and unrelated packages
included.

### LIST-3 The kind field names what an entry is
Intent: proposed
Code: conforms 2026-12-16

The kinds, and the name field of each:

| Kind | Entry | Name field |
|---|---|---|
| `module` | an installed module | its key, as the first field |
| `program` | an installed program | its name, as the first field |
| `command` | a command of an installed program | what the user types after the program name (CMD-3 group included); a program with one command and no group accepts it or nothing |
| `term` | an exported term | the term |
| `class` | a class | the class |
| `method` | one method of a class | the method |
| `instance` | an instance | the class |
| `fixity` | an operator's fixity | the operator |
| `type` | a `type`, `newtype`, `record`, `object`, `table` or `data` declaration | the type |
| `constructor` | one constructor of a `data` type | the constructor |
| `source` | a sourced name (LIST-18) | the morloc name |
| `native` | a per-language type mapping (LIST-18) | the type |
| `effect` | an `effect` declaration | the effect |

An operator's name field is the operator without parentheses. A name that
begins with two underscores is the compiler's and is not listed.

### LIST-4 A term's row shows its declared signature with every constraint
Intent: ruled 2026-12-14
Tests: spec-list-4-1
Code: conforms 2026-12-16

The declaration of a `term` row is the term's signature as declared,
printed on one line from the parsed declaration: its constraints, its type
variables with the names written, its aliases unexpanded, its effects, and
no argument docstrings. An operator is written in parentheses.

Why: 2026-12-14, rows showed the inferred type with constraints dropped and
variables renamed, so `concat :: [a] -> a` read as a total function.

### LIST-5 A term without a signature
Intent: proposed
Tests: spec-list-5-1
Code: conforms 2026-12-16

The declaration of an exported term with no signature is its name alone.
An inferred type is not shown until a displayed inferred type carries its
constraints (issues/typecheck.md, constraints dropped from displayed types).

### LIST-6 Each class method is one row that names its class
Intent: ruled 2026-12-14
Tests: spec-list-6-1
Code: conforms 2026-12-16

The declaration of a `method` row is

    class [<superclasses> =>] <class> <variables>: <method> :: <type>

with the method's type as LIST-4 writes a term's.

### LIST-7 Every class has a class row
Intent: proposed
Code: conforms 2026-12-16

Every exported class, with or without methods, has a `class` row whose
declaration is `class [<superclasses> =>] <class> <variables>`.

### LIST-8 A record's row holds its fields on one line
Intent: ruled 2026-12-14
Tests: spec-list-8-1
Code: conforms 2026-12-16

The declaration of a `record`, `object` or `table` row is

    <record|object|table> <name> [<parameters>] {<field> :: <type>, ...}

with every field in declared order, an included record as `..<type>
[hiding (<field>, ...)]` in its place, and no docstrings. A long line is
acceptable.

### LIST-9 Other type declarations are rows in full
Intent: proposed
Tests: spec-list-9-1
Code: conforms 2026-12-16

A `type`, `newtype` or `data` declaration's row holds the declaration on
one line, without docstrings or `deriving` clauses: an alias's right-hand
side, a newtype's representation, a `data` type's constructors with their
fields. A type with no general definition is `type <name> [<parameters>]`.
A `constructor` row's declaration is `data <type> [<parameters>]:
<constructor> :: <fields> -> <type> [<parameters>]`. Per-language mappings
(`type Py => ...`) are `native` rows (LIST-18).

### LIST-10 Instance and fixity rows
Intent: proposed
Tests: spec-list-10-1
Code: conforms 2026-12-16

An `instance` row's declaration is the instance head, `instance
[<context> =>] <class> <types>`, without its body; a derived instance is
listed as a declared one. A module lists the instances declared in its own
package, and every other instance it can see whose class, or a type named
in whose head, it exports. A `fixity` row's declaration is the fixity
declaration, `infixl <n> (<op>)`, `infixr` or `infix`, for each operator
that is an exported term or a method of an exported class.

### LIST-11 A module lists what a module importing it sees
Intent: ruled 2026-12-15
Tests: spec-list-11-1, spec-list-11-2, spec-list-11-3
Code: conforms 2026-12-16

The terms, types and classes a module lists are exactly those that
`import <module>` brings into scope, under the names it brings them in as:
`import m (x as y)` re-exported lists `y`, and a re-exported entry is a row
under every module that offers it. The detail and JSON name the module
that declares each entry.

Why: 2026-12-15, "what you see in `morloc list` is exactly what any module
importing would see".

### LIST-12 The description is the first line of the docstring
Intent: ruled 2026-12-14
Tests: spec-list-12-1, spec-list-12-2, spec-list-12-3, spec-list-12-4, spec-list-12-5, spec-list-12-6, spec-list-12-7
Code: conforms 2026-12-16

The `-v` field is the first line of the entry's docstring (D2), or empty
when the entry has none; classes, instances and effects included. A
term's docstring is the one on its definition when it has one there, else
the one on its signature, as the program's help takes it. A
`module` row's is the module's docstring, or the package's synopsis when
the module has none. A `program` row's is empty.

### LIST-13 Module, program and command rows
Intent: ruled 2026-12-14
Tests: spec-list-13-1
Code: conforms 2026-12-16

Installed programs are listed beside modules, as rows of the same form.
The declaration of a `module` row is `module <key> <version>`, of a
`program` row `program <name>`, and of a `command` row
`<command> :: <argument types> -> <return type>`, from the types the
program's manifest records.

### LIST-14 Rows come in a fixed order
Intent: proposed
Tests: spec-list-14-1
Code: conforms 2026-12-16

Modules by key, then programs by name. Within a module, its `module` row,
then the entries of its own package's modules, the entry module first,
then those of the modules it imports, in import order; within each module,
its entries in declaration order. A repeated row is written once. Within a
program, its `program` row, then its commands in the order its help lists
them.

## Detail

### LIST-15 A module and a name select that name's full detail
Intent: ruled 2026-12-14
Tests: spec-list-15-1, spec-list-15-2, spec-list-15-3, spec-list-15-4
Code: conforms 2026-12-16

`morloc list MODULE NAME` shows every entry of MODULE whose name field is
NAME, and refuses, naming both, when there is none. For each entry it
shows: its declaration as its row has it; its kind; the module and the
file and line where it is declared; the morloc source text of its
declaration, with the docstring above it as written; and, for a term or
method, each installed implementation: a morloc definition with its file,
line and source text, or a sourced one with its language, instance head,
foreign name and the absolute path of its file. Foreign source code is
never shown, only its path. The detail is for reading; it is not rows.

### LIST-16 `--json` carries everything
Intent: ruled 2026-12-14
Tests: spec-list-16-1
Code: conforms 2026-12-16

`--json` takes the same selections as LIST-2 and LIST-15 and writes one
JSON array with one object per row, holding every field of the row, the
description, the whole docstring, and everything of the detail, at any
verbosity.

## Sources

### LIST-17 A listing is read from the installed sources
Intent: proposed
Code: conforms 2026-12-16

A listing parses each installed module's source as it lists it; an
install records no part of a module's interface. A parsed interface may be
kept and reused while the compiler and every file it was read from are
unchanged.

Why: an interface recorded at install time goes stale when a module it
re-exports is reinstalled, and is empty for an install that skipped
typechecking.

### LIST-18 Source and native-type rows
Intent: proposed
Tests: spec-list-18-1
Code: conforms 2026-12-16

A module lists how its own package implements terms and types: a `source`
row for each sourced name, `[instance <head>: ]source <lang> from
"<path>" ("<foreign>" as <name>)`, and a `native` row for each
per-language type mapping. These rows come only from the module's own
package, never from the modules it imports, so `awk` finds which modules
implement a term.

### LIST-19 A record a listing cannot use is refused by name
Intent: proposed
Tests: spec-list-19-1
Code: conforms 2026-12-16

An install record or program manifest that cannot be read, and a module
whose source cannot be parsed, give no rows beyond the module's own. The
listing names each on standard error, lists everything else, and exits
with a non-zero status; so does a detail or JSON listing whose
implementations (LIST-15) cannot all be read. A record that names no module is never listed.
