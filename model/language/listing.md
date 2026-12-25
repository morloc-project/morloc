# Listing

`morloc list`: what is installed, the declarations a module or program
provides, a full table of every entry for `grep` and `awk`, one name's
detail, and JSON of each.
Prefix: LIST.

Notation: in a line form, `<x>` is a slot, `[x]` is present only when it
applies, and `TAB` is one tab character. An entry is anything a module
declares, implements or offers: a term, method, class, instance, fixity,
type, constructor, sourced name, native type mapping or effect.

## Views

### LIST-20 The arguments choose the view
Intent: ruled 2026-12-17
Tests: spec-list-20-1
Code: conforms 2026-12-17

- No argument and no `-a`: the inventory (LIST-21).
- An argument without `:` that selects installed modules or programs
  (LIST-2): their pages (LIST-22, LIST-23).
- An argument with `:`, or a bare word that selects nothing: the detail of
  a name (LIST-24, LIST-15).
- `-a`: the table (LIST-1), of every installed module and program, or of
  those the arguments select. A name argument (LIST-24) with `-a` is
  refused.

Arguments are handled in the order given and their output is written in
that order. `-d` adds descriptions in every view (LIST-12), `-r` adds
re-exported entries to pages and the table (LIST-26), `--registered` adds
registered programs to the inventory (LIST-28), and `--json` writes any
view as JSON (LIST-16). There are no other output options.

Why: 2026-12-17, the full table runs to tens of thousands of lines and
about a second; the usual questions are what is installed and what a
function's signature is.

### LIST-2 An argument selects modules and programs by name or glob
Intent: ruled 2026-12-17
Tests: spec-list-2-1, spec-list-2-2
Code: conforms 2026-12-17

An argument without `:` is matched whole against the keys of installed
modules and the names of installed programs: as a name, or as a glob when
it holds `*`, `?` or `[`. The modules that implement a module are other
modules, so a name selects only itself; a glob may select them. A glob
that matches nothing is refused, naming it. A word that matches nothing
is a name argument (LIST-24).

Why: 2026-12-14, `morloc list root` printed every module whose name holds
the letters r, o, o, t in order, implementations and unrelated packages
included.

### LIST-24 `MODULE:NAME` selects one name's detail
Intent: ruled 2026-12-17
Tests: spec-list-24-1
Code: conforms 2026-12-17

An argument holding `:` is split at its first colon into a module part
and a name; a module key never holds a colon. The module part selects as
LIST-2 does, and NAME is matched whole against the names of the entries
each selected module offers an importer (LIST-11). An empty module part
selects the modules that declare NAME, not those that only re-export or
implement it. A bare word that selects no module or program and holds no
glob character is read as `:<word>`. Every match is shown in detail
(LIST-15); an argument with no match is refused, naming it.

Why: 2026-12-17, several installed modules share their name with a root
term, so a module and a name cannot be told apart by looking them up, and
`.` already marks a submodule in a module key.

## Inventory

### LIST-21 The inventory is one line per installed module and program
Intent: ruled 2026-12-17
Tests: spec-list-21-1
Code: conforms 2026-12-17

A line is

    <name> <kind> <version> <library> <hash> <reason> <time> [<synopsis>]

- name: the module's key or the program's name; kind: `module` or
  `program`.
- version: the package version; library: the module's library.
- hash: the first eight hex digits of the installed commit.
- reason: `explicit`, or `auto` for a module installed as a dependency; a
  program is `explicit`.
- time: the install time in UTC, `YYYY-MM-DDTHH:MM:SSZ`.
- synopsis: with `-d` only (LIST-12).

A field with no value is `-`. Fields are separated by spaces and padded so
each column aligns, and no field but the synopsis holds whitespace. Lines
are sorted by name, a module before a program of the same name. The
inventory reads the install records and program manifests, never a
module's source.

Why: 2026-12-17, the default answers what is installed, from which
library and commit, and when.

### LIST-28 `--registered` adds the registered programs to the inventory
Intent: ruled 2026-12-19
Tests: spec-list-28-1
Code: conforms 2026-12-19

In a managed environment, `--registered` adds one line per program
registered there (`morloc make --register`, DEP-17 in mim's model) to the
inventory:

    <name> registered - - - explicit - <source>

The source is the file it was registered from, followed by ` (missing)`
when that file no longer exists; it stands where the synopsis does, with
or without `-d`. With `--json` each is an object holding its record's
fields and `"kind": "registered"`. Outside a managed environment, and
with arguments or `-a`, `--registered` is refused. Lines are sorted with
the others by name.

Why: 2026-12-19, registering keeps a program's dependencies in the
environment without installing it; the user sees, and can unregister,
what holds the environment's packages.

## Pages

### LIST-22 A module page is one declaration per line
Intent: ruled 2026-12-17
Tests: spec-list-22-1, spec-list-22-2
Code: conforms 2026-12-17

A module's page has one line per function and type of the module
(LIST-26): a term's signature (LIST-4, LIST-5), a method as LIST-25 writes
it, a type as LIST-27. Classes, instances, constructors, fixities, sourced
names, native mappings and effects have no line; a class and its
instances are found by the class's name (LIST-24). Lines come in
declaration order (LIST-14), and a repeated line is written once. With
`-d`, a line whose entry has a description ends in ` -- <description>`.

When the command names more than one module or program, or an argument is
a glob, every line of every page starts with `<name>: `, the module or
program it belongs to.

Why: 2026-12-17, a page is for recalling a signature: each line reads as
the code that would declare it, and its first word says what it is.
Classes and instances are seldom what a reader wants, and an
implementation module's page was mostly instance lines.

### LIST-27 A type on a page
Intent: ruled 2026-12-17
Tests: spec-list-27-1, spec-list-27-2
Code: conforms 2026-12-17

A `type`, `newtype` or `data` declaration is written in full, as LIST-9
writes it. A `record`, `object` or `table` is written as its head alone,
`<record|object|table> <name> [<parameters>]`; its fields are in its
detail (LIST-15).

Why: 2026-12-17, a record's fields make a page line too wide to read, and
a rule by kind, not by width, keeps a type's line the same shape as it
grows.

### LIST-25 A method on a page is a signature constrained by its class
Intent: ruled 2026-12-17
Tests: spec-list-25-1, spec-list-25-2
Code: conforms 2026-12-17

A method's line is the signature a term of the method's type would have,
with the class over its variables as the first of its constraints and the
method's own constraints after it.

Why: 2026-12-17, the constrained signature is how the method is used.

### LIST-23 A program page lists its commands
Intent: ruled 2026-12-17
Tests: spec-list-23-1
Code: conforms 2026-12-17

A program's page has one line per command, the command's declaration as
LIST-13 writes it, in the order the program's help lists them, and
nothing else. A name that is both a module and a program gives the
module's page, then the program's. LIST-22's prefix and `-d` apply.

### LIST-26 A page lists the module's own entries, and `-r` the re-exports
Intent: ruled 2026-12-17
Tests: spec-list-26-1, spec-list-26-2
Code: conforms 2026-12-17

Without `-r`, a module's page and table rows hold the module's own
entries, among those it exports: what a module of its own package
declares, and each term its package implements, by a source or a morloc
definition, without declaring it, shown with the declaration it
implements. With `-r` they hold everything LIST-11 lists.

Why: 2026-12-17, an implementation module's page answers what it
provides; the importer's view repeated every declaration of a family
under each of its modules.

### LIST-11 With `-r`, a module lists what a module importing it sees
Intent: ruled 2026-12-17
Tests: spec-list-11-1, spec-list-11-2, spec-list-11-3
Code: conforms 2026-12-17

The entries `-r` lists are exactly those that `import <module>` brings
into scope, under the names it brings them in as: `import m (x as y)`
re-exported lists `y`, and a re-exported entry is listed under every
module that offers it. The detail and JSON name the module that declares
each entry.

Why: 2026-12-15, "what you see in `morloc list` is exactly what any module
importing would see"; 2026-12-17, this view moved under `-r`.

## Table

### LIST-1 The table is one row per entry
Intent: ruled 2026-12-17
Tests: spec-list-1-1
Code: conforms 2026-12-17

`-a` writes one line per entry and nothing else: no header, no blank
line, no section title. A line is

    <module> TAB <kind> TAB <name> TAB <declaration>

and with `-d`, one more field, `TAB <description>` (LIST-12). Every line
of one table has the same number of fields, and no field holds a tab or a
newline: a docstring cannot hold a tab (DOC-8), and any other tab, newline
or carriage return in a field is written as a space. Warnings and
refusals go to standard error, in every view.

Why: 2026-12-14, a full dump filtered by `grep` and `awk` replaces search
flags; one entry per line and a kind field keep each filter one command.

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

### LIST-13 Module, program and command rows
Intent: ruled 2026-12-14
Tests: spec-list-13-1
Code: conforms 2026-12-16

Installed programs are in the table beside modules, as rows of the same
form. The declaration of a `module` row is `module <key> <version>`, of a
`program` row `program <name>`, and of a `command` row
`<command> :: <argument types> -> <return type>`, from the types the
program's manifest records.

### LIST-14 Entries come in a fixed order
Intent: proposed
Tests: spec-list-14-1
Code: conforms 2026-12-17

In the table, modules by key, then programs by name; on pages, the
modules and programs in the order the arguments select them, a glob's
matches by name. Within a module, its `module` row, then the entries of
its own package's modules, the entry module first, then with `-r` those of
the modules it imports, in import order; within each module, its entries
in declaration order. A repeated row is written once. Within a program,
its `program` row, then its commands in the order its help lists them.

## Declarations

### LIST-4 A term shows its declared signature with every constraint
Intent: ruled 2026-12-14
Tests: spec-list-4-1
Code: conforms 2026-12-16

A term's declaration is its signature as declared, printed on one line
from the parsed declaration: its constraints, its type variables with the
names written, its aliases unexpanded, its effects, and no argument
docstrings. An operator is written in parentheses.

Why: 2026-12-14, rows showed the inferred type with constraints dropped and
variables renamed, so `concat :: [a] -> a` read as a total function.

### LIST-5 A term without a signature
Intent: proposed
Tests: spec-list-5-1
Code: conforms 2026-12-16

The declaration of an exported term with no signature is its name alone.
An inferred type is not shown until a displayed inferred type carries its
constraints (issues/typecheck.md, constraints dropped from displayed types).

### LIST-6 A method row names its class
Intent: ruled 2026-12-14
Tests: spec-list-6-1
Code: conforms 2026-12-16

The declaration of a `method` row in the table is

    class [<superclasses> =>] <class> <variables>: <method> :: <type>

with the method's type as LIST-4 writes a term's. A page writes a method
as LIST-25 does.

### LIST-7 Every class has a class row
Intent: proposed
Code: conforms 2026-12-16

Every exported class, with or without methods, has a `class` row whose
declaration is `class [<superclasses> =>] <class> <variables>`.

### LIST-8 A record's declaration holds its fields on one line
Intent: ruled 2026-12-14
Tests: spec-list-8-1
Code: conforms 2026-12-16

The declaration of a `record`, `object` or `table` in the table and the
detail is

    <record|object|table> <name> [<parameters>] {<field> :: <type>, ...}

with every field in declared order, an included record as `..<type>
[hiding (<field>, ...)]` in its place, and no docstrings. A long line is
acceptable.

### LIST-9 Other type declarations in full
Intent: proposed
Tests: spec-list-9-1
Code: conforms 2026-12-16

A `type`, `newtype` or `data` declaration is printed on one line, without
docstrings or `deriving` clauses: an alias's right-hand side, a newtype's
representation, a `data` type's constructors with their fields. A type
with no general definition is `type <name> [<parameters>]`. A
`constructor` row's declaration is `data <type> [<parameters>]:
<constructor> :: <fields> -> <type> [<parameters>]`. Per-language mappings
(`type Py => ...`) are `native` rows (LIST-18).

### LIST-10 Instances and fixities
Intent: proposed
Tests: spec-list-10-1
Code: conforms 2026-12-16

An instance's declaration is its head, `instance [<context> =>] <class>
<types>`, without its body; a derived instance is listed as a declared
one. With `-r`, a module lists every instance it can see whose class, or a
type named in whose head, it exports, as well as its own (LIST-26). A
`fixity` row's declaration is the fixity declaration, `infixl <n> (<op>)`,
`infixr` or `infix`, for each operator that is an exported term or a
method of an exported class.

### LIST-12 The description is the first line of the docstring
Intent: ruled 2026-12-17
Tests: spec-list-12-1, spec-list-12-2, spec-list-12-3, spec-list-12-4, spec-list-12-5, spec-list-12-6, spec-list-12-7
Code: conforms 2026-12-17

`-d` adds each entry's description in every view (LIST-21, LIST-22,
LIST-1). It is the first line of the entry's docstring (D2), or empty when
the entry has none; classes, instances and effects included. A term's
docstring is the one on its definition when it has one there, else the
one on its signature, as the program's help takes it. A module's is the
package's synopsis as its install record holds it. A program's or a
command's is the one its manifest records.

### LIST-18 Source and native-type rows
Intent: proposed
Tests: spec-list-18-1
Code: conforms 2026-12-16

The table lists how a module's own package implements terms and types: a
`source` row for each sourced name, `[instance <head>: ]source <lang> from
"<path>" ("<foreign>" as <name>)`, and a `native` row for each
per-language type mapping. These rows come only from the module's own
package, with or without `-r`, so `awk` finds which modules implement a
term.

## Detail

### LIST-15 The detail of a name
Intent: ruled 2026-12-19
Tests: spec-list-15-1, spec-list-15-2, spec-list-15-3, spec-list-15-4, spec-list-15-5, spec-list-15-6, spec-list-15-7, spec-list-15-8, spec-list-15-9, spec-list-15-10
Code: conforms 2026-12-19

The detail shows each entry LIST-24 selects as its morloc source text,
once, then where it is declared, then what implements it. Nothing the
source text says is repeated: there is no kind line and no separate
declaration line.

An entry's block is, in order:

1. Its source text as written, with the docstring above it. A term or
   method is preceded by the fixity of the same name in the same module,
   as `infix[lr] <precedence> (<op>)`, and that fixity is not shown
   again on its own. A method is shown inside its class head,
   `class <head> where`, with its own lines indented below it. A
   `record`, `object` or `table` shows its docstring, its head
   (`record <Name>`) and its fields, one line each: name, type, and the
   first line of the field's docstring, in aligned columns. A program
   command, which has no source text, shows its docstring as `--'` lines
   above its declaration.
2. For a term with exactly one implementation, written in morloc in the
   file that declares the term: that definition's source text.
3. `in <module>`, the module that offers the entry, when the argument did
   not name exactly one module (an empty module part, or a glob).
4. `at <file>:<line>`, the absolute path of the file that declares it.
5. For a term or method, every other implementation, after a blank line,
   in aligned columns. A sourced one is its language, its foreign name in
   double quotes and the absolute path of its file (empty for a builtin);
   one written in morloc is `morloc` and its file and line, with its source
   text indented below. A method's implementations are grouped under each
   instance head (`instance <Class> <type>`), in the order the heads are
   first met. Foreign source code is never shown, only its path.

Every line but the source text and the definition is indented, `in` and
`at` by two spaces.
The instances among the selected entries follow the other entries, after a
blank line, one line each: the instance head and the file and line where
it is declared. No line names a module that the path beside it already
shows. Blocks are separated by a blank line. The detail is for reading; it
is not rows.

Why: 2026-12-19, the detail stated a name's module up to five times, its
declaration twice and an operator's fixity as a second block, and showed a
record's fields three times; the source text already carries all of it.
2026-12-17, a record's fields and a class's instances were moved off the
page to here; one block per instance buried the class.

## Output

### LIST-16 `--json` writes any view in full
Intent: ruled 2026-12-17
Tests: spec-list-16-1, spec-list-16-2
Code: conforms 2026-12-17

`--json` takes every selection the views take and writes one JSON array:
for the inventory, one object per module and program holding every field
its install record or manifest holds; for pages and the table, one object
per entry holding every field of its row, the description, the whole
docstring and everything of its detail; for a name, one object per entry
as the detail shows it. The output does not depend on `-d`.

## Sources

### LIST-17 Entries are read from the installed sources
Intent: proposed
Code: conforms 2026-12-16

Pages, the table and the detail parse each installed module's source as
they list it; an install records no part of a module's interface. A
parsed interface may be kept and reused while the compiler and every file
it was read from are unchanged.

Why: an interface recorded at install time goes stale when a module it
re-exports is reinstalled, and is empty for an install that skipped
typechecking.

### LIST-19 A record a listing cannot use is refused by name
Intent: proposed
Tests: spec-list-19-1
Code: conforms 2026-12-17

An install record or program manifest that cannot be read, and a module
whose source cannot be parsed, give no lines beyond what the inventory
shows of it. A listing names each on standard error, lists everything
else, and exits with a non-zero status; so does a detail or JSON listing
whose implementations (LIST-15) cannot all be read. A record that names
no module is never listed.
