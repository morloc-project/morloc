# Dump

`morloc dump`: a program as the compiler holds it at one stage, for a person
or an agent to read. Prefix: DUMP.

## Command

### DUMP-1 A dump names a stage, then a script
Intent: proposed
Tests: spec-dump-1-1
Code: conforms 2026-12-15

    morloc dump [STAGE] [SCRIPT]

STAGE is one of, in compiler order:

| Stage | Shows |
|---|---|
| `parse` | the main module as parsed (DUMP-4) |
| `types` | each term's typed tree (DUMP-5) |
| `placement` | each command's calls and the language each runs in (DUMP-6) |
| `pools` | each pool's functions (DUMP-7) |

STAGE defaults to `placement` and SCRIPT to `main.loc`. A single argument
that is a stage name is the stage. Any other arguments are refused with a
message that names the stages. The rendering goes to standard output;
warnings and errors go to standard error.

### DUMP-2 A failure shows the last stage reached
Intent: proposed
Tests: spec-dump-2-1, spec-dump-2-2, spec-dump-2-3, spec-dump-2-4
Code: conforms 2026-12-24

When the compiler stops before the stage asked for, the dump renders the
last stage it completed, writes a line to standard error that names both
stages, then the error, and exits with failure. A failure in parsing renders
nothing, and so does a failure to resolve imports or group operators, since
`parse` shows the grouped program (DUMP-4). The stage shown never replaces
the failure with one of its own: if a `-t` name is one that stage does not
have, nothing is rendered. When nothing is rendered, the line naming the
stages is left out.

### DUMP-3 A term selects itself and what it reaches
Intent: proposed
Tests: spec-dump-3-1
Code: conforms 2026-12-15

`-t NAME` (`--term`, repeatable) keeps only the named terms: at `parse`, the
declarations of that name; at `types` and `placement`, the term's tree and
the helper trees it calls; at `pools`, the term's manifold and every
manifold reachable from it through calls, across pools. A NAME the program
does not have is refused, naming the terms it has.

## Stages

### DUMP-4 Parse shows the main module with its operators grouped
Intent: proposed
Tests: spec-dump-4-1
Code: conforms 2026-12-15

The main module's declarations, one per line, each followed by
`-- FILE:LINE`. Infix operators are grouped by their fixities and written
prefix, and every application is parenthesized, so the grouping the parser
chose is visible. Imported modules are not shown.

### DUMP-5 Types shows every call with its type and its languages
Intent: proposed
Tests: spec-dump-5-1
Code: conforms 2026-12-15

Each root tree: its signature, constraints included, and `-- FILE:LINE` of
its definition; below it one line per node, indented by depth, giving the
node's type. A named call lists in brackets the languages that implement it
(`morloc` for a definition in morloc). A definition in the main module is
shown below its use; an imported one is shown by name only.

### DUMP-6 Placement shows each command's calls and crossings
Intent: proposed
Tests: spec-dump-6-1, spec-dump-6-2
Code: conforms 2026-12-15

A command is a tree rooted at an export; every other tree is a helper,
whatever its name. One line per named call, after inlining, in columns: the name, the language
its implementation runs in, and the file and sourced name of that
implementation. A line whose language differs from the line above it ends
with `FROM->TO :: TYPE`, the crossing and the type that crosses. Commands
come in export order, then the helper trees they call. A command the nexus
evaluates has the language `nexus`. A generic export, which is never placed
(SIG-5), is shown as at `types`. A last line gives the pool languages and
the number of crossings. With `-v`, the COST-11 check runs and each failure
is listed after it.

### DUMP-7 Pools shows the functions the translators receive
Intent: proposed
Tests: spec-dump-7-1, spec-dump-7-2
Code: conforms 2026-12-15

Each pool, then each of its manifolds as the language translators receive
it: a header with the manifold's name, the command it implements if any,
and its parameters with their types; then one statement per line. A
statement that runs only on one branch, inside a thunk or inside a loop is
written inside it. Manifolds and variables carry the names the generated
code gives them, which are the names `morloc make` gives them in the same
program. A last line counts the serializations, deserializations and
foreign calls shown.

### DUMP-8 A language selects its pool
Intent: proposed
Tests: spec-dump-8-1
Code: conforms 2026-12-15

`-l LANG` (`--lang`) keeps only the pool of LANG at `pools`. A LANG the
program has no pool in is refused, naming its pools.

### DUMP-9 The tree form names the compiler's constructors
Intent: proposed
Tests: spec-dump-9-1
Code: conforms 2026-12-15

`--ast` renders each stage as the compiler's own tree: one node per line,
named by its constructor, with its node id, and at `types` and `placement`
its type. At `pools` it names each manifold, statement and expression by its
constructor.
