# Type composition

Building a `data` type or a record from the members of others: inclusion
(`..T`), removal (`hiding`), and what the composed type is. Prefix: COMP.

A `data` type's members are its constructors; a record's members are its
fields.

### COMP-1 `..T` stands for T's members
Intent: ruled 2026-12-12
Tests: spec-comp-1-1, spec-comp-1-2, spec-comp-1-3, spec-comp-1-4, spec-comp-1-5, spec-comp-1-6, spec-comp-1-7, spec-comp-1-8, spec-comp-1-9, spec-comp-1-10, spec-comp-1-11, spec-comp-1-12
Code: conforms 2026-12-13

In a `data` declaration, `..T a1 ... ak` in the constructor list stands for
the constructors of the `data` type `T`, in `T`'s order, at that position:
`data DNAX = ..DNA | N 'N'`. In a record declaration, `..T a1 ... ak` in
the field list stands for the fields of the record `T`. A declaration may
hold several inclusions beside members of its own. Including a record in a
`data` type, a `data` type in a record, or any other type is an error, as
is an inclusion that leads back to the declaration that makes it.

### COMP-2 `hiding` removes members
Intent: ruled 2026-12-12
Tests: spec-comp-2-1, spec-comp-2-2, spec-comp-2-3, spec-comp-2-4, spec-comp-2-5, spec-comp-2-6, spec-comp-2-7, spec-comp-2-8
Code: conforms 2026-12-13

`..T hiding (m1, ..., mn)` stands for `T`'s members except those named.
Naming a member `T` does not have, or an empty list, is an error (as
MOD-22). A declaration left with no member is an error.

### COMP-3 A composed type is a new type
Intent: ruled 2026-12-12
Tests: spec-comp-3-1, spec-comp-3-2, spec-comp-3-3, spec-comp-3-4, spec-comp-3-5, spec-comp-3-6
Code: conforms 2026-12-13

A declaration with inclusions means what the declaration with every
inclusion written out would mean (COMP-4 to COMP-7). The type is distinct
from every type it includes (TEQ-6). It inherits no instance, no deriving
clause, no native form and no docstring of its own from them; it derives
as any declaration does (DERIV-6).

### COMP-4 An included member keeps its docstring and directives
Intent: ruled 2026-12-12
Tests: spec-comp-4-1, spec-comp-4-2
Code: conforms 2026-12-13

An included constructor or field carries the docstring and directives
(`@arg`, `@default`, `@unroll`, ...) of its declaration, checked at its
type in the composed declaration as if written there.

### COMP-5 A later member replaces an earlier one of the same name
Intent: ruled 2026-12-14
Tests: spec-comp-5-1, spec-comp-5-2, spec-comp-5-3, spec-comp-5-4, spec-comp-5-5, spec-comp-5-6, spec-comp-5-7, spec-comp-5-8, spec-comp-5-9, spec-comp-5-10
Code: conforms 2026-12-14

After expansion, of two members of one name of which at least one comes
from an inclusion, the later replaces the earlier: the declaration means
what it would with the earlier one hidden (COMP-2), and the later one
keeps its own type, docstring, directives and place. It is an error naming
both origins for two members written in the declaration itself to share a
name, and, after replacement, for two alphabet constructors to share a
symbol, two constructors' names to differ only in letter case (SUM-2), or
two fields to give one command-line flag. Alphabet and ordinary
constructors may not mix (SUM-8).

Why: ruled 2026-12-14, reversing 2026-12-12; unions of overlapping types
are common, alphabets above all, and refusing each overlap made every
union a list of hidden members. Replacement goes by name, never by symbol.

### COMP-6 Tags follow the expanded declaration
Intent: ruled 2026-12-12
Tests: spec-comp-6-1
Code: conforms 2026-12-13

A constructor's tag is its position in the expanded declaration (DERIV-2);
an alphabet constructor's is its symbol (SUM-8). Order and comparison
follow (SUM-5, DERIV-3).

### COMP-7 An inclusion is fully applied
Intent: ruled 2026-12-12
Tests: spec-comp-7-1, spec-comp-7-2, spec-comp-7-3, spec-comp-7-4, spec-comp-7-5
Code: conforms 2026-12-13

`..T a1 ... ak` gives `T` all its parameters. The arguments are types over
the composed declaration's parameters and are substituted into the
included members; a variable that is not a parameter of the composed type
is an error (as ALIAS-2).

### COMP-8 An included type's references to itself name the composed type
Intent: ruled 2026-12-12
Tests: spec-comp-8-1, spec-comp-8-2, spec-comp-8-3, spec-comp-8-4, spec-comp-8-5, spec-comp-8-6, spec-comp-8-7
Code: conforms 2026-12-13

In the included members, every occurrence of the included type, at any
depth and after alias expansion, is replaced by the composed type:
`data ExprX = ..Expr | Mul ExprX ExprX` gives `Add :: ExprX -> ExprX ->
ExprX`. This requires the inclusion's arguments to be distinct type
variables of the composed type; an inclusion of a self-referencing type at
other arguments is an error. Including a type that lies on a cycle through
another declared type is an error naming the cycle. The result is checked
by SUM-7.

### COMP-9 Converting between composed types
Intent: open
Code: unaudited

Between types that differ only at alphabets, `@widen` and `@narrow`
convert (INTR-10, INTR-11). Otherwise no intrinsic converts a value of one
type to a type composed from it; such a conversion is written as a match. An intrinsic is worth adding only
if it is cheaper than the match. On the wire a value of `S` is already a
value of `..S | ...` when `..S` comes first with no `hiding` (and always
for an alphabet, whose bytes are its symbols, SUM-8), so a conversion at a
crossing could decode the value as the target type at no cost. Inside a
pool each type has its own native form: only alphabets in R and Rust, and
a single alphabet value in C++, convert without a rebuild. Candidates:
(a) record projection by field name (`S -> T` where every field of `T` is
a field of `S`), the conversion most tedious by hand; (b) widening between
`data` types, free at a crossing; (c) narrowing `S -> ?T`, decided one
constructor at a time, as generic-lens `projectSub`, OCaml polymorphic
variants and PureScript `contract` offer it. Deep narrowing through
recursion must tell an absent child from one that fails to narrow, which
`?(?T) == ?T` (OPT-2) merges.

### COMP-10 Renaming a member on inclusion
Intent: open
Code: unaudited

A member is changed today by declaring it again after the inclusion
(COMP-5), which repeats its type, docstring and directives. Candidates:
(a) keep only redeclaring; (b) a renaming clause, `..T renaming (old as new)`,
keeping the member's type, docstring and directives under the new name.

### COMP-11 Two inclusions declaring one alphabet symbol
Intent: retired 2026-12-14
Code: unaudited

Settled by COMP-5: a later constructor of the same name replaces the
earlier one, and two of different names sharing a symbol are an error.

### COMP-12 Comparison order of a composed type
Intent: open
Code: unaudited

A composed `data` type orders its constructors by their place in the
expanded declaration (COMP-6, SUM-5, DERIV-3), so where `..T` is written
decides how `T`'s constructors compare with the new ones, and an upstream
change to `T` reorders them. Whether a sum type should have a derived `<`
at all is open in SUM-5; this item waits on that survey (SUM-5, DERIV-3,
DERIV-6).
