# Sum types

`data` declarations, constructors, recursive and parameterized data. Prefix: SUM.

### SUM-1 A `data` declaration lists a closed set of constructors
Intent: proposed
Code: conforms 2026-10-21

`data D a1 ... ak = C1 T11 ... | ... | Cn Tn1 ...` declares `D` with exactly
the constructors `C1 ... Cn`. Each `Ci` is a curried term of type
`Ti1 -> ... -> D a1 ... ak` and partially applies like any function.
Fields are positional and unnamed; matching is the only way to read them.
A declaration has at least one constructor once its inclusions are
expanded (COMP-2).

### SUM-2 A constructor takes its type from its name or its context
Intent: ruled 2026-12-12
Tests: spec-sum-2-1, spec-sum-2-2, spec-sum-2-3, spec-sum-2-4, spec-sum-2-5, spec-sum-2-6, spec-sum-2-7, spec-sum-2-8, spec-sum-2-9, spec-sum-2-10, spec-sum-2-11, spec-sum-2-12, spec-sum-2-13, spec-sum-2-14, spec-sum-2-15, spec-sum-2-16, spec-sum-2-17
Code: conforms 2026-12-12

A constructor name may belong to several `data` types in scope. A name
that belongs to one fixes the type without a signature. A name that
belongs to several takes its type from the top-level definition it is used
in: by the end of that definition's inference its result type must be one
of them, fixed by the signature, an annotation `(X :: B)` or unification;
literal defaulting and instance selection do not fix it. Otherwise the use
is an error naming the candidate types. Two constructors of one type may
not share a name or differ only in letter case. Same-named types (MOD-17)
whose constructors share a name cannot both be in scope. Constructors are
exported and imported with their type, and a namespaced import qualifies
them (MOD-20).

Why: ruled 2026-12-12; shared names let one type extend another
(composition.md) and let unrelated types use natural names.

### SUM-3 A match over a `data` type is exhaustive
Intent: proposed
Code: conforms 2026-10-31

A `|`-clause set or `match` that misses a constructor is a compile error
(PAT-3); a clause no value can reach is a warning (PAT-8). A catch-all `_`
satisfies exhaustiveness.

### SUM-4 A type cycle must pass through a `data` type
Intent: proposed
Code: deviates (issues/records.md)

A `data` type may refer to itself, and several `data` types may refer to
each other. A cycle of type definitions made only of aliases and records is
a compile error.

### SUM-7 A recursive `data` type or record reaches finitely many instances of itself
Intent: ruled 2026-12-08
Tests: spec-sum-7-1, spec-sum-7-2, spec-sum-7-3, spec-sum-7-4, spec-sum-7-5
Code: conforms 2026-12-08

Following the occurrences of the `data` types and records on a cycle,
starting from any instance and comparing after unfolding aliases (ALIAS-1),
reaches finitely many instances. A declaration whose self-references grow
without bound is an error naming the occurrence that grows, since such a
type has no finite schema. Legal: `data T a = L a | N (T (Id a))` with
`type Id a = a`, `data T a b = L a | N (T b a)`, `data L a = E | Up (L
Int) | Down (L Str)`, `record R a` with a field `?(R (R Int))`. Errors:
`data T a = L a | N (T [a])`, `data T a b = L a | N (T (a, b) b)`. This is
ALIAS-4's concern applied to `data` types and records, which unlike
aliases may also recur at other instances that close.

### SUM-5 Comparison follows declaration order, in every language
Intent: proposed
Code: conforms 2026-11-25

`==` compares constructors, then fields. `<` orders constructors by their
position in the declaration, then the fields of equal constructors in order;
an alphabet's constructors are in byte order (SUM-8).
The result does not depend on the language the comparison runs in. Open
(user, 2026-11-18): drop the derived `<` from sum types altogether; an
enum's relation to integers is a language's affair, not part of what a sum
type is.

### SUM-6 A constructor pattern and the scrutinee's type
Intent: ruled 2026-12-12
Tests: spec-sum-6-1, spec-sum-6-2, spec-sum-6-3, spec-sum-6-4
Code: conforms 2026-12-12

A constructor pattern is checked against the scrutinee's type as known at
the end of the top-level definition. A pattern whose constructor name
belongs to one type fixes the scrutinee's type, as the constructor does in
an expression (SUM-2); one whose name belongs to several does not.

### SUM-8 An alphabet's constructors are its symbols
Intent: ruled 2026-12-07
Tests: spec-sum-8-1, spec-sum-8-2, spec-sum-8-3, spec-sum-8-4, spec-sum-8-5, spec-sum-8-6, spec-sum-8-7, spec-sum-8-8, spec-sum-8-9, spec-sum-8-10
Code: conforms 2026-12-08

In `data D = C1 'x1' | ... | Cn 'xn'`, where every constructor is a name and
a character literal (LIT-7), `D` is an alphabet: each constructor is its
symbol's byte, and a value is stored as that byte (FMT-14). The
constructors are ordered by their symbols, whatever order they are written
in. It is an error for some constructors and not others to be so written,
for `D` to take type parameters, for a symbol to appear twice, for `D` to
derive `Packable`, and for a language to give `D` a native form of its
own. A value is read and written as its symbols (WIRE-14, CLI-22).
