# Patterns

Destructuring, `match`, guards, pattern chains, exhaustiveness. Prefix: PAT.

## Binding patterns

### PAT-1 Irrefutable patterns match every well-typed receiver
Intent: proposed
Tests: spec-pat-1-1, spec-pat-1-2, spec-pat-1-3, spec-pat-1-4, spec-pat-1-5, spec-pat-1-6, spec-pat-1-7, spec-pat-1-8, spec-pat-1-9, spec-pat-1-10, spec-pat-1-11, spec-pat-1-12, spec-pat-1-13, spec-pat-1-14, spec-pat-1-15, spec-pat-1-16, spec-pat-1-17, spec-pat-1-18, spec-pat-1-19, spec-pat-1-20, spec-pat-1-21, spec-pat-1-22, spec-pat-1-23, spec-pat-1-24, spec-pat-1-25, spec-pat-1-26, spec-pat-1-27, spec-pat-1-28, spec-pat-1-29
Code: conforms 2026-11-01

The forms are a name, `_`, a tuple of full arity, a record `{k = p, ...}`,
an as-pattern (BIND-5), and any nesting of these. A record pattern needs the
receiver to have the named keys and ignores the rest. They appear as lambda
parameters, definition parameters, `let` left-hand sides and `do` binds; a
record pattern after `let` or `do` is parenthesized. A pattern that binds
nothing still constrains its receiver. Where the receiver's type is not yet
known, every pattern and getter on it must agree on what it is: a tuple of
one width, or a record.

### PAT-2 Clauses are tried in order and the first match wins
Intent: proposed
Code: conforms 2026-10-21

A refutable pattern is an irrefutable one that may also contain literals
and constructor patterns. A literal matches by the `Eq` instance of its type.
A definition's clauses carry one pattern per parameter; a `match e` clause
carries one pattern. A `match` clause list ends at the first token that cannot
begin a clause, so a `|` always continues the innermost list.

### PAT-3 A clause list is exhaustive
Intent: proposed
Tests: spec-pat-3-1, spec-pat-3-2, spec-pat-3-3, spec-pat-3-4, spec-pat-3-5, spec-pat-3-6, spec-pat-3-7, spec-pat-3-8, spec-pat-3-9, spec-pat-3-12, spec-pat-3-13, spec-pat-3-14, spec-pat-3-15
Code: conforms 2026-10-31

Every value of the matched type is matched by some clause: a tuple or record
is covered when its fields are, a `data` type when each constructor is with
its fields, `Bool` by both literals, and no set of other literals or of list
lengths covers its type. The type may be declared in any module. Anything
else is a compile error at the definition or the `match`, naming values no
clause matches.

### PAT-8 A clause that matches nothing new is reported
Intent: ruled 2026-10-29
Tests: spec-pat-8-1, spec-pat-8-2, spec-pat-8-3
Code: conforms 2026-10-31

A clause every value of which the clauses before it already match is a
warning at the clause: it can never run.

### PAT-10 A definition takes no more parameters than its type has arguments
Intent: proposed
Tests: spec-pat-10-1, spec-pat-10-2, spec-pat-10-3, spec-pat-10-4, spec-pat-10-5
Code: unaudited

A definition whose parameters, or whose clauses' patterns, outnumber the
arguments of its type, aliases expanded, where what the type returns after
them is not a function, is a compile-time error giving both counts and the
type. Where a clause pattern in one of those argument places is a
constructor written without the fields it declares, as `Ok` in
`| Ok ys = ...`, the error names that constructor and its field count
instead: a constructor and its fields are one pattern, `| (Ok ys) = ...`.

### PAT-4 Literal patterns on reals
Intent: open
Code: unaudited

PAT-2 makes a `Real` literal pattern an `Eq` test, so `NaN` never matches and
`0.0` matches `-0.0`. Candidates: (a) allowed with those semantics; (b) a
`Real` literal pattern is rejected.

### PAT-7 A list pattern matches a list of exactly its length
Intent: ruled 2026-10-10
Tests: spec-pat-7-1, spec-pat-7-2, spec-pat-7-3, spec-pat-7-4, spec-pat-7-5, spec-pat-7-6
Code: conforms 2026-10-10

A refutable pattern may be a list `[p1, ..., pn]`, n >= 0. It matches a
`List a` of length n whose i-th element matches pi. Its receiver is `List a`
and no other container, `Vector n a` included. No clause set over list
patterns covers `List a`, so PAT-3 requires a catch-all. Matching reads only
the length and the elements the pattern tests or binds, and needs no
instance.

## Pattern chains

### PAT-5 A chain step must fit the shape of its receiver
Intent: proposed
Tests: spec-pat-5-1, spec-pat-5-2, spec-pat-5-3, spec-pat-5-4, spec-pat-5-5, spec-pat-5-6, spec-pat-5-7, spec-pat-5-8, spec-pat-5-9, spec-pat-5-10, spec-pat-5-11, spec-pat-5-12, spec-pat-5-13, spec-pat-5-14
Code: conforms 2026-10-21

The head of a getter or setter chain matches the receiver: a record takes a
key step `.k`, a tuple an index step `.n`, and a list or `IFile` a bracket
step `.[i]` or `.[i:j:k]`. Any other receiver takes a bracket step only
through an instance of `Indexable` (for `.[i]`), `Sliceable` or
`SliceableDim` (for a slice), or `PatternAccessible`; a newtype does not
inherit its representation's instance (NEWT-1). Anything else is a type
error, as is a key or index step on a list.

### PAT-6 Only a bracket slice broadcasts its tail
Intent: proposed
Code: conforms 2026-10-21

After `.[i:j:k]` the rest of the chain applies to each element of the slice:
`.[s].t xs` is `map .t (.[s] xs)`. After `.[i]` the tail applies to the one
element. No other step broadcasts.

### PAT-9 A chain given at run time fits its data as PAT-5 asks
Intent: proposed
Tests: spec-pat-9-1
Code: conforms 2026-11-08

`morloc-nexus view --pattern` checks a chain against the schema of the data
it reads, before walking it. It applies a chain only where PAT-5 applies it
at some type that schema encodes, and parses every chain morloc source
writes. A schema erases newtypes and instances, so a chain on a newtype over
a list applies to its data. The check may refuse a chain that PAT-5 applies
only through an instance, or on a table or an optional.
