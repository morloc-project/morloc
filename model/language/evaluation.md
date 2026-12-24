# Evaluation

Evaluation order, strictness, sharing of named values, and what may be reordered. Prefix: EVAL.

## Strictness

### EVAL-1 Pure application is strict
Intent: proposed
Tests: spec-eval-1-1
Code: deviates (issues/evaluation.md)

A pure argument expression is evaluated once, at the application, however
many times the function uses it. A suspension argument is passed as the
suspension, not run (see `EFF`), and a failure in the body of the function
that makes it belongs to its run (EFF-14).

### EVAL-2 Pure work may be reordered; only effects are ordered
Intent: ruled 2026-10-18
Code: conforms 2026-11-25

The compiler chooses the order of pure work. It may move, parallelize or
reorder it, including the arguments of one call, to make it faster or to
let a later read take a value an earlier one only looked at. Only effect
statements in a `do` block keep their written order, and none is shared,
duplicated or dropped (see `EFF`). When a pure abort happens, and which of
two pure aborts is reported, is unspecified, except that no move changes
which `@try` catches it (EVAL-4).

## Named values

### EVAL-3 A named value is computed at most once per evaluation of its scope
Intent: proposed
Code: conforms 2026-10-21

A `where` or `let` binding, a pure `let` in a `do` block, or a top-level
constant is computed at most once each time its scope is evaluated, at the
nearest point every use passes through. A top-level value is computed at
most once per command at each type it is used at (POLY-8). A value read by
several languages is computed once and passed to each. One exception: in a
command that calls no pool, a function chosen by a computation that may fail,
and read in several `@try` arguments, is computed at each read (FAIL-7).

### EVAL-4 Placement respects `@try` regions and effect barriers
Intent: ruled 2026-12-22
Tests: spec-eval-4-1, spec-eval-4-2, spec-eval-4-3, spec-eval-4-4
Code: deviates (issues/evaluation.md)

A `let` whose value fails, fails at the `let` (ruled 2026-12-22). There is no value for a later read, so a `@try` that reads the
name does not catch the failure, whether or not anything stands between the
two; only a `@try` around the binding's scope does. A name bound to a
suspension holds it unrun, so a failure of its run is caught by the `@try`
that runs it (EFF-14). A failing `let` fails also where its only reads are in
an arm that is not taken (ruled 2026-12-23); work wanted only in an arm is
written in the arm, or in a `where`. A `let` whose value is a `@try` does its
work where it is written as well.

A `where` binding is computed when it is first read, and at most once. Its
failure is raised at each read, so a `@try` around the read catches it, and an
arm that is not taken does not raise it (ruled 2026-12-23).

A pure `let` in a `do` block keeps its place among the effect statements: it
is never computed before one written above it, nor moved past one written
below it (ruled 2026-12-22). Work written in a `@try` argument or in an arm
of a conditional is never moved out of it, so an arm not taken computes
nothing (amended 2026-12-22, tentative).

### EVAL-5 An unused `let` is computed, an unused `where` is not
Intent: ruled 2026-12-23
Tests: spec-eval-5-1
Code: conforms 2026-12-23

A `let` that nothing reads is computed where it is written, and may fail
there. A `where` binding that nothing reads is never computed.

Note, ruled 2026-12-11: an element of a let-bound list literal whose reads
are all length tests and constant-index reads (OWN-11) is not computed when
nothing reads it, a failing one included. It is an exception to this item.

### EVAL-6 Where a value used only inside a lambda is computed
Intent: open
Code: unaudited

The manual says once, when the lambda is built; EVAL-3 would place it in the
body, once per call. Either (a) at construction, so a failing value fails
even if the lambda is never called; (b) on each call; or (c) at construction
only when it does not depend on the lambda's parameters and cannot fail.

## Values

### EVAL-7 A type that crosses into morloc behaves as a value
Intent: ruled 2026-10-17
Tests: spec-eval-7-1, spec-eval-7-2
Code: conforms 2026-10-19

morloc lets each language's code stay idiomatic, but a native type that a
morloc type maps to, or that sourced code returns into morloc, must behave
as a value:

- a copy is an independent value equal to the original, and changing one
  never changes the other;
- copying it, moving it and releasing it have no effect a program depends
  on: no output, no counter, no resource opened, closed or locked;
- it refers into no other value: it holds no reference, pointer or view
  (a C++ `std::string_view`, `std::span`, `T*` or `T&`, or a struct holding
  one) into data that something else owns, so a sourced function never
  returns one into its arguments. A `std::shared_ptr<const T>` shares
  ownership of data no one changes, so it is a value; a `std::weak_ptr` is
  not (ruled 2026-10-18);
- reading it through a `const` reference or a Rust `&` is safe from
  several threads at once (ruled 2026-10-18);
- it can be built from, assigned from and passed moved values: in C++ a
  mapped record's constructor takes no field by non-const lvalue
  reference, and no field type deletes its move constructor (ruled
  2026-10-18);
- it is not observed once the call that was given it, or returned it, has
  returned: sourced code keeps no reference, pointer or `std::weak_ptr`
  to a value or any part of it past that call, so a value morloc holds
  alone is the only holder of its parts (ruled 2026-11-21).

Sourced code never changes a value it is given: no C++ parameter of type
`T&`, no in-place change of a Python or R argument. A sourced function
that needs to mutate works on its own copy. This holds until morloc has a
way to say where a value may be changed (ruled 2026-10-18).

A program that breaks one of these rules has no defined result: what it
computes may change with the compiler's placement of copies and moves, and
a view may outlive the value it refers into.

Each language's form of these rules is in its chapter: CPP, RUST, PY and
RLANG.

morloc makes as many or as few copies of a value as it likes, moves a value
instead of copying it, and releases each copy wherever it is done with it.
How many times a type's copy constructor or `Clone` runs, and when its
destructor or `Drop` runs, is unspecified, and changes between versions of
the compiler. This is how C++ already treats copy elision.

So a program means the same for every placement of copies, moves and
releases that gives each read a value equal to the one named. The compiler
relies on this to choose a placement (OWN).

Work that must happen at a definite time, such as writing to a file or
releasing a lock, is an effect (`EFF`), done by a function morloc calls in
order, not a side effect of copying or releasing a value.

Why: moving a value at its last use is what keeps a loop over a Rust
`Box`-armed type linear (#179); a type whose copies or releases carry
effects would see them change with every such improvement.
