# Effects

Suspensions: their types, how they are built and run, effect rows. Prefix: EFF.

Morloc suspensions follow call-by-push-value: `<E> T` is a thunk of a
computation that may perform the effects in `E` and yields a `T`. Effect
labels are tags. The compiler gives them no operational meaning.

## Suspensions

### EFF-1 A suspension is a value distinct from its result
Intent: ruled 2026-09-12
Code: conforms 2026-10-21

`<E> T` and `T` are different types. A suspension is never erased,
stripped, or treated as an annotation on `T`: in every language it is a
callable of no arguments, and the only way from `<E> T` to `T` is to run it.

Why: the doctrine "effects are erased" produced #54 and #58.

### EFF-2 A suspension is the same value in every position
Intent: ruled 2026-09-12
Code: deviates (issues/effects.md)

Argument, parameter, `let`, return value, record field, list element, sum
arm, optional payload, instance of a type variable, and wire: a suspension
is a suspension in each, and crosses a pool boundary as a closure that calls
back to its home pool once per run. Its wire form is WIRE's to state.

### EFF-3 Every run of a suspension runs the computation again
Intent: ruled 2026-09-12
Code: conforms 2026-10-21

The compiler never shares, hoists, memoizes, duplicates or drops a run.
Only explicit instrumentation chosen by the user (ANN) may make a
suspension idempotent.

## Building and running

### EFF-4 `do` is the only way to build a suspension from statements
Intent: proposed
Code: deviates (issues/effects.md)

`do { s1; ...; sn; tail }` builds one suspension. A pure tail is returned;
a suspension tail is run. A `do` that runs nothing still builds a
suspension: `do 42 :: <> Int`.

### EFF-5 There is no coercion between `T` and `<E> T`
Intent: proposed
Tests: spec-eff-5-1, spec-eff-5-2
Code: conforms 2026-10-21

A pure value in a suspension slot is a type error; `do v` is the only lift.
A suspension where a pure value is expected is a type error.

Why: the 2026-09-12 ruling allowed either a constant suspension or a type
error, never a bare value; the type error was chosen.

### EFF-6 Only a bind runs a suspension
Intent: proposed
Tests: spec-eff-6-1
Code: conforms 2026-12-22

`x <- t` and a bare statement `t` in a do-block run `t`. Application,
binding, projection, passing, returning and crossing a pool run nothing.
Running a value that is not a suspension is a type error.

### EFF-14 The body of a function that returns a suspension belongs to the run
Intent: ruled 2026-12-22
Tests: spec-eff-14-1
Code: conforms 2026-12-22

Where a function's result is `<E> a`, applying it to all its arguments
builds the suspension and cannot fail: a failure anywhere in the body is a
failure of the run. So with `safe s = @try s`, `safe (f x)` and `@try (f x)`
catch the same failures. The arguments are not part of the body: a pure
argument that fails, fails at the application (EVAL-1).

Each run does the body's work again, its pure work included. Work to be done
once is passed as an argument. Whether pure work that depends on no effect of
the run is kept from one run to the next is unspecified.

The result is a suspension if the function's declared type says so. A result
declared as a type variable is not one, though the variable stands for a
suspension at some use; a method's result that is a parameter of its class is
one where the instance makes it one. The same holds of a lambda, which its own
type declares. Work a function does between its parameters is part of its
body, so a partial application does none of it.

### EFF-7 `!e` is a bind at the nearest enclosing do-block
Intent: proposed
Code: deviates (issues/effects.md)

`!e` inserts `x <- e` above the statement that contains it, with `x` in its
place. A `!` with no enclosing do-block is a type error.

## Rows

### EFF-8 Rows compare by inclusion
Intent: proposed
Tests: spec-eff-8-1
Code: deviates (issues/typecheck.md)

    E1 subset of E2      T1 <: T2
    -----------------------------
        <E1> T1 <: <E2> T2

Label order is irrelevant and duplicates collapse. Narrowing is rejected.
A row variable with no other constraint is `<>` at ground.

### EFF-9 Nested suspensions are never merged
Intent: proposed
Code: conforms 2026-10-21

`<E> (<E'> T)` is two layers and is not `<E,E'> T`. It is written only with
parentheses; `<E> <E'> T` is a parse error.

### EFF-10 A body's effects must fit its declared row
Intent: proposed
Code: conforms 2026-10-21

The effects a definition's body runs must be a subset of the row in its
signature. Declaring effects the body does not run is legal.

### EFF-11 Effects originate only in source signatures
Intent: proposed
Code: deviates (issues/effects.md)

A sourced function's declared row is an unchecked claim by its author.
Every other row is inferred from composition.

### EFF-12 Escapable effects and handlers
Intent: open
Code: unaudited

The current model says `escapable effect E` gives `E` handlers, and only a
sourced function `<E, e> a -> <e> a` can be one. Is this part of the
language, or should handlers be removed until there is a use for them?

### EFF-13 An inescapable effect an argument performs reaches the result
Intent: proposed
Tests: spec-eff-13-1, spec-eff-13-2, spec-eff-13-3, spec-eff-13-4, spec-eff-13-5, spec-eff-13-6, spec-eff-13-7, spec-eff-13-8
Code: conforms 2026-11-04

Every inescapable effect in a function type's parameters is in its result
row, so a function given something that performs one cannot hide that it
runs it. This holds for every signature, sourced or defined, and for each
instance's methods at the instance's types: `instance Run (Int -> <IO>
Int)` of `class Run a where run :: a -> Int` is rejected, since there
`run :: (Int -> <IO> Int) -> Int`. Only a sourced handler discharges an
escapable effect (EFF-12).
An effect variable may stand for an inescapable effect, so one in a
parameter's row is in the result row too: `(Int -> <e> Int) -> Int` is
rejected and `(Int -> <e> Int) -> <e> Int` accepted.
