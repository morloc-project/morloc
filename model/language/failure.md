# Failure

`Try`, `@try`, `@throw`: which failures are values and which can be caught. Prefix: FAIL.

### FAIL-1 Failure is a value, not an effect
Intent: proposed
Code: conforms 2026-10-21

A fallible operation returns `Try e a`, an ordinary `data` type with arms
`Err e` and `Ok a`. There is no failure effect, and no catch construct for
effects.

### FAIL-2 `@throw` abandons the computation
Intent: proposed
Code: conforms 2026-10-21

    @throw :: Str -> a

`@throw msg` never returns; it raises a recoverable failure carrying `msg`.
It has no effect row.

### FAIL-3 `@try` turns a recoverable failure into `Err`
Intent: proposed
Tests: spec-fail-3-1, spec-fail-3-2, spec-fail-3-3
Code: conforms 2026-12-22

    @try :: <e> a -> <e> (Try Str a)

A completed evaluation of the argument is `Ok v`. A recoverable failure that
escapes it is `Err msg`, carrying the failure's message. The effect row
passes through unchanged, and a pure argument gives a pure result.

The evaluation of an argument `<e> a` is the work written in the argument
that computes the suspension, and the run of it (amended 2026-12-22,
tentative): in `@try (roll (check n))` a failure of `check n` is the `Err`,
but in `let s = roll (check n)` it happens at the `let`, outside a later
`@try s` (EVAL-4). Where the
argument is a pure value that happens to be a suspension, the result is `Ok`
of that suspension, not run (EFF-6).

Nothing but `@try` makes a failure an `Err`. An intrinsic that returns `Try`
(INTR-1) reports the failure of its own call; a failure in an operand happens
before the call and is not its `Err`. Packing a value the intrinsic writes,
and unpacking one it reads, is part of the call: where a type's pack or
unpack function fails, `@save`, `@write` and `@load` alike return `Err`
(ruled 2026-12-22).

### FAIL-4 `@try` catches every recoverable failure, and nothing else
Intent: ruled 2026-07-18
Code: conforms 2026-10-21

Morloc throws and the native exceptions of sourced code are alike
recoverable failures, and `@try` catches both. Internal morloc errors
(bugs), interrupts, the end of a pool (FAIL-6) and a failed conversion
between languages (FAIL-7) are not recoverable failures and bypass `@try`.

### FAIL-5 A failure crosses languages unchanged
Intent: proposed
Code: conforms 2026-10-21

A recoverable failure raised in a call realized in another language than the
`@try` is caught as if it were raised in the same language.

### FAIL-6 A pool that dies is not a recoverable failure
Intent: ruled 2026-10-28
Code: conforms 2026-10-29
Tests: spec-fail-6-1

When the process running a call ends during it (out of memory, an external
kill, a crash), the failure is not recoverable: it bypasses `@try`, like an
interrupt, and the run fails with the call-failure status. A pool whose
callee died reports that death, not an internal error of its own.
Running out of shared memory ends every pool (ruled 2026-10-29), so it
fails the run the same way.

### FAIL-7 No failure of a `@try` argument escapes it
Intent: ruled 2026-12-22
Tests: spec-fail-7-1, spec-fail-7-2, spec-fail-7-3, spec-fail-7-4, spec-fail-7-5, spec-fail-7-6, spec-fail-7-7, spec-fail-7-8, spec-fail-7-9, spec-fail-7-10, spec-fail-7-11, spec-fail-7-12, spec-fail-7-13, spec-fail-7-14, spec-fail-7-15, spec-fail-7-16, spec-fail-7-17, spec-fail-7-18, spec-fail-7-19, spec-fail-7-20, spec-fail-7-21
Code: conforms 2026-12-23

`@try e` catches every recoverable failure raised in evaluating `e`, for any
expression `e` and however deep the failure is raised. No rewrite of the
program may move work written in `e` to where the `@try` does not surround
it. A value computed once for several uses (EVAL-3) keeps its failure, which
is raised at each use.

Converting a value between languages is not work written in the program, and
where it happens depends on where the compiler places the work. So a failed
conversion ends the run, and no `@try` catches it, wherever the value was made
(ruled 2026-12-23). This holds whether the value is packed or unpacked,
and whether the runtime or the type's own `pack` or `unpack` fails. Sourced
code that takes every error does not save the run. A cached call packs its
arguments to key on them, so it follows the same rule. What is passed to work
in another language is packed for it, whether or not that work reads it, and
is unpacked only in the arms that read it (EVAL-4). Packing a value that an intrinsic writes is part
of the intrinsic's call (FAIL-3), not a conversion between languages.

What a name read in `e` was bound to is not work of `e`: a `let` or an
argument that fails, fails where it is written (EVAL-1, EVAL-4).
So in `match (@try (big n)) | (Ok m) = f m` a failure of `f m` is outside the
`@try`, and in `let s = roll m in @try s` the `@try` catches what running `s`
raises and not a failure to make `s` or `m` (ruled 2026-12-23, EFF-14).
