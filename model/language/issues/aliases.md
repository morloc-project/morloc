# Aliases

- **Spelling depends on constraint order.** [reproduced] Violates ALIAS-10.
  `type WindSpeed = Int; pick :: a -> a -> a`: `pick w i` is typed
  `WindSpeed`, `pick i w` is `Int` (both should be `Int`). With
  `type A = B; type B = Int`, `pick a b` is `A`, `pick b a` is `B` (both
  should be `B`). Cause: an existential is solved to the first spelling it
  meets, and every later comparison sees the solution already substituted
  (`apply g` before `subtype`), so the variable is gone by the second
  meeting; other solutions also store the old spelling. Design question,
  awaiting a ruling:
  (a) record each existential's spellings apart from its solution (expected
  types passed unapplied where existentials are solved), join after
  solving, re-spell the annotated tree -- large change to
  Frontend/Typecheck.hs and Typecheck/Internal.hs;
  (b) a post-pass re-deriving spellings from written signatures -- needs a
  constraint graph the typechecker does not keep;
  (c) amend ALIAS-10 so the spelling at an inferred position is
  unspecified. Only printed types, CLI metadata of unannotated exports and
  docstrings at inferred positions (ALIAS-13, open) depend on it; deciding
  ALIAS-13 first narrows the choice.
- **A record literal's fields are checked at the record's full
  unfolding.** [read] Violates ALIAS-10. `checkE (NamS rs)`
  (Frontend/Typecheck.hs:2634) checks each field against
  `TE.evaluateType` of the whole record type and returns that unfolding, so
  `?(Inner Str)` in a field is spelled as the expanded record. The TupS case
  beside it reduces one step and returns the written type. Reachable
  effect: printed types and CLI metadata of record values; codegen accepts
  either spelling (null-record-payload).
- **A parameterised recursive alias headed by a list does not build in a
  pool.** [reproduced, 2026-12-06] Violates ALIAS-7. `type K a = [K a]`
  or `type L a = [(a, L a)]`, used at `K Int` / `L Int` in a sourced
  Python or C++ export (`f :: L Int -> L Int; f x = identPy x`), fails
  "Failed to infer concrete type for L Int: Could not reduce type in
  broadest scope". The tuple-headed `type M a = (a, [M a])` and
  `type Pair a = (a, ?(Pair a))`, the unparameterised `type L0 = [(Int,
  L0)]`, and a call-free export of `L Int` (nexus schema `&1Lat2j^1L`) all
  build.
- **A parameterised record holding a recursive alias at its parameter
  never finishes building in a pool.** [reproduced, 2026-12-06] Violates
  ALIAS-7. With `type Pair a = (a, ?(Pair a))` and `record R a = R { p ::
  Pair a }`, a sourced Python export `f :: R Int -> R Int; f x = identPy x`
  grows past 1 GiB in `morloc make` (killed by memguard), as does a C++ or
  Rust one; the release before the binder-id change does the same. The
  call-free export of `R Int` and a record at a fixed argument (`record R
  = R { p :: Pair Int }`, Python and C++) build. Cause not narrowed beyond
  pool code generation.
- **A recursive tuple alias does not build in a Rust pool.** [reproduced,
  2026-12-06] Violates ALIAS-7. `f :: Pair Int -> Pair Int; f x = idRust
  x` with `type Pair a = (a, ?(Pair a))` fails rustc "cannot find type
  `Pair`": the native type is spelled `(i64, Option<Pair>)`, naming a
  type nothing declares; inside a record (`record R = R { p :: Pair Int
  }`) the Rust pool refuses R ("cannot serve one of its uses"). Rust has
  no recursive tuple type, so the alias needs a generated nominal type.
- **A recursive alias whose recursion sits in a nested instance of a
  parameterised record is refused with a message about List.**
  [reproduced, 2026-12-06] Violates ALIAS-7 (and DIAG-1: the message names
  neither the program's type nor a fix). With `record Rose a = Rose { val
  :: a, kids :: [Rose a] }`, `type F = [Rose (Rose F)]` used by a sourced
  Python export (`f :: F -> F; f x = idPy x`) fails "The py form of 'List'
  takes no arguments, but 'List' has 1", located at the module's export
  list; the same in C++ and R, and on the release before the binder-id
  change. `type F = [Rose F]` builds and runs in Python.
- ALIAS-14 is open, and the unit test "mutually recursive aliases are
  rejected" (`type A = [B]; type B = [A]`, test-suite/unit/Types/SumTypes.hs)
  asserts one answer. If the ruling makes such recursion legal under
  ALIAS-7, the test becomes an accept test.
- [read] Several parallel unfolding mechanisms (TEQ-1). A newtype with no
  per-language form takes its parent's form in both TypeEval.pairEval
  (expandNewtypeBodyOneStep) and Infer.inheritedForm; the general-side
  steppers (stepTowardCompound, weave's wStep) use evaluateStep, which
  treats newtypes as opaque. `subtype` has the alias entry rule (viaUnfold)
  beside reduceAliasHead / subtypeEvaluated / reduceType arms with
  different stop sets and termination guards. filterByAliasChain is made
  finite by fuel rather than by lazy unfolding. No failing program known.
- [speculative] Desugar.hs expandParseEntries (~4869): a `@parse` command
  whose return type is a function alias flattening to more parameters than
  there are argument docs may fail with an internal error. Not run.
- [reproduced] A record that refers to itself through an alias of its
  argument makes concrete inference blow up with nesting. With `type Id a
  = a; record P a = P { val :: a, sub :: ?(P (Id a)) }` and a sourced
  Python `f :: P (P Int) -> P (P Int)`, `morloc make` takes about 45 s
  (`P Int`: 0.3 s; without `Id`: 0.4 s at either depth). The time is in
  TypeEval.pairEval (Infer.inferConcreteTypeU), whose concrete result for
  `P (P Int)` renders to about 14 million characters, built once per
  argument and result in the export check and again in serialization.
