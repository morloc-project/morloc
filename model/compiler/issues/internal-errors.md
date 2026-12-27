# Internal errors a user program reaches

Each violates DIAG-1: the input is a mistake (or a legal program), and the
compiler answers with an internal error, a raw `error` or `undefined`
instead of a located diagnostic. Type-level fixes for the classes these
belong to are in /work/plans/gadt/type-audit.md.

- **User-writable field types and names crash C++/Rust printers.** [read]
  Cpp.hs showDefType raises raw `error` on a FunT/AppT/EffectT field type;
  RustPrinter.hs raises raw `error` on a reserved Rust field name. Both are
  things a user can write and need a located rejection.
- **A native form with no type list keeps its `$N` in generated code.**
  [reproduced 2026-11-14] Violates NATIVE-1. Restructure.hs checkFormLists
  checks `$N` only for a form written with a list (`formListProblem _ _ =
  Nothing`, Restructure.hs:1280), and Macro.hs:34 leaves an unfilled `$N`
  as text. `type Foo` / `type Cpp => Foo = "X<$1>"` with sourced
  `mk :: Int -> Foo`, `unbox :: Foo -> Int` passes the compiler, and g++
  fails "'$1' was not declared in this scope". It should be refused at the
  form.
- **A program reaches the catch-all of `toNexusExpr`.** [reproduced,
  2026-11-06] `never :: <IO> Int -> Int -> <IO> Int; never t y = do y` with
  `a2 k = never (runIt (mkio k)) k`, `runIt` and `mkio` sourced, makes
  `morloc make` die with "Unreachable value of type reached" (Nexus.hs). The
  node that reaches it is not identified.
- **A List- or Set-kinded type parameter crashes the typechecker.**
  [reproduced, 2026-11-30] `type Tag (ks :: List)`, `type Py => Tag ks =
  "int"`, `f :: Tag -> Tag; f x = x` makes `morloc typecheck` die with
  `Internal.hs:(3149,5)-(3194,28): Non-exhaustive patterns in function go`
  (collectNatVarNames); `Set` the same. Restructure.hs (~2209) builds
  `VoidU (KindList KindStr)`, which no clause handles, and GHC cannot warn
  because of the false COMPLETE pragma (type-representation.md). One-line
  stopgap: build `ListVoidU` there.
- **A nullary recursive `<IO>` where-value that captures a variable reaches
  `error "impossible"`.** [reproduced, 2026-11-30]
  `f :: Int -> <IO> Int; f k = loop where loop = do { x <- bump k; ? x > 10
  = do x : loop }` with `bump :: Int -> <IO> Int` sourced in Python.
  Realize.hs etaExpandCallS (~2379-2382, ~2406-2445) finds no arrow under
  the effect and builds a zero-parameter lambda at type `<IO> Int`;
  Parameterize.hs (~92-104) requires an arrow. Without the capture the
  program builds and fails at run time (recursion-loops.md). Until the
  codegen tree tells a suspension from a nullary lambda, refuse this shape
  with a located error.
- **About 130 raw `error` calls in library/.** [read, 2026-11-30] Against
  about 15 `Fault` throw sites; MorlocError (Namespace/State.hs ~477) already
  separates Rejected, EnvFailed and Fault. Two that a user file reaches:
  Config.hs loadBuildConfig (~203) on a malformed config and the registry
  build (Monad.hs ~133), both of which should be EnvFailed. Candidate
  instead of converting all at once: one top-level handler that turns
  ErrorCall/PatternMatchFail into a located compiler-bug report, a
  HasCallStack `impossible` helper, and a test that fails if the count of
  `error`/`head`/`fromJust` in library/ goes up.
- [read, 2026-12-07] `@eq`/`@le` of a function in a command the nexus
  evaluates reports the nexus policy ("cannot hold a function or
  suspension") rather than INTR-7's own message, because
  `generalTypeToSerialAST` refuses before `checkComparable` runs
  (Nexus.hs, the comparability check). A shared builder's policy pre-empts
  the caller's better diagnosis (DIAG-1).
- **Matching on a constructor literal fails when the part folded away is in
  another language.** [reproduced, 2026-12-26] Violates DIAG-1. Two forms,
  probably one cause: the language is chosen before the match is folded
  [speculative].

  An unread field: `count | (Item _ n) = inc n | Missing = 0` and
  `f x = count (Item (label x) x)`, with `inc` from Python and `label` from R:
  "Morloc.hs:324: the manifold of root 1 is built in r but its tree is
  realized in py".

  A dead arm: `f a = match Dt | (Ci n) = (n, label a) | Dt = mkR a`, with
  `label` from Rust and `mkR` from R: "Realize.hs:701: a pool tree's manifold
  cannot be placed in rust, where it is built; it can be placed in [ r ]".

  The same message, cause not traced [reproduced, 2026-12-26]:
  `/work/tests/sumtypes/10-polyglot-taxonomy/core`,
  `morloc make -o prog-r main-r.loc`, located at `test = suite runTests` in
  `taxonomy/test.loc:9`: "Realize.hs:701: a pool tree's manifold cannot be
  placed in r, where it is built; it can be placed in [ py ]". The Python and
  C++ variants of the program build.
