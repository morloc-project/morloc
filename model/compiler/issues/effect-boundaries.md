# Effect boundaries

EBND items against the code, and the README rule that a boundary item
fails loudly naming itself.

- **The effect-boundary checker never visits four of its seven
  boundaries.** [read, 2026-10-21] Violates EBND-1. In
  CodeGenerator/EffectBoundary.hs `walk`/`descend` reach only `ExportRoot`,
  `LocalRoot` and `ForeignCalleeReturn`; `CallbackReturn`, `SourceCall`,
  `SerializeSink` and `ForeignCallerReceive` appear only in the data type,
  `boundaryExpectsPlain` and comments. So a lambda handed to a foreign
  consumer is never checked for a plain return, and since `mismatch` is
  False for every pass-through context, the suspend direction (a plain
  value where `<E> T` is declared) is never checked. Failures are
  `throwCompilerBug` messages that do not name EBND-1.
- **No check names a TC, EBND or EMIT item.** [read, 2026-10-21] Gap
  against compiler/README.md ("stops with an internal error naming the
  item"). `grep 'TC-\|EBND-' library/` finds nothing; EBND-1/2 throw
  unnamed compiler bugs; only EMIT-3's missing return names its item, via
  Haskell `error` (Imperative.hs:3349). EBND-3 states no checker and none
  exists (candidate: count `PolyEval` per path after insertion and after
  `lowerSuspensions`). Either the README rule becomes "items that have a
  checker", or each item gets one.
- **A label may move work into a suspension.** [read, speculative impact,
  2026-10-21] Suspension.hs `moveLabelIntoSuspension`: when a labeled
  manifold returns a suspension it did not build, the body becomes a
  closure running `PolyEval inner`, so `inner` (e.g. `f x`) is re-evaluated
  on every run. Run count is unchanged (EBND-3) but the pure work repeats.
  No item says whether a label may do this (ANN-10 covers placement only).
  [read, 2026-12-04] When polyOuterType cannot type the body, or the
  effect is spelled through an alias, the label stays on the application
  (~108-116), so log, benchmark and cache wrap the closure build, not its
  runs (ANN-10).
- [speculative, 2026-10-23] A loop's base leaves are forced with
  forceReturnPosition (EffectBoundary.hs goLoop), which descends into
  lambda-form manifolds; forceValuePosition does not. A tail loop whose base
  returns a closure with an effectful body may have that body forced.
- **Storing a sourced host function in a host-convention record field
  wraps it twice.** [reproduced, 2026-11-15] Performance, no item. With
  `record Ops where step :: Int -> <IO> Int` and `{step = bump, ...}`, where
  `bump` is a sourced C++ function (already in host convention), the field
  holds an adapter that calls morloc's view of `bump`, which builds a
  suspension (a `std::bind` allocation and a frame push) and then runs it:
  16.8 ns per call from a C++ source against 1.7 ns for `bump` in a
  `std::function` (10M calls, 3 runs). The adapter could store a sourced
  function whose host form matches the field as it is. The same holds for
  user-written structs. Repro: a C++ source taking `const Ops&` and timing
  `o.step(acc + i)` over 10M iterations with `std::chrono::steady_clock`.
- **Patterns on a host-held record that need adapting are refused.**
  [reproduced, 2026-12-04] Spec gap: no item says these forms work. A
  setter, a grouped getter or a bracket getter on a record a C++/Rust pool
  holds in its own convention, whose function fields need adapting, is
  now refused with a located error (EffectBoundary.hs rewrite PolyPat,
  ~326-365); before, the pool failed to compile. Real support (adapt each
  leaf, Outbound for a setter's values) is missing.
- **Suspension tests read only a written outer `EffectT`.** [not
  reproduced, 2026-12-04] EBND-1/EBND-2. The tests read the written layer:
  insertExportBoundaries (thunkArgIds, hasOuterEffect), forceReturnPosition,
  Express.hs extractReturnEffects and its CallS cases, LambdaEval.hs
  hoistThunkArgs and Value.hs isSuspension. Types reach them expanded in
  every shape probed (exports, command arguments, sourced and cross-pool
  `type IOInt = <IO> Int`). checkEffectBoundaries (walk and walkCallee)
  and the nexus export (Nexus.hs hostRootAt) refuse, as a compiler bug, a
  type that names a suspension through an alias, so they cannot miss one
  silently; the other sites have no such guard.
- **A cross-pool argument of unknown outer type is not converted.**
  [not reproduced, 2026-12-04] crossPool.crossArg (~602) skips an argument
  whose polyOuterType is Nothing (a record, list or tuple literal, a
  lambda manifold). Probe: an inline record literal with an effectful
  function field passed across py<->rust printed the correct `ok 105`.
- **A relayed packet is assumed plain at a plain-expecting boundary.**
  [read, 2026-12-04] EBND-1. EffectBoundary.hs untypedType judges
  `PolyBndVar (A _)` plain: a passthrough has no type in this pool (Express.hs
  builds it from a manifold's untyped arguments, ~1375, ~1581, ~1614, ~1664,
  ~1991, ~2222), so the check rests on the pool that made the packet having
  run its suspension before sending it. Nothing checks that here. A typed
  variable (`B`, `C`) is judged by its type. `applied` looks through a
  head's return, let, wrap, conditional (when both arms agree) and
  manifold, but not a passthrough: a variable head is always a typed
  `PolyExe` (expressPolyApp ~2034-2061 wraps it in `localApply`), so a
  passthrough head would stop as a compiler bug.
