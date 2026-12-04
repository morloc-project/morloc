# Typechecker internals

How the checker keeps its context and solutions. Items TC-1..TC-3 state
what it must produce; nothing states the context discipline those rest on
(spec gap). No end-to-end unsound program has been found for the entries
marked read; each is a missing invariant.

- **Solving an existential has no well-formedness check.** [read,
  2026-11-30] solve (Typecheck/Internal.hs ~2454) runs only an occurs check;
  the solution is never checked to be formed from what lies left of the
  existential. Only function, effect and optional solutions are articulated
  (~1974-2017), so an older `^a := List ^x` with a newer `^x` is accepted,
  e.g. in the InstRAllL case (~2167-2174), which then cuts `^x`. ForallL
  (~1560) opens its variable without a marker, relying on globally unique
  names, and is tried after InstantiateR (~1482). Four probes trying to use
  a dangling existential at two types were all rejected.
- **Solving an existential missing from the context succeeds.** [read,
  2026-11-30; reachability not probed] solveExist/solveExistWith (~2613,
  ~2636) return `Right Nothing` when the variable is not in the context,
  and callers continue with the old context (~1563, ~2131-2140,
  ~2190-2199, and the reach rules' `Nothing -> return g4`). Some callers
  check lookupU first (~2029, ~2034); InstantiateL's general case and the
  effect/optional/function articulations do not. An existential that was
  solved, cut or trimmed then matches anything. isSubtypeOfOpen's doc
  (~747-758) says the opposite. Decisive probe: in that branch, compare
  against the solution when the variable is solved and raise a compiler bug
  when it is unknown, then run the goldens.
- **apply rewrites by name across namespaces.** [read, 2026-11-30]
  `apply g (VarU v)` looks v up among solved existentials and `apply g
  (ForallU v a)` drops the binder when an existential named v is solved
  (~586-607, two FIXME comments). substitute (~2546) and openRigidGamma
  (~2559) turn a bound or rigid variable into an existential of the same
  name. Safe only while renaming keeps names apart. specializeExist and
  cacheSolved (~2427, ~2514) overwrite gammaSolved without updating the
  SolvedG entry in the context, and apply reads only the cache.
- **Kind and effect solutions sit outside the ordered context.** [read,
  2026-11-30] gammaKindSubs and gammaEffSubs are global maps that cut and
  gammaTrimAfter never scope; free reports no kind variables (Type.hs
  ~1159-1180); rigidity is four separate sets (gammaRigid,
  gammaRigidNats, gammaRigidSlots, gammaObserved). apply returns a Nat or
  Int solution without applying it again, while Str/Rec/List/Set solutions
  recurse (~592-594 vs ~615-617), and applyNatSolutions (~1152) bypasses
  insertKindSub, so `n := m + 1` then `m := 3` stays stale under one apply
  and the alias-argument comparison (~1446) can see unequal forms.
- **recheckDeferred drops what it solves.** [read, 2026-11-30; not
  reproduced] Internal.hs (~1203-1265) discards every solver result,
  including a row's field equations (its comment says field types are not
  re-checked); finishRoot runs shareWhereLengths after settleDeferred
  (Typecheck.hs ~282-284), so a row that aligns only after the settle may be
  accepted with mismatched field types.
- **Smaller rule deviations.** [read, 2026-11-30] occursCheck (~2537) looks
  for the whole existential term in `free`, so an occurrence with other
  slots or keys is missed (occursIn catches most later, and matches a
  universal of the same name). `subtype` of an application against an
  existential swaps the sides (~1508), reversing effect-row subsumption in
  its parameters. Solve.hs equate compares two lists as argument lists, so
  contravariantly, and re-adds existentials already in the context.
  subtypeEffRows closed-against-open solves the tail to exactly the
  remainder (~855-859; see EFF-8 in language/issues/typecheck.md).
- **Solvers bolted onto subtype, checks after the fact.** [read,
  2026-11-30] Five near-identical blocks in subtype (~1574-1740) convert,
  solve, pin slots and apply, or defer; recheckDeferred repeats the chain
  without the solutions. finishRoot (Typecheck.hs ~248-418) then runs
  defaulting, instance resolution, settle, shareWhereLengths, shapes,
  NatDecide, recheck, discharge, checkFinalType and REC-4; checkFinalType
  exists because the type evaluator leaves a stuck term where it should
  fail. viaUnfold decides error nesting by testing whether the rendered
  message starts with "Cannot compare the types" (~1772).
- **Record-key obligations dropped when an existential is solved.**
  [read, 2026-12-04] propagateExistGRecords (~2306) reconciles the keys
  accumulated on an existential only when it is solved to a NamU; for an
  alias application, a closed row literal, a function, optional, effect
  or primitive they are dropped (the tuple twin
  propagateExistGPositional errors), and the FunU/EffectU/OptionalU
  instantiate arms never call it. subtype's componentsAgainst (~1324,
  `(Nothing, _) -> return gx`) likewise accepts a key against any
  solution but NamU, and drops it against an open ExistU. A `.field` use
  whose field existential is never unified can pass unchecked.
- **Row, list and set solver gaps.** [read, 2026-12-04] RecSolver.hs
  linkSegs (~332-338) overwrites an earlier link of the same row variable
  (`Map.insert`), so `[r1, G, r2] == [r3, G, r3]` binds only one of r1,
  r2; the RecSolution Semigroup (left-biased union) does the same.
  ListSolver.hs solveChunks (~108) has no occurs check: `v == v ++ [x]`
  is solved to `v := v ++ [x]`. Internal.hs typeUToSetExpr (~1128) has no
  ground SetLitU case, and setExprToTypeU (~1136) writes a solved set as
  SetUnionU over elements, which normaliseSet collapses to a non-set
  (false rejections only).
