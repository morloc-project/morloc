# Ownership in generated pool code

Where a pool takes a value instead of copying it, and a later read of the
same name sees what was taken.

- **Deciding a take walks the manifold once per candidate.** [read] Cost,
  not correctness; gap in the ownership rules (no spec item says when a
  projection may take). `consumableProjectionLets`
  (library/Morloc/CodeGenerator/Grammars/Translator/Imperative.hs) counts
  uses and then runs `moveWalk` for each surviving candidate over the
  whole top-level body, and at every nested manifold or do-block the walk
  re-walks that subtree (`rnodeBinds`, `rnodeNames`). One pass in
  evaluation order with a verdict per subject could replace both the count
  (with its throw-arm exemption and max over arms) and the per-candidate
  walks.
- **A C++ conditional moves its result twice.** [reproduced] Cost, not
  correctness; no item bounds the moves a lowered conditional adds. A
  `? :` result is assigned to a default-constructed helper
  (`helper0 = std::move(n4)`) and then moved into the returned local
  (`T n5 = std::move(helper0)`), so each level of a recursion returning a
  value moves it twice, where a native conditional return moves it at most
  once (the default constructor it needs is in codegen-limits.md). Seen in
  golden:spec-emit-3-1 (`up 3`: 8 moves). An arm whose value is a
  borrowed `const T&` local is "moved" too (`helper0 = std::move(n54)`),
  which copies while reading as a move, since `armOwnsResult` counts a
  borrowed let as owned. Binding the let as `T&&` to the helper was tried
  (2026-10-19) and gains nothing where the let is returned: the return
  then moves instead of eliding; the helper itself would have to be the
  returned variable.
- **A function's local and remote-worker segments share one plan key.**
  [read, speculative impact] A C++ or Rust pool can hold two segments for
  one manifold id, the local one and its remote-worker twin
  (`emittedId`, library/Morloc/CodeGenerator/Emit.hs). The pool plan keys
  payload takes (OWN-5) by manifold id and let index
  (`consumableProjectionLets`), so a take found in one twin also applies to
  the let with the same index in the other. That is wrong only if the
  twins' let indices differ; no golden showed it, and the ownership check
  reported nothing. C++ moves (OWN-2) are planned per segment.
- **A same-pool serial call's result is never released.** [read, 2026-10-24]
  `isCallResult` (Translator/Imperative.hs) excludes `AppRecS` on the
  premise that a callee may return an argument packet as it is. In C++ and
  Rust a manifold that returns an argument now returns a copy
  (`lcDupPacket`, tagged by `serialManifoldArgsBound` in
  Grammars/Common.hs), so every serial manifold result there is a packet of
  its own; the caller of an `AppRecS` never frees it, leaking the packet
  bytes until the process ends and its shared memory until the dispatch's
  flush. Needs a reproduction (a same-pool serial recursion in C++ whose
  callee returns an argument) before changing who releases it.

- **How a let binds is decided in three layers.** [read, 2026-11-30]
  Ownership.hs letMode is refined by each member's binding pass
  (cppBindLets in Cpp.hs, rustBindLets in Rust.hs), which sets the Bind
  of every native let before lowering; C++ adds a take
  letMode calls a borrow (a constructor field of a list element), Rust
  turns every borrow outside its refs into a copy. What a projection or
  take subject is, is computed about six times with different answers
  (Imperative.hs getterOf ~2343-2362, letMode, borrowPlan.takeSubject
  ~977-984, baseVar/deepVar/varIx/letSources, OwnershipCheck
  projectionBase/projectionRoot/ctorField/getterField). takeSubject misses
  a constructor field of a bound parameter, a list element and a field of
  a list element, all takes the members produce, so the afterTake filter
  on owned parts can miss them and a reference into a by-value parameter
  or list could outlive a take of its root (OWN-1) [speculative].
- **A lent conditional is found by its key.** [read, 2026-12-10] OWN-10.
  Forms.bindConds sets each conditional's CondMode by looking up condKey,
  the let indices inside it, in the clIfs of the segment's conditional
  lets and the lrIfs of the manifold the conditional is in. A key is
  therefore unique only within a segment; validateDecided checks this
  per segment, not across segments.
- **The C++ by-value parameter rebind is not read from the IR.** [read,
  2026-12-10] OWN-2, OWN-7. A ParamTake parameter is printed as `T&&
  v_given` with the prologue `T v = std::move(v_given);` (Members/Cpp.hs,
  the `owned` list of the manifold prologue). The move carries no
  Transfer, so checkOwnMoves never sees it; `v_given` is a name only the
  prologue prints, so a later change that reads it again would build
  unchecked.
- **A conditional's key can name another conditional of its manifold.**
  [speculative, 2026-12-10] OWN-10. condKey is the set of lets inside a
  conditional. A conditional nested in another's condition or in a let's
  right-hand side, whose outer arms bind no lets of their own, can have
  the same key as a registered outer one, and would then render lent as
  well. The planner should mark the conditionals condTree visits instead
  of matching keys. No reproduction yet.
- **A part a conditional lends is found in every manifold's plan.** [read,
  2026-12-10] OWN-10. cppCondPart (Members/Cpp.hs) renders a borrowed let
  as mlc::place when its index is in the clParts of the segment's
  conditional lets or in the lrParts of any lent result in the pool, so it
  relies on let indices being unique in the pool, as the key lookup does.
- **planPool is a set of rule comprehensions with three fixpoints.**
  [read, 2026-11-30] Ownership.hs (~163-470): OWN-5/6/7/8/10 and COPY-7 are
  separate passes over the tree, settled by settle, settleTwo and
  unblocked plus one-pass corrections (`takes0 \ (lentParts `union`
  sourceParts)`, where lentParts reads takes0) whose sufficiency is not
  argued. Liveness is recomputed by neededAfter, readsInPlace, keptUnder
  and keptOnEveryPath, each over its own subset of nodes (keptUnder misses
  serial lets, patterns and loops; keptOnEveryPath ignores an if's
  condition). The checker checks a nested manifold from an empty state,
  and over-reports a field of a list element
  (OwnershipCheck.hs ctorField ~290-293) and a tag test on a bound
  parameter.
- **Nested constructor fields are keyed by different ends of the chain.**
  [read, speculative, 2026-12-08] Gap in OWN-5. For `x.f0.f1` built from
  nested `IntrCtorField`, `consumableProjectionLets.fieldOf`
  (Imperative.hs ~1448) keys the take by the outermost field, while
  `rootField` (~1451) and OwnershipCheck.hs ctorField (~292) key it by the
  field applied to `x`. The sibling and double-take tests can then disagree
  on whether two takes touch the same field. No reproduction yet: goldens
  own-char-matchers-cpp/-rust (nestFreshTwice, nestInner, holdFresh,
  holdPair, 2026-12-10) give correct values; C++ takes `c` of
  `Outer (Inner a b) c` beside borrowed `a`, `b`, and a field of a list
  element, keyed by its field index alone, is never taken.
- **What a projection of a variable is, is decided by about 21 matchers.**
  [read, 2026-12-08] Extends "How a let binds is decided in three layers".
  The planner and checker now read every projection through
  Projection.hs (one matcher, `outerStep`); the per-site predicates over
  its steps still disagree as below (full list in tier2-B-impl-log.md,
  M0-A). The members' own matchers in Cpp.hs and Rust.hs are unchanged.
  Known disagreements: `borrowableStep` (Imperative.hs ~1305, through
  `borrowableRoot`) rejects a list element (`StepElem`), a getter with
  bracket bounds and a selector with more than one leaf, while
  `letMode.isPlace` (Ownership.hs ~807) accepts a list element; `deepVar` (Ownership.hs ~777) accepts a `PatGet` with patterns,
  every other matcher requires none; `projectionOf` (Imperative.hs ~2358)
  accepts a `LetVarN` subject only, letMode's take also a `BndVarN`;
  every site now faults on an intrinsic of another arity.
  Characterized 2026-12-10 by goldens own-char-matchers-cpp/-rust and
  own-char-refused-take-cpp/-rust: every shape gives the right value in
  both languages, a part read after its root is passed on by value
  included (dRec ... dListParam). The languages differ only in cost: Rust copies
  where C++ reorders a take after a later read of the root (tagRoot: Rust
  1, C++ 0) and where C++ takes a nested field of a let built by a
  conditional (nestFreshTwice: Rust 4, C++ 3); C++ copies a data arm's
  payload of such a let where Rust takes it (condOnce: C++ 1, Rust 0).
- **A by-value plan gives every manifold of the segment the twin's
  parameters.** [read, 2026-12-10] OWN-7. Under a by-value plan,
  `cppPrepare`'s segment-wide `params` gains the twin's parameter indices
  for every manifold in the segment, not only the twin. Only the twin's
  body is emitted and checked from such a form, so no wrong output is
  known; the set should be per manifold.
