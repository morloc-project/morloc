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
- **A lent conditional is found by its key.** [read, 2026-12-10] Whether
  a conditional's value is lent or owned (Ownership.hs condLends) looks up
  condKey, the let indices inside it, in the plan's clIfs and lrIfs,
  across every manifold of the pool, so it relies on let indices being
  unique in the pool. validateDecided checks this within a segment (a
  manifold reached twice counted once); across segments nothing does. The let's Bind (LetLent LentCond)
  is itself plan output (letMode), and covers neither a nested arm
  conditional nor a manifold body, so it cannot replace the lookup. C++
  counts every form's lent results (const True), Rust only those of the
  forms that return them lent (rustLendsIn); these agree only because C++
  by-value forms also lend (fcByValueLends), which no test ties to the
  C++ lookup.
- **planPool is a set of rule comprehensions with three fixpoints.**
  [read, 2026-11-30] Ownership.hs (~163-470): OWN-5/6/7/8/10 and COPY-7 are
  separate passes over the tree, settled by settle, settleTwo and
  unblocked plus one-pass corrections (`takes0 \ (lentParts `union`
  sourceParts)`, where lentParts reads takes0) whose sufficiency is not
  argued. Liveness is recomputed by neededAfter, readsInPlace, keptUnder
  and keptOnEveryPath, each over its own subset of nodes (keptUnder misses
  serial lets, patterns and loops; keptOnEveryPath ignores an if's
  condition). The checker reads the planner's envByValue and
  envMovedBuilds as well as its last-read marks, checks a nested manifold
  from an empty state, and over-reports a field of a list element
  (OwnershipCheck.hs ctorField ~290-293) and a tag test on a bound
  parameter.
- **OWN-3: a suspension reached through a call is not held.** [read,
  2026-12-04] OwnershipCheck.hs heldBy (~309-319) stops at AppExeN and
  IntrinsicN arguments, MapOptionalN, ReturnN, EvalN, PatN, LoopN and
  ManN, so a do block passed to a call whose result is let-bound (a C++
  source storing the callable) does not hold the locals it reads, and a
  later move of one passes the check.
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
- **Two C++ moves are not read from the IR.** [read, 2026-12-10] OWN-2.
  `checkOwnMoves` (OwnershipCheck.hs) checks every read's `Transfer`, which
  is every `std::move` of a read; the getter take in `cppTakeLet` and the
  by-value parameter rebinding (Cpp.hs ~2145) move without one. A later
  change that moves at an unmarked read there builds cleanly.
- **A lent result's loop is found by its slot ids, not its manifold.**
  [read, speculative] OWN-8. `rustLentLoop`, `cppKeepSlot`, `cppLentPart`
  and the C++ loop result type (Members/Rust.hs, Members/Cpp.hs) pick the
  pool plan's `LentResult` whose `lrSlots` equal the loop's carried slots,
  over every manifold of the pool, rather than the one of the manifold the
  loop is the body of. Slot indices come from a fresh counter, so two loops
  should not share them; nothing checks it. If two did, a loop could lend
  (or not) as another manifold's plan says.
- **A by-value plan gives every manifold of the segment the twin's
  parameters.** [read, 2026-12-10] OWN-7. Under a by-value plan,
  `cppPrepare`'s segment-wide `params` gains the twin's parameter indices
  for every manifold in the segment, not only the twin. Only the twin's
  body is emitted and checked from such a form, so no wrong output is
  known; the set should be per manifold.
