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
- **The C++ OWN-1 check runs only under `MORLOC_TEST_CHECK_OWNERSHIP`.**
  [read, 2026-10-21] Against compiler/README.md (fail loudly).
  Pools/CAbi/Members/Cpp.hs:734 reads the variable; only
  GoldenMakefileTests.hs sets it, so a user build compiles a C++ pool that
  reads a moved-from value. Rust relies on rustc, whose error does not
  name OWN-1. Cost of enabling it by default is unmeasured.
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

- **The ownership check trusts the last-read marks.** [reproduced,
  2026-11-21, by a planted bug] `MORLOC_TEST_CHECK_OWNERSHIP` checks the takes
  and moves a member decided against evaluation order, given which reads
  are marked as last reads; it does not check that a rendered move sits at
  one. A C++ member changed to move an owned let at any read in a keeping
  position built cleanly under the check, and the runtime payload checks of
  golden own7-matrix-cpp caught it (15 cases read a moved payload). A check
  that recomputes last reads, or that reads the moves from the rendered
  code, would close the gap.
- **How a let binds is decided in three layers.** [read, 2026-11-30]
  Ownership.hs letMode (~809-829) is overridden by cppLetMode (Cpp.hs
  ~1152-1205) and rustLetMode (Rust.hs ~3477-3483); C++ adds a take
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
- **The OWN-8/OWN-10 lend decision is made per member.** [read,
  2026-11-30] cppLentArm/rustLentArm (Cpp.hs ~1315, Rust.hs ~3580), lentIf
  (~1302/~3546), keepSlot (~1221/~3512), lentReturn (~1387/~3565) decide the
  same thing by different rules, and both recover an inner decision by
  stripping their own rendered output (`mlc::own(` at Cpp.hs ~1280, ~1333,
  ~1393; `Cow::into_owned(` at Rust.hs ~3573, ~3597, ~3619). No test
  compares the two plans.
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
- **Marking and the check disagree on what a `do` block holds.** [read,
  2026-12-08] Gap in OWN-3. `heldReads` (Translator/Imperative.hs ~1786)
  collects a bound `do` block's names with `namedIn`, which counts a
  `LocalCallP` or `PapplyP` as a read; OwnershipCheck.hs heldBy (~314)
  uses `namesIn`, which does not. A `do` block that only calls a local
  function holds it for marking but not for the check. Needs a golden.
- **Nested constructor fields are keyed by different ends of the chain.**
  [read, speculative, 2026-12-08] Gap in OWN-5. For `x.f0.f1` built from
  nested `IntrCtorField`, `consumableProjectionLets.fieldOf`
  (Imperative.hs ~1448) keys the take by the outermost field, while
  `rootField` (~1451) and OwnershipCheck.hs ctorField (~292) key it by the
  field applied to `x`. The sibling and double-take tests can then disagree
  on whether two takes touch the same field. Needs a reproduction.
- **What a projection of a variable is, is decided by about 21 matchers.**
  [read, 2026-12-08] Extends "How a let binds is decided in three layers".
  Known disagreements: `isBorrowableProjection` (Imperative.hs ~1326)
  rejects a list element, `letMode.isPlace` (Ownership.hs ~817) accepts
  one; `deepVar` (Ownership.hs ~777) accepts a `PatGet` with patterns,
  every other matcher requires none; `projectionOf` (Imperative.hs ~2358)
  accepts a `LetVarN` subject only, letMode's take also a `BndVarN`;
  `borrowPartOf` (~2287) needs exactly `[s, IntN k]`, others `(s : _)`.
