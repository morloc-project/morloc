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
  golden:spec-emit-3-1 (`up 3`: 8 moves). Binding the let as `T&&` to the helper was tried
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

- **A take's shape is still matched outside the planner.** [read,
  2026-12-11] OWN-5. The planner and the binding read every take through
  Projection.takeShapeOf and the planner's capabilities through
  Ownership.canTake; the Rust member still matches its own shape
  (rustBindCaps `takes`, rustTakeOne: a constructor field of a `data` let),
  and letBinding checks ocTakesElems for a field of an element apart from
  canTake. borrowPlan (run for Rust only) counts a planned take only of a
  shape Rust may take (a field, a constructor field of a let) and compares
  takes by subject equality: before C++ goes through borrowPlan it must
  count C++'s shapes, and afterTake must become overlap-aware (one place a
  prefix of the other, or the arm released), or a sibling borrow read
  after an in-place CPP-6 take is demoted to a copy.
- **A part lent through a conditional is not an alias of its source.**
  [read, 2026-12-11] OWN-10, OWN-5. A let bound LetLent LentCond holds a
  value that may lie in one of clSources, but its right-hand side is a
  conditional, so Projection.aliasRootOf names nothing and refersInto
  (Imperative.hs) leaves the let out of the subject's aliases; moveWalk
  then does not count its reads as reads of the subject. Takes of a part
  of such a source are kept out only by `takes0 \ (lentParts <>
  sourceParts)` in planPool (Ownership.hs). No reproduction; a take
  planned by another path would not see the lent reads.
- **A decided borrow does not carry its place.** [read, 2026-12-11]
  OWN-6. Bind records LetBorrow without the Place, so each member re-derives
  the reference it renders: rustLoopBorrow through borrowPartOf, with a
  located error for a shape it cannot render (Rust.hs ~3962), and C++
  through the projection's own printing. Storing the place in the decision
  would delete the rematch and the error.
- **readsInPlace does not check a let in a serial loop body.** [read,
  speculative, 2026-12-11] OWN-8. Its `ok` (Ownership.hs) tests the
  native let forms RN NativeLetN and RLN LoopNLet for binding the local,
  but not RLS LoopNLet, a native let in a serial loop's body, which falls
  to `_ -> True`; a let there bound to the local or a part of it would not
  stop the local being lent. No reproduction: it needs a serial loop under
  a native manifold whose parameter is lent.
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
- **A projection is still matched outside the three queries.** [read,
  2026-12-11] Projection.hs answers which variable an expression reads
  (readRootOf), which it may refer into (aliasRootOf, aliasRootsOf through
  conditionals and coercions) and which exact part it is (placeOf); the
  planner, the binding and the checker ask only these. Matchers left:
  Imperative takenSubject (constructor and element steps over a moved
  read), namesArg (looks through a newtype coercion), readsInPlace's getter
  clause and its part test (an outer place step over a read of the local;
Ownership.hs), the tree of borrowPartOf (a field of a conditional
  or a let, not a place; only its getter leaf uses placeOf), Sinks
  projectionAt, and the members' own printing matchers. Two alias notions
  remain on purpose: the planner's aliasRootOf names the let a value ends
  in (refersInto and letSources close over every let, so a take let inside
  a right-hand side keeps its value its own: normalizing past it raised a
  copy in recursion-loop-tuple-crosspool), and the checker's
  aliasRootPastLets reads past those lets, since it binds them only inside
  the right-hand side.
  Characterized 2026-12-10 by goldens own-char-matchers-cpp/-rust and
  own-char-refused-take-cpp/-rust: every shape gives the right value in
  both languages, a part read after its root is passed on by value
  included (dRec ... dListParam). The languages differ only in cost: Rust copies
  where C++ reorders a take after a later read of the root (tagRoot: Rust
  1, C++ 0) and where C++ takes a nested field of a let built by a
  conditional (nestFreshTwice: Rust 4, C++ 3); C++ copies a data arm's
  payload of such a let where Rust takes it (condOnce: C++ 1, Rust 0).
