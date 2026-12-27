# Ownership in generated pool code

Where a pool takes a value instead of copying it, and a later read of the
same name sees what was taken.

- **Deciding a take walks the manifold once per candidate.** [read] Cost,
  not correctness; gap in the ownership rules (no spec item says when a
  projection may take). `projectionTakes`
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
- **A serial read counts as a use of the native let of its index.** [read,
  speculative impact, 2026-12-11] OWN-2, OWN-5. usesIndex
  (Translator/Imperative.hs) treats `RS (LetVarS _ j)` and `RS (BndVarS _
  j)` as reads of native local j, but serial let s<j> is another variable:
  the segment-shape probe of the golden corpus found serial and native lets
  sharing an index in 614 segments (s<i> = serialize n<i>) and serial lets
  reusing an index across the manifolds of one segment. Every question
  usesIndex answers (borrowPlan afterTake, ownedPartLets, TakeGroups
  throughFresh, the closure-let drop in lowerSerialExprRaw) then sees a read
  that is not one. loopBorrowLocalsExcept and ownedPartLets count a serial
  loop's carried ids with the native lets (`reused`), so a native let
  sharing such an id is never a borrow. No reproduction; the effect of
  each answer is not explored.
- **A field of one arm counts a field of another arm as a sibling.**
  [reproduced] Memory held, not correctness (OWN-5: the rest of the value
  is released). `projectionTakes` finds a take's siblings by
  `rootCtorField`, which names the field index and not the arm, so in
  `match s | (C _ i) = i | (D k) = k` over `data S = C [Int] Int | D Int`
  the take of `k` (D, field 0) is a sibling of the take of `i` (C, field
  1) and comes after it, so `i`'s take keeps its arm and the C++ let is a
  plain `mlc::arm(...)->f1` read: the `[Int]` lives until the subject goes
  out of scope. With `(D _) = 0` the C arm is released (golden
  own5-cheap-release, intEnd). Fields of different arms are never on one
  path, so they are not siblings.
- **A folded match on a constructor literal holds the fields it does not
  read.** [reproduced] Memory held (OWN-5 gap: nothing says when the
  unread fields of a value never built are released). `let t = A (mkL n)
  () in match t | (A _ u) = f u` lowers in C++ to `std::vector<int> n =
  mkL(...)` followed by `f(mlc::Unit{})`: the vector is computed and held,
  unread, until the manifold returns.
- **The print-time part order does not see a call into another language
  made inside a part.** [read 2026-12-12, not reproduced] OWN-2 (the
  2026-11-21 amendment keeps the order of parts that call into another
  language or force a suspension). `orderedDeps` (Grammars/Common.hs)
  keeps the order only when a part depends on a let bound across languages
  or holds an `EvalN`; a part that calls a function value (`LocalCallP`,
  `PapplyP`, a sourced higher-order function given a function-typed local)
  or a native manifold whose body calls into another language (a lambda
  given to a sourced function) is reordered like pure work. The call-order
  pass (CallOrder.hs) avoids the question by binding every argument with a
  call or effect, up to the last one it binds, to a let in written order.
- **Plain code is refused by the ownership check when a value is one arm of
  a conditional and is also sent to another language.** [reproduced,
  2026-12-26] Violates OWN-1, OWN-2; an internal error the user sees
  (DIAG-1). With `total` from C++ and `next` from Rust,

  ```
  f :: Bool -> [Int] -> Int
  f b xs = total (? b = xs : [0]) + next (total xs)
  ```

  fails to build: "Cpp.hs:899: C++ pool: ownership check failed (OWN-1,
  OWN-2): manifold 1: n5083 is read after n5083 was moved"; a Rust pool
  fails the same way (Rust.hs:2063). It builds when both calls are in one
  language. The foreign call is probably ordered after the conditional that
  takes the value, without its reads being counted [speculative]. It
  stopped 6 of 25 random programs.
