# Copies in generated C++ and Rust

Where an owning backend copies a value that no later read needs. All of
these are cost, not correctness, against the items of
model/compiler/codegen/ownership.md, which bind generated Rust and C++. Python and R share values by reference and copy only at the
wire. Reproduced 2026-10-17 at 9f24abe4 by counting copies (a counting Rust
`Clone`, C++ allocations of a 64 KiB payload); entries already in
codegen-ownership.md are not repeated.

Generated `data` arms are shared nodes in both languages (a generated Rust
arm type over `Arc`, C++ `shared_ptr`), so a copy of a `data` value is O(1); lists, strings, tuples,
records and user-mapped types copy deeply.

- **A Rust match bound by a let in an exported function is not grouped.**
  [reproduced, 2026-12-11] OWN-5. With take-group-rust's `Tree`, `build`
  and `score`, `swapNone n = census (let t = build n Leaf in let r =
  (match t | (Node (Node _ a) b) = Node (Node Leaf b) a | _ = Leaf) in
  score r)` prints `[12,2]`: both kept fields are cloned, where the same
  match as the body of a function of its own (`score (swapPlain n)`)
  prints `[12,0]`. Not grouped at 58b08a59d either (its emitted swapNone
  is identical). Cause, read: the reader `score r` is copied into each arm
  (OWN-10), so the run lies in the exported serial manifold's own body,
  and fieldTakeGroups (TakeGroups.hs) rewrites only native manifolds.
- **A function returns a copy of what it was lent where OWN-8 does not
  apply.** [read, 2026-11-22] OWN-8 removes the copies of a callee whose
  body is a tail loop or a conditional returning lent parameters or parts
  of them (every own7-matrix rec ret/part case). Left, unmeasured: a
  non-tail recursion, and a call passing another callee's lent result on.
  A callee that is not inlined and builds an owned record or list holding
  its argument copies it too (own7-matrix 80); removing that for a caller
  that only projects the result needs a worker that returns the fields.
- **A conditional with a take in it is copied.** [read, 2026-11-22] OWN-10
  does not hold a let of a conditional in place when a let in it takes a
  part (a part a by-value form moves out, OWN-5), as takes are decided per
  let, not per form.
- **A sourced reader taking its parameter by value copies an owned OWN-8
  result.** [read, 2026-11-22] A let that reads a lent-or-owned result in
  place is a reference, so a sourced function whose parameter is `T` (C++
  by value, Rust `T`) is given a copy even when the result was owned and
  could have moved. No golden measures it (own7-matrix reads with `keyp`,
  a reference).
- **A let no spine reaches is never moved.** [read, 2026-11-09; G1 not
  reproduced] Gap in OWN-2. Marking finds owned lets only along a spine
  of let forms starting at a manifold, loop or do-block body (Imperative.hs
  `markSpineN`/`markSpineS`). Nested lets in arguments, containers and
  lambdas do not reach marking (`invertSerialManifold` floats them out to
  weave sites; lambdas are manifolds), so the gaps are weave sites and
  let forms the spine grammar lacks:
  G1. `markSpineN` has no `SerialLetN` case, though weave emits one per
  serial dependency of a native body (Common.hs ~390, Serialize.hs ~1509-
  1523): everything below it is one step and its native lets own nothing.
  Three C++ shapes with a Python call (`length [mkL (pyf n)]`, a call
  beside a list literal, either order) still moved: those calls lower
  to a helper manifold, not a `SerialLetN`; the shape that produces one
  is not yet found.
  G3. A loop's fallback-woven base and continue values (`sealLoop`
  ~369-380) and a `LoopSLet` right-hand side get one step each; no copy
  is measured from them. (A conditional's test and a loop's guard are
  spines of their own.)
  Fix shape: every weave site is a spine root and every let form weave
  emits is a spine node (not a fallback spine for unreached lets, which
  would hide grammar gaps; assert in a test that every let is visited).
  Cost: `heldReads` is recomputed per nested
  root and `stepReads` walks the owned list per step (quadratic in a
  spine's lets); not measured against g++/rustc time.
- **A gather sink copies its batch into the suspension it returns.**
  [reproduced, stage 6 prototype] A C++ closure takes its parameters by
  reference (OWN-7), so the sink of a whole-list gather copies the batch
  into the suspension it builds, and the suspension, which may run again
  (OWN-3), copies it once more into the gather's list (golden
  cpp-copy-count). Taking a kept parameter by value in a closure, or a
  capture held in shared storage, would remove one or both.
- **Some captures copy a dead owned value.** [reproduced] A C++ closure that
  may cross a pool (a `MorlocClosure`, pap or staged form) copies its
  captures, since its reify thunk or stage call names them again.
- **A C++ `[=]` do-block thunk copies an owned value dead after it.**
  [read, 2026-12-12] Reads inside a do block are never last reads (OWN-3),
  so a thunk copies every non-cheap value it reads, even an owned one that
  nothing reads after the block: `let v = mkL n in keep (do keyL v)`
  deep-copies v (Cpp.hs `cppDoBlock`, CaptureCopy). Moving it in at the
  build, as a closure capture does, would remove the copy.
- **A closure built for every element of a list copies its payload each
  time.** [reproduced, 2026-12-12] In golden do-capture-census-cpp and
  -rust loopBuilt, `map (\i -> applyR (\k -> g k + i) 1) [1, 2, 3]` with
  `g` a closure over a payload makes 3 payload copies in both languages,
  one per element, where the closure could be shared (a Rust `Arc`, a C++
  reference while the inner closure runs in the frame). The value is
  correct: no build takes `g`, since a later element reads it (OWN-3).
- **A C++ do block copies a borrowed value it captures.** [reproduced,
  2026-12-12] A closure that holds its captures moves a local at its last
  read (OWN-3), but a parameter the manifold borrows is copied into it,
  even where the block is bound by a let and only run in the frame, so a
  reference would do (OWN-3 allows a `do` block to refer to what it reads).
  A C++ `std::function` copy is deep; a Rust closure is an `Arc`. Golden
  do-capture-census-cpp once 1 and own-char-matchers-cpp doParam 1; Rust 0. Fix shape: a by-reference capture
  where the let's every read runs the block in the frame, no read of a
  captured local moves while the let lives, and the block reaches no
  sourced call, store or return; it needs an escape test over the IR and a
  matching rule in the ownership check. doLambda's 1 is not this: its
  function is read by a by-value parameter between the block's runs.
- **Closure and wire paths copy what they only serialize.** [read] Rust:
  a staged closure that can cross copies each argument before its stage
  point twice per application, into the level's shared holder and into
  the `pap` that keeps its origin (`stagedDoc`, Rust.hs), where a `pap`
  over the holder would copy once; a reflected closure's origin,
  captured packet bytes included, is cloned twice when reflected and once
  per application; a closure's non-closure slots are cloned into the wire
  tuple; a variant arm needing wire conversion clones each field, though on
  the deserialize side the raw value is dead.
- **Under `--debug` a base case calls its own pool through the socket.**
  [reproduced by review, 2026-10-24] Building golden spec-cost-12-1 with
  `morloc make --debug`, the C++ base case of `loop` (`do b`) becomes a
  closure that is reified to a packet, decoded, and invoked with
  `foreign_call_v` into the C++ pool itself: one self round trip and two
  encode/decode passes per base case. The output is correct; the cost is
  not. The non-debug build calls nothing.

- **A read of a recursive `?R` field copies the node.** [read, 2026-11-03]
  CPP-6 stores the field as `std::shared_ptr<const R>` and `mlc::read_field`
  (cppmorloc.hpp) turns it into the `std::optional<R>` a `?R` value is, by
  copying `*p`: the node's other fields are copied, its own cycle field is
  shared. `isNull (.tail x)` then `require (.tail x)` copies the node twice
  per step of a walk; a node holding a large vector copies the vector each
  time. A read that only tests for null needs no copy, and a read from an
  owned receiver could move (`mlc::take_field`, OWN-5).
- **A lent-or-owned result passed on to another call is copied.**
  [reproduced 2026-11-22, goldens own7-fuzz-cpp p090, own7-fuzz-rust
  p058: 1 each] Caller `twice` over a chain `g2 (g1 (g0 x))`: the let bound
  to one OWN-8 call's result is passed to another OWN-8 call (p058, `g2 =
  g1` with `g1` a tail loop), or is also an arm of an inlined conditional
  (p090, `g2 j x = ? j > 1 = g1 (j - 1) x : x`), so it is not only read and
  takes the result owned, copying a lent one (OWN-8 open).

## A mapped Rust enum's optional field is always read as a copy [read]

RUST-4 lets a `?T` field of a user-written enum hold `Option<Box<T>>` or
`Option<Arc<T>>`, which has no `Option<T>` in memory to lend, and the
compiler cannot see which form the user wrote; Rust.hs rustCaps therefore
never lends such a field (OWN-6) and reads it as a copy, deep behind a Box.
A field held as plain `Option<T>` could be lent but is copied too.
Candidate: a trait the generated code asks for the field's form at build
time (an associated const) so `Option<T>` fields lend.
- **A shared handle is copied where a later read could take it.**
  [reproduced 2026-11-22, golden spec-own-10-2 twoMoves, C++] `holdD b`
  is given a copy of `b`'s `data` handle (a reference count increment,
  not a payload copy) rather than a move, as LambdaEval moves a let only
  one read ahead (`readFirst`).
- **A closure given only through a `std::function` it was not let-bound
  as is lent.** [read, 2026-11-23] OWN-7's closure by-value form is
  reached by a raw call with an rvalue, or by `mlc::give` through a
  `std::function` whose target is the `mlc::owning` a let wraps the closure
  in (CPP-7). A closure converted to `std::function` elsewhere (passed
  straight to a manifold parameter, stored in a field or list) keeps the
  bind as its target, so `give` lends and the callee copies what it keeps.
  A caller that gives one argument and lends another through a
  `std::function` is lent too (`give` gives every argument). Rust is not
  covered: HOST-8 lends every argument of a function value and RUST-1 lends
  a generic one, so parallel-rust's `pfilterWith` copies its survivors.
- **A parameter passed whole to a sourced call has a by-value form even
  where no caller gives it.** [measured, 2026-11-23] OWN-7's sourced-sink
  forms are emitted for every such manifold; mosm's pool.cpp grows from
  343 KB to 426 KB (48 forms). Cost, not copies; a demand signal (a source
  marked as taking its argument) would prune them and needs a ruling.
- **An element of a dying list matched by a list pattern is copied, never
  taken.** [reproduced 2026-12-12, C++] In `match (mkList n) | [a, b] =
  keyV a + keyL b | _ = 0`, with `mkList` a source returning a list and
  `keyV` taking its argument by value, the list is read nowhere after, yet
  the pattern binds `a` as `const std::vector<int>&` into the list and
  `keyV` gets `std::as_const` of it: 1 copy (census, own-char-matchers
  probe), where 0 would do (OWN-5). A let-bound list literal of the same
  shape folds (OWN-11) and copies nothing. Rust unprobed.
- **A root given to a sourced call while a part of it is borrowed is copied
  whole.** [reproduced 2026-12-12, goldens own-char-matchers-cpp dRec 1,
  dList 2, dTuple 1, dListParam 2, and copy-census-part-cpp/-rust partGive
  2] OWN-6's part copy (PartCopies.hs) copies a borrowed part so that its
  root moves only where the root's read would otherwise copy it whole: an
  element of a value built, a by-value manifold argument, a held capture,
  a setter's receiver. A whole argument of a sourced call is a give, and
  CPP-1 and RUST-5 let the callee take it by reference, so a part copy
  there could add a copy where none was made; the root is copied at the
  give instead (in C++ only where the callee takes `T`). Also left, cost
  only: two overlapping parts of one root, and a root kept inside a
  conditional that stays after the part's let, in one arm or in both
  (`let xs = .b p in (? c = keepAny p : keepAny p + 1) + keyL xs`): the
  rule reads only the let's body outside every conditional's arm. Where
  the lowering sinks the let into each arm (copy-census-part condBoth)
  each arm's let is copied on its own; a let that stays outside would
  need the moves of both arms intersected. A demand signal on a source (it takes its argument) would let the
  give count; see the entry on sourced-sink forms above.
- **A Rust manifold parameter given whole to a sourced call has no
  by-value form.** [reproduced 2026-12-12, golden call-order-census-rust
  labeled and three, 1 copy each; the C++ twin has 0] OWN-7 (the
  2026-11-23 amendment gives such a parameter a second form in C++ only;
  the spec says nothing for Rust). Rust's `OwnCaps` sets
  `ocGivesToSources = False`, so in `a@keyL ys + b@keyV ys` the call
  ordering binds `m_a(ys)` ahead and leaves `ys`'s last read at `m_b`,
  but `m_b` takes `&Chain` and `key_v(c: Chain)` clones it. A Rust second
  form would give the parameter to the source by value (RUST-5).
- **Call ordering binds a keeping call written first ahead of the reading
  call.** [reproduced 2026-12-12, goldens call-order-census-cpp and -rust
  keeperFirst, 1 copy each; optimal is 0, so a fix lowers the expected
  count] OWN-2 has a keeping part run after the parts that read the same
  local. In `b@keyV ys + a@keyL ys`, CallOrder.hs binds the reading calls
  it hoists in written order, so `m_b(ys)` is bound first and copies `ys`
  for the `m_a(ys)` read that follows. The count equals the count with no
  ordering pass at all. A fix would bind the reader ahead of the keeper,
  which EVAL-2 allows when both calls are pure. The pass does not reorder
  calls, so it cannot make this change today.
- **A call's last read that is a plain local or a sourced call is never
  ordered.** [reproduced 2026-12-12, goldens call-order-census-cpp and
  -rust plainLast and plainLastCall, 1 copy each; optimal is 0, so a fix
  lowers the expected count] CallOrder.hs hoists a reading manifold call
  only when a later manifold call reads the same local. In `plusKey
  (a@keyL ys) ys` the last read is the local itself. C++ prints
  `plusKey(m_a(ys), as_const(ys))` and copies `ys` into the by-value
  parameter (OWN-2). In `add2 (a@keyL ys) (keyV ys)`, an earlier stage
  binds the sourced `keyV ys` to a let ahead of the call, so the keeping
  read runs first and copies. A fix would treat a plain local, or a
  sourced call that keeps it, as the last read, and bind the reading
  manifold calls ahead of it.
- **A bracket getter's let copies the element before its uses copy it
  again.** [reproduced 2026-12-10, C++ and Rust alike, golden
  own-char-matchers-cpp/-rust getLet, getParam] `let y = .[1] xs in two (y,
  y)` makes 2 copies: `morloc_at` returns the element by value, then one
  tuple slot copies `y` and the other moves it (OWN-2). A borrow of the
  element would still leave 2; a take of it from a dying list, 1. `placeOf` and the alias roots
  (Projection.hs, `stepHasNoBounds`) reject a selector with a bracket:
  its index is a bracket bound.
- **A part that keeps one value is not ordered ahead of a part that keeps
  another.** [reproduced 2026-12-22, C++] OWN-2. In `(wasRead (@read
  (sizeText xs)), [xs])`, with `wasRead` a match whose arm returns the
  `Err` message, the list copies `xs`; with the bare `Try` in place of
  `wasRead` it moves (golden cpp-copy-count, runBeside). `orderedDeps`
  (Grammars/Common.hs) runs last every part that keeps any local, in the
  order given, so two such parts are not ordered by whether one reads the
  local the other keeps.
