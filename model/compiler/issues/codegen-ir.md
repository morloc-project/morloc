# Codegen tree invariants

The trees that pass from realization to segmentation. Spec gap:
codegen/realize.md is planned but not started, so the shape each pass may
assume has no items.

- **One tree type for about eight stage shapes.** [read, 2026-11-30] Only
  Many/One and the PreTyped shapes are enforced by type. By convention: no
  variable nodes after removeVarS (Express.hs ~2099, Parameterize.hs ~157),
  no applied lambda after LambdaEval (Express.hs ~2098), every call
  eta-expanded after extraction, a lambda's type is an arrow (broken by the
  nullary `<IO>` case, internal-errors.md), binder names unique. Raw
  `error` and `fromJust remote` guard these (Express.hs ~1436, ~1448,
  ~1575, ~1608, ~1656, ~1983, ~2046, ~2054, ~2325-2326; Parameterize.hs
  ~104).
- **Substitution relies on binder uniqueness that copying breaks.** [read,
  2026-11-30; no witness] Realize.hs substFreeBnd (~475), LambdaEval.hs
  substituteAnnoS (~1666) and StaticArgs.hs substitute (~290) do not avoid
  capture. substituteAnnoS copies a value with reindexAnnoS (~1705),
  which does not freshen binders, so after one duplication two copies share
  binder names; four probes passed only because outer parameters are
  substituted before inner redexes are reduced, an order nothing states.
  Candidate witness: `twice f x = f (f x)`, `quad = twice twice`. Cheap fix:
  freshen with the existing freshBinders (~1505) at copy time. Express.hs
  (~2043-2054) finds an argument by name, else `error`.
- **Stage points decided three ways.** [read, 2026-11-30] Realize.hs
  addStageEntries (~2048, stateRecStages, `v@stage` names), LambdaEval.hs
  saturateAt/stagedValue (~333-439, stateStageEntries, reading
  stateRecStages' capture count, patched after closeFreeVars at Realize.hs
  ~2014) and Realize.hs stagePoints (~2027, for normalizePop1). Two maps,
  keyed by name and by index, hold one concept.
- **Four tree copiers.** [read, 2026-11-30; impact not probed] Realize
  reindexOne/reindexWith (~2099, ~2106), LambdaEval reindexTree (~1577,
  copies stage entries), reindexAnnoS (~1705, does not) and freshBinders
  (~1505, the only one that freshens binders). A staged lambda copied
  after saturation loses its stage entry (StaticArgs.hs ~280), which would
  redo the work before the stage point on every call.
- **About ten free-variable and scope computations.** [read, 2026-11-30]
  Realize collectFreeBnds (~2237), callSitesIn (~2270) and
  countRefsMany/substFreeBnd/rebindFreeBnd (~463-497, documented as mirrors
  of LambdaEval countRefs/onFreeRef ~1624-1652); StaticArgs freeBound
  (~256); LambdaEval hoistReads, bindLet, boundIn; Parameterize's
  name-based threading; Express polyFreeVars (~2235); Segment checkScopes
  (~232); Share checkScope. Express takes closure captures from
  Parameterize in the lambda clauses (~1399, ~1505) but from polyFreeVars
  in the eta clause (~1636, ~1650); a disagreement surfaces only at
  checkScopes. Two beta reducers with different value tests: Realize
  normalizePop1 (~414, with stage points) and LambdaEval reduce (~508,
  without); StaticArgs re-runs LambdaEval (partly known, realization.md).
- **Infer has two structural walks.** [read, 2026-11-30] The module-scoped
  walk (Infer.hs ~232-275) checks the variant-ancestor set before expanding
  a `data` type (~260-265); the universal walk (~709-775) calls
  inferVariantArms directly (~733-735), which resolves fields module-scoped
  (~307, ~329). Re-entering a `data` type through the universal walk would
  end at the 64-deep bound rather than at a back-edge. canHoldType's cache
  is keyed by node index (~1181), so a type is re-inferred at every node
  and language, and its failure path restores the whole state.
- **PolyExpr and MonoExpr are near copies.** [read, 2026-11-30]
  CodeGenerator/Namespace.hs (~584-729): about 35 identical constructors;
  SerialExpr and its base functor repeat every constructor by hand, with
  four fold-record families on top (MonoidFold, FoldManifoldM,
  FoldWithManifoldM, SurroundManifoldM). ArgTypes and argTypesToTypeM
  (~744, ~1687) are dead.
- **Smaller items.** [read, 2026-11-30] Segment.hs segmentExpr computes a
  language result (~37) every consumer discards. EffectBoundary.hs
  substBndVar uses an argument id as an expression index (~405); the
  HostView docs say "The last field" for three fields (~695-708). The local
  eta clause expresses a call in the parent's language but makes its
  manifold in the callee's (Express.hs ~1628 vs ~1640; differs only for
  co-located guests). `typecheck --realize` (generatePools, Morloc.hs ~222)
  lowers generic trees that `make` filters out with containsUnk
  (~340-353). HostProvenance's join keeps the left conflict, so it is not
  commutative, and settle (~732-741) recomputes from scratch each round
  rather than joining, bounded only by a 100-round exit.
- **Tree walks that collect nodes with nested `concatMap` copy list cells
  up to once per ancestor.** [measured 2026-12-12] Compile time, no spec
  item. `n : concatMap go (rnodeChildren n)` (and `here <> concatMap ...`)
  copies a child's list at each level where it is not the last child. A pre-scan written
  as `any p (universe (RSM sm))` over spec-emit-4-3's 12 C++ segments
  (40488 nodes) allocated 4.7 GB more than no scan and cost about 5% of
  its emit time; a direct recursion (`p n || any go (rnodeChildren n)`)
  allocated nothing measurable. About 35 walks use the form, among them
  `freshIndexAfter` (Imperative.hs ~1555), the local `universe`s in
  Ownership.hs, Forms.hs, ReadOwn.hs and PartCopies.hs, `nativeLets`,
  `nativeManifoldsUnder` and the LetBind walks. Not measured one by one.
