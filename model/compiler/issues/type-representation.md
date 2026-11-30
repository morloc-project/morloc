# Type representation

The general type (TypeU) and the operations every pass shares on it. Spec
gap: model/compiler has no item on what forms a type may take or on what
substitution means; TC-2 and TC-3 assume both.

- **The first COMPLETE pragma on TypeU is false.** [read, 2026-11-30; one
  crash reproduced, internal-errors.md] Namespace/Type.hs (~610-621) declares
  a set of pattern synonyms complete that misses `KVarU` of Type, List and
  Set kind, `VoidU` of every kind but Str, a non-empty `LitU (LRec _)`, a
  record-extension operator with a non-literal key, and any operator of the
  wrong arity. The build turns incomplete patterns into errors
  (package.yaml ~105-106), so functions written against the set compile and
  crash at run time: apply (Typecheck/Internal.hs ~584-688), occursIn
  (~2460-2505), collectExistVars (~3095-3140) and the collect*VarNames
  family (~3146-3444). Each List/Set kind has two spellings (`ListVoidU` and
  `VoidU (KindList _)`, `ListVarU v` and `KVarU (v, KindList _)`), and
  closed rows have three (a RecExtendU chain, `LRec`, `NamU NamRecord`,
  bridged by asClosedRec and closedRecToNamU). Candidate: make the List/Set
  forms pattern synonyms over KVarU/VoidU, which makes the pragma nearly
  true, and handle the remaining forms by case.
- **Nine substitution functions with different semantics.** [read,
  2026-11-30; consequences not probed] substituteTVar (twice),
  parsub/parsubAll, instantiateParams, substituteAll, applySubstU,
  renameVarsU, Typecheck/Internal.hs substitute, applyVarRenaming,
  Restructure rename. Known wrong:
  - instantiateParams (Type.hs ~365-369) and parsubAll (TypeEval.hs ~835)
    stage through temporaries named `#0`, `#1`, the names canonicalHead
    mints for instance heads (~1610), and substitute them one after
    another: with `type F x y = Map x y`, `F (P #0 #1) #2` expands to
    `Map (P #0 #2) #2`. Path: Instances.hs (~357) evaluates substituted
    heads.
  - TypeU substituteTVar (~1189-1240) is not capture-avoiding under a
    ForallU, and its first equation matches the replacement: a ForallU
    replacement hoists its quantifier to the root of the target, even when
    the variable does not occur or occurs in argument position.
  - parsub substitutes under a ForallU of the same variable (TypeEval.hs
    ~880).
  - The Type instance of substituteTVar and free skip `NamT` parameters
    (Type.hs ~1025, ~1031); Serial.hs (~2119) applies it to the arms of a
    `data` declaration.
  - renameVarsU (~1636) renames in sequence, so `{a->b, b->a}` collapses
    both into one variable.
  Candidate: one pure simultaneous substitution that raises a compiler bug
  where capture would occur (rank-1 types should never reach it).
- **About 40 hand-written full traversals of TypeU.** [read, 2026-11-30]
  The one-layer traversal (traverseTypeUChildren) lives in the typechecker,
  not with the type, and skips the application head (internal-checks.md).
  About 12 alias expanders overlap (reduceType, evaluateStep,
  reduceTypeLeaves, expandHeadOnly, expandWireParent, expandHeadWith,
  expandLeavesOnce, whnf, expandAliases, unfoldAlias, reduceAliasHead,
  expandAliasHead, expandTransparentAliases, expandStructuralAliases).
  Equality is spelled three ways (structural Eq, alpha `P.==`,
  sameConstraint) and there are two pretty printers (the Pretty instance
  ~1981 and renderTypeU, Internal.hs ~3617). typeOf on a kind term returns
  `UnkT "_"` (~1153). Type is documented as ground but admits UnkT and VarT,
  which codegen re-checks with containsUnk. Namespace/Expr.hs mapExprSM on
  a pattern fakes a unit-literal node (~1347). The repo defines its own
  Bifunctor and Bifoldable classes that shadow base's.
