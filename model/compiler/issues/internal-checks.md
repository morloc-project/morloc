# Internal invariants checked silently or not at all

The entries below are fallbacks that turn an impossible shape into wrong
output. Spec gap: no item says an internal invariant fails loudly. Type
changes that remove each class are in /work/plans/gadt/type-audit.md. All
[read, 2026-10-29].

- **A data type's declared parameters paired with its arguments.** [read,
  2026-11-05] CodeGenerator/Infer.hs (needed, inferVariantArms),
  CodeGenerator/Serial.hs (appliedTypeToSerialAST) and TypeEval.hs
  (dataCtorsOf) pair the parameters a `data` declaration gives, which drop a
  specialized one, with its arguments, exactly. Not reachable today: the
  frontend refuses a bare parameterized `data` (arity check) and a `data`
  with a specialized parameter (`data Box Int b = Full b | Empty`). That
  refusal is unclear, though: "Cannot compare types Box b@q0 and Box Int
  b@q0" at the declaration [reproduced]. Namespace/Type.hs paramPairs
  pairs both cases if specialized `data` parameters are ever allowed.
- **Pairings whose lengths only an earlier check guarantees.** [read,
  2026-11-05] Restructure.hs checkAliasApplications: the kind check reads
  the first scope entry as an alias while the arity check requires every
  entry to be one, so a name with mixed entries would skip the arity check
  and reach the exact pairing (no such program found: conflicting
  declarations are refused first). Namespace/Type.hs paramPairs: its
  fallback faults when an application has more arguments than variable
  parameters; Serial.hs appliedTypeToSerialAST calls it unguarded.
  TypeEval.hs dataCtorsOf is given no arguments for a bare head.
- **Intrinsic arguments of an impossible shape.** The planner and checker
  read projections through Projection.outerStep, which faults on any other
  arity of IntrCtorField or IntrListElem. The member matchers still accept
  `(x : _)` and fall through: Cpp.hs (cppTakeLet's take clauses, its
  baseOf helpers, the element-take subject ~2987) and Rust.hs (lends,
  plainField/innerField, fieldRoot, fieldTypes); phase 3 of the ownership
  work deletes them. LambdaEval.hs endsInPart and partOf match
  `IntrinsicS IntrCtorField (r : _)` on the typed AST.
- **Effect variables dropped.** Namespace/Type.hs resolveEffectSet turns an
  unsolved effect variable into no effect when casting to Type, and argOf
  on EffectU (~1078) erases it [read, 2026-12-04].
- **Unknown type becomes passthrough.** Serialize.hs turns an UnkF argument
  into Passthrough (TC-3 is the upstream check).
- **Recursive types.** Serial.hs isSerializable is True for SerialRef, for
  the back-reference SerialVariant (empty arm list) and for SerialUnknown,
  so a non-serializable recursive value can pass through as wire form.
  SerialRef lowers to `RecF v`, dropping its type arguments, so a templated
  recursive mapping loses them. Rust.hs renders RecF from the CVar slot
  that Namespace.hs documents as unreliable (C++ looks the name up in
  cscope instead).
- **Walks whose catch-all stops instead of recursing.** [read, 2026-11-30]
  A `_ -> e` or `_ -> []` default silently skips the children of any
  constructor it does not list; a default that recurses would not. Found:
  - Frontend expressions: Treeify.hs reindexExpr (~939-953) and
    linkAndRemoveAnnotations (~521-545), Link.hs linkLocal (~659) and
    findFreeDefs (~407-415) skip a constructor node's arguments, so every
    inlining of a constructor's lambda keeps the same child indices,
    breaking the no-shared-indices invariant Treeify states (~810-813). AST.hs
    checkExprI (the eval-sandbox gate), maxIndex, getIndices and
    mapTypeInExprI skip the constructor node too, and mapTypeInExprI skips
    class declarations, binary operators and parentheses. Harmless only
    while a constructor node holds bare parameter references
    (Desugar.hs ~3668-3670). Probe: `data Box a = Box a` used at Int and Str
    in one export across pools.
  - Types: Typecheck/Internal.hs traverseTypeUChildren (~1884) skips the
    head of an application, and so do typeUChildren, mapTypeUChildren,
    everyType (defined three times), natPositions, restoreOpaque, unlabelU
    and expandAliasesWith, while the hand-written collectors visit it; an
    existential in head position is invisible to inferScheme's scan
    (Typecheck.hs ~4069). normalizeType (Namespace/Type.hs ~1251-1273) has
    no function-type clause, so nested applications inside arrows stay
    unflattened.
  - Codegen: Segment.hs monoHasRec (~172-191) and
    reindexRecShadows (~200-225) skip variants, so a recursion-bearing
    shadow under a constructor argument is not reindexed.
  - [read, 2026-12-04] More: Frontend/Typecheck.hs uncoveredEvalIdxs
    (~3299) skips lambdas (diagnostics only).
- **Checks that pass when they cannot decide.** [read, 2026-11-30] Spec
  gap as above. Realize.hs widenHelperLam `injectLam _ other = other`
  (~2343) drops captures when a helper's root is not a lambda, while
  rewriteCalls (~2370-2382) has already added the captured arguments at
  every call site (arity mismatch; not probed); widenFunType `t _ = t`
  (~2351) leaves such a call's head type unwidened. See also
  kinds-dimensions.md (DimContract fuel, refineKinds early return) and
  typecheck-internals.md (an unknown existential solved as success).
- **More fallbacks that should be compiler bugs.** [read, 2026-12-04]
  Spec gap as above. No user program is known to reach any of them.
  - Frontend: Restructure.hs checkClassKindPlacement (~1902-1940) skips a
    per-language form whose type has no general declaration (whether a
    program can write one is not probed). Instances.hs aliasLinks (~417)
    truncates the alias chain when its fuel runs out, which can miss an
    Overlapping refusal; it is pure, inside a selection predicate.
  - Serialize.hs refuseHostFunction (~1782), the HOST-9 backstop, does
    not look into a ManN's context or a LoopN's base leaves. Checking them
    (context variables with refuseHostVar, base leaves recursively) fires
    on the goldens loop-let-index-cpp and tail-loop-host-callback, so
    which of those positions can hold a host function at a serialize site
    is not settled [read, 2026-12-05].
  - Nexus.hs validateGroup (~1656) skips a group whose wire form is not an
    object (an `@unroll` record with a Packable form that is not a record
    may reach it; not probed).
  - Common.hs stageTableEntries (~1497) drops a stage entry with no
    context count (Express.hs mkPolyManifold records none for a
    ManifoldFull), so staging is lost silently; atomize (~515-523) gives a
    non-serial SerialExpr `LetVarS Nothing` (its error is commented out).
  - Rust.hs lcSourcedArg (~3904) reads a missing mask entry as "not a type
    variable, not a function parameter". Imperative.hs IntrFoldPut and
    IntrReplay (~3669-3690) and stepBatchType (~2547) give no template
    argument for a step or handle type that is not FunF or an
    application, so CppPrinter.hs foldTypes and RustPrinter.hs
    foldTurbofish print none; LowerConfig is `Monad m` only, so these
    cannot throw a located error.
- **Type predicates blind to `data` names.** [read, 2026-12-04] Serial.hs
  containsFunT, containsEffectT and containsFunF answer False for a
  `data` type, record or alias name whose body holds a function or
  suspension. The nexus export and write checks and Express.hs use the
  scope-aware containsFunTIn/containsEffectTIn, and Serial.hs
  checkReadDataType is backed by checkReadDataAST on the wire form. These
  callers still use a blind predicate, and in each a True answer changes
  what is generated, so each needs its own reading:
  - containsFunT/containsEffectT: HostProvenance.hs mark/madeIn (~110,
    ~200: a named type holding a host function is marked Portable),
    sourcedApp passes (~466) and hasFunction (~707), Realize.hs
    takesFunction (~197) and holdsCallable (~2536), LambdaEval.hs (~686)
    and Cpp.hs holdsClosure (~4286).
  - containsFunF, on a concrete TypeF (whether a name there is already
    expanded is not read): Serialize.hs R wire choice (~595) and the
    gather, fold and other write checks (~683, ~722, ~746), Grammars/Common.hs
    (~831-832) and Rust.hs variant arms (~2302).
  Not reproduced through any of them.
