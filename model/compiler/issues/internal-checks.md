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
- **Intrinsic arguments left unchecked.** Typecheck.hs:2155: the
  checkIntrinsicArgs catch-all `_ -> return g` accepts an intrinsic with no
  listed case without checking its arguments (an arity `intrinsicArity`
  fixes is refused first, :2111). Ownership.hs (:574-575 and alike): an intrinsic
  argument pattern `(x : _)` falls through to Nothing; the same pattern
  is in baseVar, deepVar, lentLeaves, condTree.part, readsInPlace.isPart
  and borrowPlan.isPart, and OwnershipCheck.hs projectionBase/projectionRoot
  (~223-244) end in `_ -> Nothing`.
- **Selector leaf with a missing key is dropped.** Typecheck/Internal.hs
  selectorGetter `maybe [] ...` drops the leaf, so a multi-key selection
  yields a shorter tuple.
- **Effect variables dropped.** Namespace/Type.hs resolveEffectSet turns an
  unsolved effect variable into no effect when casting to Type, and argOf
  on EffectU (~1078) erases it [read, 2026-12-04].
- **Unknown type becomes passthrough.** Serialize.hs turns an UnkF argument
  into Passthrough (TC-3 is the upstream check).
- **Recursive types.** Serial.hs isSerializable is True for SerialRec, for
  the back-reference SerialVariant (empty arm list) and for SerialUnknown,
  so a non-serializable recursive value can pass through as wire form.
  SerialRec lowers to `RecF v`, dropping its type arguments, so a templated
  recursive mapping loses them. Rust.hs renders RecF from the CVar slot
  that Namespace.hs documents as unreliable (C++ looks the name up in
  cscope instead).
- **Closure capture types filtered, then paired.** Rust.hs:2083 and
  Cpp.hs:933 build `ctxTs` by keeping only captures with a native type
  (`orNativeType`), then pair it with the closure table's schemas
  (`zip3Same` Rust.hs:2099, `zipSame` Cpp.hs:941); one untyped capture is
  a compiler fault rather than a located error, and the filter hides which
  capture it was.
- **Two tuple pairings bypass Morloc.Data.Zip.** [read, 2026-11-14]
  Cleanup. Frontend/Typecheck.hs:1279 and :2761 pair with `NE.zip es0
  slots`; the lengths are equal by construction, but the repo rule is to
  pair through `Morloc.Data.Zip` (`zipSame`).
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
  - Codegen: CodeGenerator/Namespace.hs mapPolySubExprs/polySubExprs
    (~1034-1077) end in `_ -> e`; Segment.hs monoHasRec (~172-191) and
    reindexRecShadows (~200-225) skip variants, so a recursion-bearing
    shadow under a constructor argument is not reindexed; about 13
    SerialAST walks in Serial.hs each repeat the 16 leaf constructors and
    several end in a stopping default.
  - [read, 2026-12-04] More: Restructure.hs collectImplicitConstraints
    (~2142-2161) does not walk under KeysU, ListToSetU, SizeU,
    ProjectFieldU, RecSingletonU, ListAppU, the Set operators or literal
    records/lists, nor a RecExtendU's field type, so a row extension there
    gets no CDisjoint/CSubset; collectKindedVarsFromScope (~2270-2303)
    skips the same, so kinded slots under them are not promoted.
    Typecheck/Internal.hs collectEffLabels (~3413) skips record, list and
    set literals, so an effect label inside a closed-record type literal is
    not checked as declared. Frontend/Typecheck.hs uncoveredEvalIdxs
    (~3299) skips lambdas (diagnostics only). Specialize.hs instantiate
    (~708) refreshes no PatS, LabelS or ShapeS index, so copies share them
    (consequence unknown); Valuecheck.hs toE has no ShapeS arm (a crash,
    not a pass).
  - [read, 2026-12-04] Codegen, more: Express.hs
    cacheWrapExpr (~471), debugWrapExpr (~569) and hasDebugWrapAt (~536)
    skip PolyVariant (a `cache: true` label inside a constructor argument
    gets no cache body); Reduce.hs reduceNativeExpr has no VariantN case,
    so `@version`/`@compiled`/`@lang`/`@datafile` in a constructor argument
    reach the translator unreduced; Serial.hs serialKids (~590) omits
    SerialClosure's argument and result ASTs (checkNested,
    checkLevelPacking and danglingRefs miss them) and setSerialHead's
    renameRefs (~896) does not enter them; Common.hs
    collectRecordsWhere.seekRecs (~1104-1130) skips the type arguments of
    NamF/EnumF/VariantF, unlike recordsInType, so a Python class record
    seen only as a type argument gets no `register_class` (PyClasses.hs
    ~76) and is decoded as a dict.
  - RustPrinter.hs printExpr (~234) ends in `_ = error`, hiding any new
    expression constructor from the exhaustiveness check.
- **Checks that pass when they cannot decide.** [read, 2026-11-30] Spec
  gap as above. Express.hs (~1316) parses the embedded lang.yaml on every
  call and maps a parse failure to `allow_string_null = True`, skipping
  the NUL check. Realize.hs widenHelperLam `injectLam _ other = other`
  (~2343) drops captures when a helper's root is not a lambda, while
  rewriteCalls (~2370-2382) has already added the captured arguments at
  every call site (arity mismatch; not probed); widenFunType `t _ = t`
  (~2351) leaves such a call's head type unwidened. The `allow_string_null`
  default is True in three more places: Express.hs `Nothing -> True`
  (~1320, no embedded descriptor), LangRegistry.hs (~296) and
  LanguageDescriptor.hs (~358-381) when the key is absent [read,
  2026-12-04]. See also
  kinds-dimensions.md (DimContract fuel, refineKinds early return) and
  typecheck-internals.md (an unknown existential solved as success).
- **More fallbacks that should be compiler bugs.** [read, 2026-12-04]
  Spec gap as above. No user program is known to reach any of them.
  - Frontend: Restructure.hs dataClassForms.dataUnder (~1837) gives up
    after 16 newtype/alias steps, so a deeper chain over a `data` type
    loses its GEN-12 class form (cycles are refused earlier, so the fuel
    guards nothing); homeOf/classForms (~1818-1884) keep a class-kind
    type's unqualified form when it has no recorded home;
    checkClassKindPlacement (~1902-1940) skips a per-language form whose
    type has no general declaration. Specialize.hs refTerm (~229-240)
    reads a signature-only reference with no term id as no reference.
    Valuecheck.hs checkRecursion (~112-124) ignores a CallS whose target
    is not on the open path, skipping BIND-7. Generalize.hs install
    (~179) does nothing for a term that is not Monomorphic. AutoRequire.hs
    resolvedType (~139) leaves an unevaluable type as it is, so a
    discarded `Try` spelled through an alias would get no fail-fast guard.
    Instances.hs aliasLinks (~417) truncates the alias chain when its fuel
    runs out, which can miss an Overlapping refusal.
  - Morloc.hs checkEvalRestrictions (~436-451) succeeds on a DAG with no
    root, a missing root key or a non-module root, and checks only the
    first of several roots: the eval sandbox gate fails open.
  - BaseTypes.hs handleStorageType/handleStorageTypeF (~298-313) return
    their input for a variable that is not a handle.
  - EffectBoundary.hs adaptCallbackParams (`adaptOne acc _`, ~705) leaves
    an untyped bound parameter unadapted; adapt on PolyRecord (~961)
    passes a literal field missing from the record type unadapted.
  - Serialize.hs refuseHostFunction (~1782-1800), the HOST-9 backstop,
    does not look into a ManN's context, PatN, AppExeN, LoopN,
    WireToNativeN or DeserializeN.
  - Nexus.hs validateGroup (~1634) skips a group whose wire form is not an
    object. SystemConfig.hs configure (~88) is a no-op that Realize.hs
    calls under "check and configure the system".
  - Common.hs stageTableEntries (~1497) drops a stage entry with no
    context count (Express.hs ~76 records none for a ManifoldFull), so
    staging is lost silently; atomize (~515-523) gives a non-serial
    SerialExpr `LetVarS Nothing` (its error is commented out).
  - Cpp.hs (~1773) and Rust.hs (~4050) lcPapply return the bare function,
    dropping the arguments, when the result type is not FunF. Rust.hs
    lcSourcedArg (~3904) reads a missing mask entry as "not a type
    variable, not a function parameter". Generic.hs translate (~114,
    ~122) drops a generated `data` or record whose declaration lookup
    misses (a NameError at run time). Imperative.hs IntrFoldPut and
    IntrReplay (~3649-3665), CppPrinter.hs foldTypes (~904) and
    RustPrinter.hs foldTurbofish (~263) drop the template arguments for a
    step type that is not FunF.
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
