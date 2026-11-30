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
  argument pattern `(x : _)` falls through to Nothing.
- **Selector leaf with a missing key is dropped.** Typecheck/Internal.hs
  selectorGetter `maybe [] ...` drops the leaf, so a multi-key selection
  yields a shorter tuple.
- **Effect variables dropped.** Namespace/Type.hs resolveEffectSet turns an
  unsolved effect variable into no effect when casting to Type.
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
  - RustPrinter.hs printExpr (~234) ends in `_ = error`, hiding any new
    expression constructor from the exhaustiveness check.
- **Checks that pass when they cannot decide.** [read, 2026-11-30] Spec
  gap as above. Express.hs (~1316) parses the embedded lang.yaml on every
  call and maps a parse failure to `allow_string_null = True`, skipping
  the NUL check. Realize.hs widenHelperLam `injectLam _ other = other`
  (~2343) drops captures when a helper's root is not a lambda, while
  rewriteCalls (~2370-2382) has already added the captured arguments at
  every call site (arity mismatch; not probed). See also
  kinds-dimensions.md (DimContract fuel, refineKinds early return) and
  typecheck-internals.md (an unknown existential solved as success).
