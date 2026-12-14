# Decisions made on rendered target text

Backends decide things by reading back the code they rendered. Spec gap
against codegen/emit.md: no item says lowering decisions are made before
rendering.

- **Rendered text read back as data.** [read, 2026-12-10] Imperative.hs
  currentChain/keepChain compare rendered text (codegen-limits.md). Rust.hs
  thinSinkNames/thinClosures key closures by their rendered manifold name
  (`render (RP.rustManifoldName i)`). Cpp.hs cppUnitCall (whether a unit
  value comes from a call that may return void) restates what the C++
  printer does: IntrClose supplies its own unit, and an EvalN of a
  DeserializeN is applied in its own block; a printer change there
  silently changes the answer. The imperative IR
  has a raw-text escape (IRawExpr, 68 uses in Imperative.hs) and the main
  lowering path carries a document (PoolDocs.poolExpr), so the typed IR
  covers only intrinsics and serialization; no precedence is known, which
  is how the Python/R operator bug arose (language/issues/values.md).
- **Byte-identical code in the C++ and Rust members.** [read, 2026-11-30]
  subVersion (Cpp.hs ~827, Rust.hs ~2019), holdsFunF/holdsFunR (~3357,
  ~2391), the schema counter and table; stageLookupDoc (~2782, ~2135) and
  makeClosureDispatch make one decision in two spellings.
- **The manifest has no shared schema.** [read, 2026-11-30] Nexus.hs
  builds the manifest JSON by text concatenation (jsonObj, exprToJson
  ~2513); the runtime reads `expr` as an untyped value with empty-string
  defaults for `schema` (manifest_ffi.rs ~855) and ignores unknown keys, so
  a renamed key on either side becomes a default. The Rust reader's own
  unit test uses `"lit_type":"str"`, which the compiler never emits.
  Candidate: typed records on both sides and a round-trip golden, with
  unknown-key tolerance gated on the manifest version.
