# Decisions made on rendered target text

Backends decide things by reading back the code they rendered. Spec gap
against codegen/emit.md: no item says lowering decisions are made before
rendering.

- **Rendered text read back as data.** [read, 2026-11-30] Common.hs
  manifoldIdOf (~1472) parses `m<N>` back into an id, and Cpp.hs uses it
  (~2191, ~2196, ~2205) although lcMakePass is passed the id
  (Imperative.hs ~3896) and C++ ignores it (id-from-name itself is known,
  runtime/issues/binder-names.md). `render x == render (nvarNamer ...)` at
  Cpp.hs ~1238, ~1415, ~1425, ~1470 and Imperative.hs ~2734
  (bodyIsBoundVar, which decides whether a packet is released before the
  body returns: a body yielding that packet under another name would have
  it released first, a use-after-free; no such shape found [read,
  2026-12-04]); Cpp.hs
  isCallExpr (~2422) decides "a call" from a trailing `)`; Rust.hs
  rustLendParam (~3495) splits on `": &"`; the ownership wrappers are
  stripped from rendered text (codegen-ownership.md). The imperative IR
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
- **A hand-rolled JSON escape.** [read, 2026-12-04] executable/
  Subcommands.hs writeEvalMeta (~631-645) escapes only `"`, `\`, newline
  and tab, so an eval expression with `\r` or another control character
  writes an invalid `.eval-meta`. Morloc.Data.Json.jsonStr exists.
