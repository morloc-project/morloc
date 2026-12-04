# Spelling of values built from the wire

A C++ or Rust pool builds a value from its wire form, and spells or
marshals its native type from the serial form's head and carried
arguments. No case below gives a wrong value; each fails to build or fails
the call.

- **A recursive alias whose parameters are all kinds does not build.**
  [reproduced, 2026-11-17] Violates ALIAS-7. `type R (n :: Nat) = (Int, [R
  n])` used at `R 3` fails with "Cannot find constructor in VarF "R"": the
  application, having no type arguments, reaches Serial.hs makeSerialAST'
  as a bare name, which the alias branch cannot expand without its
  argument. Nested instances at different arguments, which the bare name
  could conflate, cannot arise: ALIAS-4 refuses an alias that refers to
  itself at other arguments.
- **A recursive alias over a Packable body is an internal error.**
  [reproduced, 2026-11-30] Violates DIAG-1. `import map-py (Map)`, `type T =
  Map Str [T]` (legal under ALIAS-7), Python `idPy :: T -> T`: `morloc make`
  fails with "Compiler bug at Serial.hs:1026: a wire schema refers back to
  'T' outside any declaration of it". The pool builder renames the outer
  node to the alias only when the alias is in the language scope
  (Serial.hs ~1120-1126, ~1368-1378, ~1181); the nexus builder
  (retagOuterName, ~1988, ~2152) always renames, and a call-free export of
  T builds and round-trips. Per runtime/issues/value-encoding.md (a packer
  inside a recursive cycle), the right outcome is a located refusal.
- **Two functions turn a type into its wire form.** [read, 2026-11-30]
  makeSerialAST' (Serial.hs ~1006-1609, pools) and generalTypeToSerialAST'
  (~1923-2160, call-free nexus exports) must agree and nothing checks that
  they do; which one decides a command's input format depends on whether
  the export is sourced (Nexus.hs ~376-389 vs ~530-542). Differences seen:
  outer renaming (above), no `uint` case in the nexus, the optional's name,
  applied `data` types (re-inferred vs paired by zipSame), alias-of-data,
  and a nexus `error "Cannot handle terminal types"` (~1991). A test that
  compares both for every exported type needs the allowed difference
  (per-language hints) stated first.
- **The recursion binder lives in a node's name.** [read, 2026-11-30;
  latent] emit declares `&name` only on lists, tuples, non-table objects
  and variants (Serial.hs ~451), while serialOuterKey (~639-644), and so
  danglingRefs and rerootUnder, also count optionals and packers as
  declaring; rerootUnder matches a back-reference by name only, emission
  by name and arguments. About 200 lines (retagOuterName, setSerialHead,
  renameRefs, rerootUnder, pushDecl, backRefMatches, refersTo/From) keep
  these in step. Not reached today because the frontend refuses a
  recursive optional alias.
- **Small spelling decisions made on text.** [read, 2026-11-30]
  Serialize.hs holdsNatively (~919-922) decides Python's representation by
  the rendered schema's prefix (`"a"`, `"<list>a"`); the `CV "struct"`
  sentinel (Serial.hs ~170, GenDefs.hs ~390); placeholder parameters are
  TVars spelled with a `&` prefix (GenDefs.hs ~72-79). Serialize decides a
  let's serialization state three ways (serialExpr ~226 with the unheld
  check; nativeExpr ~414 and buildLoopBody ~302 without) [speculative].
- **`UInt` has no wire form on the nexus path.** [read, 2026-12-04]
  Serial.hs generalTypeToSerialAST' (~1957) lists Int, I8-I64 and U8-U64
  but not `UInt`, so a pure-morloc export over UInt fails "cannot
  serialize unknown type variable: UInt" or reaches `error "Cannot handle
  terminal types"`. Probe: `id' :: UInt -> UInt; id' x = x` exported with
  no language import. Cleanup: haddock blocks in Serial.hs are stacked on
  checkNested and attached to the wrong functions around
  findPackerInstances' and setSerialHead.
