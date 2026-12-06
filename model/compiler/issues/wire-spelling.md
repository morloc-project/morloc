# Spelling of values built from the wire

A C++ or Rust pool builds a value from its wire form, and spells or
marshals its native type from the serial form's head and carried
arguments. Except where an entry says so, no case below gives a wrong
value; each fails to build or fails the call.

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
- **A call-free export of a name for a recursive type fails at run
  time.** [reproduced, 2026-12-06] Violates ALIAS-1 and ALIAS-7. With
  `record Tr = Tr { v :: Int, kids :: [Tr] }` and `type T2 = Tr`, the
  pure export `f :: T2 -> T2; f x = x` builds, and `./nexus f
  '{"v":1,"kids":[]}'` fails "schema error: back-reference to undeclared
  name 'Tr'": the nexus schema is `m21vj4kidsa^2Tr` with no `&2Tr`. The
  same for `newtype T3 = Tr` (with or without a per-language form), a
  record field of type T2, `type Q = Pat` over `type Pat = [Pat]`, and
  `type Q = Pair Int` over `type Pair a = (a, ?(Pair a))`. Cause:
  Serial.hs retagOuterName (~2263, called from the VarT alias arm ~2097 and
  resolveAliasApp ~2250) renames the outer node to the outer alias even
  when that node already declares a binder for back-references of
  another name; nothing on the nexus path runs danglingRefs. The same
  signatures sourced in a pool give `&2Tr...^2Tr` and run.
  **Wrong value** when the lost binder is shadowed by an outer one of the
  same name: with `record Container a = Container { val :: a, sub ::
  ?(Container a) }` and `type CI = Container Int`, the pure export `f ::
  Container CI -> Container CI` gets `&9Containerm23valm23valj3sub?^9Container3sub?^9Container`
  (the inner `Container Int` lost `&bContainer#1`, so its `sub` points at
  the outer `Container CI`): `./nexus f
  '{"val":{"val":1,"sub":{"val":2,"sub":null}},"sub":null}'` is refused,
  and the ill-typed `'{"val":{"val":1,"sub":{"val":{"val":2,"sub":null},"sub":null}},"sub":null}'`
  is accepted and echoed. Goldens whose sourced exports would hit this if
  call-free: spec-gen-9-6 (`Container CI`, `Foo (Foo Int)`),
  spec-nom-7-1 (`Forest`, `Bush`, `Wood`, `Rose Bush`, `[Forest]`),
  spec-native-1-15 (`Forest`), spec-gen-14-11 (`Rose`).
- **A call-free export of a record that refers to itself through an alias
  is refused.** [reproduced, 2026-12-06] Violates ALIAS-1. With `type Id a
  = a` and `record P a = P { val :: a, sub :: ?(P (Id a)) }`, the pure
  export `f :: P Int -> P Int; f x = x` fails "Cannot build a wire form
  for Id Int: its expansion does not terminate". generalTypeToSerialAST'
  cuts a cycle only on a structurally equal type (`Set.member t0 anc`,
  Serial.hs ~2139), and `P (Id Int)` is not `P Int` until Id is reduced.
  The sourced twin (golden spec-gen-1-3) builds `&1Pm23valj3sub?^1P` in
  the pool.
- **Two functions turn a type into its wire form.** [reproduced,
  2026-12-06] makeSerialAST' (Serial.hs, pools) and generalTypeToSerialAST'
  (call-free nexus exports) must agree and nothing checks that they do;
  which one decides a command's input format depends on whether the export
  is sourced (Nexus.hs getFData vs annotateGasts). A probe running both on
  every export of nine golden groups found, besides hints and the two
  entries above: a recursive alias over a Packable body (above); the pool
  unrolls a recursive alias once or more before its binder (`type Pat =
  [Pat]`: pool `a&3Pataa^3Pat`, nexus `&3Pata^3Pat`; same wire, schema text
  grows with each recursive occurrence, `BTree` about tenfold); a table
  row spelled by an alias (`Table 3 Schema`) is `T:3...` in the pool and
  an unchecked `T` in the nexus; the pool's optional takes its inner
  type's name (hints `<dict>?`, `<optional>?`; serialOuterKey counts it as
  a binder). Applied, nested and aliased `data` types agree. The nexus
  `error "Cannot handle terminal types"` (~2088) is unreachable by reading
  (the terminal flag is set only on per-language typedefs).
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
- **Misplaced haddock blocks in Serial.hs.** [read, 2026-12-04] Cleanup:
  haddock blocks are stacked on checkNested and attached to the wrong
  functions around findPackerInstances' and setSerialHead.
