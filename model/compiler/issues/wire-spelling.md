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
- **A call-free export of a record that refers to itself through an alias
  is refused.** [reproduced, 2026-12-06] Violates ALIAS-1. With `type Id a
  = a` and `record P a = P { val :: a, sub :: ?(P (Id a)) }`, the pure
  export `f :: P Int -> P Int; f x = x` fails "Cannot build a wire form
  for Id Int: its expansion does not terminate". generalTypeToSerialAST'
  cuts a cycle only on a structurally equal type (`cutAt (== t0) anc` in
  its NamT and AppT arms), and `P (Id Int)` is not `P Int` until Id is reduced.
  The sourced twin (golden spec-gen-1-3) builds `&1Pm23valj3sub?^1P` in
  the pool.
- **Two functions turn a type into its wire form.** [reproduced,
  2026-12-06] makeSerialAST' (Serial.hs, pools) and generalTypeToSerialAST'
  (call-free nexus exports) must agree and nothing checks that they do;
  which one decides a command's input format depends on whether the export
  is sourced (Nexus.hs getFData vs annotateGasts). A probe running both on
  every export of nine golden groups found, besides hints and the entry
  above: a recursive alias over a Packable body (`type T = Map Str [T]`)
  is refused in a pool and builds call-free (the nexus lowers Map as its
  alias body); a table row spelled by an alias (`Table 3 Schema`) is
  `T:3...` in the pool and an unchecked `T` in the nexus; the pool's
  optional takes its inner type's name (hints `<dict>?`, `<optional>?`).
  Differences in binder names and cut points no longer reach the schema
  text, which is canonical (FMT-12), so a file one writes is read by the
  other (golden ifile-reopen-canonical). Acceptance test for one builder:
  pool and nexus give equal canonical text for every golden type, with no
  allow-list. The nexus `error "Cannot handle terminal types"` (~2088) is
  unreachable by reading (the terminal flag is set only on per-language
  typedefs).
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
- [read, 2026-12-07] The pool walk (`makeSerialAST`) and the general walk
  (`generalTypeToSerialAST'`) describe one wire form and are never compared.
  `@schema` comes from the general walk; every header, packet and table a
  pool writes comes from the pool walk. INTR-4 and FMT-12 promise one text,
  but nothing executes that. A divergence is a wrong constant that no
  cross-language golden sees, since every language prints the same general
  text. Candidates: table columns (general reads them from a `NamT`
  argument, pool from `KiA (RowK ...)`; speculative) and `SerialUnknown`
  pass-through types (pool only). The emit-time check
  (`lcRegisterSchema` comparing with `generalSchemaText`) is not sound
  where it sits: it sees only the finished texts, in the translator's own
  monad, with no general `Type`. Placing it at `makeSerialAST` needs a
  `TypeF` to general `Type` projection, which does not exist.
- [read, 2026-12-07] Tree scans over `SerialAST` disagree on what is
  inside a node. `withHeld` (Serial.hs, checkReadDataAST) includes handle
  storage; `incomparable` stops at handles; `serialAstHasString` excludes
  storage on purpose; `wireParts` includes storage and closure signatures.
  A policy written as a tree scan picks one of these by accident. Policies
  belong on `Type` (`containsFunTIn`, `containsEffectTIn`).
- [read, 2026-12-07] `closureLeaf` (Serial.hs) is a general closure node
  whose signature is a placeholder (`() -> ()`): the general walk does not
  walk a closure's signature. Only `@schema` text reaches it today (STRM-10
  keeps closures out of handle storage, and the nexus refuses functions).
  A later caller that turns a general tree back into a type or codec
  would get a wrong signature silently.
- [read, 2026-12-07] Constants are folded (Constant.hs, INTR-4) after
  `eraseCollect`, `lowerGuests` and `autoRequire` have rewritten types, so a
  type one of them changes would reach `@typeof`/`@schema` rewritten (a
  `Collect a` read as `()`). Unreachable today: a term whose type holds
  `Collect` is refused before it can be an argument (`@collect` only ends a
  command body, and a command cannot be called). The ordering is an
  unstated assumption.
