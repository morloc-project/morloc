# Spelling of values built from the wire

A C++ or Rust pool builds a value from its wire form, and spells or
marshals its native type from the serial form's head and carried
arguments. Except where an entry says so, no case below gives a wrong
value; each fails to build or fails the call.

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
- [read, 2026-12-07] Tree scans over `SerialAST` disagree on what is
  inside a node. `withHeld` (Serial.hs, checkReadDataAST) includes handle
  storage; `incomparable` stops at handles; `serialAstHasString` excludes
  storage on purpose; `wireParts` includes storage and closure signatures.
  A policy written as a tree scan picks one of these by accident. Policies
  belong on `Type` (`containsFunTIn`, `containsEffectTIn`). handleStorage's
  STRM-10 check scans the storage tree it builds (`serialSubtrees`): it is
  the one constructor of storage trees, so a handle nested inside is
  checked where its own storage is built.
- [read, 2026-12-07] `closureLeaf` (Serial.hs) is the nexus target's
  closure node, whose signature is a placeholder (`() -> ()`): `toWire`
  does not walk a closure's signature for the nexus. Only `@schema` text
  reaches it today (STRM-10 keeps closures out of handle storage, and the
  nexus refuses functions). A later caller that turns a nexus tree back
  into a type or codec would get a wrong signature silently.
- [read, 2026-12-07] Constants are folded (Constant.hs, INTR-4) after
  `eraseCollect`, `lowerGuests` and `autoRequire` have rewritten types, so a
  type one of them changes would reach `@typeof`/`@schema` rewritten (a
  `Collect a` read as `()`). Unreachable today: a term whose type holds
  `Collect` is refused before it can be an argument (`@collect` only ends a
  command body, and a command cannot be called). The ordering is an
  unstated assumption.
- [reproduced, 2026-12-08] A recursive alias whose body is an alias
  application around the self-reference does not build in a pool:
  `type Id a = a; type W a = Id (a, [W a])` with a sourced Python
  `f :: W Int -> W Int` fails "Cannot infer concrete type for Int / Could
  not reduce type" (on HEAD 907815183 too); the call-free export builds.
  Narrowed: TypeEval.pairEval gives the concrete side of `W Int` as
  `tuple int (list (Id (Int, [W Int])))`: at the protected inner `W Int`
  it expands W one step and leaves the general `Id (...)` unreduced, so
  Infer's structural walk pairs `W Int` with `Id (Int, [W Int])` through
  the applied-type shortcut (one argument each) and then `Int` with the
  tuple. `type W a = Id (a, [W (Id a)])` builds; the difference is where
  pairEval's recursion guard stops.
