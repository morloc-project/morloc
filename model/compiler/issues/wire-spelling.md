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
  alias body); the pool unrolls a recursive alias once or more before its
  binder (`type Pat = [Pat]`: pool `a&3Pataa^3Pat`, nexus `&3Pata^3Pat`; same wire, schema text
  grows with each recursive occurrence, `BTree` about tenfold); a table
  row spelled by an alias (`Table 3 Schema`) is `T:3...` in the pool and
  an unchecked `T` in the nexus; the pool's optional takes its inner
  type's name (hints `<dict>?`, `<optional>?`). Applied, nested and
  aliased `data` types agree. The nexus names the outer list or tuple of an
  alias's body by the alias (`type T = Map Str [T]` is `&1Tat2sa^1T`; a
  record or `data` body keeps its own name), the pool by the body; with `type Wrap a = [a]; type R = Wrap [R]` the pool writes
  `aa&6List#2aaaa^6List#2` and the nexus `&1Raa^1R`, and a file one writes
  is refused when the other reopens it (runtime/issues/ifile-access.md).
  A pool also names a record by a newtype over it when the newtype has a
  form in the pool's language (setSerialHead under `Map.member gv
  cscope`), which the nexus cannot know: with `record Tree = Tree { v ::
  Int, kids :: [Tree] }`, `newtype T2 = Tree` and `type Py => T2 =
  "dict"`, the Python pool writes `&2T2...^2T2` and the call-free form is
  `&4Tree...^4Tree`, so an `IFile [T2]` a sourced export writes is refused
  by a call-free reopen (the release before the binder-id change refused
  the IFile at build time, and its call-free form was dangling). Passing
  T2 through Python and call-free works (golden
  newtype-form-recursive-record). One builder needs one naming rule; its acceptance test: both give equal
  general-schema text for every golden type, except an explicit
  allow-list. The nexus `error "Cannot handle terminal types"` (~2088) is unreachable by reading
  (the terminal flag is set only on per-language typedefs).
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
