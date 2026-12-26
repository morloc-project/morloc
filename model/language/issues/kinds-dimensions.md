# Kinds and dimensions

- **Some dimensions are not checked.** [read, 2026-10-30] Violates DIM-3.
  Input decoders check a schema's fixed array lengths (the JSON reader,
  voidstar landing and in-place checks), but a value a
  sourced function returns is never checked (each binding writes it with
  no length check, and a by-reference packet is not walked). A header
  (DIM-9) and a Table's row count are checked only by the command-entry
  check, not by the decoders (no schema carries them).
- [read, 2026-10-31] Gap in DIM-3 (code level): a debug build checks a
  value one pool hands another only where it is decoded into shared memory
  (a file the program wrote). Every pool reads an inline
  voidstar packet in place, with no fixed-length check: C++
  (lang/cpp/cppmorloc.hpp mlc_read_inline_packet), Python (pymorloc.c
  from_voidstar on the payload), R (rmorloc.c) and Rust (rustmorloc
  lib.rs, MorlocSpace::payload). A value passed by reference is not walked
  either.
- [speculative, 2026-11-14] A release nexus started by a sourced function of
  a debug build inherits `_MORLOC_CODE_CHECKS=1`. It clears the variable for
  its pools (morloc-nexus/src/main.rs:508-512), but if its own runtime
  config is loaded before that line (morloc-runtime/src/packet.rs:119-132,
  read once), the nexus itself runs code-level checks. Cost only; nothing
  goes unchecked.
- [speculative, 2026-10-31] An `@unpack` argument is built by the nexus as
  the parent command loads it (morloc-nexus/src/dispatch.rs, the Embed
  arm), checked against the parent's schema; the entry decodes it as a
  value the program built. If the entry's schema could differ from the
  parent's, its fixed lengths would never be checked. Not reproduced.
- [read, 2026-11-05] Open ruling, DIM-10: a length an instance head
  introduces (`pack :: [a] -> f a` at `instance Pack (Vector n)`) is the
  caller's: it is solved at the use, and a morloc instance body must hold
  for every n (a probe was refused), so a sourced instance claims any length
  the caller asks for. A class signature's own lengths are observed as a
  function's. Ruling needed: head lengths are the caller's (as now) or the
  method's (observed at each use, which instance resolution would have to
  report).
- [read, 2026-11-05] Open ruling, DIM-10: polarity stops at a type head, so
  `newtype P (n :: Nat) = V n -> Int` makes `run :: Int -> P n` the
  function's while `run :: Int -> (V n -> Int)` is the caller's. Options:
  each parameter's variance from its declaration (NEWT-9), or heads are
  opaque, stated and tested.
- [read, 2026-11-05] Open ruling, DIM-10: one length per body for a callback
  argument the function chooses, so `apply f = f v3 + f v4` with `apply ::
  (V n -> Int) -> Int` is refused though every legal callback takes both.
  Incomplete, not unsound. The same holds for branches: `g k = ? isZero k =
  mk k : mk 0` (and its recursive form `... : g 0`) is refused, as each
  branch chooses its own length and the body has one.
- [read, 2026-11-05] DIM-10: the call side does not assume the callee's
  domain for an observed length (Frontend/Typecheck.hs adds it for the body
  only), so a correct caller of a function choosing `V (n + 1)` may be refused.
- [read, 2026-10-31] Gap in DIM-10: a Table's row count is not among the
  lengths a command's input gives (Frontend/Typecheck.hs `runTimeVars`
  matches only Vector), so the main pass of an unsigned export may solve
  it rather than hold it for every value.
- [reproduced, 2026-12-25] POLY-3: a signed definition in a `where`, whose
  name label only a condition of its signature uses, is refused where its
  body depends on the name: `h :: Member f (Keys r) => f@Str -> Table n r ->
  Int` with body `size (getCol f t)`, used as `h "x" t`, fails "The type of
  this term is not determined". At the top level it is accepted
  (Frontend/Specialize.hs keyOf); a nested one is tied to its use by the
  variables of its type only (signaturePairs, Frontend/Typecheck.hs).
  Incomplete, not unsound.
- [reproduced, 2026-12-25] A name-labelled function partially applied and
  passed to another function is refused: `ap (getCol "x") t` with `ap :: (a
  -> b) -> a -> b` fails "Cannot compare types r."x" and Int", since the
  field type is compared before the argument fixes `r`.
- [reproduced, 2026-12-25] Mutual recursion over a table is refused as
  polymorphic recursion where a body reads a column: `f1` and `f2`, each
  `Member f (Keys r) => f@Str -> Int -> Table n r -> Int`, call each other
  and `f1` holds `size (getCol f t)`. At `Table 3 r` it is accepted. The
  body checked at a use's type keeps the row count open (shadow mode shows
  `Table v@0 r` where checking at the key gives `Table 3 r`), so the inner
  use has another key. Cause not found; start at checkedAt
  (Frontend/Typecheck.hs).
- [reproduced, 2026-12-25] Against TAB-7: no check of a condition over a
  command's label arguments is placed at its start, so every export whose
  signature states one is skipped (Morloc.hs skipConditionedExports). `go :: f@Str
  -> Table 3 ({x=Int, y=Str} + Singleton f Int)` should build and refuse the
  input `x`. The condition would go in the manifest beside `dims`.
- [read, 2026-12-25] Gap in DIM-10: a list literal of names (`selectCols [f]
  t`, `f` a parameter) is read as an unknown list, so a condition that `f`
  meets is not used for it. Incomplete, not unsound (labelValue,
  Frontend/Typecheck.hs).
- [reproduced, 2026-12-25] A label may choose a type inside a body that the
  use's type does not hold: `w :: f@Str -> Table n r -> Int`, `w f t = len
  (getCol f t)`. The uses `w "x" t` and `w "y" t` have one specialization key
  but need `len` at two types. Both are refused ("nothing in the program
  fixes '{x=Int, y=Str}.f'"). Violates POLY-3; the key must hold the label.
- [reproduced, 2026-12-25] Rows over an unsolved name are not compared, so
  valid programs are refused: `rbind (asCol s v) (asCol s w)` ("Cannot compare
  Rec expressions"), and a class method `colk :: f@Str -> a -> Vector n Int ->
  Table n (Singleton f Int)` called with its own label ("Singleton a Int <:
  Singleton a Int") or a literal one ("Singleton "x" Int <: {x=Int}"). typeUToRecExpr (Typecheck/Internal.hs) has no case for
  RecSingletonU, RecRestrictU or RecDiffListU.
- [read, 2026-10-31] DIM-10 rejects a call whose label argument is a
  computed expression even when it is arithmetic over literals and labels
  (`roll (w + 1) src`): labelValue (Frontend/Typecheck.hs) reads only a
  literal or a name in scope. It also rejects a valid call through a let or
  lambda alias (`let r = roll in r 3 src`), whose one type would serve every
  call. Incomplete, not unsound.
- [read] Gap in DIM-3: a command's dimension relations are checked only on
  its arguments at entry. A value a pool reads from a file (`@open`, a load
  function) is not checked.
- [read] Gap in DIM-3: a `@default` that violates a command's dimension
  relations is reported only when the command runs with it, not at
  compile time.
- [read] Gap in DIM-3: a length or header expression whose variables no
  other slot binds is checked when it is `v + c`, `v - c`, `c - v` or
  `c * v` (solved, CodeGenerator/DimContract.hs `invert`) or any other
  expression of `+` and `*` in one such variable (searched). One with
  another `-` or `/` around the variable (`Vector (n * n - 1) Int`), or with
  two unbound variables (`Vector (2 * n * m) Int` needs an even length), is
  not checked.
- [read] Cost of the DIM-3 entry check (cost ruled out of scope for now,
  2026-10-30): on a remote command the nexus decodes in full each argument
  a relation reads (runtime/morloc-nexus/src/dispatch.rs
  check_dims_of_packets), so a file argument is read twice and a streamed
  file is loaded whole into the nexus's shared memory, doubling its peak;
  the daemon parses each command's relations on every request
  (morloc-runtime/src/cli.rs dims_of). Reading only the array headers a
  relation needs, and parsing at manifest load, would remove both.
- [read] The entry check refuses a label value beyond 128 bits ("too
  large to check its dimensions", morloc-runtime-types/src/dims.rs
  int_value) even where its relations would hold.
- [reproduced, 2026-10-30] Gap in records.md: `record Entry n where a ::
  Vector n Int` is rejected ("'n' has kind Nat, but a type that classifies
  a value has kind Type"); `record Entry (n :: Nat)` is accepted. A record
  parameter's kind is not inferred from its fields.
- [reproduced, 2026-10-30] Gap in records.md: a record field may name a Nat
  variable the record does not take (`record TwoOpts where left :: Vector
  n Int; right :: Vector n Int`); all fields share it, which no item
  states. Golden spec-dim-3-2 relies on it.
- [read] Solving a Nat equation (NatSolver solveSOP) keeps only solutions
  whose coefficients are non-negative, so `k ~ n - w + 1` is deferred
  rather than solved; KIND-3 allows the solution, since the position
  carries its own condition.
- [read] Violates DIM-7 ("at the term that produced the condition"). The
  POLY-7 body check (Frontend/Typecheck.hs checkRigidNats) reports an
  undecided group at the innermost term holding any of its conditions,
  not one that is undecided; a solved inferred variable records no term.
- [reproduced, 2026-11-28] Gap in DIM-4: an omitted Nat argument of a
  record erases the constraint its fields share. With `record BaseQual (n
  :: Nat) where bases :: Vector n U8; quals :: Vector n U8`, `BaseQual n`
  is checked statically and at command entry, but at `BaseQual` (shown as
  `BaseQual _`) each field's length is unknown on its own: `vecNo ::
  Vector 3 U8 -> Vector 1 U8 -> BaseQual; vecNo a b = {bases = a, quals =
  b}` typechecks, and a command `noN :: BaseQual -> Int` accepts
  `{"bases":[65,67,71],"quals":[40]}` (no dims contract: DimContract.hs
  lengthOf binds only a Nat variable or expression, not `_`). Open
  ruling: one unknown per occurrence of the type, shared by its fields
  and checked at run time (DIM-3), or none. biolib's `SeqRead` relies on
  the first.
- [reproduced, 2026-11-28] Unsound path under DIM-5 (open): an omitted
  dimension flows into a concrete one with no check. With `len3 ::
  Vector 3 U8 -> Int` sourced from Python, `getNo :: BaseQual -> Int;
  getNo r = len3 (.bases r)` compiles, and `getNo
  '{"bases":[65],"quals":[40]}'` hands `len3` a 1-element vector. Neither
  candidate of DIM-5 holds: it is not a type error, and no run-time check
  is placed.
- [read] A Nat position whose arithmetic holds a node with no expression
  form (Typecheck/Internal.hs natPositionExpr: an unknown dimension `_`, an
  unexpanded alias application) is skipped by the KIND-4 checks. For `_`
  this is a gap in DIM-4: whether a gradual dimension inside arithmetic is
  checked at run time (DIM-3) is not ruled.
- [read] Violates DIM-7 (ruled 2026-10-30): an undecided condition is a
  type error (Frontend/Typecheck.hs checkRigidNats, the DIM-6 check after
  inference) where DIM-7 makes it a run-time check with a warning. Waits
  on the DIM-3 run-time checks.
- [reproduced, 2026-11-05] Violates DIM-7: NatDecide returns Holds with a
  witness that does not satisfy the condition. QuickCheck property
  `prop_int_holds_sound` (NatDecideTests.hs, "with Int variables, a holds
  verdict is satisfied") failed once after 33 tests on
  `0 - (2 + 1) + (b*i + (j + i)) = (i*b + a*c) + ((c + j) + (b - 1))` over
  Nat a, b, c with Int i, j; witness a = b = c = 3. Not yet rerun with the
  seed; the property passes on most runs, so the suite is intermittently red.
- [read] DIM-7 has no complete procedure for linear arithmetic: a group
  of linear conditions over several inferred variables, beyond one
  equation with lower bounds, is decided by a bounded search, so a
  satisfiable group with only large solutions is reported undecided
  (Typecheck/NatDecide.hs satisfiable). The Omega test would make every
  linear group exact.
- [read] DIM-7 decides an Int variable as the difference of two naturals,
  which hides facts its coefficients showed: `h * h >= 0` with `h@Int`
  rigid is not proven (Typecheck/NatDecide.hs decideAssuming), so a body
  needing it is rejected as undecided, unless the condition is settled
  before the split (every Int at an even power).
- [reproduced, 2026-10-30] Messages about a local signature's variables,
  checking against signatures: an effect variable it fixes is reported at
  the enclosing definition and by its internal name (`fixes the effect
  variable 'e@e0'`), and a constraint the enclosing body lacks is reported
  with the local signature's constraints listed as given, because they
  stay among the givens after the local body (Frontend/Typecheck.hs,
  validate). The verdicts are right (POLY-4).
- [read] Gap in POLY-4: an annotation in a body (`(x :: a)`) still means
  the enclosing signature's variable, while a `where` signature's `a` is
  its own.
- [reproduced, 2026-11-14] Violates POLY-7 and POLY-4. A `where` signature
  inside an unsigned definition never has its Nat and Int variables held
  rigid (only signed definitions are checked; Frontend/Treeify.hs
  Validation), so
  `f x = g x where g :: Vector k Int -> Int; g y = h y` with `h ::
  Vector (m + 1) Int -> Int` is accepted.
- [read] The POLY-7 check locates a refutation at the innermost condition
  that conflicts with the body's equations; when the equations conflict
  only together it falls back to the definition.
- [read] Violates DIM-6 ("at the term that produced it"). A Nat equation
  deferred during instance resolution (after synthesis) has no recorded
  term; the error falls back to the export (Frontend/Typecheck.hs, the
  deferred recheck after resolveInstances).
- [reproduced] Kind-equation diagnostics print renamed variables:
  `4 ~ ((5 + a) + b)` for a signature written with `n` and `m`.
- [reproduced] Violates KIND-6. A reserved type used without its declaring
  module has no parameter kinds: with only `import root`,
  `type MyTable n = Table n {x = Int, y = Bool}; g :: MyTable -> Int` fails
  "takes 1 argument, but is applied to 0"; with `import table (Table)` it is
  accepted (`n` inferred Nat and filled). Repro:
  `/work/plans/issues/164/repro/tables-alias/a.loc`.
- [read] Operator reclassification in refineKinds (Restructure) misses two
  forms: its set test does not match a non-empty set literal, so
  `s - {'a}` stays Nat subtraction; it runs before named builtins are
  rewritten, so `Singleton k v + Singleton g w` stays Nat addition. Alias
  kind inference classifies both correctly.
- [read] Violates KIND-5 (one reading of an under-applied head). Restructure
  reads an under-applied kinded head three ways: collectKindedVarsFromScope
  matches arguments to parameters by position, fillMissingKindArgs by kind
  bucket, and alias kind inference treats every argument as Type.
- **Recursive newtypes through a container.** [reproduced, 2026-10-21] Gap
  in NEWT-6. `newtype T = [T]` and `newtype T = (Int, ?T)` are accepted
  (the latter round-trips `[1,[2,null]]`), but `newtype A = [B]; newtype
  B = (C, Int); newtype C = A` is rejected as mutual recursion. Candidates:
  (a) a cycle guarded by `[ ]`/`?` is legal, self or mutual (as ALIAS-7);
  (b) every representation cycle is an error. Repro: /work/plans/model-audit-2026-10-21/repro/B/t/rec1.loc,
  rec2.loc, cyc3.loc.
- **Hand-written Packable instances bypass NEWT-8's determinacy rule.**
  [read, 2026-10-21] NEWT-8 forbids deriving `pack` for a parameter the
  representation does not determine, since the claim would be unchecked,
  but NEWT-9 allows `instance Packable (List a) (Buffer n a)` (manual
  buffer.loc, stdlib `Vector`). No item says whether such a `pack` is
  trusted, checked at run time, or illegal.
- **A slice of a `Vector` takes any length.** [reproduced, 2026-10-21]
  Violates DIM-3 on a path the compiler creates. `s3 :: Vector 3 Real ->
  Vector 7 Real; s3 y = .[0:2] y` typechecks and prints `[1,2]`; the
  manual's conv example then returns 7 elements typed `Vector 6`. No item
  types a slice of `Vector n a` (COLL-3 covers `[T]`). Repro: /work/plans/model-audit-2026-10-21/repro/C/dim/sl.loc,
  conv.loc.


- [read, 2026-11-20] DIM-10: the typechecker joins the lengths of copies of
  a parameterless where-binding by a rule that restates the one
  Frontend/Share.hs uses to bind those copies once (Typecheck.hs
  `shareWhereLengths`), meant to be stricter but not checked against it. Share should confirm that each joined pair ended up under one binder
  and report a compiler bug otherwise, or both should call one predicate.
- [read, 2026-11-20] DIM-10: some copies of a where-binding that Share binds
  once are not joined, so a correct program using the value twice is
  refused: uses inside an `if` arm (even with another use in the
  condition), under a pattern or an intrinsic, of a binding whose type
  holds a type variable, and the Int labels a call chooses (only Nat
  lengths are joined). Incomplete, not unsound.
- [reproduced, 2026-11-30] Violates DIM-3. A Nat shared through a `data`
  type is never checked at command entry. With `data Box a = Box a`,
  `dotBox :: Box (Vector n Int) -> Vector n Int -> Int` sourced in Python
  returns `2` for `'{"Box":[[1,2,3]]}' '[1,2]'`, while the tuple version
  `(Vector n Int, Int)` is refused with "dimension mismatch".
  DimContract.hs `lengths` has no `data` case: a type it cannot expand
  binds nothing. A Packable carrier such as `Map Str (Vector n Int)`
  probably drops the same way [speculative]. The missing case should be an
  error, not a silent pass.
- [reproduced, 2026-11-30] Widen the POLY-4/POLY-7 entry above to Type
  variables: `f x = g x where g :: a -> a; g y = "s"` is accepted and `f`
  is typed `Str -> Str`. Frontend/Typecheck.hs (~2471-2473) turns a `where`
  signature's variable into an existential when the enclosing definition
  is unsigned (`gammaRigid` is Nothing). Fixing it will reject programs
  accepted today, so it needs the POLY-4 gap above ruled and a library
  sweep first.
- [read, 2026-11-30] Gap in POLY-3. Desugar.hs quantifyType (~1236-1343)
  promotes a variable used in both a Nat and a Str position to Nat
  silently, because Nat promotion runs first; its three collectors
  (collectNatVars, collectStrVars, collectRecVars) end in `go _ _ =
  Set.empty`, so they do not descend into literal lists, records or
  unlisted operators, and collectNatVars ignores ForallU binding. Kinds are
  then inferred again in Restructure (inferAliasParamKinds, refineKinds,
  promoteLabelKindsExpr); kindOfLabelInner (~2108) dispatches on the type
  names "Str", "Int" and "List" as text, and refineKinds keys its kind map
  by TVar, so a general and a per-language form of one type collide.
- [read, 2026-11-30] Restructure.hs refineKinds (~2030-2045) returns the
  program untouched when no typedef has a kinded parameter, which also
  skips promoteLabelKindsExpr and augmentImplicitConstraints (the
  CDisjoint/CSubset constraints of record extension); masked while any
  import declares a kinded parameter. Separately, augmentImplicitConstraints
  (~2127) and AST.mapTypeInExprI skip class declarations, so a class method
  signature over record extension never gets those constraints. Effect not
  probed.
- [reproduced, 2026-12-04] Against DIM-10/POLY-7 (dimensions.md,
  polymorphism.md): /work/tests/tables/{01-genomics-variants,
  02-finance-orderbook, 04-linguistics-corpus, 05-epidemiology-outbreak}/
  main.loc are refused by the current compiler with DIM-10 / POLY-7
  errors. Either the programs or the rules are out of date; needs a
  ruling per program. Deferred 2026-12-06 to a reconsideration of kinds.
- [reproduced, 2026-12-04] Violates KIND-2 (a field must be of kind
  `Type`). A row field given a Nat literal is accepted: with `type Box
  (r :: Rec)`, both `f :: Box {a = 3} -> Int; f k = 1` and a use of `mk ::
  Int -> Box {a = 3}` typecheck. Restructure.hs opOperandKinds gives the
  value operand of a row extension kind Type, but nothing checks a field of
  a row literal against it. `ProjectField r "a"` is kinded Type
  (Namespace/Type.hs opKind), so a Nat position given it is refused, which
  is consistent only once such rows are refused too.
- [reproduced, 2026-12-04] Spec gap in DIM-3: a length or header value
  inside a recursive type (`record Tree (n :: Nat) where v :: Vector n Int;
  kids :: [Tree n]`, `f :: Tree n -> Vector n Int`) lies at no fixed path,
  which the `dims` binding paths cannot express. DimContract.lengths
  refuses such a type at build ("In 'f': the dimensions of Tree n cannot be
  checked: the type is recursive"). At a recursive occurrence it replaces
  each argument by a stand-in of its kind that needs a check exactly when
  the argument does, and walks that instance as any other type; it refuses
  if anything below binds (a variable length, a header, a table row count,
  literal or not) and accepts otherwise (spec-dim-3-5, spec-dim-3-6).
  Deciding whether an argument needs a check walks that argument, which
  can meet the argument again (`kids :: [R (R Int)]`); a repeat adds
  nothing (types/recursive-nested-instance). Termination rests on these
  guards and on earlier passes refusing polymorphic and mutual type
  recursion; no checked argument covers every program [read]. Open: refuse
  (as now), or give the run-time check a recursive path. Deferred 2026-12-06 to a reconsideration of kinds; the refusal stays.
- [reproduced, 2026-12-04] Gap in DIM-3: an argument length or header value
  that counts the fields of a row known only at run time (`Table m r ->
  Vector (Size r) Real`) is refused at build, since a `dims` binding cannot
  name a Table's column count. A size of a row written out or named by an
  alias is reduced and checked (types/vector-size-argument). Open: refuse
  (as now), or bind `Size r` from a Table argument's columns. Deferred 2026-12-06 as above.
- [reproduced, 2026-12-26] Violates DIM-10 (a label argument that is the
  enclosing signature's own label is known). With `f` and `g` both `Vector n
  Real -> d@Int -> Vector (n * d + d) Real` and `f` sourced, `g a d = f a d`
  is refused at the export of `g`: `(c + (c * a)) ~ (b + (b * a))` does not
  hold. `(n + d) / 2` and `(n + d - 1) / d` fail alike;
  `n + d` is accepted. The two labels seem to be joined only when solving the
  length equation joins them [read]. Cause not found.
- [reproduced, 2026-12-26] Violates DIM-3 and KIND-4: a length under a list
  or optional may have no value at run time, and a condition that names it is
  then skipped (dims.rs, `Eval::Unbound`), while the body is checked as if it
  held (`runTimeVars` in Frontend/Typecheck.hs, `gammaRigidDomain`). With
  `mk :: k@Int -> Vector k Int` and `g` sourced, `f :: k@Int -> [Vector n Int]
  -> Vector (k - n) Int; f k vs = g k vs (mk k)` runs `mk (-5)` for
  `f -- -5 '[]'`. Open: what such a condition means with no `n` (refuse the
  input, or do not let the body assume it).
- [reproduced, 2026-12-26] Incomplete, POLY-7: `Size` of a written-out row is
  taken as any natural in a signature's domain though its number is known.
  `f :: k@Int -> Vector (k - Size {a = Int, b = Int}) Int; f k = h k (mk k)`
  is refused "at Size {a=Int, b=Int} = 0".
