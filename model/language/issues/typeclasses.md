# Typeclass and instance issues

- **Term and method names: two open questions.** [reproduced,
  2026-11-04] Spec incomplete (CLS-3, SIG-9, MOD-12); brief
  /work/plans/error-clusters/briefs/ruling-term-method-collision.md.
  (1) An unsigned top-level definition named like a method of an
  imported class becomes a new term that shadows the method
  (`import root-py` then `abs x = 7.0`): refuse it, or keep it?
  (2) A method of a class the module declares, named like a term it
  imports with a whole module, is refused (spec-cls-3-3). Should the
  method shadow the term (SIG-7 for methods)? Doing so needs every name
  resolver to agree: Link, the export resolver (Restructure), Treeify
  `definitionOf` and TerminalActions `visibleSigs`; a Link-only shadow left
  the module's export of the name pointing at the imported term, and its
  importers hit a compiler bug. This refusal, and the refusal of an
  unsigned top-level definition named like a local method (spec-cls-3-1),
  are where SIG-7 (a method's signature counts, SIG-6) and SIG-9 deviate:
  sound, but narrower than the ruled text. Before, both silently
  bypassed the instances.
- **Import conflicts are reported without a location.** [read 2026-11-04]
  Violates DIAG-2. Link.hs `mergeLinkStates` ("Illegal masking of type
  signatures", the term/class conflict) uses `throwInheritanceError`,
  which names the module but no import line.
- **Two classes never in one scope may not share a method name.**
  [reproduced 2026-11-04] Violates CLS-3 ("in scope"). Link.hs
  `insertWithCheck` checks method names against every class in
  `ieClasses`: `ca` declares `class A a where foo :: a -> Int`,
  `cb` declares `class B a where foo :: a -> Int`, `main` imports
  `.ca (bar)` and `.cb (baz)`: "The typeclasses 'A' and 'B' have
  conflicting definitions of the term 'foo'". The instance table is keyed
  by class, so what remains is a check of the classes in scope.
- **Same-named classes of unrelated modules are one class.** [reproduced
  2026-11-07] Violates CLS-16 (candidates are the class's instances).
  `ieByClass` and `ieClasses` are keyed by class name, and `insertClassInfo`
  overwrites. `a` declares `class C a` (`m1`) with `instance C (Int, a)`; `b`
  declares `class C a` (`m2`) with `instance C (a, Int)`; `main` imports `.a (f)`
  and `.b (g)`, and `f :: (Int, Int) -> Int` using `m1` is refused: "several
  instances match". Superclasses (`ciSupers`) and `argConstraint`'s method type
  also read the last class of that name. Fix keys classes by declaration.
- [speculative, 2026-11-04] An instance whose type extends a method's
  parameters (`mk :: Int -> a` at `Int -> Int` is `Int -> Int -> Int`,
  APP-1) keeps the class signature's argument docs, written for fewer
  parameters (Link.hs `substituteInstanceTypes`, `et {etype = t}`); code
  pairing docs with inputs would misalign them.

- **An omitted method falls through to a more general instance.** [read]
  Spec gap: CLS-12 (open). Instances.methodSources takes the most
  specific more general instance that gives an implementation of the method,
  so `instance C Int` without `g` runs `g` from `instance C a`, whether or
  not `instance C Int` has a body. root's bodiless `instance Eq (List a)`
  relies on this for `==` on lists. Option (a) of CLS-12 would make these
  uses errors.

- **Classes the compiler names still live in `root`.** [read] Violates
  CLS-15. `Functor` (`map`, found by name in
  library/Morloc/Frontend/Treeify.hs for a bracket chain's map) and `Integral`
  and `Numeric` (literal defaulting, library/Morloc/BaseTypes.hs) are
  declared in stdlib `root`, so a replacement prelude without them breaks
  code generation.
- **A sourced function with a class constraint ignores the instance.**
  [reproduced] Violates CLS-21. root's `sort :: Ord a => [a] ->
  [a]` is sourced in every root-* as `morloc_sort`, which uses the native
  comparison, not the selected `Ord` instance. With
  `newtype Z = Real deriving (Eq, Ord)`, Python `sort [0.0, -0.0]` gives
  `[0,-0]` while `<=` and `min` on the same values order `-0` first. On a
  `data` type deriving `Ord`, C++ `sort` fails in g++ (no `operator<` for
  the generated struct) instead of being rejected or using `<=`. The same
  holds for hand-written instances and any other sourced constrained
  function. So a root-* cannot source `!=`, `<`, `>` or `>=` natively:
  the source would be chosen at every type, and `v < w` on a vector-py
  Vector would run numpy's `<` (reproduced 2026-11-02: a run failure)
  instead of the vector instance. Reproduced 2026-12-19 (0.117.0): on
  `data Rank = Two | Jack | Ace deriving (Eq, Ord)`, `ranked = sort`
  raises in Python ("'<' not supported between instances of 'Rank' and
  'Rank'") while `fold1 max` works; root-cpp and root-r now sort it
  correctly.
- **R orders strings by locale collation, Python and C++ by code point.**
  [reproduced, 2026-11-02] `"B" < "a"` is FALSE in R (under C.UTF-8) and
  True in Python, so a comparison's result depends on which language it is
  placed in. Spec gap: DERIV-3 orders a derived instance's strings by
  UTF-8 bytes, while DERIV-6 makes the primitive instance the host
  operator; whether `Str`'s host order must agree across languages needs
  a ruling.
- **An instance declared without a body omits a method silently.**
  [reproduced, 2026-11-05] An instance whose declarations do not mention a
  method is reported at a use of it ("selects the instance Foo Int, which
  gives no implementation of it"). A bodiless declaration (`instance Sh
  A`) lists every method with no implementation, so a use selects it and
  typechecks, and only realization says "No implementation found for
  'sh'", naming no instance. Open: CLS-14.
- **A Nat-omitting Packable instance head fails NEWT-9.** [reproduced]
  `newtype Vec (n :: Nat) a = [a]; instance Packable [a] (Vec a)` is
  rejected "The Packable instance for 'Vec a' packs from '[a]', but the
  representation of 'Vec a' is '[a]'"; `Vec n a` builds. The head seems to
  be compared before its Nat is filled (KIND-5).



- **Sourced root sort/unique are not the instance's relation.** [read
  2026-11-05] CLS-21. root-r `morloc_sort` (root-r/R/core.R:316-331)
  sorts with `method="radix"`: NA/NaN dropped (length changes), C-locale
  string order where R's `<` collates by locale, and a list of lists by
  its first element only. root-py `morloc_unique` (core.py:288) dedups
  through a `set`: TypeError on list or record elements, hash equality
  instead of the selected Eq. So a primitive-instance test alone does not
  make a sourced constrained term agree with the instance. Reproduced
  separately: `sort` at `newtype Z = Real deriving (Eq, Ord)` in Python
  gives [0,-0,1] (derived order is totalOrder). Open: rulings Q4/Q6 in
  /work/plans/error-clusters/s2-rulings.md. Fixed by CLS-21's classes.
- **A signed term's class constraints cannot be instantiated when its
  signature binds a label.** [reproduced 2026-11-05, latent] Typecheck.hs
  `signatureConstraints` instantiates the signature with `instantiateAll`
  and subtypes the use against it; a label (`l@[Str] -> Table a b -> Table
  a (b # l)`) becomes a plain existential, so `{x=Int} <: {x=Int, y=Str} #
  l` fails. Today only row constraints occur with labels and no class
  constraint is owed, so it returns none; a signature with both would stop
  at its compiler bug. Instantiate labels as the checker does at the use.
- **An instance no use selects is never checked for its own uses.**
  [reproduced 2026-11-06, open question] An undetermined or missing-instance
  use inside an instance body is reported only at a use that selects the
  instance (probes q5, v2 in the step 3 r2 scratch); a broken instance is
  accepted until something uses it. Spec gap in CLS-2/CLS-5: say whether an
  instance body must check on its own.
- **The standard list map is recognised by module name and install path.**
  [reproduced 2026-11-06, narrowed] A bracket chain over a list stays in the
  nexus when the selected `Functor List` is sourced from root-cpp, root-py,
  root-r or root-rust (ruled 2026-11-06: it must not start a pool). A program's
  own module named `root-py` was taken for the standard one and its map bypassed
  (spec-cls-16-17, fixed by requiring the source under the module library). An
  installed module named `root-py` that is not the stdlib's is still trusted, and
  is bypassed silently: `Instances.intrinsicMapServes`. Closing it needs a
  declared claim on the source (a pragma beside `%inline`), or root's instance
  written as the intrinsic itself, so the claim is the definition. Syntax and
  stdlib change: needs a ruling.
- **A bracket step cannot call an instance's morloc body.** [reproduced,
  2026-11-06] Violates CLS-2. An `Indexable`, `Sliceable` or `SliceableDim`
  instance implementing its method by a body is refused at build
  (spec-real-3-1, Express.hs `evidenceSource`), though the body is callable and
  a bracket chain's `map` calls one (spec-cls-16-11). The same holds for
  `PatternAccessible` (spec-pat-5-13). A fix makes the pattern a method use
  when the selected instance has a body: Treeify must add a use of the method
  and of `__to_index__` per bound, under a new wrapper node that synthE types
  and resolveInstances discards or applies, about 80 lines.
- **normalizeType does not descend into a function type.** [read, 2026-11-06]
  Namespace/Type.hs `normalizeType` has only the curried FunU clause, so the
  catch-all returns any other FunU as is, and the method type of an instance
  over a partly applied head keeps `(Pairs k) a`. subtype and apply flatten such
  an application when they meet it; no failure is known.
- **A class variable that no signature of the class can fix.** [reproduced,
  2026-11-07] Spec gap in CLS-18, whose first sentence speaks of a signature's
  constraints. `class Gen a where gen :: Str -> Str` is accepted, and every use
  fails "needs Gen a: no instance gives Gen a", which does not say why. `instance
  Named b => Foo Int`, whose context names a variable its head lacks, is accepted,
  and every use fails "nothing fixes #ctx.b in Named (a)". Say whether each is an
  error where it is declared.
- **A constraint prints a Nat variable under another name.** [reproduced,
  2026-11-07] `prettyConstraint` shows `Sizeable (Vector n a)` as `Sizeable (Vector
  b a)`. Spec gap in diagnostics.md: no item says a message quotes what the
  user wrote.
- **A method used at an open type inside its own instance is refused.**
  [reproduced, 2026-11-07] Deviates from CLS-2. `instance Tally List where tally
  xs = ? isEmpty xs = "empty" : tally []` (spec-cls-2-14), or `tally (mkB xs)` at
  `Box ?a` (spec-cls-2-12), fails "is not determined, so it cannot be compiled",
  though the class argument (`List`, `Box`) selects the instance and only the
  method's own variable is open. The same `tally []` outside the instance compiles
  (spec-cls-2-15): a stuck use there is expanded in place, while a use inside its
  own expansion must stay a reference to terminate, and a reference needs a solved
  type. Refusing costs one extra collection pass.
- **map-r declares its form at every `Map`, so a `Map Int v` cannot enter R.**
  [read, 2026-11-07] Stdlib, against CLS-16's example. map-r declares `type R =>
  (Map a b) = "list" a b` but packs only `Map Str val`. Declaring the form at `Map
  Str b` alone (NATIVE-1, spec-native-1-8) would let a `Map Int v` enter R as a
  list of pairs, but map-r's sources at `Map a b` (`keys`, `lookup`, ...) assume
  names and would then receive pairs: they must handle both forms or become
  instances at `Map Str b` (CLS-21) first.
- **Conversion instances exist only in language modules.** [reproduced,
  2026-11-07] Gap in CLS-2 and MOD-11 for the standard library. root declares
  `TotalInto` and `PartialInto` but none of their instances at the numeric
  types; root-py, root-cpp, root-r and root-rust each declare them. A
  language-independent module that converts (`multiplier = tryInto (48271 ::
  Int)` at `I64`, /work/tests/sumtypes/03-procgen-bsp-dungeon/core/cli.loc)
  is refused checked on its own: "needs PartialInto Int I64: no instance
  gives" it, though every program that imports a language module compiles. root
  declares `Integral` at every numeric type for this reason; the conversions
  could be declared there the same way.
- **`Ord` does not give `Eq`.** [reproduced, 2026-11-14] Spec gap in CLS-15,
  which declares both classes in `internal` but does not say whether `Eq` is
  a superclass of `Ord`. `class Ord a` has no superclass
  (lib/stdlib/internal/main.loc:44). So `neq :: Ord a => a -> a -> Bool;
  neq x y = x != y` is refused with "needs Eq a but its signature does not
  declare it (... give Ord a)". The same refusal hits
  /work/tests/sumtypes/07-persistent-redblack/core/rbtree/main.loc:265:
  `modelStep :: Ord k =>` calls `without :: Eq k => ...`. Ruling needed:
  either `Ord` takes `Eq` as a superclass, or such signatures must name
  both classes and that test changes.
- **Class default methods do not exist.** [read, 2026-11-25] Violates
  CLS-7, CLS-8, CLS-9, CLS-10, CLS-11. A class body is a signature list
  only (Frontend/Parser.y typeclass_decl), so a method definition inside
  `class ... where` is a parse error. With no defaults there are no
  alternative defaults (CLS-9), no class-level typing (CLS-10) and nothing
  that reaches every instance (CLS-11). Consequence [reproduced
  2026-12-19, 0.117.0]: root's `Monoid` cannot default `mconcat` to
  `fold (<>) mempty` (as its own comment says it equals), so a user
  instance giving only `mempty` and `(<>)` fails at any use of `mconcat`
  ("selects the instance Monoid Tally, which gives no implementation of
  it"), including inside parallel `pfoldMap` (parallel/main.loc:142), which
  a user cannot see. Every user Monoid instance must define `mconcat` by
  hand.
- [reproduced, 2026-12-04] CLS-5 is silent on whether a class context may
  hold Member, Subset or Disjoint. The code refuses them at the class,
  provisionally until a ruling (Link.hs findDefs; unit test "a class
  context holding a Subset is refused" in Types/Typecheck.hs): nothing checked them per instance and
  nothing assumed them in method bodies, and over a Type-kinded class
  variable they cannot be decided today (`Keys a`; issues/typecheck.md, the
  unsolved ground `Subset` entry). Ruling needed: refuse them (then CLS-5
  says so), or check them per instance once ground record constraints
  are decided. Deferred 2026-12-06 to a reconsideration of kinds; the refusal stays.
- [read, 2026-12-04] CLS-5. A Member, Subset or Disjoint in an instance
  context (`instance (Subset ...) => HasX (R a)`) may never be checked:
  `resolve` takes `idContext` as givens (Link.hs checkSuperclasses,
  Instances.hs resolve), and no check of a primitive in it at instance
  selection was found. Probe needed.
- [read, 2026-12-04] Restructure.hs augmentImplicitConstraints does not
  recurse into a class declaration, so a class method whose type uses
  record restriction or extension may lack the implicit Subset/Disjoint
  constraints a top-level signature gets. Probe needed.
- [read, 2026-12-04] CLS-16 (message only). Frontend/Instances.hs `agree`
  (dependentsAgree) uses `unifyU`, whose Nothing also means undecided
  (Namespace/Type.hs unifyDecide). Its False refuses the use (Disagrees),
  so this is sound, but a fundep argument the unifier cannot compare (Nat
  arithmetic, an existential) is reported as "fixes the rest otherwise"
  rather than as undecided.
- [read, 2026-12-04] NEWT-9 is unclear for a Packable head naming a
  transparent alias. Restructure.hs checkPackableRepresentations returns
  without a check when the head's scope entries hold no newtype, so `type
  Foo = Int; instance Packable Str Foo` is accepted unchecked. NEWT-9 asks
  for `newtype N vs = T` and exempts built-in wire primitives; the alias is
  transparent, so the instance may be read as `Packable Str Int` (a
  primitive: exempt?) or as one whose head is not a newtype (refuse?), and
  an alias of a newtype (`type D v = Map Str v`) may be read as that
  newtype. Ruling needed before the check is added. Left as is 2026-12-06: no failing program known.
