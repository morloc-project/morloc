# Frontend pass structure

How parsing, desugaring, restructuring, linking and treeifying divide their
work. Spec gap: frontend/names.md and frontend/module-graph.md are planned
but not started, so these boundaries have no items.

- **One expression type for every frontend phase.** [read, 2026-11-30]
  Declarations (module, class, type, source) are expression constructors,
  and constructors that a pass removes stay in the type: binary operators
  and parentheses after handleBinops, `!` after hoistEvals, ExportAll after
  import resolution (`error "Unreachable"`, Restructure.hs ~687-688,
  Treeify.hs ~208). AST.findEdges is partial (~45); moduleNameOf falls back
  to "<unknown>"; Desugar uses `last`/`init` on argument docs (~3186-3189).
  About 15 hand-written walks over it disagree on which constructors have
  children (internal-checks.md). The module graph is a type synonym for a
  Map, so acyclicity is re-checked five times.
- **Four scope resolvers.** [read, 2026-11-30; one probe] Desugar
  freeVarsE, Rename, Link and Treeify's namer each resolve local scope.
  Link's local scoping (Link.hs ~435-441, ~577-578, ~616-647) is dead:
  Rename renames every local binder first (Restructure.hs ~72), so "Illegal
  shadowing of typeclass term" can never fire; `g show = show * 2` and `let
  show = ...` both typecheck. Needs a ruling (may a local shadow a method?)
  before the dead code goes. freeVarsE treats a let as simultaneous
  (Desugar.hs ~2150) while Rename treats it as sequential (BIND-3); safe
  only because the result over-approximates. renameLocals runs a second
  time in Treeify (~139). A `|`-clause's pattern variables may shadow
  where-bindings (CRefutAssE calls checkWhereScope with nothing, Desugar.hs
  ~3225) while an ordinary definition's parameters may not.
- **Terminal-action synthesis lives in Desugar but runs after linking.**
  [read, 2026-11-30] About 1500 lines of Desugar.hs (~3819-5336) build
  `@with`/`@render`/`@parse`/`@collect` code; TerminalActions.hs runs them
  during Restructure on a desugar state whose constructor, kind, language,
  namespace and doc tables are empty (~110-137), so shared helpers that
  read them (recordForm, checkQualifier) see nothing. The
  parser and desugar states are near-identical records whose conversions
  drop fields (Parser.y ~1527-1563).
- **readProgram parses by retrying.** [read, 2026-11-30] Parser.y
  (~1612-1745) tries up to five strategies (as written, wrapped in a main
  module, token surgery, expression only, parseClosing), each a full parse
  and desugar, and reports the error that got furthest; what a program
  means can depend on which strategy accepts it. parseClosing re-lays the
  file once per error position. Its `dag` parameter is always empty
  (API.hs ~136, ~256). attachGroupAnnotations (~1802) matches `--*` groups
  by symbol text across every module of a file and discards existing
  groups, so in a multi-module file one module's groups apply to another's
  same-named exports.
- **Classes and namespaces recovered from text.** [read, 2026-11-30]
  Link.hs qualifyMethods (~216-220) and bareMethods (~684-698, `take 1`, an
  arbitrary pick) rebuild a class's namespace by string arithmetic; a class
  counts as the compiler's when its arity and method names match
  (~516-547, plus `MV "internal"` and "Packable"); Instances nativeServes
  lists eight stdlib module names (partly known, language/issues/
  typeclasses.md, CLS-15/16).
- **Smaller items.** [read, 2026-11-30] A repeated docstring directive
  (`@default` twice) silently replaces the earlier one (Desugar.hs
  ~810-818). freshIdSpan records `Just ""` as the path of a synthesized
  position while posSrcLoc maps an empty path to Nothing. Valuecheck's
  substituteExpr is not capture-avoiding (~489, no path found). collectRoot uses -1 as a
  "no term" sentinel (Treeify.hs ~554). `error` on reachable-if-broken
  paths: Treeify.hs ~910, Valuecheck.hs ~472. Monad.hs getDocStrings
  (~662) is dead and partial. The FromJSON DepSource message lists `pkg`,
  which parseDepSource rejects (State.hs ~700).
- [reproduced, 2026-12-07] Building a nexus-only command that is a chain
  of n independent lets (`let a1 = [x] in ... let an = [x] in @typeof x`)
  takes 5.5 s at n=1000 and 46 s at n=2000; n=4000 passes 120 s. About
  cubic. `morloc typecheck` takes 0.6 s at n=2000, so the cost is in a
  pass after the frontend's typecheck (shareBindings, realization or
  codegen; not narrowed). No performance item covers a let chain; TYCK-2
  and CHAIN-1/2 are its nearest relatives (model/performance).
