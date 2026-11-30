# Meaning carried in generated names

Several passes decide what a name is from how it is spelled. Spec gap: no
item says what names the compiler may generate or how they are kept apart
from user names (the user-visible half is in language/issues/syntax.md).

- **One character carries several meanings.** [read, 2026-11-30] A
  backtick marks a renamed local, a recursion token (`` `t<k> ``), a shared
  specialization (`` `p<k> ``) and a back-edge counter; Treeify.hs (~745)
  expands rather than references a signed term whose name has one,
  Specialize.hs readsConstant (~684) skips it and PatternCheck.hs (~84)
  strips at `@` or backtick. Type-variable roles are prefixes and infixes
  in Instances.hs (`@q` generated, `?` fixed-open, `#ctx.`, `#subst.`,
  `#held.`, `#wire`, `#erased`). In codegen, Value.etaParts (~106) knows
  the typechecker's eta lambdas by `@@` in their parameter names (made at
  Typecheck/Internal.hs ~3722 and LambdaEval.hs ~185); StaticArgs.isCopy
  (~108) tests `@static`; `v@stage`, `v@nexus`, `v@<lang>` and `v@<index>`
  carry meaning too. In the typechecker: `_pattern_`, `set_slot_`,
  `#opaque ` + show, `__div__`/`__int__` (NatSolver.hs ~166-183) and
  `__spec_cmp`; the identity of an opaque size is the text of its show.
- **Two generated type variables can merge.** [read, 2026-11-30]
  Instances.hs fixOpenVars.fixedName (~696-710) drops `@q`, so `a1@q2`
  and `a@q12` both become `?a12`; tvarname joins prefix and counter with
  no separator. Two independent open variables would then be one in a
  constraint. Fix: keep a separator.
- **A memo key carries a diagnostic.** [read, 2026-11-30] Specialize.hs
  `canonical` deliberately leaves ForallU binders unrenamed so that a
  second unresolved method use misses the first's memo entry; otherwise
  the ambiguity error would disappear. That check belongs before
  elaboration.
- Candidate for the whole file: one module that mints and recognizes every
  generated name, with separators, using a first character the lexer
  cannot produce (as `.group_subj_` and `.pat_` do), mangled where a name
  reaches target code.
