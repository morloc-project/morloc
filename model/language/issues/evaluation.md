# Evaluation

- [reproduced, 2026-11-04] A partial application whose work is a source
  call reached through a generic function runs that call once per use, not
  once where it is applied (APP-3). With `mkS :: Int -> a` (a source that
  returns a function), `apply1 f = f 1` and `each xs = map (apply1 mkS) xs`,
  the Python pool builds `apply1`'s specialized root as `\x ->
  make_adder1(1)(x)`, so `make_adder1(1)` runs once per element. A root
  stays a lambda over its inputs, so the call is not hoisted; the staging
  that hoists work before a returned function does not see it. The result
  is right and the source is pure (any effect is in its type), so the cost
  is time only. Candidate: stage a root whose body applies a value its
  parameters do not reach.
- **No item says how often the work a function does before the function it
  returns runs.** [read, 2026-10-27] Spec gap beside EVAL-1, EVAL-3 and
  EVAL-6. The code stages such a function: applied to the arguments before
  the function it returns (`f a` for `f a = let k = g a in \b -> ..`, or a
  conditional or recursion choosing the function), the work runs once and
  the returned closure reuses it; the goldens staged-partial-application,
  staged-function-roots and staged-recursion-returns-function pin this,
  and arch-compiler-sharing.asc relies on it, but no spec item states it or
  cites those tests. Needs an item (likely under EVAL, next to EVAL-6, which
  asks the related question for a value used only inside a lambda).
- Spec gap in FAIL-3. [reproduced, 2026-12-22] The message a `@try` catches
  from a throw inside a recursive helper carries a trace line
  (`"bad\n  at down [py] (mid=6416, main.loc:79:1)"`), while one from a
  helper that is not recursive is the bare `"bad"`. FAIL-3 says only that
  `Err` carries "the failure's message"; nothing says whether the trace is
  part of it.
- [reproduced, 2026-12-22] Violates EVAL-1. A source whose declared result is
  a type variable does its work at once, though the variable stands for a
  suspension. With `pyAt :: Int -> [a] -> a` and `safe s = @try s`,
  `safe (pyAt 3 [roll 5])` catches the index error, which belongs before
  `safe`. Value.hs `makesAtOnce` takes every source call for one that works
  when the suspension runs; the declared signature that tells them apart is
  read only in EffectBoundary.hs (`declaredSignature`).
- [reproduced, 2026-12-22] Violates EVAL-4. A constant inside a definition
  leaves the conditional arm it is written in when the definition is used
  twice. With `g b x ? b = (let y = boom 1 in add x y) : x`,
  `(g b 1, g b 2)` fails for `b` false, though neither arm runs `boom`.
  Share.hs `placeGroups` binds the copies `markConstants` marks at their
  nearest common point, whatever arms lie between. Uses in a `@try`, a lambda
  or a suspension keep the failure and raise it at each use (`readsLate`), in
  a program that has a `@try`; an arm could do the same, but `Try` need not be
  in scope, and constants read in arms are common enough to measure first.
- Optimization, low priority (ruled 2026-12-22): a function that returns a
  suspension does its pure work again at each run (EFF-14). Keeping it from
  one run to the next needs a cache in the suspension. The work can be passed
  as an argument instead.
- [read, 2026-12-23] Violates EVAL-3. A `where` binding that is a `Table`, may
  fail and is read only in several `@try` arguments is computed at each
  (Share.hs, `keepable`): its failure must be raised at each read (FAIL-7), and
  no value but a variable holds a table, so its outcome cannot be kept.
  Example: `f n = (rep (@try (rows t 1)), rep (@try (rows t 2))) where t = mk n`.
  Keeping a function that returns the table computes it once where maker and
  reader share a pool, but three times, not two, where the table crosses
  (tried 2026-12-24): the function is made again on the other side. Share.hs runs
  before languages are placed, so it cannot choose. A `data` field that may
  hold a table would fix it.
- [read, 2026-12-23] Violates EVAL-4. A value read natively in several arms
  that one run may pass is unpacked where it is bound, so a failure to unpack
  it is raised even if no arm is taken (Serialize.hs `convertsLate`); unpacking
  in each arm would repeat the work.
- [read, 2026-12-23] The manual (features-where.asc, "When bindings are
  evaluated") says a `let` used only inside `@try` is caught there, that one
  used in a single arm is computed in the arm, and that `let` and `where`
  differ in exactly one way. EVAL-4 rules otherwise.
- **A `where` value read through a setter is computed twice.** [reproduced,
  2026-12-24, 0.117.0] Violates EVAL-3. `f x = two (.(.n = 5) h) h where h =
  mk x` calls the sourced `mk` twice, in Python and in Rust; so do two
  getters given away, `g (eat (.c h)) (eat (.c h))` [read in the Rust pool].
  `two h h`, and the same bodies with `let`, call it once.
