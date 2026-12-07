# Function types: grouping, labels and docstrings

How a function type's arrows group. APP-1 rules that `a -> (b -> c)` and
`a -> b -> c` are one type; HOST makes grouping a property of a source.

- [read] A docstring on a parenthesized result group is shown as the
  return's (CodeGenerator/Docstrings.hs:200-201 pads or drops argument docs against the
  flat type). Needs a ruling on what such a docstring documents.
- [read] Host call grouping is carried by nesting: when a source's type
  variable is instantiated to a function (`feed_split :: ((Int -> b) -> c)
  -> c` at `b = Int -> Int`, golden spec-host-2-2), the nested function type
  inside the callback argument is what tells codegen to call the host's
  function one argument at a time. Any pass that flattens arrows inside
  arguments (a flattening FunU constructor, or `normalizeType` recursing
  into a FunU's parameters) silently breaks it, and `normalizeType`
  already flattens a FunU nested in a tuple, list or record (its AppU and
  NamU arms recurse) while it does not recurse into a FunU's own parameters
  or result, so a callback held in a tuple loses its grouping [read]. Spec gap: model/language
  host-calls.md says grouping is declared at the source, but the compiler
  reads it from the instantiated type's shape.
- **A lambda passed back into a C++ higher-order call from a mixed
  py/cpp expression is a compiler error.** [reproduced, 2026-11-23]
  `viaCall k = cwith (\f -> capply (f k) 1) (\x -> padd2 (readings x))`,
  with `readings` and `padd2` sourced from Python and `capply`/`cwith`
  from C++, fails `morloc make` with "Compiler bug at Express.hs:1491: a
  lambda value is realized in py inside an expression realized in cpp".
  Reproduction: /work/plans/mosm-perf/artifacts/round2/ice (ice.loc,
  cap2.py, cap2.hpp). Spec gap or realizer bug: placement should either
  realize the inner lambda in cpp or refuse the program with a user error.
- **A C++ sourced function that returns a function value does not build
  when applied to all its arguments.** [reproduced by review, 2026-12-01]
  `maker :: Int -> (Int -> DNA)` sourced as `std::function<DNA(int)>
  maker(int)`, and `viaFn x = applyTo (maker 0) x` with a generated
  `applyTo f x = weight (f x)`, fails at pool build with "too many arguments
  to function maker(int)": provideClosure puts every argument in the first
  group, as C++ has no declared-arity mask like Rust's HOST-8 IntoFnValue.
- **A `@fold` whose accumulator is a function is a compiler error.**
  [reproduced, 2026-12-07] With `stepR :: (Int -> Int) -> [I64] -> (Int ->
  Int)`, `@fold=stepR @init=f` on a `<IO> (Collect I64)` export fails `morloc
  make` with "Compiler bug at Serialize.hs:708: @fold: its step is not a
  function of an accumulator and a batch": the step's type flattens to three
  arguments (`FunF [acc, batch, Int] Int`), which IntrFold does not expect.
  STRM-5 names no restriction on the accumulator's type. Wrapping the
  function in a tuple builds and runs (golden streams/fold-closure-init-r).
  Either accept a function accumulator or refuse it with a user error.
