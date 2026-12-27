# Native forms

Where the code does not yet treat a form's list as NATIVE-1 states (the
declared parameters work like a function's: the list after the form names
any of them in any order, `$i` is its i-th type item, a form with no `$i` is
its text). To be resolved together in the macro-expansion refactor.

- **A Rust list argument is passed as a Vec whatever its form.**
  [reproduced, 2026-12-16] Deviates from NATIVE-1. Rust.hs buildSrcListMask
  (~1706) marks a sourced function's parameter by its morloc type alone
  (`List a`), so the call site (~3651) emits `rustPassList` (`lend_list` /
  `give_list`, which take `&[A]` / `Option<Vec<A>>`) instead of the generic
  `rustPass`, whatever form the parameter has in Rust. With
  `type Rust => (List Int) = "std::collections::VecDeque<i64>" Int` and
  `source Rust from "f.rs" ("total")`, `total :: [Int] -> Int`, `f.rs` as
  `pub fn total(xs: &std::collections::VecDeque<i64>) -> i64`, rustc fails:
  expected `Vec<_>`, found `VecDeque<i64>` in
  `total(::rustmorloc::give_list(...))`. Introduced by bedc4ec9f. The list
  path should apply only when the parameter's Rust form is `Vec<$1>`.

- **A head's language form is taken from its first declaration, whatever
  the arguments.** [read, 2026-12-15] Deviates from NATIVE-1. Infer.hs
  inferConcreteVar returns the first terminal entry of the concrete scope,
  so with root-r and `type R => (List Col) = "vector" Col` declared,
  `inferConcreteVar R List` gives `vector` (traced while fixing the List
  hint). Serial.hs (AliasIsList) builds a list-shaped alias's node with that
  form, which would name `vector` on a list of any element. Not reproduced:
  a plain `type Shades = [Shade]` is expanded before it reaches that path
  (spec-native-1-16 covers it and passes).

- **A type alias's form must list its parameters in declaration order.**
  [read, 2026-11-17] Deviates from NATIVE-1. Restructure.hs formListProblem
  refuses a list out of the declaration's order, because later passes pair
  a form's list with the declared parameters by position.
- **Several passes pair a form's list with the declared parameters by
  position.** [read, 2026-11-17] Deviates from NATIVE-1. Desugar.hs gives a
  record form with no list the declared parameters as its list;
  Restructure completeValue replaces a form's list with the declaration's;
  GenDefs recordArgs/useArgs refill arguments by parameter position; the
  C++ marshalling header (Cpp.hs makeSerial templateTerms) declares a
  template parameter for every declared type parameter, including ones no
  `$i` spells, so `record Cpp => Ph k = "ph_t" k` does not compile.
- **The C++ record renderer appends the arguments to a form without `$i`.**
  [reproduced, 2026-11-17] Deviates from NATIVE-1. Cpp.hs
  renderTemplatedType spells `record Cpp => Box a = "BoxS"` as `BoxS<int>`
  at record sites, while type expressions in signatures spell `BoxS`
  (expandMacro). spec-cost-15-4 and object-1-c rely on the appending (their
  C++ types are templates written without `$1`). A value built from the
  wire is then spelled two ways (issues/wire-spelling.md).

- **A reordered or partial record list in C++ does not build.** [reproduced,
  2026-11-17] Deviates from NATIVE-1. `record Cpp => P a b = "PObj<$1,$2>" b a`
  (fields `x :: a`, `y :: b`, used at `P Int Real`) spells both `PObj<int,double>`
  and `PObj<double,int>`, and g++ refuses the conversion; `"PObj<$1>" b` gives
  "template parameters not deducible in partial specialization". Both fail at
  the C++ compiler, never at run time.
- **spec-native-1-6 asserts the deviation.** [read, 2026-11-17] It passes by
  refusing an out-of-order type form list, which NATIVE-1 allows; it turns red
  when the order rule is lifted, and is then rewritten as an accept.
- **A per-language line's own parameter list decides which items are kinds.**
  [read, 2026-11-17] Restructure isTypeItem reads the kind from the line's
  parameters, so `record Cpp => P n a = "PObj<$2>" n a` for a general
  `record P (n :: Nat) a` counts `n` as a type item and accepts `$2`, which
  codegen (kind args dropped) leaves unfilled. Affects type forms too.
- **A C++ form is undeclared when no term of its file is used.**
  [reproduced, 2026-12-04] Gap in NATIVE-1: no item says where a written
  form's definition comes from. A C++ pool includes a sourced file only
  when it uses a term sourced from it, so `record Cpp => (Sequence a s) =
  "BioSequence<$1,$2>"` (bio-cpp/main.loc, defined in bio-cpp/bio.hpp) is
  undeclared in a program that uses `NamedSeq` but no bio-cpp or
  convert-cpp term: `'BioSequence' was not declared in this scope`. In a
  copy of projects/mosm, `module v1 (cstatsCommand)` importing
  `.lib.stat (cstatsCommand)` fails; exporting `convertCommand` too, which
  calls `readFasta`, makes it build.

- **An optional field behind an Arc is copied deep when only read.**
  [reproduced, 2026-12-24] Gap in RUST-4 and REC-8. Reading
  `Option<Arc<Counted>>` from a value still needed clones the `Counted`: the
  reader wants `&Option<Counted>`, which is not in memory. A parameter written
  `Option<&T>` could be lent it with no copy.
- **A Rust function returning `Result` with another error type needs a
  wrapper.** [reproduced, 2026-12-24] Gap in RUST-7. `fn f(x: &str) ->
  Result<i64, ParseIntError>` for `Str -> Try Str Int` fails with E0277: only
  `String` is an error. Any `E: Display` could become the message.
- **A generic Rust function given a 64-bit integer or an `Int` does not
  build.** [reproduced, 2026-12-26] Gap in NATIVE-11 and RUST-4. `pub fn
  ident<T>(x: T) -> T` sourced at `I64 -> I64` (also `U64`, `Int`) fails with
  E0283, type annotations needed, at the call's number conversion; `I8` and
  `F32` build. A concrete `fn(i64) -> i64` builds.
