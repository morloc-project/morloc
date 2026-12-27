# Standard library implementations

## root-r `map` drops or refuses null results

`morloc_map` in root-r (`R/core.R`) picks its output container from the
first result. When a later call returns `NULL` (a null `?T`), the result is
wrong: an integer or factor first result goes through `unlist`, which drops
the `NULL`s, so the list comes back shorter; a character first result goes
through `vapply`, which refuses a result of length 0. A factor (a `data`
value) through `unlist` also loses its levels, so the decoder then refuses
an integer where it expects a constructor. `map` must keep one result per
element; no spec item states it, since the library has no spec.

Evidence: reproduced. `f :: Int -> ?Int; f x = match x | 2 = Null | _ = x`,
`g xs = map f xs`, everything in an R pool: `./nexus g '[1,2,3]'` prints
`[1,3]`. With `f :: Lone -> ?Lone` (`data Lone = P | Q`, Q to Null),
`map f ["P","Q"]` fails with "Expected a factor or a constructor name, but
got integer"; with an alphabet result it fails with "values must be length
1".

## Functions that give wrong answers without failing

All reproduced 2026-12-26; causes read. REAL-1 lets the compiler pick any
implementation, so each of these also makes the answer depend on
placement.

- **root-r `map` flattens lists of lists.** `map (map (+1)) [[1],[2,3],[]]`
  gives `[[2],[3],[4]]`, not `[[2],[3,4],[]]`; `map length [[1],[2,3],[]]`
  through a lambda gives `[1,1,1]`. `[[Real]]`, `[[I64]]` and
  `map (filter p)` do the same; `[[Str]]` fails "values must be length 1".
  Happens when the first result has length 1: core.R:280 `morloc_map`
  takes it for a scalar and `unlist`s the rest (same function as above).
- **root-r list functions turn I64 and U64 values into zeros.**
  `takeWhile (< 3) [1,2,5,2]` at `[I64]` gives `[0,0,0,0]`; `dropWhile`,
  `partition`, `unique`, `scanl`, `groupSort` and `cons` do the same, and
  `find` returns null. `for (x in xs)` and `c(list(x), xs)` strip the
  integer64 class (core.R:401-477, 525-570). Violates NUM-3.
- **root-cpp `**` on I64 and U64 goes through double.** `3 ** 39` gives
  4052555153018976256, exact is 4052555153018976267 (core.hpp:233,
  `std::pow`). Python, R and Rust are exact. Violates NUM-2.
- **Real `%` is wrong in C++, R and Rust, Real `//` in C++ and Rust.**
  `1e17 % 3` is 0 (exact 1), `1.0 % 0.1` is 0 (0.0999...), `5 % inf` is nan
  (5), `1.0 // 0.1` is 10 (9, as Python and R give). They compute
  `x - y*floor(x/y)` and `floor(x/y)`, which round first (core.hpp:206,213;
  core.rs:98; core.R `morloc_float_mod`). Violates NUM-8; the floored `%`
  has no item.
- **root-cpp `unique` and `groupSort` lose values after a NaN.**
  `unique [nan,1,2,1]` gives `[nan]`; `groupSort` puts keys 1 and 2 in the
  NaN group. `std::set` and `std::map` with NaN keys (core.hpp:664,678).
- **root-r `sort` on `[[a]]` changes the list.** `sort [[1,2],[1,1]]` gives
  `[[1,2],[],[],[1,1]]`, and four lists come back as five (core.R:321).
- **root-r on `[U8]`.** `elem 2 [1,2,3]` is false: the list is `raw`
  (NATIVE-8) and never equals an integer. `sum`, `map (+1)`, `sort`, `show`,
  `takeWhile` and `cons` on `[U8]` fail at run time.
- **`round` of a half differs by language.** `round 2.5` is 2 in math-py and
  math-r, 3 in math-cpp and math-rust. Ruling needed; math.rs:91 documents
  half away from zero.
- **The text modules disagree.** `split "," "a,,b,"` is 4 fields in Python,
  C++ and Rust, 3 in text-r, where `split` and `lines` of "" are also `[]`.
  text-cpp `padLeft` counts bytes, `toUpper`/`toLower` change ASCII only,
  and `chars` of non-ASCII text fails as invalid UTF-8. `trim` and `words`
  differ on U+00A0 and U+3000 [reproduced by review]. Violates BASE-5.

## Functions that crash, hang or refuse valid values

All reproduced 2026-12-26; causes read.

- root-cpp `fold1 []` ends the pool with a segfault, which `@try` cannot
  catch (core.hpp:397). `uncons []` and `unsnoc []` are undefined behavior
  too.
- root-cpp `rangeStep a b 0` never ends and takes memory until killed
  (core.hpp:700); so does text-cpp `replaceAll "" x s`. Python raises for
  the first, Rust returns []. A negative step also differs: Python counts
  down, the others return [].
- root-r `subSat` and `mulSat` on I64 and U64 fail on ordinary values
  (`subSat 5 3`): the type's bounds are not values R can hold (NUM-3).
  `addSat` fails when it reaches the same branch.
- root-r comparisons with NaN fail, "Expected one TRUE or FALSE", also inside
  `filter`; the other languages answer false.
- root-r `zipWith` with a function returning null drops the element or fails
  (core.R:356), and `cons` on a list of enum values fails in the decoder.

## Sorting

Reproduced 2026-12-26; causes read.

- **root-cpp `sortBy` with `<=` invents values or segfaults.**
  `sortBy (\a b -> a <= b)` on seventeen 5s gives `[0,5,5,...]`; on 400
  pairs with equal keys the pool dies with SIGSEGV. core.hpp:462 gives the
  user's predicate to `std::sort`, which needs a strict order. core.rs:537
  uses a merge sort and says why.
- **`sortBy` orders ties differently by language.** With `<=`, Python, C++
  and Rust reverse ties and R keeps them; with `<` the reverse (core.R:339
  swaps on `!cmp(a, b)`). Ruling needed: which predicate, and stable or not.
- **root-r `sort` drops nulls and compares tuples by their first field.**
  `sort [3,null,1,null]` at `[?Int]` gives `[null,3]`; `[["a",2],["a",1]]`
  is unchanged. Same cause as the sourced root sort entry in
  ../../language/issues/typeclasses.md.

## Maps

Reproduced 2026-12-26; causes read.

- **map-r loses keys whose value is null.** `insert "new" 5` into
  `{a: null, b: 2}` drops `a`, `values` skips it, and `member "a"` is false:
  `result[[k]] <- NULL` removes the entry (map-r/R/map.R).
- map-r fails on the key "", "Expected integer or numeric for MORLOC_INT, but
  got NULL".
- `keys` and `values` come in insertion order in map-py and sorted in
  map-cpp. No item says which.

## Tables

Reproduced 2026-12-26; causes read unless marked. The other languages give
the right answer in each case.

- **table-cpp turns every null into 0, "" or false.** `sliceRows 0 5` on
  `[{"x":1,"s":"a"},{"x":null,"s":null}]` returns `{"x":0,"s":""}` for the
  second row; also `selectCols`, `dropCols`, `filterRows`, `pickRows`,
  `sortRows`, `distinctRows`, `rbind`, `renameCol`. table.hpp `copy_value`
  never reads the validity bitmap, nor do the sort and distinct keys.
- **table-r `addCol` and `asCol` drop nulls, then recycle.** Adding
  `[null,2]` to two rows gives 2 and 2; `asCol "s" ["a",null]` has one row.
  `unlist` on a list holding NULL (R/table.R `morloc_asCol`,
  `morloc_setCol`).
- **table-r rounds U64 columns above 2^53.** 9007199254740993 reads back as
  9007199254740992, even when another column is the one changed. Violates
  NUM-3, NUM-4. Likely `as.data.frame` of an arrow uint64 [speculative].
- **`pickRows` does not check its indices in C++ and R.** On 3 rows, index 3
  or -1 gives `[{"x":0}]` in C++ (a read past the column), and -2 gives rows
  2 and 3 in R. Python and Rust refuse all of them.
- **`sortRows` places nulls differently.** Ascending: last in Python and R,
  first in Rust; descending: last in all three. Ruling needed.
- table-r `sortRows` fails on an I64 column with a value above 2^31, "can
  only order one vector at the moment".

## Vectors and tensors

Reproduced 2026-12-26; causes read.

- **tensor-r makes I64 and U64 tensors of zeros.** `matmul` of two I64
  matrices gives zeros, Python `[17,39]`; `fill2 3 1 2` too. `array()` and
  `aperm` strip the integer64 class (R/tensor.R). Violates NUM-3.
- **vector-py `//` and `%` on integers floor.** `-7 // 2` and `-7 % 2` are -3
  and -1 at I64 and -4 and 1 at `Vector 1 I64`. Violates NUM-6.
- tensor-py and vector-py `zeros`, `ones` and `identity` fail at every
  integer element type, "Expected int for int64_t, but got float".
