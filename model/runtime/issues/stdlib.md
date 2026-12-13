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
