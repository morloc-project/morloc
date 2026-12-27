# Collections

Lists, tuples and maps: construction, access, slicing. Prefix: COLL.

### COLL-1 A list is homogeneous and of any length
Intent: proposed
Code: conforms 2026-10-21

`[T]` is the same type as `List T`. Every element of a `[T]` has type `T`.

### COLL-2 A tuple of n types is `TupleN` of those types, for any n
Intent: proposed
Code: conforms 2026-10-21

`(T1, ..., Tn) == TupleN T1 ... Tn` for n >= 2, and there is no upper bound
on n. Tuple types and tuple values share the same parenthesized syntax.

### COLL-3 Indexing and slicing follow Python's semantics
Intent: proposed
Code: deviates (issues/values.md)

`.[i]` picks an element, `.[i:j]` a sub-range and `.[i:j:k]` a strided
sub-range. A negative index counts from the end, out-of-range slice bounds
are clamped, and a slice of a `[T]` is a `[T]`. The result is the same in
every language.

### COLL-4 An index out of range is a recoverable failure
Intent: ruled 2026-12-12
Code: conforms 2026-12-12
Tests: spec-coll-4-1

`.[i] xs` with `i` outside `xs`, counting a negative `i` from the end, is a
recoverable failure that `@try` catches (FAIL-4), in every language. The
wording of its message may differ by language.
Rejected: a `Try` or `?T` result, which would change the type of `.[i]`, and
whatever the realizing language does, which would break COLL-3.

### COLL-5 A map with a repeated key keeps the last pair
Intent: ruled 2026-12-26
Code: deviates (issues/values.md)

`Map k v` is a distinct type over a list of key-value pairs. When a value
arriving as pairs repeats a key, the last pair with that key wins, whatever
language builds the map and whether or not one does.

### COLL-6 A set has no order
Intent: ruled 2026-10-29
Tests: spec-coll-6-1
Code: deviates (issues/values.md)

`Set a` has no order. The order of its elements, in any form and in any
language, is unspecified: it may differ between languages, runs, versions
and ways of building the same set, and no program may depend on it. Equal
sets nonetheless hash (`@hash`) and compare (`@eq`, `@le`) the same in every
language, so a set's wire form lists its elements sorted, whatever the
order of its native form.

### COLL-7 A tuple getter fixes its receiver's shape
Intent: proposed
Tests: spec-coll-7-1, spec-coll-7-2, spec-coll-7-3, spec-coll-7-4, spec-coll-7-5, spec-coll-7-6, spec-coll-7-7, spec-coll-7-8, spec-coll-7-9, spec-coll-7-10, spec-coll-7-11, spec-coll-7-12, spec-coll-7-13
Code: conforms 2026-11-01

`.i t` is element `i` of the tuple `t`, and has that element's type. Where
the type of `t` is not yet known, `.i t` makes it a tuple of more than `i`
elements whose element `i` is the result; every other use of `t` must agree,
so `t` cannot also be a record, a function or an element of itself. A setter
`.(.i = e) t` requires `e` to have the type of element `i`.

### COLL-8 A newtype of a list may declare a rule its wire form keeps
Intent: open
Code: unaudited

The rules of COLL-5 and COLL-6 belong to the type, not to the functions that
build its native form, since a value may be read, passed on and written
without reaching one. Proposed:

- One rule: the wire list is strictly ascending by key (DERIV-3), and of
  several elements with one key the last is kept. The key of a map is the
  first element of each pair; the key of a set is the whole element. A
  newtype whose body is a list may declare it:

  ```morloc
  newtype Map a b = [(a, b)] keyed
  newtype Set a = [a] distinct
  ```

- The rule is part of the type's schema, a modifier on the list's code as a
  fixed length is, and not a `<hint>`, which FMT-12 drops where two types are
  compared. A reader that does not know it refuses the schema.
- A value is brought to its rule where it is read from outside the program,
  where a pool writes it (an argument, a result, a callback's argument or
  result, a stream element, a saved value), and where a literal or `@default`
  makes it. A derived `pack` applies it too, or deriving `Packable` is refused
  for such a type (NEWT-7, NEWT-10).
- Data stored as the plain list reads as the ruled type by applying the rule,
  and data stored under the rule reads as the plain list unchanged; WIRE-16
  must then allow this pair. An `IFile` of one ruled value over a file of the
  plain list is refused, since the rule needs the whole value.
- Nested types are brought to their rules innermost first. The check is one
  scan of adjacent keys; only a value that breaks the rule is copied.
- A key type with no order (a function, a handle, a table) is refused at
  build.

Open:

- Pair order. Sorting makes equal maps hash alike in every language, but a
  Python or R map loses its insertion order when it crosses, and DERIV-4's
  example no longer holds. Keeping the first position of a repeated key
  instead leaves two equal maps with different wire forms, so a set of maps
  breaks COLL-6.
- Float keys, nested ones included. Native containers merge `-0.0` with `0.0`,
  which DERIV-3 holds apart, and disagree on NaN. Rewriting the bits breaks
  WIRE-7; comparing them as equal without rewriting breaks COLL-6. Refusing
  them at build is sound but rejects `Set Real`.
- Whether a pool's value is checked where the pool writes it, at the cost of a
  scan per send, or trusted.
- The spelling of the declaration, and whether a newtype over a ruled type
  inherits its rule.
