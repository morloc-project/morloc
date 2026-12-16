# Deriving

`deriving` clauses: instances the compiler builds from a declaration. Prefix: DERIV.

### DERIV-1 A deriving clause declares instances
Intent: ruled 2026-10-18
Tests: spec-deriv-1-1, spec-deriv-1-2, spec-deriv-1-3, spec-deriv-1-4, spec-deriv-1-5, spec-deriv-1-6, spec-deriv-1-7, spec-deriv-1-8, spec-deriv-1-9, spec-deriv-1-10, spec-deriv-1-11, spec-deriv-1-12
Code: conforms 2026-10-18

`newtype N vs = T deriving (C, ...)`, `data D vs = ... deriving (C, ...)`
and `record R vs deriving (C, ...) where ...` declare an instance of each
class named for the declared type. The classes are `Eq`, `Ord`, `Show` and
`Hashable` (DERIV-2), for a newtype also `Packable` (NEWT-8), and for a
`data` type whose constructors take no arguments also `TotalInto U8`, the
one class written applied to a type, and to `U8` by that name; any other is an error, and so is a
class that is not in scope where the type is declared.

### DERIV-2 Derived instances act on the wire value
Intent: ruled 2026-10-18
Tests: spec-deriv-2-1, spec-deriv-2-2, spec-deriv-2-3, spec-deriv-2-4, spec-deriv-2-5, spec-deriv-2-6, spec-deriv-2-7, spec-deriv-2-8, spec-deriv-2-9, spec-deriv-2-10
Code: conforms 2026-10-18

A derived `==` is `@eq`, `<=` is `@le` (INTR-7), `show` is `@show` and
`hash` is `@hash`, each on the value as it crosses between languages; `!=`
is the negation of `@eq`, `>=` is `@le` with its arguments swapped, and
`<` and `>` hold when `@le` holds one way and not the other. The
instances of the type's components are not used, so the result is the same
in every language and needs no instance for the type's parameters. A
derived `into :: D -> U8` is the byte a value of `D` is stored as, its
constructor's 0-based position in the declaration, or for an alphabet its
symbol (SUM-8).

### DERIV-3 The order of wire values
Intent: ruled 2026-10-18
Code: conforms 2026-10-18

Fields compare left to right; a `data` value by its constructor's
declaration order, then its fields; an absent optional before a present one;
lists lexicographically; strings by their UTF-8 bytes; integers by value;
floats by IEEE totalOrder. Two values are equal exactly when every float in
them has the same bits, so equal values have equal hashes. INTR-7's tests
exercise this order.

### DERIV-4 The wire form is compared as it is
Intent: ruled 2026-10-18
Tests: spec-deriv-4-1
Code: conforms 2026-10-18

Deriving compares the wire form whether or not it is canonical: two maps
with the same entries held in different orders are not equal under a
derived `==`. A type that needs the equality of a canonical form writes its
instance.

### DERIV-5 A type does not both derive and implement a class
Intent: ruled 2026-10-18
Tests: spec-deriv-5-1, spec-deriv-5-2, spec-deriv-5-3, spec-deriv-5-4
Code: conforms 2026-10-18

A deriving clause and a hand-written instance of the same class for the
same type are a compile error. A newtype's own `unpack` (NEWT-7) is not a
deriving clause.

### DERIV-6 `Eq` and `Ord` are derived where no instance is given
Intent: ruled 2026-11-03
Tests: spec-deriv-6-1, spec-deriv-6-2, spec-deriv-6-3, spec-deriv-6-4, spec-deriv-6-5, spec-deriv-6-6, spec-deriv-6-7, spec-deriv-6-8, spec-deriv-6-9, spec-deriv-6-10, spec-deriv-6-11, spec-deriv-6-12, spec-deriv-6-13, spec-deriv-6-14, spec-deriv-6-15
Code: conforms 2026-11-03

A type with no `Eq` instance has the derived one (DERIV-2), as if it had a
deriving clause. A type with no `Ord` instance has the derived one only if
its `Eq` is derived too, so that `==` and `<=` agree; a type with a
hand-written `Eq` and no `Ord` has no `Ord`. A type whose values `@eq`
cannot compare (INTR-7) has neither. "Type" is the ground type of the use:
with only `instance Eq (Box Int)` written, `Box Str` has the derived `Eq`.
As DERIV-2 says, the derived instance needs no instance for the type's
parameters. A
hand-written instance replaces the derived one, and is how a type gets a
faster comparison; it is not a DERIV-5 conflict. The primitive types have
hand-written instances that are the host operators (CLS-21). `List`,
`Deque` and optionals have hand-written instances (in root) that compare
elements with the element's instance, as `Eq a => Eq [a]`, ruled
2026-11-05.

Why: a catch-all host-operator instance claimed `Eq` for every type, and
was wrong wherever the host operator was.
