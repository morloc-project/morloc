# Records

Record declarations, literals, field access and update. Prefix: REC.

### REC-1 A record declaration names a fixed set of typed fields
Intent: proposed
Code: conforms 2026-10-21

`record R = R { f1 :: T1, ..., fn :: Tn }`, or the equivalent `where` form,
declares a type `R` with exactly the fields `f1 ... fn`, at least one once
its inclusions are expanded (COMP-2). Field names are unique within the
declaration; different records may share a field name.

### REC-2 A record literal binds every declared field by name exactly once
Intent: proposed
Code: conforms 2026-10-21

Field order in a literal is irrelevant. A literal that misses a declared
field, names a field the record does not have, or names a field twice is a
compile error.

### REC-3 A record literal takes its type from context
Intent: ruled 2026-10-07
Code: conforms 2026-10-21

A record literal has the record type that a signature or an annotation
gives it; the field names alone never determine its type.

### REC-4 An instance never gives a record literal its type
Intent: ruled 2026-10-17
Tests: spec-rec-4-1, spec-rec-4-2
Code: conforms 2026-10-17

A record literal that no signature or annotation types is an anonymous
record. Instance resolution does not choose a type for it: a literal that
would get its type only from the instance a class method resolves to, as
in `{num = n, den = 2} == {num = 2 * n, den = 4}` with `instance Eq Q`, is
rejected at compile time, at the literal.

Why: ruled 2026-10-17 (#160); rejecting every untyped literal would remove
anonymous records, which pure nexus code, getters and views use.

### REC-5 Field access and update are getter and setter patterns
Intent: proposed
Tests: spec-rec-5-1, spec-rec-5-2, spec-rec-5-3, spec-rec-5-4, spec-rec-5-5, spec-rec-5-6, spec-rec-5-7, spec-rec-5-8
Code: deviates (issues/typecheck.md)

`.f r` is the value of field `f` of `r`. `.(.f = e) r` is a new record equal
to `r` except that `f` is `e`; `r` itself is unchanged. Naming a field the
record type does not have is a compile error, also where the type of `r` is
not known at the getter and is fixed later by a caller.

### REC-6 A native record form names only the container
Intent: proposed
Code: conforms 2026-10-21

`record L => R = "name"` names the representation of `R` in language `L`.
Field names and types come from the general declaration and are not
repeated. What the named container must provide is in native-types.md.

### REC-7 A user-written record struct holds exactly its record's fields
Intent: ruled 2026-11-18
Tests: spec-rec-7-1
Code: conforms 2026-11-18

In a compiled language, the struct a user-written form names
(`record Rust => R = "S"`) has exactly the record's fields, and a value of
it is built from them alone: no other field is filled. A type parameter no
field of the record uses is usually not passed to the struct
(`record Rust => Loc k = "LocT"`); a struct that takes it uses it in a
field's type (through a trait, `<A as Kind>::Id`), since Rust refuses an
unused parameter and a marker field (`PhantomData`) would be a field the
record lacks.

### REC-8 A field of a user-written struct holds its morloc type
Intent: ruled 2026-12-24
Tests: spec-rec-8-1, spec-rec-8-2, spec-rec-8-3, spec-rec-8-4, spec-rec-8-5, spec-rec-8-6
Code: conforms 2026-12-24

Each field of the struct a user-written form names (REC-7) holds the field's
morloc type `T`, and a program that gives a field another type does not
build, whether or not morloc code reads the field.

In Rust the field's type is the native form of `T`, or a `Box` or an `Arc` of
it, and for `?T` an `Option` of one of those, as in an enum's arm (RUST-4). A
program means the same with any of them. A field in an `Arc` is shared, not
copied, when its record is copied or another of its fields is set; taking the
field (OWN-5) copies the value only where another holder of it is alive. A
field that is only read is lent in place, an `Option<T>` included, and a field
type need not be `Clone` unless a use needs a second value.

In C++ the field is a `std::shared_ptr<const T>`, shared as an `Arc` is (for
`?T`, one of the value, null when absent), or it has the shape of `T`: an optional only for `?T`, a tuple only
for a tuple, and the same container as the native form of `T`, with the same
elements. A field that is itself a number may have another numeric type that
NATIVE-11 allows, which holds of every value put in it, one morloc code sets
or builds included.
