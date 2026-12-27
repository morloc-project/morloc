# Tables

`Table` types: schemas, column operations, nesting. Prefix: TAB.

### TAB-1 A table type carries its row count and schema
Intent: proposed
Code: deviates (../runtime/issues/tables-tensors.md)

In `Table n r`, `n :: Nat` is the row count and `r :: Rec` maps column names
to column types. Both are erased at run time. `Table` is opaque: each
language supplies its own form.

### TAB-2 Merging schemas that share a column name is a type error
Intent: ruled 2026-12-25
Tests: spec-tab-2-1, spec-tab-2-2, spec-tab-2-3
Code: conforms 2026-12-25

`r1 + r2` where `r1` and `r2` have a key in common is a type error, whether
the result type is written or inferred.

### TAB-3 Naming a column the schema does not have is a type error
Intent: ruled 2026-12-25
Tests: spec-tab-3-1, spec-tab-3-2, spec-tab-3-3, spec-tab-3-4
Code: deviates (issues/typecheck.md)

A field lookup or projection of a schema by a name or names known at
compile time fails at typechecking when a name is not in the schema. It
never leaves an unreduced type for a later stage.

### TAB-4 A table may be nested in another value
Intent: ruled 2026-09-27
Code: deviates (temporary build-time rejection)

A `Table` may be an element of a tuple or list, a record field, or a stream
element, like any other value.

### TAB-5 Which types a column may hold
Intent: open
Code: unaudited

Columns of `Bool`, `Int`, `Real`, the sized numbers and `Str` work. Is a
column of lists, records or optionals (a) a type error, or (b) legal, mapped
to the matching nested column type? Either way, a column type the program
cannot build must not pass typechecking.

### TAB-6 A schema no argument determines
Intent: open
Code: unaudited

A function whose result schema is a variable bound by none of its arguments
lets the caller claim any schema, and nothing confronts the claim with the
columns that arrive. Candidates: (a) check the claimed schema at run time
where the value arrives, as DIM-3 does for dimensions; (b) reject such
signatures.

### TAB-7 A condition on column names holds for every name it may meet
Intent: ruled 2026-12-25
Tests: spec-tab-7-1, spec-tab-7-2, spec-tab-7-3, spec-tab-7-4, spec-tab-7-5, spec-tab-7-6, spec-tab-7-7, spec-tab-7-8, spec-tab-7-9, spec-tab-7-10, spec-tab-7-11, spec-tab-7-12, spec-tab-7-13, spec-tab-7-14, spec-tab-7-15, spec-tab-7-16, spec-tab-7-17, spec-tab-7-18, spec-tab-7-19, spec-tab-7-20, spec-tab-7-21, spec-tab-7-22, spec-tab-7-23, spec-tab-7-24, spec-tab-7-25, spec-tab-7-26, spec-tab-7-27, spec-tab-7-28, spec-tab-7-29, spec-tab-7-30, spec-tab-7-31, spec-tab-7-32, spec-tab-7-33, spec-tab-7-34, spec-tab-7-35, spec-tab-7-36, spec-tab-7-37, spec-tab-7-38, spec-tab-7-39, spec-tab-7-40, spec-tab-7-41, spec-tab-7-42, spec-tab-7-43, spec-tab-7-44, spec-tab-7-45, spec-tab-7-46, spec-tab-7-47
Code: deviates (issues/kinds-dimensions.md)

A signature's rows state conditions: `r1 + r2` that the two share no name
(TAB-2), and `ProjectField r f` and `Restrict r l` that `r` has the names
(TAB-3). These and the signature's written `Member`, `Subset` and `Disjoint`
constraints are its conditions. `r - l` states none.

The body of a signed definition may assume its own signature's conditions.
Each use must meet those of the term it uses: they hold at the names the use
gives, follow from an assumed condition over the same variables, or hold by
construction, as in `(r - f) + Singleton f a`. Over a name known only at run
time, a condition must hold for every value of it (DIM-10); otherwise it is
a type error at the term that needs it.

A command has no caller to meet its conditions. One over its label arguments
is checked when the command starts, and a name that breaks it is an error in
the input (DIM-3's data level). An exported term with a condition that no
such check covers is not a command: the build warns, naming it and the
condition, and builds the other commands, which may call it. Giving it an
action or a `@parse` argument is a type error.

### TAB-8 An empty table and an all-null column are tables like any other
Intent: proposed
Tests: spec-tab-8-1
Code: conforms 2026-12-26

A table of no rows keeps its declared columns, however it came to be empty: a
slice, an empty chunk, or the JSON `[]`, which names no columns and so holds
none that are missing. A column whose library gives it a type with only nulls
in it takes the declared column type; a null in it is still refused where that
type is not optional. A command that runs no pool prints a table in every
format one with a pool does.
