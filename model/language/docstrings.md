# Docstrings

`--'` comments: what they attach to and which directives they carry. Prefix: DOC.

### DOC-1 A docstring attaches to what follows it
Intent: proposed
Tests: spec-doc-1-1, spec-doc-1-2, spec-doc-1-3
Code: conforms 2026-10-21

A `--'` block attaches to the next module header, signature (a class
method's included), definition, type inside a signature, `source` item,
`type`/`newtype`/`record`/`data` declaration, `data` constructor, record
field, or `class`, `instance` or `effect` declaration (whose docstrings are
for readers of the source). An item of a `source` list takes the blocks above it, above
the comma before it, and above the list's opening parenthesis if it is the
first, and two of these blocks for one item are an error; an item of a `source` block takes the block above it, `%inline`
included. A block above anything else documents nothing and is ignored with
a warning. A line beginning `@keyword` is a directive, any other is prose;
prose lines join in order, `\@` escapes a leading `@`, and an unknown
directive is kept as prose with a warning.

### DOC-2 A docstring above a signature describes the term
Intent: ruled 2026-10-08
Code: conforms 2026-10-21

It is the term's description, never the description of the signature's
types or of the return type.

### DOC-3 A type's docstring is inherited wherever the type is used
Intent: ruled 2026-10-08
Tests: spec-doc-3-1, spec-doc-3-2, spec-doc-3-3
Code: conforms 2026-10-09

A docstring on a `type` declaration belongs to the type. Every argument or
return position whose type is that type carries the docstring. A function,
effect or optional alias carries it where it is written in a signature; a
position whose type is inferred does not inherit it.

### DOC-4 Term docstrings are never inherited on assignment
Intent: ruled 2026-10-08
Tests: spec-doc-4-1
Code: conforms 2026-10-09

`bar = foo` gives `bar` its own docstrings, or none; never `foo`'s. The
docstrings of the types in `bar`'s signature still apply (DOC-3).

### DOC-5 The nearest docstring wins
Intent: proposed
Code: conforms 2026-10-09

For one argument position: a docstring written inline on the type in the
signature, else the docstring of the alias named there, else that of the next
alias down its chain, field by field. A `newtype` does not inherit its
representation's docstring.

### DOC-6 Directive form
Intent: retired 2026-10-27
Code: unaudited

Directives are written `@keyword` (DOC-1).

### DOC-7 Cost directives state sizes, counts and times for the realizer
Intent: retired 2026-10-26
Code: unaudited

The realizer reads no directives (cost.md: COST-1).

### DOC-8 A docstring holds no tab
Intent: ruled 2026-12-14
Tests: spec-doc-8-1, spec-doc-8-2
Code: conforms 2026-12-16

A tab character in a `--'` line is a compile error located at the line.

Why: 2026-12-14, a docstring line is printed inside tab-separated rows
(LIST-1) and in help text, where a tab is always an accident.
