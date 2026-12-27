# Literals

Syntax of numeric, string, boolean, list, tuple and record literals. Prefix: LIT.

## Numbers

### LIT-1 Integer literals are decimal, hexadecimal, octal or binary
Intent: proposed
Code: conforms 2026-10-21

`42`, `0xff`, `0o755`, `0b101`; the base letter and hex digits are case
insensitive. A prefixed literal containing a digit invalid for its base is a
lexical error, never a literal followed by a name.

### LIT-2 A real literal has a decimal point or an exponent
Intent: ruled 2026-10-09
Code: conforms 2026-11-25

`1.0`, `1e0` and `6.022E23` are real literals; `1` is an integer literal.
An integer literal takes a real type from a context that expects one; a
real literal never takes an integer type. `Inf` and `NaN` are real literals.

### LIT-3 A `-` against a digit is part of the literal
Intent: proposed
Code: conforms 2026-10-21

`-1`, `-1.5` and `-Inf` are atomic literals, legal wherever a literal is.
Any other prefix `-e` is `negate e`.

### LIT-4 An out-of-range numeric literal
Intent: open
Code: unaudited

A literal that does not fit the type it is written into is rejected
(NUM-5), but only when code is generated, so `morloc typecheck` accepts it,
and so does `morloc make` when the literal is in code dropped before then.
Candidates:
(a) it is a type error whenever the type is known at typechecking;
(b) it is a realization error, raised only for the precision the literal is
realized at.

## Text and structure

### LIT-5 String literals
Intent: proposed
Tests: spec-lit-5-1, spec-lit-5-2, spec-lit-5-3, spec-lit-5-4
Code: conforms 2026-10-31

A string is double-quoted. The escapes are `\n \t \r \0 \\ \" \' \#` and any
other is a lexical error. In a `"""` or `'''` string, leading spaces through the
first newline and trailing spaces through the last are dropped, then the
smallest common indentation is removed from every source line, an
interpolation counting as one character of content; escapes are decoded
after. `#{e}` splices `e`
into the string, and requires `G |- e : Str`; `\#{` is the text `#{`, and a `#`
before anything else needs no escape. All other text is literal, a language's
own interpolation marks included.

### LIT-6 Container literals
Intent: proposed
Code: conforms 2026-10-21

`True`, `False` and `Null` are literals. `[e1, ..., en]` is a list,
`(e1, ..., en)` with n >= 2 a tuple of arity n, `()` the unit value. A record
literal `{k1 = e1, ...}` names every field of its record exactly once, in any
order, and its record type comes from context.

### LIT-7 A character literal is one byte
Intent: ruled 2026-12-07
Tests: spec-lit-7-1, spec-lit-7-2, spec-lit-7-3
Code: conforms 2026-12-08

`'c'` is one character other than `'`, `\` and a newline, or one of the
escapes `\xHH \0 \n \r \t \\ \'`, where `\xHH` takes exactly two hex
digits. Its code point must be at most U+00FF, and the literal is that
byte. It is not an expression. Anything else between single quotes,
or a literal directly followed by a name character or a quote, is a
lexical error; a quote directly after a name belongs to the name (LEX-2). A quote that opens no character literal keeps its other
meanings: a triple quote opens a string (LIT-5), and a quote before a name
is a tick name (LEX-2).
