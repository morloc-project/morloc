# Lexical structure

Characters, tokens, comments, indentation and layout, identifier classes. Prefix: LEX.

### LEX-1 `--` always opens a comment
Intent: proposed
Code: conforms 2026-10-21

`--` runs to the end of the line, whatever follows it. `--'` opens a
docstring line (DOC-1) and `--*` an export-group line. `--^` is rejected.
`{-` ... `-}` is a block comment, and block comments nest. No operator name
begins with `--` (OP-1).

### LEX-2 The case of a name's first character fixes its class
Intent: proposed
Tests: spec-lex-2-1
Code: conforms 2026-12-08

A name starts with a letter or `_` and continues with letters, digits, `_`
and `'`. Lowercase or `_` first: a term or a type variable. Uppercase
first: a type, a constructor, a class or a kind. A lone `_` is a wildcard.
`'name` is a tick name, used only in type-level label lists; its name has
no `'`, and a closing quote makes it a character literal (LIT-7).

### LEX-3 Keywords are reserved
Intent: proposed
Code: conforms 2026-10-21

`deriving module import export source from as where type newtype data record object
class instance effect escapable infixl infixr infix match let in do` and the
literal words `True False Null Inf NaN` cannot be used as names.

### LEX-4 Blocks are delimited by indentation or by explicit braces
Intent: ruled 2026-10-14
Tests: spec-lex-4-1, spec-lex-4-2, spec-lex-4-3, spec-lex-4-4, spec-lex-4-5, spec-lex-4-6, spec-lex-4-7, spec-lex-4-8
Code: conforms 2026-11-01

The bindings after `where`, `let` and `do` form a block delimited by
indentation, or by `{` and `}` with `;` separators when `{` directly follows
the keyword. After `do`, a `{` followed by a lowercase name and `=` begins a
record literal, the first statement of an indented block, since no
statement begins with `name =`. An indented block also ends before the
first token that cannot continue it, other than the module body's: in
`(do f x, 1)` the `,`, in `? c = do f x : g x` the `:`, in
`do { y <- do f x; y }` the `;`, in `t x = do f x where ...` the `where`. A
program that parses without ending a block this way means what its
indentation says. An annotation `do f x :: T` annotates the last statement.

### LEX-5 Whitespace around `@` and `-` changes the token
Intent: proposed
Code: conforms 2026-10-21

`x@p`, with no whitespace on either side, is a binder (BIND-5). `@name` at
the start of a line or after whitespace or a delimiter is an intrinsic.
`-` written directly against a digit is part of a numeric literal (LIT-3).
`hiding` is a keyword only in an import (MOD-22).

### LEX-6 Non-ASCII letters in names
Intent: open
Code: unaudited

String literals and comments may hold any Unicode text. May a name contain
non-ASCII letters? Candidates: (a) yes, any Unicode letter, with case
deciding the class as in LEX-2; (b) no, names are ASCII, which every target
language can spell.

### LEX-7 A dot written against a name or a closing bracket
Intent: ruled 2026-11-29
Tests: spec-lex-7-1, spec-lex-7-2, spec-lex-7-3, spec-lex-7-4, spec-lex-7-5, spec-lex-7-6, spec-lex-7-7
Code: conforms 2026-11-30

`.` written directly after an uppercase name and before a letter or an
operator is a namespace qualifier (MOD-19). Written directly after any
other name, a literal, `)`, `]` or `}`, it is a lex error, except where
it continues a getter (`.1.[i]`, `.a.b`) or a module name in a
`module` or `import` header (`module bio.test`, `import .lib.types`). A
field is read with `.f x`, never `x.f`, and a getter written against a
term is never applied to it.

