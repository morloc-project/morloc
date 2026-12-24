# Intrinsics

The `@` intrinsics (`@load`, `@read`, `@stdin`, ...): their types and meaning. Prefix: INTR.

### INTR-1 An intrinsic that touches the world carries `<IO>`; one that can fail returns `Try`
Intent: proposed
Code: conforms 2026-10-21

A missing file, a full disk, a broken pipe or a decode mismatch is an `Err`
arm, never an effect label (see `FAIL`). `@read` is fallible and pure.
`@close`, `@tell`, `@stream`, `@stdout` and `@stderr` have no failure value.
`@throw` and `@try` are `FAIL`'s. Both facts are read from the result type an
intrinsic is declared with (`Morloc.Intrinsics`), never from its type at a use.

### INTR-2 A data-reading intrinsic yields data
Intent: proposed
Code: conforms 2026-10-21

The result type of `@load`, `@read`, `@next`, `@open` and `@stdin` contains
no suspension and no function. If inference solves it to one, the build is
rejected and asks for an annotation. A file or stream never holds one (STRM-10).

### INTR-3 What `@save` or `@savej` writes, `@load` reads back equal
Intent: ruled 2026-10-22
Tests: spec-intr-3-1, spec-intr-3-2
Code: deviates (../runtime/issues/nexus-cli.md)

`@load` returns a value equal to the one written, or `Err` if the file does
not hold a value of the expected type. A file that is not a packet is read
as an argument file is, by its bytes and the expected type: unquoted text
is a value of a text type, and at `?T` for such a type the token `null` is
`Null`.

### INTR-4 `@schema`, `@typeof`, `@lang`, `@version` and `@compiled` are constants fixed at compile time
Intent: ruled 2026-12-07
Tests: spec-intr-4-1, spec-intr-4-2, spec-intr-4-3, spec-intr-4-4, spec-intr-4-5, spec-intr-4-6, spec-intr-4-7, spec-intr-4-8, spec-intr-4-9, spec-intr-4-10, spec-intr-4-11, spec-intr-4-12, spec-intr-4-13, spec-intr-4-14, spec-intr-4-15, spec-intr-4-16, spec-intr-4-17, spec-intr-4-18
Code: deviates (issues/values.md, @typeof of an inferred type)

None of them is a function, and none is computed when the program runs:
each is a string fixed when the program is compiled. `@schema e` and
`@typeof e` are fixed from the type of `e`, and `e` is never evaluated; a
binding whose every use is such an argument is never computed. A do-block
step `y <- e` still runs for its effect.

`@typeof` gives the morloc type as written in a signature, never a
language-native name. A generic type is a type: a variable nothing
determines is named `a`, `b`, ... in order of first appearance (`@typeof []`
is `[a]`). `@schema` gives the type's hint-free canonical schema text
(FMT-12), the same in every language and in the nexus; a function or
suspension is a closure, `t3sjaau1`, wherever it appears in the type, the
root included. A schema is always fully resolved: `@schema` of a term whose
type holds a variable nothing determines (`@schema []`, `@schema (\y -> y)`)
is a compile-time error naming the term, and so is `@schema` of a type
declared only by language forms, which has no language-independent wire
form. `@lang` gives the language of the pool where
its value is used, `"morloc"` outside any pool; a `let` bound to `@lang`
means `@lang` written at each use. `@version` is the compiler's version and
`@compiled` the time of compilation, each one value across the program.

### INTR-5 `@version`, `@compiled` and `@datafile` are fixed when the program is built
Intent: proposed
Tests: spec-intr-5-1
Code: deviates (issues/values.md)

`@version` and `@compiled` are constants of the compilation (INTR-4).
`@version` is the compiler's version. `@compiled` is the UTC time,
to the second (`YYYY-MM-DDTHH:MM:SSZ`), at which compilation started; every
pool and the nexus of one program hold the same value.
`@datafile p` is the installed location of data file `p`, or `p` unchanged
when the program is not installed.

### INTR-6 Whether `@lang` may expose the realization
Intent: open
Code: unaudited

`@lang` is the canonical identifier of the language that evaluates it
(`"morloc"` outside any pool), a constant fixed at compile time (INTR-4),
so a program's value can depend on which
implementation REAL picks. Either (a) allowed, and REAL's interchangeability
excludes `@lang`; or (b) `@lang` is restricted to positions that cannot reach
a result, such as logging.

### INTR-7 `@eq` and `@le` compare wire values
Intent: ruled 2026-10-18
Tests: spec-intr-7-1, spec-intr-7-2, spec-intr-7-3, spec-intr-7-4, spec-intr-7-5, spec-intr-7-6
Code: conforms 2026-11-03

`@eq a b :: Bool` and `@le a b :: Bool` take two values of one type and
compare them as DERIV-3 orders them, in whichever language or in the nexus.
The type must be known where the program is compiled, and its wire form may
hold no function, suspension, stream, file handle or table; otherwise the
use is a compile-time error.

### INTR-8 `@show` and `@hash` depend only on the wire value
Intent: proposed
Tests: spec-intr-8-1
Code: conforms 2026-12-07

A value gives the same `@show` text and the same `@hash` in every language,
whichever text of its type's schema (FMT-12) it was read or written with.

### INTR-9 An intrinsic given more arguments than it takes applies its result to the rest
Intent: proposed
Tests: spec-intr-9-1, spec-intr-9-2, spec-intr-9-3, spec-intr-9-4, spec-intr-9-5, spec-intr-9-6
Code: conforms 2026-11-04

`@i x1 ... xn y1 ... ym`, where `@i` takes n arguments, is
`(@i x1 ... xn) y1 ... ym`: it typechecks only where the intrinsic's
result is a function of the remaining arguments (APP-4), and is otherwise
a located type error.

### INTR-10 `@widen` converts to a type that holds every value of the source
Intent: ruled 2026-12-14
Tests: spec-intr-10-1, spec-intr-10-2, spec-intr-10-3, spec-intr-10-4, spec-intr-10-5, spec-intr-10-6, spec-intr-10-7, spec-intr-10-8, spec-intr-10-9, spec-intr-10-10, spec-intr-10-11, spec-intr-10-12, spec-intr-10-13, spec-intr-10-14, spec-intr-10-15, spec-intr-10-16, spec-intr-10-17
Code: deviates (issues/intrinsics.md)

`@widen x :: B`, with `x :: A`, holds when A and B, after aliases expand,
are one type except at leaf pairs (a, b), each one of: a an alphabet and b
an alphabet holding every symbol of a; a an alphabet and b `U8`; a a list
of an alphabet whose symbols are all below 0x80 and b `Str`; a `Str` and b
a list of `U8`, holding the string's UTF-8 bytes. Elsewhere the
two have one head and arity and their arguments pair up the same way. The
result holds the same bytes in the same places. B is fixed as SUM-2 fixes
a constructor's type; a use where it is not, where A and B are not so
related, or where either holds a function, suspension, stream, file
handle or table, is a compile-time error naming both types and the first
place they differ. Stored data widens at a read by WIRE-16's own table.

### INTR-11 `@narrow` converts to a type, failing on a byte it does not hold
Intent: ruled 2026-12-14
Tests: spec-intr-11-1, spec-intr-11-2, spec-intr-11-3, spec-intr-11-4, spec-intr-11-5, spec-intr-11-6, spec-intr-11-7, spec-intr-11-8, spec-intr-11-9, spec-intr-11-10, spec-intr-11-11, spec-intr-11-12, spec-intr-11-13, spec-intr-11-14
Code: deviates (issues/intrinsics.md)

`@narrow x :: Try Str B`, with `x :: A`, holds when A and B are related as
in INTR-10 with each leaf pair taken in either direction, but a list of
`U8` never to `Str`, a pair of
alphabets needing only a symbol in common, and with these leaf pairs
added: a `U8` and b an alphabet; a `Str` and b a list of an alphabet,
whose bytes are the string's UTF-8 bytes. It is `Ok` of the value holding
the same bytes in the same places when each byte is a symbol of the
alphabet it lands in, and otherwise `Err` naming the first byte that is
not, its place, and the target alphabet. B is fixed, and other uses are
errors, as for `@widen`.
