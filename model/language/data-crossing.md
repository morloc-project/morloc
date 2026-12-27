# Data crossing

How each type's values cross between languages: wire form, round trip, copying and sharing. Prefix: WIRE.

### WIRE-1 A value crosses between languages unchanged
Intent: proposed
Tests: spec-wire-1-1, spec-wire-1-2
Code: conforms 2026-10-21

A value of a serializable type that crosses from one language to another
arrives equal to the value sent, and crossing back returns the original. The
transport (inline, shared memory or temp file) and its thresholds never
change the value delivered.

### WIRE-2 `Int` arrives as the receiving language's default integer
Intent: proposed
Code: conforms 2026-10-21

`[[Int]]_L` is NUM-1's. A program that needs one width everywhere uses a
fixed-width type.

### WIRE-3 An `Int` that does not fit the receiving language fails the crossing
Intent: proposed
Code: deviates (../runtime/issues/value-encoding.md)

The crossing fails, naming the value and the receiving language; it never
wraps or truncates (NUM-4).

### WIRE-4 A Python `Vector n Int` is a numpy array of dtype object
Intent: ruled 2026-10-07
Code: conforms 2026-10-21

`Int` is unbounded in Python, so its vectors keep Python integers. A vector
of a fixed-width element type gets the matching native dtype: `I64` is
`int64`.

### WIRE-5 A suspension crosses as a callable of no arguments, never as its result
Intent: ruled 2026-09-12
Code: conforms 2026-10-21

`<E> T` crossing between languages is a closure that runs its computation in
its home language each time it is forced. It is never run by the crossing and
never serialized under `T`'s schema (see `EFF`).

### WIRE-6 A function crosses as a closure over its home language
Intent: proposed
Code: conforms 2026-10-21

A function value passed to another language is called there as a native
callable; each call runs the function in the language where it was built
(see `EFF`).

### WIRE-7 A float crosses bit for bit, NaN payloads included
Intent: ruled 2026-10-14
Code: deviates (../runtime/issues/value-encoding.md: Python and R `F32` scalars)

An `F32` or `F64` value, alone or in a vector, arrives with the bits it was
sent with when the receiving type has the same width, signalling NaNs
included. A crossing between widths converts to the nearest value (NUM-4).

### WIRE-8 A `Bool` byte is not validated on read
Intent: ruled 2026-10-14
Code: deviates (../runtime/issues/value-encoding.md)

Writers write only 0 or 1. A reader may meet another byte only in corrupt
data, and pays nothing to detect it: the value it reads is defined, but
language-specific (C++ and Rust read it as false), never undefined
behaviour.

Why: a check on every `Bool` costs every program; corrupt data is caught by
checks made for it, not by a coincidental `Bool`.

### WIRE-9 A float in JSON is the shortest text that reads back as the same value
Intent: ruled 2026-10-15
Tests: spec-wire-9-1
Code: conforms 2026-10-15

A finite `F64` or `F32` is written in JSON with the fewest significant
digits that read back as the same value of its type, laid out as C's
`%.15g` (`%.7g` for `F32`) lays out digits: a normal `F64` that layout
already wrote exactly is written as before. An `F32` is read from its
decimal text with one rounding, never through an `F64`, and a decimal
beyond the range of its type is an error, not an infinity. How a
non-finite float is written is open (IFACE-9).

Why: `%.15g` and `%.7g` lost digits, so no JSON interface round tripped,
and `F64::MAX` was written as a number above it.

### WIRE-10 An enum tag read from outside the program names a constructor
Intent: proposed
Tests: spec-wire-10-1
Code: deviates (../runtime/issues/value-encoding.md)

A value read from a file, a buffer or another process's packet is refused
when one of its enum tags is past its type's constructors, with an error
naming the tag and the constructors, whichever language reads it and
wherever the enum sits (alone, in a list, record, optional or nested
list). Unlike a `Bool` byte (WIRE-8), such a tag has no value in any
language: R drops it, and a Rust or C++ enum with it is undefined. Only
values that hold an enum pay for the check.

### WIRE-11 JSON reads back without the writer's directives
Intent: ruled 2026-12-07
Tests: spec-wire-11-1
Code: conforms 2026-12-08

Given the schema, a morloc program reads JSON written by any morloc
program without knowledge of the other program's docstring directives.
Where a type has more than one JSON form, every reader accepts every form
at every position the type occurs; a directive chooses only what a writer
writes, and `@savej` and every writer in a pool write the default form. A
table's JSON is read against its declared columns (TAB). `@render` output
is not morloc data: it is a rewrite of a value into another form, and
nothing reads it back.

### WIRE-12 A byte list is an integer list or a base64 string in JSON
Intent: ruled 2026-12-07
Tests: spec-wire-12-1
Code: conforms 2026-12-08

At a `[U8]` or `Vector n U8` (wire `au1`, `a:<n>u1`), a JSON reader accepts
a list of integers 0 to 255, or an RFC 4648 base64 string in the standard
or the URL-safe alphabet, padded or not. Whitespace, characters of both
alphabets in one string, incomplete or excess padding, and nonzero unused
bits are errors. JSON escapes are decoded before the base64, and a
`Vector n U8` must decode to n bytes. The default writer writes the
integer list. Base64 is written in the standard alphabet with padding, and
binary table cells are written so.

### WIRE-13 `@encoding base64` makes JSON writers write a byte list as base64
Intent: ruled 2026-12-07
Tests: spec-wire-13-1, spec-wire-13-2
Code: conforms 2026-12-08

`@encoding base64` makes every JSON writer of a command, on every
interface, write a byte list as a base64 string (WIRE-12) where it reaches:
the value of a return whose docstring or type alias (DOC-3) carries it,
through an optional or an effect; each element of a stream whose return
carries it; and a record field whose docstring or type alias carries it,
wherever the record occurs in what a command writes, at every depth. A byte
list it does not reach, including an element of a list returned under it,
is written as the integer list. The JSON Schema of the command's output
says which form each byte list takes. It is a build error where it reaches
a value that is not a byte list, when written in an argument's or a
function's docstring, on a constructor or on any declaration but a type
alias, and with a value other than `base64`; an argument whose alias
carries it ignores it. A command whose argument is read by `@parse` writes
as it does without one. An action (`@with`) writes as its handler's return
says, on a fresh run, on a saved output and with `@parse`. It never changes
reading. It is independent of `@mime` (IFACE-19): `@mime` decides whether a
value is delivered as bytes, and `@encoding` decides the JSON form of a
byte list whenever one is written as JSON.

### WIRE-14 An alphabet sequence is one JSON string
Intent: ruled 2026-12-07
Tests: spec-wire-14-1
Code: conforms 2026-12-09

At a list of an alphabet type, JSON is one string, the byte b written as
the character U+00b; a single value is a one-character string. A reader
refuses a character above U+00FF, one that is not a symbol, a constructor
name, a JSON array, and a string of the wrong length for a `Vector n`.
`-f raw` writes a sequence as its bytes.

### WIRE-15 An alphabet byte from outside the program is a symbol
Intent: ruled 2026-12-07
Tests: spec-wire-15-1
Code: conforms 2026-12-08

A byte read at an alphabet from outside the program (JSON, argv, a file, a
packet, an IFile read), or written from a native form that can hold a
non-member, is refused unless it is a symbol, with an error naming the
byte. A value one pool writes in shared memory for another is not checked
again.

### WIRE-16 Stored alphabet and Str data reads as a byte list or text
Intent: ruled 2026-12-20
Tests: spec-wire-16-1
Code: conforms 2026-12-21

Where a program reads morloc data that carries a schema (a packet or stream
file given as an argument, `@load`, `@open` of an `IFile` or `IStream`, a
handle passed between pools, a stream on stdin), the stored type may differ
from the type read at leaf pairs (stored, read), each one of: an alphabet
and `U8`; a list of an alphabet whose symbols are all below 0x80 and `Str`;
`Str` and a list of `U8` with no fixed length. Elsewhere the two are one
type, as FMT-12 compares them. No other pair widens: not one alphabet to
another, an enum to `U8`, a byte list to `Str`, nor a `Str` to a `Vector n
U8`. The bytes are checked as stored: each byte of an alphabet is a symbol
(WIRE-15) and a `Str` is UTF-8 (FMT-10), whatever type reads it. A pairing
that needs two different leaves at one position of a recursive type is
refused. A handle is a reference, so a handle a command returns still names
the stored file. Writing is exact: an `@append`, a concatenation and an
`OStream` handle take only the file's own type (FMT-12), and a command
writes its value under its own declared type. JSON and argv text read
under the type read (WIRE-12), so a byte list there is base64 or integers,
never alphabet text.

### WIRE-17 A record's names: only an optional field may be left out
Intent: ruled 2026-12-26
Tests: spec-wire-17-1
Code: conforms 2026-12-26

Where a record is read from a form that names its fields (a JSON object from
any interface, a file or `@load`; a table header, CLI-14; a dict or a named
list a sourced function returns), every name given is a field of the record
and is given once. A field whose type is optional may be left out, and is then
`Null`. Any other field left out, any unknown name and any repeated name is an
error. In an unrolled argument a field left out takes its `@default` first.
The rule holds at every depth, and for a record in a `@default`.

A form that lists its fields in order gives every field. A `Table` keeps
undeclared columns (CLI-14).

Why: a misspelled optional field would otherwise be read as a missing one, and
its value lost without a word.
