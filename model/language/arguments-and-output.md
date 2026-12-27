# Arguments and output

Argument shapes, parsing, stdin, `@parse`, `@render`, output rendering. Prefix: CLI.

## Arguments

### CLI-1 An argument is read by its wire type
Intent: proposed
Tests: spec-cli-1-1
Code: deviates (../runtime/issues/nexus-cli.md)

A number, a `Bool` or a `Str` is its argv token, verbatim. Any other type is
inline JSON or a path to a file whose format (JSON or a morloc packet) is
detected from its bytes, not its name; a file that is neither is an error
naming the file. The shape follows the wire
form, not the type's name: a type that packs to `[(a, b)]` reads as one.

A `Str` read from a file or from standard input is the text itself, whatever
it opens with, less one trailing newline (LF or CRLF); an empty file is "".
A `?Str` is `Null` for the token `null`, the string a complete JSON string
writes, and otherwise the text as written, so the text "null" is written
`"null"`. This holds for a token, a file, each `@many` token, and each line
or cell of `@form list`.

A list takes a stream packet as well as a packet of the list, from a file or
from `-`. An `IStream` takes either packet from either place, and refuses a
file that is no packet, JSON included. Read from a pipe, a stream without a
final footer is refused (SLOT-29).

The rows of `@form list` are split by TAB or comma, decided by the first row;
spaces never separate cells. A leading byte order mark is dropped.

### CLI-2 Argument shape is one atom per docstring field
Intent: proposed
Code: deviates (issues/programs.md)

`@source inline|file`, `@form list|table|bytes|bytes-only|packet` and `@check.path`
each take one value, and the `@list.` forms do the same per element. No field
takes an OR chain, and `auto` cannot be written. A combination the wire type
does not allow is a build error at the docstring line that wrote it.
`@form bytes` and `@form bytes-only` read a file's bytes; with
`@source inline` they are a build error, since a byte list on the command
line is JSON (WIRE-12).

### CLI-3 At most one argument per command reads standard input
Intent: proposed
Tests: spec-cli-3-1
Code: deviates (issues/programs.md)

A second `-` in one run is a run-time error. An `@stdin` argument is a `Str`
or an alphabet sequence, the last positional, and at most one per command;
anything else is a build error. Its token names a file, and `-` or no token
names stdin: a `Str` is that path, and an alphabet sequence is the file's
symbols (CLI-22), never the token's.

### CLI-4 What `@default` is written in
Intent: open
Code: unaudited

The directive reference says `@default <json>`, but an unrolled `data`
argument takes a bare constructor (`@default dot`). Either (a) a default is
always the JSON of the value; or (b) a default is written as the argv token
the argument would accept.

Ruled 2026-12-05 under either reading: an integer in a default is written
in plain integer form, as in source (LIT-2); `1e2` and `2.0` at an integer
type are build errors (test default-integer-spelling).

## Tables

### CLI-13 `@form table` reads a headed table
Intent: ruled 2026-10-15
Tests: spec-cli-13-1, spec-cli-13-2
Code: conforms 2026-10-15

`@form table` applies to a `Table`, with or without declared columns, and to
a list of records whose fields are cells (CLI-17): `Str`, `Bool`, `Int`, the
sized numbers, `Real`, an enum, or an optional of one. An enum is not a
`Table` column. Any other type, tuples and `Map` included, is a build error,
and so is `@form table` on an option or on a field of an unrolled record:
an option's `@default` is JSON. The argument is a path or `-`, never an
inline value, and holds delimited text with a header row, Arrow IPC,
Parquet, or a morloc packet of the declared type. Input whose first byte
after a UTF-8 byte-order mark and ASCII space is `[` or `{` is JSON, and an
error. With `@source`, `@check.*`, `@list.*`, `@many` or `@parse` it is a
build error. The `@table.` directive names are reserved: any of them
is a build error.

### CLI-14 Header names bind columns by name
Intent: ruled 2026-10-15
Tests: spec-cli-14-1
Code: conforms 2026-10-15

For a list of records the header names the record's fields, in any order, and
each column binds to the field it names. A field whose type is optional may
have no column, and is then `Null` in every row (amended 2026-12-26). For a `Table` the
header contains every declared column; any other column is kept as `?Str`.
Names compare exactly. A missing, unexpected, duplicated, empty or
NUL-holding name is an error. Arrow IPC and Parquet columns bind by name
too, and their names follow the same rules. Into a list of records a
columnar value converts only between integer widths when it fits, from
`F32` to `Real`, and from a dictionary to its values; into a `Table` it
converts by the table's own rules, and an undeclared column keeps its type.

### CLI-15 The header decides the delimiter
Intent: ruled 2026-10-15
Tests: spec-cli-15-1
Code: conforms 2026-10-15

A leading UTF-8 byte-order mark is dropped; UTF-16 is an error. The first
record is split on TAB, then on comma, and the first split whose names meet
CLI-14 decides the delimiter of the whole input. A table with no declared
columns takes the first split with more than one name, and TAB otherwise.
A file's name is never consulted. This holds for every delimited table
read, with or without `@form table`. Under `@form table` a `Table`'s header
is checked before the command runs, from the first MiB of the file; a
longer header is an error.

### CLI-16 An empty cell is null
Intent: ruled 2026-10-15
Tests: spec-cli-16-1
Code: conforms 2026-10-15

An unquoted empty cell is null: absent for an optional field, an error for
any other. A quoted empty cell, `""`, is the empty `Str`, and an error for
any other type.

### CLI-17 How a cell spells a value
Intent: ruled 2026-10-15
Tests: spec-cli-17-1
Code: conforms 2026-10-15

`Bool` is `true` or `false` in any case. An integer is `-?[0-9]+`, in
range for its type, and an unsigned type takes no `-`; an `Int` in a list of
records has no bound, an `Int` column of a `Table` is 64 bits. A real is
`-?D+(.D+)?([eE][+-]?D+)?` or `nan`, `inf`, `-inf`; it reads as the nearest
value of its type, and a finite spelling that overflows is an error. An enum
is a constructor name. A `Str` is the cell's text verbatim, and holds no NUL.
Quoting changes no value except that `""` is not null. Nothing else is
accepted: no `+`, no surrounding space, no `NA`.

### CLI-18 Quoting and records
Intent: proposed
Tests: spec-cli-18-1
Code: conforms 2026-10-15

A cell that opens with `"` is quoted: it runs to a `"` not doubled, may hold
delimiters, line feeds and doubled quotes, and must end at a delimiter or
record end. A `"` later in an unquoted cell is a literal character. A record
ends at LF or CRLF; a CR elsewhere outside quotes is an error. Every line
ending ends a record and the last needs none, so a blank line is a record of
one empty cell; in a one-column table a trailing blank line is a null row
(ruled 2026-10-15). A record with a different number of cells from the header is
an error.

### CLI-19 A table result writes as headed text
Intent: ruled 2026-10-15
Tests: spec-cli-19-1
Code: conforms 2026-10-15

`-f csv` and `-f tsv` write a `Table` or a list of records as a header row
of names and one line per record, each ended by LF. Null is an empty cell,
the empty `Str` is `""`, and a cell or name holding TAB, comma, `"`, CR or
LF, or opening with `[` or `{`, is quoted with doubled quotes, whichever the
delimiter. `Bool` is `true`
or `false`; a real is the shortest text that reads back to it, or `nan`,
`inf`, `-inf`. What a command writes this way, an argument of the same type
reads back as an equal value under `@form table`, for a list of records and
for a `Table` whose undeclared columns are `Str`.

### CLI-20 A table read error names where it is
Intent: proposed
Code: deviates (../runtime/issues/tables-tensors.md)

A rejected table names the line (or row, for a columnar file), the column,
the cell and the type it is not, and is reported before the command runs.
A `Table` is read by the pool that holds it, so only its header is checked
before the command runs; a cell error reaches the caller through the pool's
failure (the deviation).

### CLI-23 A JSON argument error names where it is
Intent: proposed
Tests: spec-cli-23-1, spec-cli-23-2
Code: conforms 2026-12-12

A rejected JSON argument is reported before the command runs, and the
report names the command, the argument (a positional by its 1-based
position among positionals, an option by its flag) and the argument's
declared type. It names what was expected and the text found there. When
the text is the user's, written verbatim on the command line, in a file or
on stdin, it also names the path to the offending value from the
argument's root, in jq syntax, and shows that text with the value marked;
a file or stdin adds the line and column. Text the program generated from
the user's input is never shown as theirs: the report names the input it
came from, or omits the path. An internal failure while reading an
argument is not reported as a fault in the argument.

### CLI-24 The rows of `@form list` have no header
Intent: ruled 2026-12-26
Tests: spec-cli-24-1
Code: conforms 2026-12-27

Each line is a value, and a delimited row gives a record's fields, or a
tuple's elements, by position. A first delimited row whose cells are the
record's field names, each once and in any order, is refused as a header:
the names are compared without the spaces around them and without case. The
error names `@form table`, which reads columns by name. A value whose fields
hold those very names is written as a JSON line. A header that renames or
omits a column, or stands above rows of tuples, has no names to compare: it
is read as a row, and fails only where a cell does not fit its type.

### CLI-21 A byte list is one item
Intent: ruled 2026-12-07
Tests: spec-cli-21-1
Code: conforms 2026-12-08

A `[U8]` or `Vector n U8` is one item, like a `Str`. `@form list` and
`@many` take a list of them, `[[U8]]`, and on a byte list itself are build
errors. Every `@form list` line is a JSON value. `-f jsonl` writes a value
as `@form list` reads it: one line per element of a list, and a byte list
on one line. Which lines are written depends on the value's type alone: a
stream's value is the list of its elements, so a stream of `U8` is one
line whether it is written as it runs, viewed from a file or from stdin,
or sliced by a pattern.

## Output

### CLI-22 A token at an alphabet position is its symbols
Intent: ruled 2026-12-09
Tests: spec-cli-22-1
Code: conforms 2026-12-09

An argument of `@source` auto whose value, or `@many` element, is an
alphabet value or sequence (through one optional) is a symbol position.
Its argv token is read as text, each code point becoming one byte; it is
never a path or stdin, unless it selects one of the argument's `@parse`
formats (after `morloc:` it is again symbols). An option's value may begin
with `-`; a positional token spelled only by the command's short flags is
those flags, and needs a `--` before it. At an optional, `null` is null
unless the optional holds a sequence whose alphabet has all of `n`, `u` and
`l`. A symbol position takes no `@form`, its default is JSON, and `@many`
on an alphabet sequence itself is refused, as on a byte list (CLI-21); the
compiler and the nexus both refuse these.

A file an argument reads (`@source file` at an alphabet value or sequence,
`@stdin` or `@form bytes` at a sequence) holds the raw symbols, one trailing newline
dropped unless a newline is a symbol; a packet is read as a packet. A file
read by any other means (`@load`, a file packet) is read as its format
says. A `@form list` line at an alphabet element is text like a token: the
symbols, a trailing carriage return dropped unless it is a symbol, or a
JSON string when `"` is not a symbol; such lines are read only inline.

### CLI-5 A command writes its result to stdout in the `-f` form
Intent: proposed
Tests: spec-cli-5-1
Code: deviates (../runtime/issues/nexus-cli.md)

A `-f` form the result type cannot produce is an error, never an
approximation. In JSON, a top-level `()` or `Null` prints nothing unless
`--keep-null` is given; binary forms always write the value, and a `null`
inside a value is always written. `-f raw` writes a value as its bytes with
nothing added: a `Str` as its UTF-8 bytes, a list or `Vector n` of
fixed-width integers (`I8` to `U64`) as its elements' bytes back to back,
little-endian, and an alphabet sequence as its symbols (WIRE-14); an
absent optional writes nothing. It is an error at any other result type
and on a command that streams. Byte order is little-endian on every
platform morloc builds for; FMT-6 does not yet fix it
(../runtime/issues/value-encoding.md).

## Output actions

### CLI-6 An output action is a flag that applies a handler to the output
Intent: proposed
Code: conforms 2026-10-21

`--' @with -s/--name=f` and `--' @render -s/--name=f` each add a flag
`-s/--name[=PATH]` to the command. `f :: A -> B` with `A` unifying with what
the command writes to stdout. Given a `PATH`, the action writes its output
there instead of to stdout, and several actions given paths may run in one
run. `@with` keeps `B` typed, so it is written in the `-f` form (CLI-5).

### CLI-7 Which output reaches standard output
Intent: proposed
Code: conforms 2026-10-21

In order, the first that applies:

1. `--no-stdout`: nothing.
2. An action flag given without a path. Two such flags in one run are an
   error.
3. The `@default` action, unless `-f` was given or that action was given a
   path.
4. The command's own value, in the `-f` form; without `-f`, a value whose
   type carries `@mime` is its bytes (IFACE-19).

At most one action per command is `@default`; a second is a build error.

### CLI-8 A `@render` action writes its handler's bytes verbatim
Intent: proposed
Tests: spec-cli-8-1, spec-cli-8-2
Code: deviates model/runtime/issues/cli-directives.md (return type unchecked)

The handler returns `Str`, `Vector U8` or an alphabet sequence, or a list of
one of these, and its
bytes are written without quoting or escaping; a list's bytes are its
elements' bytes in order, with nothing between them. Under `@stream` the
handler applies to each batch and each result's bytes are written in batch
order, with nothing between batches, so a handler of any of these return
types streams. Any other return type is a build error at the directive.

### CLI-9 `-f` on a run whose stdout is a `@render` action
Intent: open
Code: unaudited

The code ignores `-f` when an action flag picks a `@render` action, which
CLI-5 forbids. Either (a) `@render` actions are exempt from `-f`; or (b)
`-f` together with a `@render` action flag is an error.

## Help

### CLI-10 An absent optional help field is left empty
Intent: ruled 2026-10-10
Tests: spec-cli-10-1
Code: conforms 2026-10-21

When a value help would show was not declared (a description, for one), its
slot is printed empty. Help never fills it with a different field, such as
a media type or a type name.

### CLI-11 The Return block of a command with output actions
Intent: ruled 2026-11-15
Tests: spec-cli-11-1
Code: conforms 2026-10-10

A command without actions prints `Return: T` and then its return
description lines; for a streaming command `T` is `[a]` (STRM-7). A command with actions prints `Return:` and then:

- `type:` what the command writes when no action writes stdout (CLI-7 case
  4); for a streaming command, the batch element type.
- `desc:` the return description, when there is one.
- `actions:` one row per action in declaration order: the flag, the type of
  its output (its media type when it has one), `(raw bytes)` for a
  `@render` action, and `default` for the `@default` action.

### CLI-12 `--json-help` carries every epilogue verbatim
Intent: ruled 2026-10-10
Tests: spec-cli-12-1
Code: deviates (issues/programs.md)

`program.epilogues` and each command's `epilogues` list that docstring's
`@epilogue` blocks in order, one string per block, its lines joined by
newlines and nothing trimmed. No blocks is `[]`.
