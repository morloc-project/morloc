# Binary formats (FMT)

The binary formats processes exchange and write to disk: packets, shared
memory, voidstar values and stream files. The docs' Build Architecture
chapter describes them in full; these items are the rules a test can check.

### FMT-1 A packet is a 32-byte header, `offset` bytes of metadata, `length` bytes of payload
Status: draft
Magic 0x0707f86d at offset 0; plain/version/flavor reserved 0; mode u16 at
10, whose bit 0 asks on a request, and answers on a reply, that the
connection be kept for the next call, and whose bit 1, on a header-only
reply, says the callee let a kept connection go without running the
request it carried (NET-7), the other bits reserved 0;
command at 12 (type byte first); offset u32 at 20; length u64 at 24.
Integers are little-endian.

### FMT-2 Packet types: 0 data, 1 call, 2 ping, 3 stream, 4 footer
Status: draft
Call: entrypoint at 13, mid u32 at 16, payload = argument data packets
concatenated. Data: source 13, format 14, compression 15, encryption 16,
status 17, generation u16 at 18 (little-endian; the SHM-13 generation of a
reference's block, 0 for inline data). Sources: 0 inline, 1 file, 2
shared-memory reference. Formats: 0 JSON, 2 text, 3 data (the file holds a
whole data packet), 4 voidstar (inline, by reference, or a file holding the
value's flat form), 5 Arrow. Format 1 is reserved (FMT-11).

### FMT-3 Metadata blocks are `mmh`, kind u8, size u32, body
Status: draft
Region zero-padded to a multiple of 32. Kinds 1 schema, 3 volume index,
4 frame index, 5 subpacket index, 6 stream diag, 7 final footer, 8 footer
status, 9 program file (empty body: the file a file-reference packet names
was written by this program, its cache or a value one pool hands another,
so a reader takes it as a value the program built, PANIC-14), 10 a program
file mark taken off an argument of a call packet read from a file (FMT-10;
readers skip it). (2 xxhash: defined, unused.)

### FMT-4 A relative pointer is volume index (bits 62-48) and offset (47-0); -1 is null
Status: implemented
Checked by: roundtrip_vol_idx_and_offset, relnull_is_sentinel, the_primary_volume_is_never_volume_zero, every_header_constant_matches_its_rust_value, small_values_decode_as_vol0, an_unrebased_offset_does_not_resolve
Volume 0 is never mapped; in a self-contained buffer, volume 0 offsets are
relative to the buffer start.

### FMT-5 Volume and block headers
Status: draft
Volume: magic 0xFECA0DF0 (stored last), name[128], index i32, size u64,
poison u64 (SHM-6), lock, cursor, next_index u32 and grow_lock (SHM-12),
kind u32 and committed u64 (SHM-18); padded to 16. Block: magic 0x0CB10DF0,
refcount u32 (0 free, all ones tearing down), size in bits 0-47 and
generation in bits 48-63 of a u64 (SHM-13); a merged header is all zero;
data 16-aligned, sizes multiples of 16.

### FMT-6 Voidstar slot layout per schema code
Status: draft
Tests: group_result_has_the_fmt6_layout, golden view-pattern-group-layout, a_unit_field_writes_nothing_past_its_record, every_sizer_covers_its_writer
See docs table. `z` (unit) is 0 bytes: nothing is written or read for it.
`s`/`a` 16 bytes {count, relptr}; `j` {limbs, word|relptr};
`?` relptr; `v` tag byte, 7 zero bytes, relptr to arm tuple; `t` C-struct
rules aligned to max field; `m` same with alignment 8 (an open question);
numeric array data 64-byte aligned.

### FMT-7 Schema counts and name lengths are base-64, low digit first
Status: implemented
Checked by: test_parse_long_record_key, test_parse_long_recursive_name, test_enum_at_the_count_boundary, test_malformed_count_is_rejected, a_wide_tuple_parses
Digits 0-9a-zA-Z+/; >= 64 written `=` <low digit> <rest>. Name lengths are
BYTES.

### FMT-8 A stream file is head, data batches, footer, 8-byte tail
Status: implemented
Checked by: stream_tail_roundtrip, stream_tail_magic_is_reversed_packet_magic, stream_tail_rejects_wrong_magic, stream_file_roundtrip_with_footer, final_footer_packet_carries_all_blocks_including_status, repair_keeps_every_complete_sub_packet_and_marks_the_footer_repaired
Tail = footer length u32 LE + bytes 07 07 f8 6d. Footer holds subpacket
index, final marker, status (0 closed, 1 paused, 2 failed, 3 repaired by
`morloc-nexus file --repair`; SLOT-28).

### FMT-9 A stream handle's schema names what its file stores
Status: draft
Tests: golden spec-strm-1-1
`F`, `O` or `I`, then a count (FMT-7) and that many bytes: the canonical,
closed schema of the file's contents, `a` for `IFile a` and `[a]` for
`IStream a` and `OStream a`. Every point that makes a handle from a path or
a slot compares it with what the file or slot holds (STRM-1): a read handle
takes a stored type that widens to its own (WIRE-16), a write handle only
its own. A process decodes a read handle's elements under the type it
reads the handle at, with the stored leaves (FMT-12), so a fixed length is
checked on each element read (DIM-3). A process that has read a handle at
one type refuses to read it at a type with other fixed lengths. A type that
holds itself through a handle has no closed form and is refused at build.

### FMT-10 A Str is valid UTF-8 on the wire, and no output form drops one
Status: implemented
Checked by: the_first_invalid_byte_is_found, a_recovered_ifile_of_the_stage_output_is_the_programs_own, a_str_that_is_not_text_fails_every_read_of_a_file, a_str_column_that_is_not_text_is_refused, raw_output_writes_a_str_that_is_not_text_byte_for_byte, a_debug_build_checks_the_text_of_its_own_raw_output_unless_the_check_is_off, a_stdout_sub_packet_is_materialized_as_the_programs_own_value, a_debug_build_checks_the_text_of_its_own_stdout_unless_the_check_is_off, a_stage_file_is_the_programs_own_only_where_the_nexus_puts_it, bytes_are_trusted_by_the_descriptor_they_were_read_from_never_by_their_name, a_call_packet_read_from_a_file_passes_every_argument_as_outside_data, a_call_argument_that_runs_past_the_packet_is_refused, a_call_read_from_a_file_refuses_shared_memory_and_spills_inline_values, golden:spec-base-4-1, golden:stdout-raw-bodies, golden:stdout-raw-producers

A `Str` body is valid UTF-8 text (BASE-5). A binding whose language can
hold other bytes (C++ `std::string`, an R string built from raw bytes or
marked as bytes, Python `bytes` given for a `Str`) checks each body as it
encodes it, and an R string marked latin1 (read as CP1252, as R reads it),
or native in a locale that is neither UTF-8 nor ASCII, is translated to
UTF-8. A failure names the language and the byte
position. A body read from outside (a file, standard input, a packet) is checked as it is decoded, slice and element reads
included, and every Arrow column holding text is checked as a table is
imported. An output form never prints a body it cannot carry as empty: raw
output writes the bytes, and JSON output fails, naming the byte position.
`MORLOC_UTF8_CHECK=off`, or a program built with `--unsafe-skip-utf8-check`,
turns off the check of the bodies the program builds, never that of data
read from outside; a process reads the setting once. The output the stage
of a multi-output run saves is a value the program built, and each replay
reads it as one, a stream or a value, whether the pools or the nexus read
it. That is decided from where the file is, never from what it holds, and
only by the nexus of a replay child, which takes the last input of the
hidden replay command (not a user interface) as the program's own when it
is `stream.pkt` or `value.pkt` in a `morloc-stage-XXXXXX` directory of the
nexus's temporary directory, the directory owned by the user and closed to
everyone else, the file regular, not a link, with one link, owned by the
user and writable by no one else. The nexus opens it without following a
link and keeps it open, and trusts only that inode, in that process and
the streams it opens for its pools; the origin of bytes is that of the
descriptor they were read from, never of a name looked up again. Every
other file, one where a stage saves its output or named by a packet marked
as the program's included, read as a command argument, from stdin, by a
call packet or by the daemon, is data from outside. A call packet read
from a file (call-packet mode) has every argument read as data from
outside: the nexus writes each inline argument to a new file of its own
and passes it by name, which a pool reads as data from outside, takes the
program-file mark off each file argument, and refuses an argument in
shared memory or one that runs past the packet. Another
process of the same user is outside this guarantee. The program's own
values skip only the text, fixed-length and enum checks; every relptr and
extent check still runs, and in a debug build a stage file that fails a
check is a defect (PANIC-14). The frames of a run's
own output streams are values the program built (DIM-3). Raw output
writes their bodies without scanning them, except in a debug build, which
checks them as DIM-3 checks the program's values and which the setting
also turns off; every path to them checked each body where it was made:
C++ in its leaf writer and, for a container standing for a `Str`, after
writing its bytes, in the in-place and the copy paths alike; Python in its
write pass, in place and as a copy; R in its size pass, which runs before
every write of a value (in place, as a copy, and into a new block for a
call or a crossing), and as each element of a character vector is placed
in place; and a body read from outside as it was decoded. A Rust `String`
is text by its own invariant: a sourced function that breaks it (with
`from_utf8_unchecked`) is undefined behaviour in Rust, outside morloc's
checks. JSON output of a body that is not text fails without naming it as
read from outside.

### FMT-12 A type has one canonical schema text
Status: deviation

A schema means the infinite tree it unfolds to. Two schema texts are one
type exactly when their unfoldings are equal; binder names and where a
cycle is cut do not count. The canonical text of a type depends only on
that tree:

- Minimal: the text is printed from the smallest equivalent graph (nodes
  merged when their labels, keys and ordered children are equal, `<hint>`
  prefixes included). Printing walks it depth first from the root; a node
  already open on the current path is written as a back-reference `^`, and
  a node is declared with `&` exactly where some back-reference names it.
  Nothing is unrolled; a node not on a cycle is written in full wherever it
  occurs.
- Binders are numbered: the n-th distinct node declared, counting in the
  order the walk first declares them from 1, is named by the decimal digits
  of n (`&11a^11`). A node declared again in a sibling subtree keeps its
  number.
- A closure's argument and result schemas are each canonical on their own.
- The hint-free canonical text of a type is the canonical text of its
  tree with every `<hint>` dropped.
- A `<hint>` names the native type a pool reads the node as. Deviation:
  a C++ hint of a templated form keeps its unfilled template
  (compiler/issues/codegen-limits.md).

Only the compiler writes schema text, with one exception below, and it
writes only canonical text, for every schema a program uses (a stream's element `a` and its stored
`[a]` both). The runtime parses schema text once, where it enters: a
pool's compiled table at first use, or a file or packet header when read.
Everywhere else it passes the parsed schema. A pool's table gives each
schema as a pair, its hinted text for the pool and its hint-free text, and
the parsed schema keeps the hint-free text. The runtime writes only text it
was given, byte for byte: that hint-free text, or the header of a file it
read; it never composes, rewrites or canonicalizes a schema, with one
exception: a `morloc-nexus view --pattern` packet of a part of the input's
type (an element, a field, a group) is written by the nexus with the
runtime's one canonical writer, which is held to the compiler's corpus
(`schema-canonical.tsv`) by test. A pattern result that means the input's
type (a slice of a list) is written with the input's text. A schema a
user gives on the command line (`--schema`) must mean the input's type, and
the output keeps the input's header. Every comparison of two schemas (FMT-9,
STRM-1, NOM-7) compares the parsed schemas by the types they mean, never
their text. A value's hash (`@hash`, INTR-8, and a cache key) is
computed from the type its schema means, so it is the same under every
text of that type. Where a reader takes data, an array with no fixed length
matches one of any length, and a stored leaf may widen as WIRE-16 says. A
read that widens decodes under the landing schema: the read type with each
widened leaf replaced by the stored one, so lengths are checked as read and
symbols and text as stored. Everything a file holds means the type its
header names, so a writer that adds to a file (an append, a
concatenation) takes only data whose type is the header's, array lengths
included. A value appended to a file whose header means the value's type
keeps the file's header.

A command's writer schema (WIRE-13) is the one other text the runtime
parses: the hint-free canonical text of what the command writes, with a
`<base64>` hint on each byte list a JSON writer writes as base64. The
manifest reader refuses one that means another type than the value's
schema or that holds any other hint. It is read only by JSON writers and
the output's JSON Schema, which honor its hints and no other schema's, and
it is never compared, written or used to read data.

### FMT-13 A schema nests at most 128 levels
Status: implemented
Checked by: a_text_deeper_than_a_parse_reads_is_refused, test_nesting_depth_is_capped, every_refused_corpus_text_is_refused, every_walker_survives_the_deepest_closed_tree, golden:schema-depth-limit

Depth is counted as the parser counts it: each node, binder, hint and a
handle's stored schema adds a level. The compiler refuses, at the source of
the type, any type whose canonical text, or the canonical text of any part
of it rendered alone, is deeper. The runtime refuses deeper input text when
it parses it. There is no limit on a schema's length.

### FMT-14 An alphabet's schema text lists its symbols in ascending byte order
Status: implemented
Checked by: an_alphabet_schema_holds_its_symbols, an_alphabet_schema_is_canonical_or_refused, an_alphabet_array_has_the_layout_of_a_byte_array, an_alphabet_keeps_its_symbols_across_the_c_schema, an_alphabet_is_written_as_its_sorted_symbols

An alphabet is `A<count><symbols>`, 1 to 256 symbols, strictly ascending,
each of `[0-9A-Za-z]` written as itself and every other byte as `%` and two
uppercase hex digits; any other spelling is refused. A value is its
symbol's byte, and a list of them has the layout of a byte list.

### FMT-15 A packet of status 4 is a failed conversion between languages
Status: implemented
Checked by: a_conversion_failure_packet_is_a_failure_that_says_so, a_noted_conversion_failure_replaces_the_reply, a_producers_failed_conversion_is_noted_by_its_reader, golden:spec-fail-7-9, golden:spec-fail-7-16, golden:spec-fail-7-17, golden:spec-fail-7-18, golden:spec-fail-7-20, golden:spec-fail-7-21, a_failed_conversion_is_left_for_the_caller_when_its_text_cannot_be_written

Its payload is the failure's text. Only a reply has this status, never an
argument. A pool that reads one raises a failure that no `@try` catches
(FAIL-7) and replies with the same status. A pool in which a conversion failed
while it served a request replies with it whatever the request's code did with
the error. The thread that serves the request notes the failure, and a helper
thread of the runtime hands its note over (WPOOL-3). On a thread or in a
process that user code started, no request is known, so the failure is counted
for the whole pool process, in a word it shares with the processes user code
forks from it. Another request the same process serves at that time then
reports the failure too, as for a dead peer (LIFE-5). The arguments that a
debug build packs to record them are not noted.

A stream producer in which a conversion failed marks its channel, which then
takes no more batches, and a reader that reaches the mark notes the failure as
its own; a reader that stopped earlier does not learn of it (SLOT-35). A remote
job leaves its failed reply where the caller reads the result, in a file made
before the call runs. A cache stores no value computed while a conversion
failed; on a thread user code started, which cannot tell its own failures from
others, it stores none once any conversion has failed in the process.

### FMT-11 A data packet in format 1 is refused, naming MessagePack
Status: implemented
Checked by: a_msgpack_packet_is_refused_by_name

Format 1 once meant MessagePack. Every reader of a packet header refuses a
data packet in it with an error that says MessagePack packets are no longer
supported, so a packet written by an older build fails clearly instead of
being read as something else.
