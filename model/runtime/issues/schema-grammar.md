# Schema grammar

The schema alphabet is written by the Haskell emitter (Serial.hs,
SchemaText.hs) and parsed by the Rust runtime (morloc-runtime-types
schema.rs); the round trip is checked by
morloc-runtime-types/tests/schema_corpus.rs and canonical text by the
canonical_tests in schema.rs.

- [read, 2026-12-06] A list element that refers back to a declaration
  above the list (the kids of `&11m24kidsa^111vj` hold `^11`) has no
  schema on its own: rendering it is an error ("refers back ... outside
  any declaration of it"). parse_schema moves every list or optional
  declaration whose element refers to it into the element, so a root
  list's element is always closed; a reader that takes the element of a
  list nested in a record has only the full walk to resolve against. No
  reader is known to do that [speculative].
- [read, 2026-12-06] Violates INTR-4: `@schema` returns the pool's
  concrete, hinted text, so one type answers differently by pool language.
- [read, 2026-12-06] Violates FMT-12 and FMT-13 (both written for the
  runtime that only copies text; the runtime still renders): a closed part
  rendered alone can be deeper than its root and hits the compiler's pure
  `error` (Serial.hs serialAstToSchemaWith; Nexus altArmFieldSchemas,
  validateGroup, Common.hs schemaText); C++ pool.cpp and rustmorloc
  with_schema_str abort when schema_to_string returns NULL; the runtime
  refuses canonical text over 1 MiB, which the compiler does not check.
  Removed by the schema-object refactor
  (/work/plans/haskell-audit-2026-11-30/a4a-schema-objects-design.md).

- [read, 2026-12-07] Violates FMT-12: the nexus accepts a stream on stdin
  whose header holds language hints (morloc-nexus stdio_server.rs
  `check_incoming_schema` ~557 parses it with `parse_schema` and compares
  text), while the same bytes opened from a file as an IStream are
  refused as written by an older build (`SchemaRoot::read_header`).
  Schema-object step 4.
- [read, 2026-12-07] Violates FMT-12 (a file's contents all mean the type
  in its header): the nexus stdout stream compares a second open's schema
  with the first by `schema_strings_compatible` (morloc-nexus
  stdio_server.rs `write_logical_packet` ~761), so a second open as `ai4`
  can write lists of any length under a header the first wrote as `a:3i4`.
  Concat and @append compare with `schemas_equivalent`; this path should
  too. Schema-object step 4.
