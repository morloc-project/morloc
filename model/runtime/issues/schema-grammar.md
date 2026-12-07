# Schema grammar

The schema alphabet is written by the Haskell emitter (Serial.hs,
SchemaText.hs) and parsed by the Rust runtime (morloc-runtime-types
schema.rs), which writes no schema text of its own. Canonical text is
checked by the compiler's unit tests (SchemaHintTests.hs) over the shared
corpus schema-canonical.tsv; the runtime's canonical_tests and
tests/schema_corpus.rs check that each corpus text parses to the type of
its canonical text.

- [read, 2026-12-06] A list element that refers back to a declaration
  above the list (the kids of `&11m24kidsa^111vj` hold `^11`) has no
  schema on its own: its back-reference is unbound. parse_schema moves
  every list or optional declaration whose element refers to it into the
  element, so a root
  list's element is always closed; a reader that takes the element of a
  list nested in a record has only the full walk to resolve against. No
  reader is known to do that [speculative].
- [read, 2026-12-06] Violates INTR-4: `@schema` returns the pool's
  concrete, hinted text, so one type answers differently by pool language.
- **Transport packet builders accept a null schema.** [read, 2026-12-07]
  The file writers (@save, `-f voidstar`, cache persist) refuse a null
  schema through packet_ffi `root_text`, but the transport builders
  (`build_schema_metadata`, packet_ffi.rs ~177, and its callers) write no
  schema entry for one. Whether any caller legitimately passes null is
  unchecked; FMT-12 says nothing about a packet without a schema.
