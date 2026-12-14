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
- **Transport packet builders accept a null schema.** [read, 2026-12-07]
  The file writers (@save, `-f voidstar`, cache persist) refuse a null
  schema through packet_ffi `root_text`, but the transport builders
  (`build_schema_metadata`, packet_ffi.rs ~177, and its callers) write no
  schema entry for one. Whether any caller legitimately passes null is
  unchecked; FMT-12 says nothing about a packet without a schema.
- [speculative, 2026-12-06] The compiler has no size cap on a type's
  schema: alias doubling (`T(n+1) = (Tn, Tn)`) makes the text exponential
  in source size, and `schemaGraph` allocates per tree node before any
  check runs, so such a program can exhaust memory at `morloc make`.
  FMT-13 limits depth, not length. Not reproduced.

## Plans (recorded, not scheduled)

- **A schema graph with resolved back-references.** The runtime holds a
  parsed schema as a tree in which a list or optional declaration is moved
  into its element at parse (`close_declared_containers`), so that every
  element is a walk root; this is why the nested-list element above has no
  schema on its own, and why a closed tree is up to about twice as deep as
  its text. Plan: hold a schema as an index-based graph whose
  back-references are resolved to their targets at parse; any node is then
  a walk root and nothing is unrolled. Languages read it through accessors.
  The Rust `Schema` is owned, cloned data used across four binders, so
  this is a refactor of every walker.
- **A read-only parsed schema table built at `morloc make`.** Every pool
  parses its compiled schema table at first use, and the nexus parses the
  manifest's. Plan: write the parsed table once at build time as a file
  every process of the program maps read-only, instead of parsing per
  process or sharing it through shared memory.
- **Hints out of type identity.** A `<hint>` is part of a schema node's
  label, so the hinted graph of one type can be larger than its hint-free
  graph, and a pool's table carries a (hinted, hint-free) pair per entry
  (FMT-12). Plan: a schema is its shape alone, and each pool keeps a
  per-pool table of native forms keyed by shape node.
