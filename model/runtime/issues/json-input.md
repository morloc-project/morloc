# JSON input errors

- **Unknown record keys: two loaders disagree.** [read] Spec gap in
  model/language/data-crossing.md, which says nothing about a JSON object
  key the record does not have. `LoadWalk` (morloc-runtime/src/json.rs,
  the `SerialType::Map` arm) skips it; `load_record_fields_from_json`
  (the `@unroll` bundle loader, same file) rejects it. Under skipping, a
  misspelled key is named only when a field is then missing (CLI-23
  reports `missing field 'ages' (the key 'agse' is not a field)`); an
  extra key beside a complete record passes silently. Needs a ruling.

- **`render_schema_type` prints `Sint32` as `Int`.** [read]
  morloc-nexus/src/schemas.rs `render_node`; the morloc type is `I32`
  (`Int` is the arbitrary-precision integer, serial type `Int`). Shows in
  `-hhh` record field types.

- **How found text is shown is unspecified.** [read] Spec gap in CLI-23
  (model/language/arguments-and-output.md), which says the report names
  "the text found there" but not how: quoting, clipping of long text,
  escaping of control characters, or whether a whole argument or its
  first token is described. The runtime quotes, clips to 40 characters
  with the full length, and escapes (morloc-runtime-types/src/shown.rs);
  needs a ruling to make that the contract.

- **Excerpt caret misaligned under wide characters.** [read]
  morloc-runtime/src/json_locate.rs `excerpt` counts columns in chars, so
  under a line holding CJK or emoji (two terminal cells each) the `^`
  marks sit left of the offending value. CLI-23 asks for the value to be
  marked.

- **`expected one of ...` lists every constructor.** [read]
  json_locate.rs `describe` joins all keys of an `Enum` or `Variant`, so a
  type with hundreds of constructors prints them all in one message line.
