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
