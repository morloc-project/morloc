# Modules

- **A file declaring two unrelated modules builds.** [reproduced,
  2026-11-25] Gap in module-names.md: no item says what a file holding
  `module main (foo)` and `module myinstances (bar)`, neither importing the
  other, means. `morloc make foo.loc` builds it and ignores the second
  module. test-suite/integration/suites/errors/multi-rooted-dag expects a
  refusal (it used to reach an internal compiler-bug path), so it fails
  until this is ruled.
