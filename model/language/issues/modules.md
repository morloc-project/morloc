# Modules

- **A file declaring two unrelated modules builds.** [reproduced,
  2026-11-25] Gap in module-names.md: no item says what a file holding
  `module main (foo)` and `module myinstances (bar)`, neither importing the
  other, means. `morloc make foo.loc` builds it and ignores the second
  module. test-suite/integration/suites/errors/multi-rooted-dag expects a
  refusal (it used to reach an internal compiler-bug path), so it fails
  until this is ruled.
- **A class imported under an alias is accepted and then absent.**
  [reproduced, 2026-12-16] Gap in module-names.md: no item covers
  per-name aliases (`import m (x as y)`). `import .sub (Tally as Count)`
  parses, but `Count a => ...` in the importer is refused ("The class
  'Count' is not declared or imported"), and exporting `Count` is refused
  ("does not export ... [Count]"). Term aliases work. Either the alias is
  honoured or the import is refused; accepting it silently is not an
  option. `morloc list` already prints instances, classes and methods
  under the root's names (LIST-11), so it needs no change when this is
  fixed.
