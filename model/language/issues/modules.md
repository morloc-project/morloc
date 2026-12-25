# Modules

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
