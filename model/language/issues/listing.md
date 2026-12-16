# Listing

Open questions around `morloc list` (executable/List.hs,
library/Morloc/Listing.hs) and the docstrings it prints.

- **A docstring block reaches across a plain comment.** [read,
  2026-12-14] DOC-1 says nothing on it. In stdlib root/main.loc, `--'
  Optionals`, a `--------------` comment line, then `--' The value inside
  an optional` all attached to `require`, whose LIST-12 description became
  "Optionals". Lexer `extractDocstrings` collects `--'` lines across plain
  comments. The stdlib line is now a plain comment (uncommitted in
  stdlib/root, 2026-12-16); it was the only such case in stdlib and
  biolib. Needs a ruling: does a plain comment end a docstring block?
- **A stale std-library `bio` record in this environment.** [reproduced,
  2026-12-16] /opt/morloc-state/fdb/std.bio.module was written by
  0.115.0, lists `bio` as its own dependency, and its source uses old
  syntax (`readFasta Cpp :: ...`, io/main.loc:15), so a full `morloc list`
  reports it unparseable and exits 1 (LIST-19, as intended). `morloc list
  bio` selects it and notes biolib's `bio/bio` on standard error. Likely a
  leftover install, not a code bug; reinstall or uninstall it to check.
