# Listing

Open questions around `morloc list` (executable/List.hs,
library/Morloc/Listing.hs) and the docstrings it prints.

- **A docstring block reaches across a plain comment.** [read,
  2026-12-14] DOC-1 says nothing on it. In stdlib root/main.loc, `--'
  Optionals`, a `--------------` comment line, then `--' The value inside
  an optional` all attached to `require`, whose LIST-12 description became
  "Optionals". Lexer `extractDocstrings` collects `--'` lines across plain
  comments. The stdlib line is now a plain comment; it was the only such case in stdlib and
  biolib. Needs a ruling: does a plain comment end a docstring block?
