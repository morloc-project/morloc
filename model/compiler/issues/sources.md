# Sources

How a term's sources are chosen.

- **A script's local modules imported by name are not its own.** [read,
  2026-11-20] SRC-9 says a script's own modules are the modules of no
  package. shadowImportedSources (Frontend/Treeify.hs ~83-87) counts, for a
  script, only the root module and modules whose name starts with `.`, so
  a module with no package imported by a plain name does not shadow an
  imported source of the same term, and the two stay ambiguous. Reproduce
  with a script importing a package-less sibling module by name; confirm
  how such a module resolves before fixing.
- **The cache key skips a sourced path that names no file.** [read,
  2026-12-05] Data/PoolHash.hs computePoolHashes hashes `filesUnder` each
  sourced path, which yields nothing for a path that is not a file or
  directory. That is the case for a C++ source named by a bare header name
  (`source Cpp from "foo"`, resolved on the header search path by Cpp.hs
  flagAndPath), so edits to such a header do not change the pool's cache
  key. The SRC-8 record (computeSourceHashes) now refuses such a path; the
  cache key needs the resolved path.
