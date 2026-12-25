# Sources

How a term's sources are chosen.

- **The cache key skips a sourced path that names no file.** [read,
  2026-12-05] Data/PoolHash.hs computePoolHashes hashes `filesUnder` each
  sourced path, which yields nothing for a path that is not a file or
  directory. That is the case for a C++ source named by a bare header name
  (`source Cpp from "foo"`, resolved on the header search path by Cpp.hs
  flagAndPath), so edits to such a header do not change the pool's cache
  key. The SRC-8 record (computeSourceHashes) now refuses such a path; the
  cache key needs the resolved path.
