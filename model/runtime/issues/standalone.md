# Standalone executables

- **`mul_add` is about three times slower than under `make`.** [measured
  2026-12-24 on one Zen 3 laptop: 9.3 ns a call against 2.9 ns] Gap beside
  SOLO-15 and SOLO-16. Rust code for baseline x86_64 calls the C library's
  `fma`. glibc's uses the processor's instruction where there is one; musl's
  computes the result in software. Results are equal. The other functions
  measured (exp, ln, pow, sin, atan2, tanh, fmod, cbrt) are as fast or nearly.
  Fix option: an `fma` beside the SOLO-15 routines that checks the processor.
- **Rust code cannot be built for a newer processor level.** [read
  2026-12-24] Gap beside SOLO-16, for `make` and `compile`. C++ pools take
  `cpp:flags=-march=...`; Rust has no such parameter, so loops that nobody
  wrote for AVX2 stay at the baseline. An option such as x86-64-v3 was left
  out of the first `compile` for its costs: Rust's standard library stays at
  the baseline; build scripts pass the setting on to C code unevenly; C code
  may then fuse multiplications and additions, which changes last digits, so
  the level would belong in the cache key (SOLO-13); and a program must refuse
  an older processor with an error before any new instruction runs.
- **A crash in the C library's own routines shows no caller.** [read
  2026-12-24] Gap beside SOLO-7, which says so. musl is built without unwind
  tables, so a fault in `memset` or `strlen` ends the trace there. The
  message still names the morloc function that was running.
