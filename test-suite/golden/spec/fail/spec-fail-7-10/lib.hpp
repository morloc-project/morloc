#pragma once
#include <cstdint>
#include <cstdio>
inline int p_pack(int n) { return n; }
inline int p_unpack(int n) { return n; }
inline int64_t cppId(int64_t n) { return n; }
inline int64_t two(int64_t a, int64_t b) { return a + b; }
inline int64_t three(int64_t n) { return n; }
inline int64_t note(int64_t n) { fprintf(stderr, "note: %d\n", (int)n); return n; }
