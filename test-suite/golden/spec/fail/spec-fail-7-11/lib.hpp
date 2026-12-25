#pragma once
#include <cstdint>
struct P { int n; };
inline P p_pack(int n) { return P{n}; }
inline int p_unpack(const P& p) { return p.n; }
inline int valP(const P& p) { return p.n; }
inline int64_t cppId(int64_t x) { return x; }
inline int valQ(const P& p) { return p.n; }
