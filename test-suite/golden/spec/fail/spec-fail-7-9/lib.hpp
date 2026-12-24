#pragma once
#include <stdexcept>
struct P { int n; };
inline P p_pack(int n) { return P{n}; }
inline int p_unpack(const P& p) { if (p.n < 1) throw std::runtime_error("cpp cannot send"); return p.n; }
inline P mk(int n) { return P{n}; }
inline int val(const P& p) { return p.n; }
inline int add(int a, int b) { return a + b; }
