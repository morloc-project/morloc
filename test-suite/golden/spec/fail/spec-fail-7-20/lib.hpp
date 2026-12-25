#pragma once
#include <stdexcept>
struct P { int n; };
inline P p_pack(int n) { return P{n}; }
inline int p_unpack(const P& p) { return p.n; }
inline int check(const P& p) {
    if (p.n == 1) throw std::runtime_error("one");
    return p.n;
}
inline int add(int a, int b) { return a + b; }
