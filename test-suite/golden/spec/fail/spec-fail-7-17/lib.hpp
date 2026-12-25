#pragma once
#include <stdexcept>
struct P { int n; mutable bool spent = false; };
inline P p_pack(int n) { return P{n}; }
inline int p_unpack(const P& p) {
    if (p.spent) throw std::runtime_error("cannot send");
    return p.n;
}
inline P mk(int n) { return P{n}; }
inline int bad(const P& p) {
    if (p.n < 1) { p.spent = true; throw std::runtime_error("bad"); }
    return p.n;
}
