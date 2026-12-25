#pragma once
#include <functional>
#include <stdexcept>
struct P { int n; };
inline P p_pack(int n) { return P{n}; }
inline int p_unpack(const P& p) {
    if (p.n < 1) throw std::runtime_error("cannot send");
    return p.n;
}
inline P big(int n) { return P{n}; }
inline int cppId(const P& p) {
    if (p.n == 1) throw std::runtime_error("one");
    return p.n;
}
inline int attempt(std::function<int(int)> f, int x) {
    try { return f(x); } catch (...) { return -1; }
}
