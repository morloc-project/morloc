#pragma once
#include <tuple>
struct PairT { int a; int b; };
inline PairT packPair(const std::tuple<int, int>& t) { return {std::get<0>(t), std::get<1>(t)}; }
inline std::tuple<int, int> unpackPair(const PairT& p) { return {p.a, p.b}; }
inline int inc(int x) { return x + 2; }
inline int total(const PairT& p) { return p.a * 100 + p.b; }
template <class F> int call(F f, int x) { return f(x); }
