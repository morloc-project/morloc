#pragma once
#include <stdexcept>
#include <tuple>
#include <vector>
inline int roll(int n) { return n + 100; }
inline int boom(int n) { if (n < 1) throw std::runtime_error("boom"); return n; }
inline int add(int a, int b) { return a + b; }
inline int total(const std::tuple<int, int>& p) { return std::get<0>(p) + std::get<1>(p); }
inline int sumL(const std::vector<int>& xs) { int s = 0; for (int x : xs) s += x; return s; }
struct P { int n; };
inline P p_pack(int n) { return P{n}; }
inline int p_unpack(const P& p) { if (p.n < 1) throw std::runtime_error("cannot send"); return p.n; }
inline P mkP(int n) { return P{n}; }
inline int valP(const P& p) { return p.n; }
