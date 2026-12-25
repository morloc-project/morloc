#pragma once
#include <cstdint>
#include <vector>
// a native int narrower than the values Python makes
inline int cppId(int n) { return n; }
inline int roll(int n) { return n; }
inline int cadd(int a, int b) { return a + b; }
inline int total(const std::vector<int>& xs) { int s = 0; for (int x : xs) s += x; return s; }
