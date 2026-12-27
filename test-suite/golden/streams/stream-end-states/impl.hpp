#pragma once
#include <vector>
inline int total(const std::vector<int>& xs) { int n = 0; for (int x : xs) n += x; return n; }
