#pragma once
#include <vector>
inline int total(const std::vector<int>& xs) {
    int s = 0;
    for (int x : xs) s += x;
    return s;
}
inline int plus(const std::vector<int>& xs, int y) { return total(xs) + y; }
