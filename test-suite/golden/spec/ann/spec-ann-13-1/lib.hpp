#pragma once
#include <iostream>
#include <vector>
inline int total(const std::vector<int>& xs) {
    std::cerr << "compute" << std::endl;
    int n = 0;
    for (int x : xs) n += x;
    return n;
}
