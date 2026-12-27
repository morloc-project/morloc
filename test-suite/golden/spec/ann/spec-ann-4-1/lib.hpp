#pragma once
#include <cstdint>
#include <iostream>
#include <vector>

inline std::vector<int64_t> cppseq(int64_t n) {
    std::cerr << "computed cpp" << std::endl;
    std::vector<int64_t> xs;
    for (int64_t i = 0; i < n; i++) xs.push_back(i);
    return xs;
}
