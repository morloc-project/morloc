#pragma once
#include <fstream>
#include <string>
#include <vector>
inline std::vector<int> rd(const std::string& path) {
    std::ifstream h(path);
    std::vector<int> xs;
    for (int x; h >> x;) xs.push_back(x);
    return xs;
}
inline int both(const std::vector<int>& a, const std::vector<int>& b) { return (int)(a.size() + b.size()); }
