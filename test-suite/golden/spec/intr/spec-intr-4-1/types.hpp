#pragma once
#include <cstdint>
#include <string>
#include <vector>

struct pt_t {
    std::string name;
    double x;
    std::vector<int64_t> ys;
};

struct tree_t {
    int64_t value;
    std::vector<tree_t> children;
};

inline pt_t pt_id(const pt_t& p) { return p; }
inline tree_t tree_id(const tree_t& t) { return t; }

template <typename T> T same(const T& x) { return x; }
