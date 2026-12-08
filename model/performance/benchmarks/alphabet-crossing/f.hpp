#pragma once
#include <vector>
#include <cstdint>
template <class T> std::vector<T> mk(int64_t n, T x) { return std::vector<T>((size_t)n, x); }
template <class T> int64_t len(const std::vector<T>& xs) { return (int64_t)xs.size(); }
