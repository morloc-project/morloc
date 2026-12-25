#pragma once
#include <cstdint>
#include <functional>
#include <vector>
struct Wide { int64_t n; };
inline int id32(int n) { return n; }
inline int64_t id64(int64_t n) { return n; }
inline int64_t half(int64_t n) { return n / 2; }
inline Wide mk_wide(int64_t n) { return Wide{n}; }
inline uint64_t id_unsigned(uint64_t n) { return n; }
inline double small(double x) { return x; }
inline void produce(int64_t n, std::function<void(std::vector<int64_t>)> sink) {
    for (int64_t i = 0; i < n; i++) sink(std::vector<int64_t>{i});
}
inline int join32(int acc, const std::vector<int64_t>& xs) { return acc + int(xs.size()); }
inline int plus32(int a, int b) { return a + b; }
