#pragma once
#include <cstdint>
#include <iostream>
#include <stdexcept>
#include <tuple>

inline int64_t boom(int64_t) { throw std::runtime_error("native"); }
inline int64_t add(int64_t x, int64_t y) { return x + y; }
inline int64_t total(const std::tuple<int64_t, int64_t>& p) {
  return std::get<0>(p) + std::get<1>(p);
}
inline int64_t note(const std::tuple<int64_t, int64_t>& p) {
  std::cerr << "noted\n";
  return std::get<1>(p);
}
