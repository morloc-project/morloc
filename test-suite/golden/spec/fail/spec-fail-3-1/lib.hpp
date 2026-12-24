#pragma once
#include <cstdint>
#include <iostream>
#include <stdexcept>

inline int64_t roll(int64_t x) { return x; }
inline int64_t neg(int64_t x) { return -x; }
inline int64_t add(int64_t x, int64_t y) { return x + y; }
inline int64_t work(int64_t x) {
  std::cerr << "work\n";
  return x;
}
inline int64_t boom(int64_t) { throw std::runtime_error("native"); }
inline void touch(int64_t) {}
