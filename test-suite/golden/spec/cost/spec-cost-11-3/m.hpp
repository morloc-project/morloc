#pragma once
#include <cstdint>
#include <stdexcept>
inline uint8_t narrow(int x) {
    if (x < 0 || x > 255) throw std::runtime_error("does not fit");
    return static_cast<uint8_t>(x);
}
inline int less(int a, int b) { return a - b; }
