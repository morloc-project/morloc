#pragma once
#include <cstdint>
#include <vector>

enum class Color : int32_t { Red = 0, Green = 1, Blue = -1 };

inline Color pick(int64_t i) {
    return i == 0 ? Color::Red : i == 1 ? Color::Green : Color::Blue;
}

inline int64_t count(const std::vector<Color>& cs) {
    int64_t n = 0;
    for (Color c : cs) n += c == Color::Blue;
    return n;
}
