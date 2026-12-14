#pragma once
#include <cstdint>
#include <vector>

inline std::vector<uint8_t> rev(const std::vector<uint8_t>& xs) {
    return std::vector<uint8_t>(xs.rbegin(), xs.rend());
}
