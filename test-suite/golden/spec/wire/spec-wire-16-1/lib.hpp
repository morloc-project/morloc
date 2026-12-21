#pragma once
#include <cstdint>
#include <string>
#include <vector>

int bytes_sum(const std::vector<uint8_t>& xs) {
    int s = 0;
    for (uint8_t x : xs) s += x;
    return s;
}

int text_len(const std::string& s) {
    return static_cast<int>(s.size());
}
