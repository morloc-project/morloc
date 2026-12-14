#pragma once
#include <cstdint>
#include <vector>

struct blob_t {
    std::vector<uint8_t> packed;
    std::vector<uint8_t> plain;
};

inline std::vector<uint8_t> same(const std::vector<uint8_t>& xs) {
    return xs;
}

inline blob_t blob(const std::vector<uint8_t>& xs) {
    return blob_t{xs, xs};
}
