#pragma once
#include <cstdint>
#include <vector>

inline std::vector<std::vector<uint8_t>> make_batch(int64_t n, int64_t len, int64_t k) {
    static const uint8_t sym[4] = {'A', 'C', 'G', 'T'};
    std::vector<std::vector<uint8_t>> xs(n);
    for (int64_t i = 0; i < n; i++) {
        xs[i].resize(len);
        uint8_t* p = xs[i].data();
        for (int64_t j = 0; j < len; j++) p[j] = sym[(i * 7 + j + k) & 3];
    }
    return xs;
}

template <typename T>
int64_t total(const std::vector<std::vector<T>>& xs) {
    int64_t t = 0;
    for (const auto& x : xs) t += static_cast<int64_t>(x.size());
    return t;
}
