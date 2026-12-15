#ifndef __SPEC_INTR_11_12_HPP__
#define __SPEC_INTR_11_12_HPP__

#include <cstdint>
#include <optional>
#include <tuple>
#include <vector>

inline std::vector<uint8_t> cpp_seq(int64_t n, bool bad) {
    std::vector<uint8_t> v(static_cast<size_t>(n), static_cast<uint8_t>('A'));
    if (bad) v.back() = static_cast<uint8_t>('N');
    return v;
}

inline std::optional<std::vector<uint8_t>> cpp_opt(int64_t n, bool bad) { return cpp_seq(n, bad); }

inline std::vector<std::tuple<int, uint8_t>> cpp_pairs(int64_t n, bool bad) {
    std::vector<std::tuple<int, uint8_t>> v;
    v.reserve(static_cast<size_t>(n));
    for (int64_t i = 0; i < n; i++) v.emplace_back(static_cast<int>(i), static_cast<uint8_t>('C'));
    if (bad) std::get<1>(v.back()) = static_cast<uint8_t>('N');
    return v;
}

inline int64_t cpp_size(const std::vector<uint8_t>& v) { return static_cast<int64_t>(v.size()); }

#endif
