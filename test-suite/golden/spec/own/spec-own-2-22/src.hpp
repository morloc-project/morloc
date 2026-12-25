#pragma once
#include <cstdint>
#include <string>
#include <tuple>
#include <vector>
#include "mlc/types/local/main.hpp"

inline const void*& cpp_made_ptr() {
    static const void* p = nullptr;
    return p;
}

inline std::string cpp_text(const std::string& s, int reps) {
    std::string t;
    for (int i = 0; i < reps; i++) t += s;
    cpp_made_ptr() = t.data();
    return t;
}

inline std::vector<mlc::types::local::main::Dna> cpp_seq(const std::string& s, int reps) {
    std::vector<mlc::types::local::main::Dna> v(s.size() * reps);
    for (size_t i = 0; i < v.size(); i++) v[i] = static_cast<uint8_t>(s[i % s.size()]);
    cpp_made_ptr() = v.data();
    return v;
}

template <typename T>
bool cpp_made(const std::vector<T>& xs) { return cpp_made_ptr() == static_cast<const void*>(xs.data()); }

template <typename T>
int64_t cpp_size(const std::vector<T>& xs) { return static_cast<int64_t>(xs.size()); }

inline std::vector<uint8_t> cpp_bytes(const std::string& s, int reps) {
    std::vector<uint8_t> v(s.size() * reps);
    for (size_t i = 0; i < v.size(); i++) v[i] = static_cast<uint8_t>(s[i % s.size()]);
    cpp_made_ptr() = v.data();
    return v;
}

inline std::tuple<int, std::vector<mlc::types::local::main::Dna>> cpp_pair(const std::string& s, int reps) {
    return {reps, cpp_seq(s, reps)};
}

template <typename T>
bool cpp_made_pair(const std::tuple<int, std::vector<T>>& p) { return cpp_made(std::get<1>(p)); }
