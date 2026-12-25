#pragma once
#include <cstdint>
#include <string>
#include <type_traits>
#include <vector>

namespace gen15 = mlc::types::local::main;

std::vector<gen15::Dna> complement_dna(const std::vector<gen15::Dna>& xs) {
    std::vector<gen15::Dna> out;
    out.reserve(xs.size());
    for (gen15::Dna x : xs) {
        if (x == gen15::dna::A) out.push_back(gen15::dna::T);
        else if (x == gen15::dna::T) out.push_back(gen15::dna::A);
        else if (x == gen15::dna::C) out.push_back(gen15::dna::G);
        else out.push_back(gen15::dna::C);
    }
    return out;
}

std::vector<gen15::New> flip_new(const std::vector<gen15::New>& xs) {
    std::vector<gen15::New> out;
    for (gen15::New x : xs) out.push_back(x == gen15::new_::X ? gen15::new_::Y : gen15::new_::X);
    return out;
}

bool same_type(int64_t) {
    return std::is_same_v<gen15::Dna, uint8_t> && std::is_same_v<gen15::New, uint8_t>;
}

int64_t first_bad_dna(const std::string& s) {
    return static_cast<int64_t>(gen15::dna::first_bad(reinterpret_cast<const uint8_t*>(s.data()), s.size()));
}
