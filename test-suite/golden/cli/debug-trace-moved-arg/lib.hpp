#pragma once
#include <vector>
#include <tuple>
#include <stdexcept>
inline int boom(const std::tuple<std::vector<int>, int>& t) {
    throw std::runtime_error("boom size=" + std::to_string(std::get<0>(t).size()));
}
