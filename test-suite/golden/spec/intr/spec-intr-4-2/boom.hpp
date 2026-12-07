#pragma once
#include <cstdint>
#include <stdexcept>

inline int64_t boom_cpp(int64_t) {
    throw std::runtime_error("the argument of @schema or @typeof was evaluated");
}
