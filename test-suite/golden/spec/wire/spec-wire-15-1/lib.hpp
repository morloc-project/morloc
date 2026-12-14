#pragma once
#include <vector>

template <class T>
std::vector<T> corrupt(std::vector<T> xs) {
    if (!xs.empty()) xs[0] = static_cast<T>(88);
    return xs;
}
