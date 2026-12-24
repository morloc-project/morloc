#pragma once
#include <functional>
#include <stdexcept>
inline std::function<int(int)> mk(int n) {
    if (n < 1) throw std::runtime_error("mk");
    return [n](int x) { return x + n; };
}
inline int add(int a, int b) { return a + b; }
