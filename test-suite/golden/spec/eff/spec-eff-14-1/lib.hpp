#pragma once
#include <functional>
#include <iostream>
#include <stdexcept>

inline int roll(int n) {
    std::cerr << "ran" << std::endl;
    if (n > 100) throw std::runtime_error("bad roll");
    return n + 100;
}

inline int withS(const std::function<int()>& s, int n) { return s() + n; }

inline int look(int n) {
    std::cerr << "look" << std::endl;
    return n;
}
