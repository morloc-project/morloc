#pragma once
#include <iostream>
#include <stdexcept>

inline int roll(int n) {
    std::cerr << "ran" << std::endl;
    if (n > 100) throw std::runtime_error("bad roll");
    return n + 100;
}
