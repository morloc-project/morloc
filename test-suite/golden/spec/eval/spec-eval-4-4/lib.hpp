#pragma once
#include <stdexcept>
inline int chk(int n) { if (n < 1) throw std::runtime_error("bad"); return n; }
inline int add(int a, int b) { return a + b; }
