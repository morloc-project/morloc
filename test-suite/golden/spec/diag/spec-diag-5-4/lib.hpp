#pragma once
#include <functional>
#include <stdexcept>
#include <string>
#include <vector>
inline std::vector<std::string> odd(int n) { return {n > 5 ? std::string("a\xff", 2) : std::string("ok")}; }
inline int size(const std::vector<std::string>& xs) { return (int)xs.size(); }
inline std::function<int(int)> mk(int n) { return [n](int x) { return x + n; }; }
inline void tick(int) {}
inline int chk(int n) { if (n > 100) throw std::runtime_error("too big"); return n; }
inline int inc(int n) { return n + 1; }
inline int add(int a, int b) { return a + b; }
