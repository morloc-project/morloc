#pragma once
#include <cstdint>
#include <string>
#include <vector>
inline int64_t cppId(int64_t x) { return x; }
inline std::string cppText(int64_t n) { return n > 0 ? std::string("fine") : std::string("\xff\xfe"); }
inline double total(const std::vector<double>& v) { double s = 0; for (double x : v) s += x; return s; }
inline std::vector<double> raised(std::vector<double> v) { for (double& x : v) x += 1; return v; }
