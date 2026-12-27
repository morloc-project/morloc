#pragma once
#include <vector>
#include <string>
#include <cstdio>
template <class F> std::vector<std::string> cmap_(F f, const std::vector<double>& xs) {
    std::vector<std::string> out;
    for (double x : xs) out.push_back(f(x));
    return out;
}
inline std::string cwrap(const std::string& s) { return "c(" + s + ")"; }
inline std::string cshow(double x) { char b[32]; snprintf(b, sizeof b, "cpp%g", x); return b; }
template <class F> double cfold(F f, double x, const std::vector<double>& ys) {
    for (double y : ys) x = f(x, y);
    return x;
}
inline double cadd(double x, double y) { return x + y; }
