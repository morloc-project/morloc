#pragma once
#include <functional>
#include <vector>
template <class F> std::vector<int> c_mapi(F f, const std::vector<int>& xs) {
    std::vector<int> out;
    for (int x : xs) out.push_back(f(x));
    return out;
}
inline double addr(double x, double y) { return x + y; }
inline int applyAll(const std::vector<std::function<double(double)>>& fs, int x) {
    double s = 0;
    for (auto& f : fs) s += f(x);
    return static_cast<int>(s);
}
