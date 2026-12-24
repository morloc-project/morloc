#pragma once
#include <cstdint>
#include <memory>
#include <optional>
#include <vector>

struct Held {
    std::shared_ptr<const std::vector<double>> xs;
    std::shared_ptr<const std::vector<double>> o;
    int64_t n;
};

struct Outer {
    std::shared_ptr<const Held> h;
    int64_t k;
};

inline Held mk_held(int64_t n) {
    auto xs = std::make_shared<const std::vector<double>>(std::vector<double>{double(n), 0.5});
    return Held{xs, xs, n};
}
inline Outer mk_outer(int64_t n) { return Outer{std::make_shared<const Held>(mk_held(n)), n}; }
inline double total(const std::vector<double>& xs) {
    double t = 0;
    for (double x : xs) t += x;
    return t;
}
inline std::vector<double> grown(std::vector<double> xs) {
    xs.push_back(1);
    return xs;
}
inline std::vector<int> both(const Held& a, const Held& b) {
    return {int((*a.xs)[0]), int(a.n), int((*b.xs)[0]), int(b.n), a.xs == b.xs};
}
inline std::vector<int> both_outer(const Outer& a, const Outer& b) { return both(*a.h, *b.h); }
inline double opt_total(const std::optional<std::vector<double>>& xs) { return xs ? total(*xs) : 0; }
