#pragma once
#include <functional>
#include <stdexcept>
#include <thread>
#include <vector>
struct P { int n; };
inline P p_pack(int n) { return P{n}; }
inline int p_unpack(const P& p) {
    if (p.n < 1) throw std::runtime_error("cannot send");
    return p.n;
}
inline P mk(int n) { return P{n}; }
inline int value(const P& p) { return p.n; }
inline int attempt(std::function<int(int)> f, int x) {
    try { return f(x); } catch (...) { return -1; }
}
inline std::vector<int> on_thread(std::function<int(int)> f, const std::vector<int>& xs) {
    std::vector<int> out(xs.size());
    std::vector<std::thread> threads;
    for (size_t i = 0; i < xs.size(); i++) {
        threads.emplace_back([&, i] {
            try { out[i] = f(xs[i]); } catch (const std::exception&) { out[i] = -1; }
        });
    }
    for (auto& t : threads) t.join();
    return out;
}
