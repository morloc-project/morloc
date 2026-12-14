#ifndef __OWN_CHAR_HPP__
#define __OWN_CHAR_HPP__

#include <atomic>
#include <functional>
#include <cstdlib>
#include <new>
#include <tuple>
#include <vector>

// A payload from mkL holds 20000 + key ints; every allocation of 64 KiB or
// more that mkL did not make is a copy of one.
constexpr std::size_t BIG_ALLOC = 64 * 1024;
constexpr int BASE = 20000;
inline std::atomic<long> g_big_allocs{0};
inline std::atomic<long> g_built{0};

void* operator new(std::size_t n) {
    if (n >= BIG_ALLOC) g_big_allocs.fetch_add(1, std::memory_order_relaxed);
    if (void* p = std::malloc(n ? n : 1)) return p;
    throw std::bad_alloc();
}
void operator delete(void* p) noexcept { std::free(p); }
void operator delete(void* p, std::size_t) noexcept { std::free(p); }

inline std::vector<int> mkL(int key) {
    g_built.fetch_add(1, std::memory_order_relaxed);
    return std::vector<int>(BASE + key, key);
}

inline const std::vector<int>& escape(const std::vector<int>& v) {
    asm volatile("" : : "r"(v.data()) : "memory");
    return v;
}

inline int keyL(const std::vector<int>& v) { return (int)escape(v).size() - BASE; }
inline int keyV(std::vector<int> v) { return (int)escape(v).size() - BASE; }

struct Pair { int a; std::vector<int> b; };
inline Pair mkPair(int key) { return Pair{key, mkL(key)}; }
inline int keyP(const Pair& p) { return 1000 * p.a + keyL(p.b); }

inline int two(const std::tuple<std::vector<int>, std::vector<int>>& t) {
    return 10 * keyL(std::get<0>(t)) + keyL(std::get<1>(t));
}

inline int three(const std::tuple<std::vector<int>, std::vector<int>, std::vector<int>>& t) {
    return 100 * keyL(std::get<0>(t)) + 10 * keyL(std::get<1>(t)) + keyL(std::get<2>(t));
}

inline int keyLs(const std::vector<std::vector<int>>& xs) {
    int k = 0;
    for (const auto& x : xs) k = 10 * k + keyL(x);
    return k;
}

inline int add2(const std::vector<int>& a, int k) { return 100 * keyL(a) + k; }

template <class T> int keepAny(T t) { T u = std::move(t); (void)u; return 1; }

inline int applyF(std::function<int(int)> f, int x) { return f(x); }

// The value it is given, then the payload copies made so far.
inline std::tuple<int, int> census(int v) {
    return std::make_tuple(v, (int)(g_big_allocs.load() - g_built.load()));
}

#endif
