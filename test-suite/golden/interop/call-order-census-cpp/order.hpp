#ifndef __CALL_ORDER_CENSUS_HPP__
#define __CALL_ORDER_CENSUS_HPP__

#include <atomic>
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

inline int add3(int a, int b, int c) { return a + b + c; }

inline int add2(int a, int b) { return a + b; }

inline int sumT(int a, std::tuple<std::vector<int>, int> t, int c, int d) {
    return a + std::get<1>(t) + c + d + (int)escape(std::get<0>(t)).size() * 0;
}

template <class F>
inline int app3(F f, int a, int b, int c) { return f(a, b, c); }

// x itself, so the value does not depend on the order of the parts (EVAL-2).
inline int seen(int x) { return x; }

inline int seen4(int a, int b, int c, int d) { return 1000 * b + a + c + d; }

inline int plusKey(int a, std::vector<int> v) { return a + (int)escape(v).size() - BASE; }

// The value it is given, then the payload copies made so far.
inline std::tuple<int, int> census(int v) {
    return std::make_tuple(v, (int)(g_big_allocs.load() - g_built.load()));
}

#endif
