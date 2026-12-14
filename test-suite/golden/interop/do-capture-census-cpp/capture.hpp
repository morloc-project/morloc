#ifndef __CAPTURE_HPP__
#define __CAPTURE_HPP__

#include <atomic>
#include <cstdlib>
#include <functional>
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

inline int keyL(const std::vector<int>& v) {
    asm volatile("" : : "r"(v.data()) : "memory");
    return (int)v.size() - BASE;
}

inline int applyR(const std::function<int(int)>& f, int x) { return f(x); }

// keep stores a thunk past the call that gives it; runKept runs it later.
inline std::function<int()>& kept() {
    static std::function<int()> k;
    return k;
}
inline int keep(std::function<int()> t) {
    kept() = std::move(t);
    return 0;
}
inline int runKept(int x) { return kept()() + x; }

// The value it is given, then the payload copies made so far.
inline std::tuple<int, int> census(int v) {
    return std::make_tuple(v, (int)(g_big_allocs.load() - g_built.load()));
}

#endif
