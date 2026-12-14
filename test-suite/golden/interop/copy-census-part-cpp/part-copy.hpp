#ifndef __PART_COPY_HPP__
#define __PART_COPY_HPP__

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

struct Pair { std::vector<int> b; std::vector<int> c; };
inline Pair mkPair(int key) { return Pair{mkL(key), mkL(key + 1)}; }
inline int keyP(const Pair& p) { return 10 * keyL(p.b) + keyL(p.c); }

inline int add2(const std::vector<int>& a, int k) { return 100 * keyL(a) + k; }

template <class T> int held(const std::tuple<T, int>& t) { return std::get<1>(t); }

inline int keepGive(Pair p) { Pair q = std::move(p); escape(q.b); escape(q.c); return 1; }

// The value it is given, then the payload copies made so far.
inline std::tuple<int, int> census(int v) {
    return std::make_tuple(v, (int)(g_big_allocs.load() - g_built.load()));
}

#endif
