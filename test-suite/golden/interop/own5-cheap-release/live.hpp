#ifndef __OWN5_CHEAP_RELEASE_HPP__
#define __OWN5_CHEAP_RELEASE_HPP__

#include <atomic>
#include <cstdlib>
#include <new>
#include <vector>

// A payload from mkL holds 20000 + key ints. Each allocation of 64 KiB or
// more is counted while it is live, and every one mkL did not make is a copy.
constexpr std::size_t BIG_ALLOC = 64 * 1024;
constexpr int BASE = 20000;
inline std::atomic<long> g_live{0};
inline std::atomic<long> g_big{0};
inline std::atomic<long> g_built{0};

void* operator new(std::size_t n) {
    void* p = std::malloc(n + 16);
    if (!p) throw std::bad_alloc();
    *static_cast<std::size_t*>(p) = n;
    if (n >= BIG_ALLOC) {
        g_live.fetch_add(1);
        g_big.fetch_add(1);
    }
    return static_cast<char*>(p) + 16;
}
void operator delete(void* q) noexcept {
    if (!q) return;
    void* p = static_cast<char*>(q) - 16;
    if (*static_cast<std::size_t*>(p) >= BIG_ALLOC) g_live.fetch_sub(1);
    std::free(p);
}
void operator delete(void* q, std::size_t) noexcept { operator delete(q); }

inline std::vector<int> mkL(int key) {
    g_built.fetch_add(1);
    return std::vector<int>(BASE + key, key);
}

// The payloads live when it is called.
template <class T> int liveU(const T&) { return (int)g_live.load(); }

// 1000 times the payloads live when it is called, plus k.
inline int liveI(int k) { return 1000 * (int)g_live.load() + k; }

// 1000 times v, plus the payload copies made so far.
inline int copies(int v) { return 1000 * v + (int)(g_big.load() - g_built.load()); }

#endif
