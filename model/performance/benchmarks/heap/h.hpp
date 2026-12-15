#pragma once
#include <chrono>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <memory>
#include <string>
#include <sys/resource.h>
#include <vector>

namespace heapbench {
inline long status_kib(const char* key) {
    std::ifstream f("/proc/self/status");
    std::string line;
    size_t k = std::strlen(key);
    while (std::getline(f, line))
        if (line.compare(0, k, key) == 0) return std::stol(line.substr(k));
    return -1;
}
inline long minflt() {
    rusage u;
    getrusage(RUSAGE_SELF, &u);
    return u.ru_minflt;
}
inline std::string report(int64_t label, double ms, long flt) {
    char buf[160];
    std::snprintf(buf, sizeof buf, "%lld %.3f %ld %ld %ld", (long long)label, ms, flt,
                  status_kib("VmRSS:"), status_kib("VmHWM:"));
    return buf;
}
using clk = std::chrono::steady_clock;
inline double since(clk::time_point t0) {
    return std::chrono::duration<double, std::milli>(clk::now() - t0).count();
}
}

inline std::vector<int64_t> cpp_gen(int64_t k) {
    std::vector<int64_t> v(k);
    for (int64_t i = 0; i < k; i++) v[i] = i;
    return v;
}

inline int64_t cpp_len(const std::vector<int64_t>& xs) { return (int64_t)xs.size(); }

inline std::string cpp_stats(int64_t n) { return heapbench::report(n, 0, heapbench::minflt()); }

inline std::string cpp_grow(int64_t mib) {
    auto t0 = heapbench::clk::now();
    long f0 = heapbench::minflt();
    std::string chunk(4096, 'A');
    std::string s;
    for (int64_t i = 0; i < mib * 256; i++) s += chunk;
    int64_t n = (int64_t)s.size();
    std::string().swap(s);
    return heapbench::report(n, heapbench::since(t0), heapbench::minflt() - f0);
}

inline std::string cpp_churn(int64_t kib, int64_t reps) {
    auto t0 = heapbench::clk::now();
    long f0 = heapbench::minflt();
    int64_t acc = 0;
    for (int64_t r = 0; r < reps; r++) {
        std::unique_ptr<uint8_t[]> v(new uint8_t[kib * 1024]);
        std::memset(v.get(), (int)r, kib * 1024);
        acc += v[kib * 512];
    }
    return heapbench::report(acc, heapbench::since(t0), heapbench::minflt() - f0);
}

inline int64_t cpp_peak(int64_t mib) {
    std::vector<std::vector<uint8_t>> keep;
    for (int64_t i = 0; i < mib; i++) {
        keep.emplace_back(1 << 20, (uint8_t)i);
        new uint8_t[64];
    }
    int64_t n = 0;
    for (auto& v : keep) n += v[0];
    return n;
}

inline std::string cpp_mixed(int64_t kib, int64_t reps) {
    auto t0 = heapbench::clk::now();
    long f0 = heapbench::minflt();
    uint64_t seed = 1;
    int64_t acc = 0;
    for (int64_t r = 0; r < reps; r++) {
        std::vector<std::unique_ptr<uint8_t[]>> bufs;
        std::vector<size_t> sizes;
        for (int i = 0; i < 64; i++) {
            seed = seed * 6364136223846793005ULL + 1442695040888963407ULL;
            size_t n = 1024 * (1 + (seed >> 33) % (uint64_t)kib);
            bufs.emplace_back(new uint8_t[n]);
            std::memset(bufs.back().get(), 1, n);
            sizes.push_back(n);
        }
        for (int i = 0; i < 64; i++) acc += bufs[i][sizes[i] / 2];
    }
    return heapbench::report(acc, heapbench::since(t0), heapbench::minflt() - f0);
}
