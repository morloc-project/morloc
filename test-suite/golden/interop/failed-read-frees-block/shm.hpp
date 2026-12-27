#pragma once
#include <cstdint>
#include <fstream>
#include <string>
#include <vector>

// Bytes of shared memory this process maps.
template <class T>
int64_t mapped(const std::vector<T>&) {
    std::ifstream f("/proc/self/smaps");
    std::string l;
    int64_t t = 0;
    while (std::getline(f, l)) {
        if (l.find("/dev/shm/") == std::string::npos) continue;
        auto d = l.find('-');
        t += std::stoll(l.substr(d + 1, l.find(' ') - d - 1), nullptr, 16) - std::stoll(l.substr(0, d), nullptr, 16);
    }
    return t;
}

// A long list that fails to decode only at its last element.
template <class N>
std::string text(N n) {
    std::string s = "[";
    for (N i = 0; i < n; i++) s += "1,";
    return s + "99999999999999999999999]";
}

template <class T>
int64_t size(const std::vector<T>& xs) {
    return (int64_t)xs.size();
}
