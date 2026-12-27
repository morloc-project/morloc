#pragma once
#include <cstdint>
#include <numeric>
#include <string>
#include <vector>

template <typename N, typename F>
void sized(const std::vector<N>& ns, F sink) {
    for (auto n : ns) {
        std::vector<int64_t> xs((size_t)n);
        std::iota(xs.begin(), xs.end(), 0);
        sink(xs);
    }
}

template <typename F>
void texts(F sink) {
    using Batch = std::vector<std::vector<std::string>>;
    sink(Batch{{"a", "b"}, {}});
    sink(Batch{});
    sink(Batch{{"c"}});
}
