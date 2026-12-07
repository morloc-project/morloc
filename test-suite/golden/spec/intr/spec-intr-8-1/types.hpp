#pragma once
#include <cstdint>
#include <memory>

template <typename A, typename B>
struct alt_t {
    int64_t x;
    std::shared_ptr<const alt_t<B, A>> next;
};

template <typename A, typename B>
alt_t<A, B> alt_id(const alt_t<A, B>& a) { return a; }
