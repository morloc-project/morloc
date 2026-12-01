#pragma once
#include <memory>
#include <optional>
#include <vector>
#include "mlc/types/_local/main.hpp"

using DNA_ = mlc::types::_local::main::DNA;
using Pair_ = mlc::types::_local::main::Pair;
using Box_ = mlc::types::_local::main::Box;

inline DNA_ tagOf(int x) { return static_cast<DNA_>(x); }

inline std::vector<DNA_> tagsOf(int x) {
    return {DNA_::A, DNA_::C, static_cast<DNA_>(x)};
}

inline Pair_ pairOf(int x) {
    Pair_ p;
    p.base = static_cast<DNA_>(x);
    p.count = 1;
    return p;
}

inline Box_ boxOf(int x) {
    Box_ b;
    b.v = std::make_shared<const mlc::types::_local::main::Box_Full>(mlc::types::_local::main::Box_Full{static_cast<DNA_>(x)});
    return b;
}

inline std::optional<DNA_> maybeOf(int x) { return static_cast<DNA_>(x); }

// Calls f with the tag x, which it makes itself.
template <typename F>
DNA_ callWith(F f, int x) { return f(static_cast<DNA_>(x)); }
