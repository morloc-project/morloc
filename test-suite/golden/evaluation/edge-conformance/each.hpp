#pragma once
#include <string>
#include <vector>
template <class F, class A> std::vector<std::string> each(F f, const std::vector<A>& xs) {
    std::vector<std::string> out;
    for (const auto& x : xs) out.push_back(f(x));
    return out;
}
