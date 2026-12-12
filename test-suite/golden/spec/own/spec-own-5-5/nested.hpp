#pragma once
#include <string>

struct Inner {
    std::string b;
    std::string c;
};

struct Outer {
    Inner a;
    std::string z;
};

template <class T> T ident(const T& x) { return x; }
