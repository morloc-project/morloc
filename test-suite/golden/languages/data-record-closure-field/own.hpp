#pragma once


template <class N>
int size(int k, const N&) {
    return k + 1;
}

template <class T>
T ident(T x) {
    return x;
}

template <class F>
auto call(F f, int k) {
    return f(k);
}
