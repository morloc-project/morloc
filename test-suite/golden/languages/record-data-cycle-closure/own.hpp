#pragma once

template <class N>
int size(int k, const N&) {
    return k + 1;
}

template <class T>
T ident(T x) {
    return x;
}
