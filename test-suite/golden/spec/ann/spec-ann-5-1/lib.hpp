#pragma once

inline int cadd(int a, int b) { return a + b; }

template <class F> int capply(const F& f, int x) { return f(x); }
