#pragma once

struct MyWrapC { int v; };

inline MyWrapC pack_wrap(int x) { return MyWrapC{x}; }
inline int unpack_wrap(const MyWrapC& w) { return w.v; }

template <class O>
int use_ops(const O& o, int x) { return o.f(x).w.v; }
