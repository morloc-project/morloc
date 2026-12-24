#pragma once
#include <iostream>
#include <stdexcept>
inline void note(const char* s) { std::cerr << "note: " << s << std::endl; }
inline int chk(int n) { note("chk"); if (n < 1) throw std::runtime_error("bad"); return n; }
inline int act(int a, int b) { note("act"); return a + b; }
inline int done(int n) { note("done"); return n; }
inline int add(int a, int b) { return a + b; }
inline int inc(int n) { return n + 1; }
inline int dec(int n) { return n - 1; }
