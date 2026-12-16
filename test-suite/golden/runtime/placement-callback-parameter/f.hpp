#pragma once

template <typename F>
int with_inc(const F& f) { return f([](int x) { return x + 1; }); }

template <typename F>
int with_inc_from(int k, const F& f) { return f([k](int x) { return x + k; }); }
