#pragma once
#include <functional>

int addC(int a, int b) { return a + b; }

int applyC(std::function<int(int)> f, int x) { return f(x); }
