#pragma once
#include <stdexcept>
#include <string>

int boom(int x) { throw std::runtime_error("boom " + std::to_string(x)); }
