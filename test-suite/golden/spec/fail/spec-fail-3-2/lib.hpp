#pragma once
#include <stdexcept>
#include <string>

inline bool flag(bool b) { return b; }
inline std::string boom(bool) { throw std::runtime_error("native"); }
