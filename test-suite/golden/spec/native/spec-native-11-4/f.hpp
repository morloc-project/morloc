#pragma once
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

inline int64_t byString(int x) { return x; }
inline int64_t byString(const std::string& s) { return -1; }
inline int64_t byVector(int x) { return x; }
inline int64_t byVector(const std::vector<int>& v) { return -1; }
inline int64_t byOptional(int x) { return x; }
inline int64_t byOptional(std::optional<int> x) { return -1; }
inline int64_t bySign(unsigned x) { return x; }
inline int64_t bySign(const std::string& s) { return -1; }
inline int64_t byWidth(int x) { return -1; }
inline int64_t byWidth(int64_t x) { return x; }
inline int64_t dflt(int x, int y = 1) { return x; }
inline int64_t dflt(const std::string& s) { return -1; }
template <class T> T tmpl(T x) { return x; }
template <class T> int64_t tmpl(const std::vector<T>& v) { return -1; }
inline int64_t second(const std::string& s, int x) { return x; }
inline int64_t second(const std::string& s, const std::string& t) { return -1; }
inline double real(double x) { return x; }
inline double real(const std::string& s) { return -1; }
