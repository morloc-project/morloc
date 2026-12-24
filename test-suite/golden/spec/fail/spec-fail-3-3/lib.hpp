#pragma once
#include <optional>
#include <stdexcept>
#include <string>
#include <tuple>
#include <vector>

struct Temp { int c; };

inline Temp mk_temp(int c) { return Temp{c}; }
inline std::vector<Temp> temps(int c) { return {Temp{1}, Temp{c}}; }
inline int degrees(const Temp& t) { return t.c; }

inline Temp from_plain(int c) {
  if (c < 0) throw std::runtime_error("too cold");
  return Temp{c};
}

inline int to_plain(const Temp& t) {
  if (t.c < 0) throw std::runtime_error("too cold");
  return t.c;
}

inline Temp strict(int c) { return from_plain(c); }

inline std::tuple<std::string, std::optional<Temp>> pair_one(int c) { return {"a", Temp{c}}; }
inline std::vector<std::tuple<std::string, Temp>> pairs(int c) {
  return {{"a", Temp{c}}, {"b", Temp{2}}};
}
