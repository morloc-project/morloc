#pragma once
#include <string>
#include <vector>
inline int fmtLen(const mlc::types::std::time::TimeParse& t) { return (int)t.format.size() + t.year; }
inline int total(const mlc::types::local::main::Bag& b) {
  int s = 0;
  for (int x : b.xs) s += x;
  return s + (int)b.label.size();
}
