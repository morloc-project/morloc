#pragma once
#include "mlc/types/local/main.hpp"
inline mlc::types::local::main::B mkB(int k) {
  mlc::types::local::main::B b;
  b.t = k / 10.0;
  b.n = k;
  return b;
}
