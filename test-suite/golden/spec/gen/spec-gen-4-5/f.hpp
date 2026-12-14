#pragma once
namespace g = mlc::types::local::geo;
inline int score(const g::Pt& p) {
  g::Color c = g::Color::Green;
  return p.x + p.y + (c == g::Color::Green ? 10 : 0);
}
