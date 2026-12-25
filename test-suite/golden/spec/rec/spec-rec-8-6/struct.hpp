#include <cstdint>
struct Held { F x; int64_t n; };
inline Held mk_held(int64_t n) { return Held{0.5, n}; }
inline int64_t count(const Held& h) { return h.n; }
