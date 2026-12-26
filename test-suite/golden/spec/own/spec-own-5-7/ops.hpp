#pragma once
#include "mlccpptypes/prelude.hpp"

template <class F, class A> A fold2(F f, const A& a, const A& b) { return f(a, b); }

inline mlc::Unit note(int64_t) { return mlc::Unit{}; }
