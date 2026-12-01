# Function values in same-pool higher-order calls

Measured 2026-11-30 to 2026-12-01: `map baseComplement` (a four-clause
match over `data DNA = A | C | G | T`) and `fold step 0` over 1e8
elements in C++ and Rust pools. Gap: no performance item covers the
per-element cost of a function value passed to a higher-order call.

- **C++ function-typed parameters and lets are `std::function`.** [read]
  Cpp.hs `cppTypeOf (Function ...)`, CPP-7 `mlc::owning`: a morloc-defined
  higher-order function that is not inlined calls its argument through type
  erasure on every element. Loop lets alone use `auto`. Not measured. A
  closure that may cross to another pool keeps its `std::function` form
  (`MorlocClosure`), whose reify thunk needs it.
