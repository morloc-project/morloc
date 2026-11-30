# What the typechecker hands to code generation

Code generation receives types the typechecker should have rejected, and
reports them at the export list. Language-side entries are in
model/language/issues/typecheck.md.

- **Gap: no item states what a typechecked type may contain.** frontend/
  has no item saying every type leaving the typechecker is `Type`-kinded
  and has no unreduced type-level expression. Written types are now
  checked (KIND-2, KIND-5, TAB-3), but a list column in a `Table` passes
  typecheck and fails when code generation serializes it ("A declared
  table column must be a primitive ..."). Candidate: TC-4, enforced by a
  check at the boundary that fails as an internal error.
- **Gap: locations are lost after typechecking.** No item says a
  diagnostic raised after the typechecker names the construct that caused
  it (DIAG-2). The table-column rejection above is reported at the
  module's export list (`main.loc:1:14`); some code-generation errors are
  now located (Serial.hs:1093's opaque-type message points at the call).
- **A Nat variable is printed as `a` in a no-instance message.**
  [reproduced 2026-11-02] The message shows `Vec a Int` for `Vec n Int`.
