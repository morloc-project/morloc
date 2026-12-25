# Intrinsics issues

- [read, 2026-12-14] INTR-10 and INTR-11 accept a conversion whose types
  hold a type with a packer of its own, but code generation refuses it
  ("@widen of a value whose type holds a type with a packer of its own is
  not implemented", `CodeGenerator/Serialize.hs` intrinsicSchema and
  `CodeGenerator/Nexus.hs` toNexusExpr). The conversion reads the value
  through its wire form, which for such a type is the packed form; the
  open question is whether the packed forms of source and target must be
  related as INTR-10 relates the types, or the refusal belongs in the spec.
