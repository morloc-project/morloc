# Kind arguments (Nat, Str, Rec) in native forms and checks

Type arguments that are not types (`n :: Nat`, `r :: Rec`, string
literals) are told apart from type arguments by several separate rules,
and they disagree. Spec gap: model/language/native-types.md does not say
how kind arguments reach a native form.

- [reproduced] A record form cannot specialize on a Nat literal: `record
  Cpp => Foo (3) a = ...` beside `record Cpp => Foo (4) a = ...` is
  refused as conflicting forms. Restructure.hs `completeValue` replaces
  the form's parameters with the general declaration's before the
  conflict check, so both look alike; with one such form, its literal
  never reaches makeSerial.
- [read, 2026-11-05] Three walks decide whether a ground row fills a Rec
  parameter (Infer.hs argWith/argWith2, weaveArgs, and retagArg after a
  walk, also used by Serialize.hs record literals), each with its own row
  forms. They agree on the forms tested (row term, anonymous record, a
  form that drops the row); one slot-aware helper for all three is the
  general fix.
- [read, 2026-12-07] Infer.hs `inferGeneralType` (the nexus wire form of
  a `data` instantiation) pairs only the `Left` parameters of a `data`
  declaration (`dataDeclOfName`) with its arguments; when the counts
  differ (a specialized parameter) it leaves the type unexpanded and the
  walk stops with "Cannot resolve the arms of ...". Whether a general
  `data` declaration can carry a specialized parameter is not known.
  Unreproduced.
