# Guest languages

Guest-language signatures (GUEST) against the code. Reproduced on 0.109.0
(dev 3a238d96).

- **Two Futhark files cannot share a program.** [reproduced, 2026-12-04]
  Each .fut file compiles (Guest/Futhark.hs buildOne, `futhark --library`)
  to a library defining the whole Futhark runtime (`futhark_context_new`,
  ...) and `futhark_entry_<name>`, so two of them failed at link with
  duplicate symbols. futharkBuild now refuses them by name
  (languages/futhark-two-files). Supporting it needs one Futhark program
  built from all the files, or per-file symbol prefixes; the glue name
  `_mlc_fut_<entry>` would then need the file in it too.
- **An unsourced Futhark entry with a `bool` parameter breaks every build
  of its file.** [reproduced, 2026-10-21] Violates GUEST-3 (which governs
  sourced signatures). `loadManifest` converts every entry (Futhark.hs:344),
  and `bool` is missing from `elemTokenSet` (:219), so sourcing another
  entry fails "Futhark entry pick: unknown opaque type bool". Gap: GUEST-3
  says "fixed-width numeric scalars"; whether `Bool` is allowed is
  unstated. Repro: /work/plans/model-audit-2026-10-21/repro/F/fut/k.fut, g1.loc.
  Separately, the code accepts non-nested tuples (at most 8 fields) and
  Tensor3..5 in a Futhark signature (Futhark.hs classifyMorloc and
  morlocToFT), which GUEST-3 does not list.
- **A GUEST-3 rejection names no term or location.** [reproduced,
  2026-10-21] "Futhark: unsupported type Int (only fixed-width numeric
  scalars, ...)". Repro: /work/plans/model-audit-2026-10-21/repro/F/fut/g1.loc.
