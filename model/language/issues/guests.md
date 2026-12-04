# Guest languages

Guest-language signatures (GUEST) against the code. Reproduced on 0.109.0
(dev 3a238d96).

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
- **Futhark glue is keyed by source alias alone.** [read, 2026-12-04] Spec
  gap (GUEST says nothing of one alias in two modules). Guest/Pass.hs
  (~76) builds its bindings with `Map.fromList` over aliases, so two
  modules sourcing different entries of one `.fut` under the same alias
  both call one `_mlc_fut_<entry>` (the wrong kernel). rewriteFutSource
  (~89-95) leaves a Futhark source no call reaches pointing at the raw
  `.fut`, which must never be included.
