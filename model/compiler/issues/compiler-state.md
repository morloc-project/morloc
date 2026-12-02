# Compiler state

- **withModuleLock drops state changes when its action throws an IO
  exception.** [read, 2026-10-28] Gap: no item says what state survives a
  caught exception. library/Morloc/Module.hs `withModuleLock` runs the action
  as plain IO and does `put` / `tell` only on a normal return, so a caller
  that catches an IOException continues with the state from before the
  action: indices handed out inside it are handed out again, and package
  metadata (`appendMeta`) and logs recorded inside it are lost.
- **Nothing bounds the compiler's heap.** [gap, 2026-10-28] The compiler
  monad held every earlier MorlocState through lazy fields, a lazy StateT and
  a lazy WriterT: 1713 MiB in use to build
  /work/tests/sumtypes/02-phylogenetics-pruning/core main-rust.loc, 203 MiB
  once strict. No test or benchmark checks residency (`+RTS -s` maximum
  residency on a known program), so a lazy `modify` or layer can bring it
  back unnoticed.
- **copyState leaves index-keyed state behind.** [read, 2026-11-30; impact
  not probed] Frontend/Namespace.hs copyState (~41-157) says every index is
  copied, but passes about 13 index-keyed fields through unchanged
  (stateWhereOwner, stateDefinitionSite, stateNameSource,
  stateManifoldLang, stateArgTypes, stateManifoldEffects,
  stateStageEntries, stateStageContext, stateNamedGasts, stateDebugCallee,
  stateHostFunctionArgs, stateExportTypes, stateNativeRecEntries). Treeify's
  reindexing calls newIndex after Link fills stateWhereOwner and
  stateDefinitionSite (Link.hs ~445, ~479), so inlined copies lose those
  entries. Desugar freshExprFrom is a second copier that copies only the
  source map. Cause: `Map Int` fields over five index spaces (expression,
  term, lambda, argument, manifold) in one 94-field record, so which to
  copy is a hand list nothing checks. Candidate: a registry of every
  index-keyed field with its index space and copy rule, and a test that
  fails on an unlisted field (as registry.tsv does for the runtime).
- **Build options and dynamic scopes kept as mutable state.** [read,
  2026-11-30] About 20 fields are command-line options that never change,
  stateEvalSandbox (a security gate) among them; three fields are stacks
  saved and restored by hand (stateRecordAncestors,
  stateVariantAncestors, stateVariantArgsResolving; Infer.hs ~937); 11
  sites snapshot and restore the whole state with `put st0`, rewinding the
  index counter too (Morloc.hs ~91, ~113, Infer.hs ~1202, GenDefs.hs ~121,
  Generalize, HostProvenance). updateList adds a re-indexed export to
  stateExports but not to stateExportGroups [speculative].
