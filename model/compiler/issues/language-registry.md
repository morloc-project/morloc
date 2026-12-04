# Language registry

No single object describes a language. lang.yaml is parsed three times
(LangRegistry's entry, LanguageDescriptor, the `declared*` helpers), and
API, Treeify, Generic and Express each do their own embedded-then-plugin
lookup with their own defaults and error handling. Facts the description
should own live in Haskell and templates instead (Common.manNamer,
Language.makeExecutableName's compiled list, Pool.memberFor). [read,
2026-10-23]

- **Plugin languages half work.** Needs a ruling: are languages under
  `<home>/lang/*` supported? If not, delete the plugin path (scanLangDir and
  the filesystem fallbacks in Treeify and Generic); if so, one loader in
  runMorlocMonad must build the registry from embedded and plugin files,
  fail on a malformed file, and every consumer must read only it.
  Today `extendRegistry` (LangRegistry.hs:99) has no caller, so a plugin's
  `preamble`, `run_command`, `is_compiled`, `allow_string_null`, `host`
  and `aliases` fall back to defaults (a plugin pool runs as
  `<langname> <pool>`; `allow_string_null: false` gets no NUL check at the
  literal stage or the boundary); a malformed plugin lang.yaml is skipped
  silently (API.hs `scanLangDir`), so the user sees "unknown language";
  plugins hit "Unsupported language" in Serial.hs on passthrough types;
  descriptors are found by directory name in Treeify and Generic but by the
  yaml `name:` in discovery, so the two can disagree. No spec item, docs or
  test covers plugins. [read, 2026-12-04] The registry lookups default for
  an unknown name (registryAllowStringNull True, registryIsCompiled
  False, no run command), `poolOf` (~209) makes a guest whose `host:` is
  not registered its own pool, and LangYamlMeta has no `onlyKeys`, so a
  misspelled key in a lang.yaml is ignored.
- **Dead registry functions.** Unused: registryMakeExecutablePoolName, registryMakeSourcePoolName,
  registryMakeExtension, registrySerialType, Monad.readLang.
- [read, 2026-11-30] More language-name sites: 47 `case` on a language in
  17 files and about 70 literal language names in 22 files outside
  DataFiles; new ones include Serialize.hs holdsNatively (~920), Infer.hs
  (~471), Express.hs (~1208, ~1218, and ~1316, which re-parses lang.yaml on
  every call), SystemConfig.hs (~632-660) and Pool.memberFor (equality with
  cppLang/rustLang). LowerConfig has 88 fields, many of them decision hooks
  (lcLentIf, lcKeepCallArg, lcTwinCall, lcBuildOwnership) rather than
  spellings. "Pass by value" scalars differ: Cpp.hs isScalarCppType (~184)
  vs Rust.hs rustIsCopy/copyScalars (~515, ~536), which omits usize, isize,
  char, i128 and u128, so a by-value Rust parameter of those types gets a
  reference and rustc rejects it. ldKeyAccess is a string with a fallback
  (Generic.hs ~1222) while ldFieldAccess beside it is an enum. Text-keyed
  per-language state: stateHoldCache, stateLangParams, `depPolicy "py"`,
  PackageMeta's per-language fields, and ExposeSet, which has no rust field.
