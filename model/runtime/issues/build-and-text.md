# Build tooling and stale text

- **A rebuild on a filesystem without directory exchange has a window
  with no build.** [read] Violates ART-3 there. `swapIn`
  (library/Morloc/ProgramBuilder/Build.hs) exchanges the staged build with
  the old one (renameat2 RENAME_EXCHANGE, renamex_np RENAME_SWAP); where
  that is unsupported (NFS, CIFS, many FUSE filesystems) it renames the old
  build to `<target>.old.<pid>` and then the new one in, and where even that
  rename fails (EXDEV, an overlayfs lower layer) it deletes the old build
  first, so a kill between leaves no build at the target, and a registered
  program's record names a build that is gone until the next build. Fix direction: publish
  through a symlink that is renamed over, or have the staging sweep
  restore a `.old.<pid>` tree whose target is missing.
- [read, 2026-11-15] Dead code: the `IAccess` printers are never reached,
  nothing builds an `IAccess` (Grammars/Translator/Generic.hs:1254-1259,
  CppPrinter.hs:86-88, RustPrinter.hs:99-101). The comment at
  binders/py/pymorloc.c:2191-2196 cites a code-generator note that does
  not exist and calls the variant pair form interim.
- **Init still has windows a concurrent build can see.** [read
  2026-11-22] Gap beside LIFE-6. `morloc init -f` removes the init-owned
  lib and include files (SystemConfig.hs, the force clean) before the
  language init scripts write them again, so a `morloc make` or a Python
  or R pool started meanwhile finds them missing (a clean failure, not a
  crash). Each header is renamed into place, but a C++ build during init
  can still take some headers old and some new; LIFE-6 checks neither the
  archive nor the headers. `morloc make` checks the header and binding
  markers (installedRuntimeMismatches) without the init lock, so during
  `init -f`, which clears the markers before the shims rebuild, a build
  can find a language unconfigured and compile against bindings being
  replaced.
- **Within one morloc version, a built program runs on a newer runtime
  unchecked.** [reproduced] ART-5 compares version strings, which do not
  change between development commits, and the build id is per run. A
  program built before `morloc init` installs a newer runtime keeps its
  generated pool code against the new libraries: after 7205b50c an older R
  pool fails every call with `could not find function ".mlc_entry"`, which
  the new librmorloc dispatch calls.
- **The compiler cannot tell an uninitialized runtime source edit.** [read
  2026-11-26] The compiler embeds only morloc.h from runtime. After an
  edit to the runtime source without `morloc init -f` (with MORLOC_RUNTIME_DIR
  at the edited tree), `morloc make` passes and Rust and C++ pools build
  against the previous runtime and its persisted copy. The same holds the
  other way since the compiler carries the Rust binding (SHIM-6): an init
  that reuses a persisted runtime source older than the compiler's tree
  pairs this compiler's rustmorloc with that source's morloc-runtime-types,
  which fails at the pool's compile when they disagree. Releases are not
  affected: the compiler and the runtime source come from one tag, and
  provisioning always re-runs init. A fix pins the compiler to the runtime
  source it was built from (a build id embedded at compile time), which
  would make every runtime edit need `stack install`; needs a ruling.
- **Rust crates are resolved per pool, outside the environment's solve.**
  [read] Rust pools resolve rust-deps one pool at a time against an
  environment lock the compiler maintains (Build/CargoLock.hs), while
  Python, R and C++ packages are solved by mim into one solved set per
  environment (mim model/dependencies.md DEP-3, DEP-7; DEP-8 leaves crates to
  cargo). Consequences: a version cargo had to bump for one pool (lib/biolib
  salmon-rust: anyhow ^1.0.104 against the runtime's 1.0.102) is dropped
  when the merge re-bases on the runtime's lock, so each rebuild re-resolves
  it online (violates the intent of DEP-7: versions move only when forced,
  and stay). Ruled
  2026-10-14: crates join the single solved environment. One lock per
  environment, resolved by cargo over a workspace of the runtime crates and
  every program's rust-deps; every pool builds against it, with no
  per-pool merge. For crates, "one package, one version" means one version
  per crate per semver-compatible line: cargo links several major lines of
  one crate into one binary, and the ecosystem relies on that during major
  migrations, so one version per crate name would make ordinary crate
  combinations unsatisfiable. Conflicting exact pins fail the build. Needs
  its own session: DEP-3/DEP-8 wording in mim's model, the solve in mim or
  the build hook, removal of the compiler's lock merge.
- **A native type form does not bring in the file that defines the type.**
  [reproduced, 0.109.0; C++ in lib/biolib FINDINGS F7, Rust in rnaseq R26]
  Gap in NATIVE-3: it says the user defines the struct and links it with
  `record Rust => R = "R"`, not how its definition reaches the pool. A pool
  includes a module's sources in its language only when it runs one of that
  module's manifolds (`stateSources`, Emit.hs `findSources`); lib/biolib
  bio-rust maps `record Rust => FragHits = "BioFragHits"` (defined in
  bio.rs), and a program calling only bioquant-rust functions fails in
  cargo "cannot find type `BioFragHits`". Workaround in lib/biolib: an extra
  `bioRustAnchor` argument that pulls bio.rs in. Needs a ruling. Rejected
  after DA review: including the declaring module's sources for every type
  form the pool mentions. Root forms (`type Rust => Int = "i64"`) would
  include core.rs in every Rust pool, whose flat namespace then clashes with
  user files (E0252/E0428); R pools `source()` into one environment, so an
  extra file can silently shadow a function; and a user who defined the
  struct themselves gets a duplicate definition. Direction ruled
  2026-10-14: language-specific type forms move into `source` blocks, so a
  form travels with the file it is declared from; `type L =>` keeps working
  with a deprecation warning. Proposal and open questions:
  /work/plans/source-type-forms.md.

- **The Rust source type-variable mask is keyed by the bare source name.**
  [read] Two Rust files that each define `f` share one mask (Rust.hs
  `buildSrcTypeVarMask`). Crate-root `include!` already forbids the two
  definitions; for source-type-forms, which owns per-file scope.
- **A sourced file's identity is its spelling, not the file.** [read,
  2026-11-02; needs a design] Python bindings and import paths are now
  injective in the written path (case kept, normalised, plane-relative),
  but identity is still lexical and settled per backend: `sub/../x.py`,
  a symlink, or an absolute and a relative spelling of one file are two
  files (loaded twice, or bound under two names); the C++ member includes
  headers by spelling, source hooks run per spelling, and Nexus source
  hashes and Realize/EffectBoundary `sameSource` compare raw paths. A
  Python file with no extension cannot be imported (its path takes the
  dotted branch). A dotted name resolves under the first source root that
  has it, so a program `x/h.py` answers for a plane `x/h.py`, and a
  program file may be found in the run-time working directory. Fixing it
  needs one identity, settled where a Source is made, and a root model
  that holds under `morloc install --build` (cwd inside the plane),
  `--build-dir` and `-o dir/name` builds, and a moved build: an attempt on
  2026-11-02 that classified roots from the build's working directory made
  an installed program load from the plane instead of its mirror.
  [reproduced 2026-11-02, UNSOUND; design in
  /work/plans/error-clusters/briefs/source-identity-design.md] SRC-8 checks
  one file while the pool loads another: a `--build-dir` program run from a
  directory holding a decoy `x.py` loaded the decoy; a `cp -a` copy of a
  make build loads its own edited `x.py` while SRC-8 checks the original,
  and refuses to run once the original is moved. By reading, an installed
  program loads its Python/R code from the plane, not its `exe/<module>`
  mirror, which SRC-8 records. Python also appends the run-time working
  directory to `sys.path`, so a sourced file's bare sibling import can be
  answered from wherever the program runs; R pools have the same
  fallback. `morloc make -o ../out/prog` with _MORLOC_BUILD_HOOK set fails
  "invalid program name": the `-o` value becomes the program key.
  Reproduced 2026-12-19 (0.117.0) without the hook, inside a mim
  environment: `morloc make -o /abs/dir/prog main.loc` for a program that
  triggers "Provisioning environment dependencies" fails "Environment
  error: invalid program name '/abs/dir/prog': must be non-empty and
  contain no path separators", while `-o sub/prog` for a program with
  nothing to provision builds.
  `@datafile` paths resolve against the build root, not the declaring
  module's directory (Reduce.hs).
- **`cargo clippy` fails on morloc-runtime.** [reproduced 2026-10-15]
  `clippy::not_unsafe_ptr_arg_deref` (deny by default) at
  morloc-runtime/src/stream/write.rs `write_subpacket`: a safe
  public function takes an `AbsPtr` (`*mut u8`) it passes on to
  `voidstar::flatten_portable_in_place`.
  The crate's own lint denials (json.rs casts) go unchecked while this
  stops the run. About 60 safe `pub fn`s in morloc-runtime take raw
  pointers (heuristic).
- [reproduced] `morloc init -f` exits 0 when binders/cpp/cppmorloc.cpp
  fails to compile, leaving the previous libcppmorloc.a installed. Strict
  conda mode now aborts; outside it the shim build is an `optionalStep`
  that only warns (SystemConfig.hs:320).
- [observed once] A `morloc make` run with the current compiler on PATH
  (`~/.local/bin/morloc`, built 2026-10-17) produced a Rust pool whose code
  only morloc 0.100.2 emits (`rustmorloc::FrameGuard`, removed in
  7205b50c). The environment sets `_MORLOC_BIN=/opt/morloc-runtime/morloc`,
  which is 0.100.2 (2026-09-03), and `morloc make` provisions through
  `_MORLOC_BUILD_HOOK` (mim sync), so some step ran the older compiler. A
  rebuild in the same directory, and a build in a fresh one, both used the
  current compiler. Repro attempt: the #179 program under
  /work/plans/issues-2026-10-05/r5-rust-loop-clone/mapped, built in a new
  directory right after a compiler reinstall.
- **A killed init leaves hidden staging files.** [read 2026-11-23] Gap
  beside ART-2. The init scripts stage into `.<name>.tmp.<pid>` beside each
  header, archive and library, and pymorloc into
  `opt/.pymorloc-build.<pid>/`, removing them on exit through a trap; a
  SIGKILL skips the trap, and nothing sweeps them later.
- **Strings crossing two runtime-type copies.** [read, 2026-10-23]
  rustmorloc statically links its own copy of morloc-runtime-types beside
  the one in libmorloc.so. Strings and CSchema built by one copy and freed by
  the other change allocator if a user's Rust pool sets a
  `#[global_allocator]`. Strings the caller frees now come from `malloc`
  (malloc_cstr), but a CSchema is Box/CString/Vec. Manifest expression
  strings (manifest_ffi.rs ~815, ~1048, ~1277) are never freed (the nexus
  is short-lived).
- **Rust-layout values crossing two runtime-type copies.** [read,
  2026-12-07] Beside the entry above. libmorloc reads Rust-layout state
  that rustmorloc's copy of morloc-runtime-types wrote: a CSchema's
  `converted` (a `PublishOnce<Converted>` holding an `Arc<SchemaRoot>`),
  read by `CSchema::root` and `CSchema::tree` in every open and schema
  entry, and the `SchemaRoot` pointer (as `void*`) that `mlc_read_handle_root` takes
  from the Rust pool. This is sound only if both copies give these types
  one layout, which Rust guarantees only for one compiler and one set of
  flags. LIFE-6's build id hashes the runtime source, not the rustc
  version or profile, and the Rust pool is built when the program is
  (rustc was upgraded once, around 2026-11-01, see below), so a pool built
  after a toolchain change can run against a libmorloc of the old layout.
- **`morloc init` rebuilds the runtime unless incremental, whatever `-f`
  says.** [read 2026-11-04, from mim's list] SystemConfig.hs:181 is
  `force == ForceOverwrite || not runtimeBuilt || not incremental`; the
  comments at :172-179 and :327-330 describe other behaviour.
- **A killed Rust build leaves its crate in the cache.** [read
  2026-12-25] Gap beside ART-7. A build removes its crate's outputs when it
  ends, also on Ctrl-C, but any other signal ends `morloc` before that. The
  leftovers are never used. `mim clean` (mim ENV-12) removes those in the
  shared caches, and those that older compilers left; those in a project's
  `.morloc-rust` stay until that cache is emptied or deleted.
- **Some units of local crates stay in the cargo cache.** [reproduced with
  cargo 1.100.1, 2026-12-25] Gap beside ART-8; never reused, so only disk is
  lost. Cargo reports a unit only once it is built, so a local crate that
  fails to compile leaves its directory at every attempt. With the cache
  layout of older cargos a `cdylib` is reported without its hash, and its
  `.fingerprint` directory stays. A registry crate that depends on a crate
  patched in from a path (`.cargo/config.toml`) is compiled anew at every
  build, and stays too.
- **The shared Rust target dir grows without bound: dependency copies.**
  [measured 2026-11-23] ART-7 gives no bound for them. Libraries took about 22 GB of
  `deps/` (rlib 16.2, rmeta 3.7, proc-macro .so 2.2), with many builds of
  each crate: zerocopy 0.8.47 built 26 times with identical features,
  cf1_rs 36 x ~380 MB, piscem_rs 45, arrow_array 54, morloc_nexus 19.
  Cargo's per-unit hash covers rustc, profile and the hashes of all
  dependencies, so a difference anywhere below a crate forks it. Observed
  sources of difference:
  - the release profile: `lto` is `thin` by default and `off` in test
    runs (`rust:lto=off`), and every change to the profile `makeCargoDocs`
    writes (Rust.hs ~3761: debug, rustflags) starts a new set; zerocopy
    has 10 rustc/profile combinations dated 09-14 to 11-21;
  - the rustc version (one upgrade, to 1.99.1, around 11-01);
  - per-pool resolution: each pool is its own Cargo project with its own
    Cargo.lock and feature unification, so syn appears with 6 feature
    sets and 6 versions (1.0.109, 2.0.117, 3.0.5/6/9/10); same-profile
    zerocopy builds differ only in their zerocopy-derive, which differ
    only in their syn.
  Superseded builds are never removed.
- **Abandoned build staging trees are swept only by a rebuild of the same
  target.** [observed and read, 2026-12-22] Gap beside ART-2. `sweepStaging`
  (ProgramBuilder/Build.hs) looks only for `<target>.tmp.*`, so the tree of
  a killed build that is never repeated stays: `STATE/exe/testcpp2.tmp.4096100`
  (2026-12-11), and three `MORLOC_HOME/tmp/morloc-eval-*/eval-build.tmp.*`,
  which `mim clean` skips too since it removes only empty eval dirs. Cleanup
  runs through `catchError`, which an interrupt passes by, and the compiler
  handles no SIGTERM.
- **`morloc eval` leaves empty work dirs.** [observed 2026-11-15, cause
  not found] `MORLOC_HOME/tmp` holds 342 empty `morloc-eval-*` dirs dated
  2026-10-01 to now, though Subcommands.hs:557 removes the dir in a
  `bracket`. A SIGKILL (the MCP eval wall-clock kill, memguard) skips a
  bracket; unconfirmed.
- **A user's profile override for a local crate may clash with Morloc's.**
  [read 2026-12-25] Beside ART-8. Each crate read from a path gets its own
  `[profile.release.package."<id>"]` table in the generated manifest. A
  package setting for the same crate from a cargo configuration file, spelled
  another way (by name), probably ends the build with cargo's error about
  several overrides that match one package. Not reproduced.
- **Two homes at one path are taken for one.** [read 2026-12-25] Gap in
  SHIM-8: two containers whose homes have the same path, on one state
  (`MORLOC_STATE` set by hand), share one record of the source's times.
- **A language init skips is a warning even in strict mode.** [read
  2026-11-26] SystemConfig.hs's language loop warns and continues when a
  language's tools are not in the conda prefix, so an init asked to build
  that language exits 0 without it; a caller that re-runs init until the
  binding exists loops.
- **R's init breaks when R_HOME is set.** [reproduced 2026-11-26] R's
  front-end script prints `WARNING: ignoring environment value of R_HOME`
  to stdout when `$R_HOME` is set to another home, before handling its
  arguments (`R_HOME=/x R RHOME` prints the warning, then the home).
  binders/r/init.sh's `R_HOME=$(R RHOME)` then captures two lines and
  links against `-L"<warning>\n<home>/lib"`.
- **Old copies of the Rust binding are never removed.** [read 2026-11-26]
  Init writes `$MORLOC_HOME/lang/rust/rustmorloc-<hash>` for its compiler
  (SHIM-6) and leaves other compilers' copies, since nothing tells whether a
  build of another compiler still reads one. Each rustmorloc edit in
  development leaves another copy (about 300 KB) behind.

- **A manifest of another version whose shape changed fails as a parse
  error.** [read 2026-11-28] Against ART-5. morloc-manifest lib.rs
  `parse_manifest` (:1189-1199) deserializes the whole Manifest before
  comparing `build.morloc_version`, so a renamed required field or a new
  enum tag gives "Failed to parse manifest JSON: ..." instead of the
  rebuild message its doc comment promises. Read the version first.
- **A program built with an absolute `-o` does not start.** [reproduced,
  2026-12-25, 0.118.0] No item says where a build's manifest is found from
  its executable. `morloc make -o /abs/dir/p main.loc`, run in `/abs/dir` or
  elsewhere, with or without `--build-dir`, exits 0, and `./p` then fails
  "Failed to load manifest '/abs/dir//abs/dir/p-build/manifest.json'": the
  build directory is joined to the working directory though it is absolute.
