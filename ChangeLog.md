Unreleased
----------

 - fix valid C++ and Rust programs failing to build with "ownership check failed"
 - fix getters of several fields, such as `.(.0,.1.[1:])`, failing to build in Rust

0.118.0 [2026-12-25]
--------------------

Breaking changes
 * Upgrade mim first. The runtime environment contract is 1.2
   (`MORLOC_HEAP_TRIM_IDLE_MS`), and the build hook now speaks a numbered
   protocol, 2. A mim from before the protocol is refused, with advice to
   upgrade
 * In a managed environment a plain `morloc make` only checks that the
   environment already satisfies the program. It changes nothing and
   never fetches a missing module; it names the module and the remedies
   instead. `make --register` and `make --install` add the program's
   dependencies to the environment, and `--offline` is removed. A library
   install adds the languages it sources and its declared dependencies to
   the environment. Modules installed before this release have no such
   record and must be reinstalled
 * `morloc list` is rebuilt (see New features). `--modules`, `--programs`
   and `-v` are removed, and the detail form `morloc list MOD TERM` is now
   `morloc list MOD:TERM`. Install records no longer carry `exports`
 * `typecheck -r/--realize` is removed; `morloc dump placement` shows the
   same decisions
 * `morloc uninstall` refuses a module that installed modules import and
   names them; `--recursive` removes them together. A dry run refuses the
   same way
 * A file holding several modules has one root, which no other module of
   the file imports and which reaches all the rest. A module nothing
   reaches is refused rather than dropped with its errors, an import may
   not pick a module below the root, and a helper module may be imported
   only from its own file. Dropping a module silently could swap a
   program's own instance for a derived one
 * Native forms: a C++ alphabet is `uint8_t`, and Rust list parameters are
   slices (`&[A]`) or owned vectors, so sourced code written against the
   old forms must follow. A user struct field must hold its morloc type's
   native form, optionally behind a shared or owning pointer; any other
   shape is refused at build, naming both types. A number its native type
   cannot hold ends the run, where C++ calls, fields and constructors cut
   it silently. A generic Rust function sourced at a concrete `U64` or
   `I64` parameter no longer builds
 * A label (an argument whose value appears in a type, as a length or a
   column name) is unknown unless its value is read at the call. String
   and string-list labels are now treated as integer labels were. Swapped
   column names, a column returned under another's name, and vectors of
   the wrong length reached through a local alias, a higher-order
   function, a class method or an argument-free definition all typechecked
   and are now refused. Some valid programs are refused too, such as a
   call through a let or lambda alias: give the function the argument its
   type depends on. A suspension that chooses its own length can no longer
   be passed to a function typed `<IO> a -> <IO> [a]`
 * `r + Singleton f Int` requires that `f` is not already a column, and
   this now holds for names known only at run time, which could silently
   overwrite a column. Signatures state their row conditions, uses must
   meet them, and an undecidable condition is an error. An export with
   such a condition is skipped with a warning, like a generic one, but
   still compiled
 * `@try e` catches exactly the throws and errors of work written in `e`,
   judged on the source before rewriting; work bound outside fails where
   it is bound. A value that cannot be converted between languages always
   ends the run, and user code cannot catch it. The reply packet gains a
   status for it
 * An unknown Rust build parameter, such as raw compiler flags, in a build
   configuration or `MORLOC_LANG_PARAMS` stops the build instead of being
   ignored
 * A module installed from a directory records no commit. A package pin
   that meets such an install stops the install (`--force` replaces it), a
   snapshot pin warns, and a directory named on the command line outranks
   every pin. A ref on a directory that is not a repository is refused; a
   `.git` file, as in a worktree or submodule, now counts as a repository
 * Rust crates read from a path are compiled at every build and can no
   longer open files from their build script's output directory at run
   time; they must embed them
 * The shared Rust cache moves to `cache/rust-base` and holds only what no
   project can influence. A project that declares crates or configures
   cargo or the toolchain builds in its own `.morloc-rust` beside its
   sources, so its first build is longer. The old `rust-build` and
   `rust-standalone` caches are no longer read (`mim clean --crates`
   empties them)

New features
 * `morloc compile prog.loc -o prog` builds a pure morloc or Rust program
   into one static x86_64 Linux executable that runs with no morloc
   installed, even in an empty root. A term with a Rust and a foreign
   implementation uses the Rust one; a program that needs another
   language, a remote label, `@datafile` or a package setup script is
   refused with every term in the way, its places and the commands that
   need it. The build needs Rust's musl target and a gcc, and says what is
   missing
 * `@widen` retypes a value to a type that holds every value it may hold
   (a larger alphabet, `U8`, `Str` for an ASCII alphabet sequence, `[U8]`
   for a `Str`) and cannot fail. `@narrow` goes back and returns a `Try`
   naming the first byte outside the target. Both work inside lists,
   tuples, records and optionals, cost no copy where the native forms
   agree, and a wrong direction is a compile error. In alphabet
   composition a later member of one name replaces an earlier one
 * Stored data reads at wider types: an alphabet as `U8`, an ASCII
   alphabet sequence as `Str`, a `Str` as a byte list, in argument files,
   streams, `@load`, `@open`, handles and piped stdin. Symbols and UTF-8
   are still checked as the writer stored them, lengths as the reader
   declares them
 * `morloc dump [parse|types|placement|pools]` shows the program at one
   stage of the build's own code path: grouped operators, every node's
   type, each call's language and crossings, or each pool's functions as
   the translators receive them. `-t NAME` narrows to a term, `-l LANG` to
   a pool, `--ast` names compiler constructors. A failed build shows the
   last stage reached, and `dump parse` reports operator grouping errors
   rather than printing a misleading tree
 * `morloc list` is computed from the installed sources and cached. With
   no argument it lists installed modules and programs (version, library,
   commit, explicit or dependency, install time); `morloc list MOD` prints
   the module's functions and types, one declaration per line;
   `MOD:NAME` shows one name's source text, location and every
   implementation; `:NAME` finds the module that declares it; a quoted
   glob selects several modules. `-a` gives one tab-separated table of
   every entry, `-r` adds re-exports, `-d` docstring first lines, `--json`
   everything, and `--registered` the environment's programs
 * `morloc unregister`, `make --register`/`--replace`, `install
   --replace`, and `make --ssh` (which `install --build` passes through)
 * Sourced Rust functions that take `&str` or a slice of fixed-width
   numbers or an alphabet read the argument in place, without decoding.
   `usize` and `isize` stand for 64-bit integers, `Result<T, String>` for
   a `Try`, and optional and path parameters are lent, none with a copy

Changed
 * When equally placed definitions tie, the choice follows their
   structure, not definition or import order, and a tie between differing
   implementations, one in the program's own modules, warns at the use
 * Trace frames name the definition that actually ran, per language
 * Fixed lengths are checked on stream and IFile reads, as on packet
   reads. One process reading a handle at two types with different fixed
   lengths is refused at the second. Schema mismatch errors name the first
   differing position
 * A clause pattern that leaves out a constructor's fields (`f | Ok ys`)
   is an error naming the constructor and its field count
 * Definitions are specialized by the column names their uses give, so a
   wrapper around a column accessor compiles
 * A program's help description and command groups come from its own
   module, not the last or first module of its file
 * Builds swap into place atomically, the staging trees of killed builds
   are swept, and the build hook is no longer announced on every build
 * `-h` and rejected command lines leave no run directory behind
 * Pools keep freed heap for reuse and return it once idle, which speeds
   up streams of many short reads. Alphabet symbols are checked with a
   SIMD scan on x86-64
 * `morloc init` rebuilds the runtime whenever its contents change, where
   an unpacked or pre-edited source could look built; the first init
   after upgrading rebuilds the runtime crates. Init holds a lock on the
   shared build cache, its child programs hold its locks until they end,
   an interrupted init counts as none, a language whose setup fails is
   recorded as not built, and the wait for another init is announced. It
   runs cargo outside the calling directory. Lock files take their mode
   from the umask

Fixes
 * Any enumeration deriving `TotalInto U8` made every hand-written
   `TotalInto X U8` (such as root-py's `Bool`) a duplicate instance
 * An annotation with fewer arguments than its function made the
   typechecker loop until memory ran out
 * An argument over 64 KiB, or any table, was refused beside one read by a
   `@parse` handler
 * A `--debug` build ended runs that the plain build completes
 * Running a suspension whose type was not yet known let an integer reach
   a string parameter
 * A specialized R list form (`type R => (List Col) = "vector" Col`) was
   ignored by R's dynamic decoder
 * A run interrupted while finishing its output left its temporary files
   and shared memory, and a stack overflow in the dispatcher died
   silently
 * Two projects at one path sharing a cargo cache, as containers do, could
   be handed each other's Rust pool, local crate or C-linking crate with
   no error
 * Two installs whose homes share one state could mix their runtimes, and
   killing `morloc init` left a new runtime library beside the old Rust
   runtime source
 * Swapping two import lines could break a program that imported a helper
   module of another file
 * Installing a package with several modules in one file into a managed
   environment looked for a file per module

0.117.0 [2026-12-13]
--------------------

Breaking changes
 * A package is identified by its library and name. A package that names
   no `library` belongs to the reserved library `local`, and stdlib
   packages declare `library: std`
 * Generated types are named after the package that declares them, not
   its file. Sourced code spells them `mlc::types::<library>::<package>::T`
   in C++ (header `mlc/types/<library>/<package>.hpp`),
   `crate::mlc::types::<library>::<package>::T` in Rust and
   `mlc_types.<library>.<package>` in Python. The bare crate-root names of
   Rust `data` types are removed
 * An entry file inside a package is the module of its position, so a
   suite at `test/main.loc` builds with the package's dependencies; a
   module header naming anything else is refused. A package holding both
   `foo.loc` and `foo/main.loc` is refused
 * A program in no package whose `module` line gives no name is the module
   `main`, and installs as `main` rather than as a hidden `.<file>`
   launcher
 * The runtime environment contract is 1.1 (`MORLOC_WORKSPACE`,
   `MORLOC_EXPOSE_LIB_DIR`); mim compares only the major version
 * Unknown keys in `package.yaml`, a module config or `lang.yaml` are
   errors naming the file and key, so a misspelled version gate no longer
   disables itself. A missing `--config` file is an error rather than
   defaults, `~` in config paths is expanded, and `lang.yaml` must state
   `allow_string_null`
 * Sourced files that leave the package root through `..`, links leading
   outside a sourced tree, and FIFOs or devices are refused at build and
   install. A plugin language whose name or alias collides with another
   language is refused
 * An `eval` input may declare only one module
 * A byte list is one item, like a string: `-f jsonl` prints a returned or
   streamed `[U8]` as one line, and `@form list` or `@many` on a byte list
   is a build error. `@source inline @form bytes` is removed, since bytes
   on the command line are JSON. Arrow binary table cells print as base64
   rather than hex
 * An integer CLI default must be written as a plain integer (`1e2` and
   `2.0` at an integer type are build errors), an unsigned default above
   the type's range is refused at build, and a malformed directive value
   is an error rather than falling back to a default
 * Stream and file headers with language hints, as written by older
   builds, are refused with an error naming the file. `@append` and
   `@concat` add only data of exactly the header's type; open-length
   arrays appended to a file of fixed-length arrays were accepted and
   broke later loads
 * `view --schema` must name the input's exact type, and the output keeps
   the input's header
 * `@schema`, `@typeof`, `@lang`, `@version` and `@compiled` are string
   constants fixed at compile time; their argument is never evaluated.
   `@schema` gives the hint-free canonical text, the same in every
   language, and is a compile error on a type that is not concrete.
   `@typeof` keeps aliases and names generic variables `a`, `b`, ... in
   order. `@lang` is the language of the pool where the value is used.
   `@compiled` is one stamp per compilation
 * Hashes and cache keys depend only on the type a value has, not on how
   its schema is spelled. `@hash` of recursive values changes, and their
   cache entries miss once
 * A file or stream whose values hold functions is refused (STRM-10)
 * A tick name ending in a prime (`'a'`) is now a character literal
 * Checks that could not decide no longer pass the program. Newly refused:
   field access on a function, optional or primitive; a constructor
   pattern of the wrong arity or of another type; instances that may
   overlap through type-level arithmetic (`Vec 3 Int` and
   `Vec (m+1) Int`); a callback whose effect row variable may stand for
   IO, inside a pure function (EFF-13); `!` in a match scrutinee or guard
   of an expression-level `let`; loading or reading data that holds a
   function; a Vector length that would need a run-time check inside a
   recursive type; more than one Futhark source file. Unsigned
   definitions that are neither generalized nor used are now checked

New features
 * Several `data` types may share a constructor name (`data Boolean = T | F`
   beside `data DNA = A 'A' | ... | T 'T'`). A shared name takes its type
   from the signature, an annotation or the values it meets, and is an
   error naming the candidate types otherwise
 * `..T` in a `data` or record declaration includes the constructors or
   fields of `T`, and `hiding (...)` leaves some out
   (`data DNAX = ..DNA | N 'N'`). Included members keep their docstrings
   and directives, so one option record can be narrowed per command
 * `morloc stubs` writes the source files a program lacks: one declaration
   per sourced function, in the form the pool calls, with a body that fails
   when called. The comments carry the docstrings, the morloc signature and
   the native form of every type used. It never overwrites a file; `-o DIR`
   writes every stub under another directory, and `--print PATH` shows the
   declarations expected of one file
 * Alphabet types: a `data` type whose constructors are each a name and a
   character literal (`data DNA = A 'A' | C 'C' | G 'G' | T 'T'`). A
   sequence has the layout of a byte list, crosses between languages in
   bulk, and reads and writes in JSON as one string (`"GATTACA"`).
   Membership is checked wherever bytes enter a program. Pools hold an
   alphabet as an enum valued by its symbol in Python, a raw vector in R
   and a one-byte enum in C++ and Rust, where generated one-byte enums
   gain zero-copy `as_bytes` and `from_bytes`
 * Character literals: `'A'` and the escapes `\xHH \0 \n \r \t \\ \'`
 * `deriving (TotalInto U8)` on an enumeration gives each value's wire
   byte: its position, or for an alphabet its symbol
 * Workspaces: a build reads the package holding its entry file, and the
   members of the nearest `morloc-workspace.yaml` (or `--workspace`,
   `MORLOC_WORKSPACE`), from their working trees, so a change to a package
   and its dependents is tested before either is installed. A package's
   suite lives at `test/main.loc`, with its dependencies under `test-deps`
 * A byte list in JSON may be an RFC 4648 base64 string (standard or
   URL-safe, padded or not) as well as a list of integers, and
   `@encoding base64` makes a command write its byte lists as base64
 * `-f raw` writes a result's bytes to stdout: a `Str` as UTF-8, a list of
   fixed-width integers as little-endian elements, an alphabet sequence as
   its symbols
 * `@stdin`, `@mime` and `@render` accept alphabet sequences
 * The JSON Schemas served by `--json-help` and MCP admit exactly what the
   reader admits: sized integers carry their bounds, fixed-length lists
   their length, byte lists their base64 form, recursive types refer back
   to their declaration, and an optional admits null

Changed
 * A constructor pattern whose name belongs to one type fixes the type of
   the value it matches, so a match over it needs no signature
 * A value annotated with `T` is accepted where `?T` is expected
 * An input error names the command, argument and type, then what was
   expected and found, the jq path, the file line and column, and the
   option, record field, `@many` value or `@form list` line it came from,
   with a caret under the bad value. Arguments are counted from 1, as in
   `-h`. Echoed user text is quoted, clipped to 40 characters with its
   length stated, and escaped, so control characters no longer reach the
   terminal raw
 * An out-of-range list index is a failure `@try` catches in every
   language (with the matching root-cpp and root-r); C++ read past the
   buffer and R produced an uncatchable missing value
 * Generated C++ moves values at their last use instead of copying them:
   function-valued closure captures, a value kept in several places in one
   step, a whole value kept after a part of it was borrowed, and several
   call arguments reading one value. A C++ `data` arm is freed when a cheap
   field is its last read. Rust drops some clones
 * A match on a let-bound list literal never builds the list, and an
   element no surviving arm reads is not evaluated
 * Files a package exposes (headers, Python and R modules, shared
   libraries) are staged per build, so one installed package can no longer
   shadow another
 * Cache keys of records and recursive types cost about a quarter of what
   they did, and hash, show and compare in Python pools are about twice as
   fast
 * A JSON stdout stream still open when a run ends fails the run rather
   than leaving an unfinished array and exiting 0
 * `view -o` no longer empties its target when it fails
 * A failed reinstall restores what the setup script built, and the run
   log's `{version}` is the program's own
 * Ownership in generated C++ and Rust is checked on every build, adding
   up to about 15% to compile time on the largest programs

Fixes
 * An `eval` input could declare a second module whose `source`
   statements escaped the sandbox check
 * The NUL-in-string check was skipped for plugin languages
 * `morloc uninstall foo` also removed `foo-tools`, and accepted
   path-escaping names. A module installed from a clone now records the
   commit actually fetched. An integer `@default` of `1e1000000000`
   exhausted memory
 * Call-free exports of recursive type aliases returned wrong values and
   accepted ill-typed input
 * A file of a recursive type written by one build or export was refused
   when another reopened it
 * `Map Str (Box Int)` failed in Python and C++ pools; a sourced recursive
   alias through a transparent alias never finished compiling; a recursive
   helper over a phantom-parameter `data` type crashed code generation;
   the nexus lost a `data` arm's dimension, accepted nested tables and
   refused a record recursing through an alias
 * Assorted recursive-type failures: an `@unroll` default on a recursive
   type, nested suspensions, recursive closure signatures (a Rust panic),
   C++ records reached through cycles holding closures, an R pool's
   spurious "converts differently" error
 * C++ moved both a field and a field inside it out of one record, leaving
   one empty; a C++ debug frame dump could serialize a moved-from value; a
   function stored in a value and called after its last field read could
   crash
 * Rust builds were refused when a closure or do block captured a matched
   value, and a Rust let lent from a call and never read crashed the
   compiler
 * An export returning a `data` type or record holding a function shipped
   internal closure handles
 * In a do-block `let`, a `!` failed with an undefined generated name or a
   type error; each binding may now read earlier bindings
 * A `UInt` export failed on the pure nexus path; an R pool rounded
   unsigned literals above 2^53
 * A Packable type inside a `data` arm was missing from a command's
   wire-form help; a `@with` action on a command with an `@unroll` sum-type
   argument published no per-arm schemas; `/discover` and a sum field's
   published wire carried the hinted C++ text
 * A slice of a fixed-length array kept the input's length, so its packet
   claimed elements it did not hold
 * `view` ignored `--schema` on most conversions; a stdout sub-packet's
   header and a second stdout open of another array length went
   unchecked; an unparseable stdin schema silently became Nil; `@concat`
   could join a file renamed over its source
 * `@form bytes` reads of a fixed-length byte list never checked the
   length, and strided IFile slices skipped the checks on strings and enum
   tags
 * A cached C++ expression with no arguments generated zero-length arrays;
   a SLURM result whose schema could not be read skipped its check; each
   command-line token leaked a shared-memory block
 * A quote, backslash or control character in a C++ hint or record key
   broke the generated source
 * A missing source file is reported at its `source` statement in every
   language, Rust included
 * An error while desugaring a program was reported as "module main is
   declared twice"
 * A rejected command-line argument containing a space was reported as its
   first word, and text after a complete value (`3 4`) as a wrong value
   rather than trailing characters

0.116.0 [2026-12-02]
--------------------

Breaking changes
 * Namespace aliases are capitalized (`import geom as Geom`). Everything
   an import brings in under a namespace (terms, constructors, types,
   classes, methods and operators) is in scope only qualified, so bare
   names come from a plain import beside it. Programs using a lowercase
   alias, or a bare type or method that arrived through a namespace, must
   be rewritten
 * A dot written directly against a name or a closing bracket (`x.f`,
   `x.0`, `(e).f`) is a lex error rather than an application of a getter
 * A `(*)` module no longer re-exports what it imports under a namespace
 * A constraint must name a class declared in or imported into its module;
   a class the module never imported is an error instead of being silently
   dropped
 * `morloc typecheck` prints a signed export as the signature its author
   wrote, with its constraints, variable names and argument labels, rather
   than the type inferred for it

New features
 * `hiding` drops names from a whole-module import
   (`import geom hiding (area)`)
 * `morloc make --unsafe-skip-enum-check` lets a C++ match that tests
   every enum constructor skip its last test

Changed
 * Same-pool `map` and `fold` over C++ and Rust functions are several
   times faster: C++ function values are lambdas rather than `std::bind`,
   native manifolds are inlined, C++ pools build with
   `-fvect-cost-model=cheap` when g++ accepts it, and a leaf function
   records its trace label only when a failure unwinds through it
 * A crash report from inside a leaf function names its caller
 * Enum tags read from the wire are checked against the constructor count

Fixes
 * A negative literal used as an operand in Python and R is parenthesized:
   `(-2.0) ** x` was emitted as `-2.0 ** x`, which those languages read as
   `-(2.0 ** x)`, so results were silently wrong
 * A qualified constructor pattern matches only its own type: `B.Red` no
   longer matches a value of `A.Color`
 * Two namespaced modules exporting the same type name no longer leave
   that type unwritable
 * `morloc typecheck` prints a type-level list of strings with tick names
   (`['z]`) and a field projection as `ProjectField r "x"`, so its output
   reads back as the type it prints

0.115.0 [2026-11-29]
--------------------

Breaking changes
 * MessagePack is removed: `-f mpk` is gone, and an argument file that is
   neither a packet nor JSON is an error. A packet in the old MessagePack
   format is refused by name
 * Environment variables are renamed to say what they turn on, and units
   go in the name: `MORLOC_NO_SHM` is `MORLOC_SHM=off`,
   `MORLOC_SKIP_NULL_CHECK` and `MORLOC_SKIP_UTF8_CHECK` are
   `MORLOC_NULL_CHECK=off` and `MORLOC_UTF8_CHECK=off`,
   `MORLOC_EVAL_ALLOW_NO_AUTH` is `MORLOC_EVAL_AUTH=off`, and
   `MORLOC_INLINE_SIZE`, `MORLOC_DEBUG_CACHE_MAX`, `MORLOC_R_GC_BUDGET` and
   `MORLOC_FORK_HEAP_PAD` gain a `_BYTES` suffix. `MORLOC_TRACE` takes a
   topic list (`packet`, `ipc`, `arrow`, `all`) and replaces
   `MORLOC_TRACE_CLOSE` and `MORLOC_ARROW_STATS`; `MORLOC_SHM_STATS` is
   `MORLOC_SHM_STATS_PATH`. `MORLOC_PAR_POOL`, `MORLOC_PY_POOL` and
   `MORLOC_RUN_BASE` are removed. Setting a retired name is an error that
   names its replacement
 * Variables morloc sets for its own children use the `_MORLOC_` prefix,
   and test-only variables `MORLOC_TEST_`. This includes the ones mim sets
   (`MORLOC_ENV`, `MORLOC_BUILD_HOOK`, `MORLOC_PIXI` and others), so
   upgrade mim alongside this release
 * Environment variable values are parsed strictly: a value that does not
   parse or is out of bounds is an error rather than a silent default.
   A boolean is `1 true yes on` or `0 false no off`; a `_BYTES` size is an
   integer with an optional unit (`K`/`KiB` ... powers of 1024, `KB` ...
   powers of 1000); an empty path is unset. `MORLOC_WRITE_BUFFER_BYTES`
   below 4096 is an error instead of being raised to 4096
 * Setting `MORLOC_TMPDIR` no longer keeps the packet files written without
   shared memory; set `MORLOC_KEEP_FILE_PACKETS` for that
 * The environment manager contract is versioned (`env_version` in
   `morloc versions`): the compiler refuses a managed environment from a
   mim that does not speak it
 * Unused macros and functions are removed from `morloc.h`
   (`EXIT_PASS`, `EXIT_FAIL`, `BUFFER_SIZE`, the `json_buf_*` and
   `json_write_*` API, `quoted()`, and the MessagePack pack/unpack calls);
   `MORLOC_X_CATCH` is `MORLOC_X_TRY`

Changed
 * JSON output no longer escapes `/`, and writes backspace and form feed as
   `\b` and `\f`
 * The nexus checks every user environment setting before starting a pool,
   and no longer passes its own plumbing or the server's bearer token on to
   user code
 * Walk paths reject a field name starting with a digit, a tuple index with
   a leading zero and an index too large for the platform, as the compiler
   already did
 * Values crossing between pools with shared memory off travel as voidstar
   `.bin` files instead of MessagePack

Fixes
 * Setting `MORLOC_EVAL_AUTH` (formerly `MORLOC_EVAL_ALLOW_NO_AUTH`) to `0`
   no longer waives eval authentication
 * An empty `MORLOC_HOME` or `MORLOC_STATE` is treated as unset instead of
   as a path, and temporary files respect `MORLOC_TMPDIR`
 * The daemon's port file is valid JSON for a socket path holding a control
   character
 * Malformed packets (oversized call argument sizes, schema metadata running
   past its packet, a remote call argument without a schema) are refused
   instead of read past the buffer or aborting the process
 * The daemon's busy reply carries the same CORS headers as its other
   replies, and an MCP eval holding a NUL is refused as a 400 instead of a
   500
 * A failed shared memory volume is unmapped and its name removed
 * Fix assorted runtime error-path leaks and messages

0.114.0 [2026-11-27]
--------------------

Breaking changes
 * `MORLOC_RUST_DIR` is now `MORLOC_RUNTIME_DIR`
 * Language binding markers record every input a binding is built from
 * The deprecated `@literal` directive is removed
 * Support for `morloc-dependencies` in project yaml files is dropped
 * `morloc install` over HTTPS never prompts for a username or password
 * A language description can no longer name an external pool printer

New features
 * `morloc init --check [--lang L]` reports each language binding's state
   (ok, absent, stale, unavailable, outside-prefix) as JSON. It builds and
   writes nothing and takes no lock, so it runs in a read-only image;
   `lang-support` advertises it as `bindings_check: 1` (schema 1.1)

Changed
 * Init and `morloc make` check the installed runtime and bindings against
   the compiler: init rebuilds what disagrees, and make refuses, naming the
   binding, why it is stale and the command that repairs it
 * Init refuses a runtime source whose crates are at another morloc version
   or whose header differs from the compiler's, including a
   `$MORLOC_HOME/runtime` link to one, and rebuilds a kept runtime whose
   nexus reports another version; such a runtime used to install and then
   refuse every program
 * Init builds the runtime in a staging directory and installs it only once
   it has built and passed its checks, so a failed build leaves the
   existing install untouched
 * The Rust binding (`rustmorloc`) is installed by the compiler at every
   init, so generated Rust code always calls the binding of the compiler
   that generated it
 * The R binding refuses an R of another minor version, and the Python
   binding names the repair when its module will not import
 * A failed module fetch is reported as an install error naming the URL and
   passing on git's message

Fixes
 * Importing a non-existing repository no longer hangs on git's password prompt
 * A local install at `@branch:<name>` works for a branch other than the
   one checked out ("pathspec did not match")
 * An incremental init keeps the home's SLURM and sanitize settings instead
   of turning both off
 * A failed runtime build no longer leaves a home with a new header beside
   the old libmorloc
 * A launcher path occupied by a directory is refused before any pool is
   compiled, instead of escaping as an uncaught exception after the build

0.113.0 [2026-11-24]
--------------------

Breaking changes
 * A streaming command returns `Collect a` instead of `()`: write its
   signature as `<IO> (Collect T)`. `@stdout` is now a bracket,
   `(OStream a -> <IO,e> b) -> <IO,e> (Collect a)`, and each path of a
   streaming command ends in exactly one stdout source; several `@collect`
   sites on one path, or streaming and then returning a value, are build
   errors
 * Installed modules are namespaced by library: `import x` names module `x`
   of the standard library, `import l/x` names module `x` of library `l`,
   and each resolves to one path with no fallback search. A module's
   library and name come from its package.yaml. Libraries `std` and `bio`
   ship with every environment; others are registered by their first
   install or by `morloc library add`, and a morloc-deps entry may name an
   exact `source`
 * The package.yaml `dependencies` field is removed and refused, even when
   empty: link names move onto the cpp-deps entry that provides them
   (`libs`), tool executables onto tool-deps (`bin`)
 * Python `data` values are generated classes: an enumeration is an
   `enum.Enum` whose values are the wire tags, and each constructor of
   another `data` type is a frozen dataclass, built as `Shape.Circle(r)` and
   matched with `case Shape.Circle(r):`
 * A user-written Rust enum mapped to a `data` type holds one field per
   morloc field in each tuple variant (in a Box or an Arc where it
   recurses), not one Box of a tuple of the fields; `rustmorloc::RecBox`
   is removed
 * A generated recursive C++ or Rust record is a handle to shared fields:
   C++ reads them with `->` and builds one as `R{{...}}`, Rust reads them
   through Deref. A generated Rust `data` arm is named `D_C`
 * A Python or R record or object form written as `"struct"` is an error
 * Python environments require pydantic v2
 * The schema text of some recursive types changed, so files written with
   them by an older build no longer load

New features
 * A record needs no per-language form: C++ and Rust get generated types
   named after their declaring module, which sourced code can name.
   Parameterized records and `data` types are templates or generics, named
   at their arguments (`Container<int>`, `Choice<i64>`)
 * `record Py => R = dataclass` or `= pydantic` makes a Python record a
   frozen generated class; `dict` remains the default
 * `morloc types FILE.loc -o DIR [--lang L]` writes a program's generated
   types for outside programs: a C++ header tree, a Python package and a
   Rust crate
 * cpp-deps and rust-deps entries take `namespace` and `import` keys, so a
   generated type may hold a dependency's types
 * `morloc-nexus file --repair` closes an unfinished stream file with a
   REPAIRED footer that readers accept and `@concat` carries forward
 * A sourced Rust function may take each argument as `T`, `&T`, `&str` or
   `&[A]`; an argument at its last use is moved in
 * A sourced C++ function may take an argument at its last use by rvalue
   (`T&&`), and `mlc::give` hands a function value a batch the caller will
   not read again
 * A streamed `@render` handler may return `[Str]` or `[[U8]]`
 * Python 3.14 is supported
 * A program can be started through a symbolic link to its launcher

Changed
 * A Str is valid UTF-8. Invalid bytes built in C++ or R, or Python bytes
   given for a Str, fail the call, naming the language and the byte, where
   output used to print an empty body and exit 0; R converts latin1 and
   other locale strings to UTF-8. Data from outside is checked as it is
   decoded
 * Raw stdout (`-f raw`) writes a program's text without scanning it
   again; each language checks a Str when it is built, which is where an
   invalid byte is now reported
 * A stream file whose writer failed is refused by readers. A failed run
   ends its packet stdout with a FAILED footer, as does a run whose stdout
   stream did not finish, which now fails; `-o` replaces its file only when
   the run succeeds
 * A `@write` batch that fails before any of it is delivered writes
   nothing; one that fails later fails the stream, which refuses further
   writes with the cause
 * Python and C++ exceptions keep their own type through morloc calls and
   closures, so code that catches them around a callback works
 * `@form list` input is one value per line and one per cell, with one
   delimiter chosen for the whole file; a type error is reported naming the
   line, field and expected type instead of trying another reading
 * R values with no morloc form are refused: NA in a Str or Bool, an empty
   vector where one value is expected, a record missing a field (a missing
   optional field is written as null)
 * A missing IFile is refused before the command runs wherever the argument
   holds it (list, optional, record field); an open that fails names the
   path
 * A program started while `morloc init` replaces the runtime exits 75
   asking to be run again, instead of crashing
 * Native builds in a managed environment add its include and library
   directories and a run path themselves, so any compiler, macOS included,
   finds provisioned packages; a declared header or tool that does not
   resolve is refused by dependency name before compiling
 * An exception escaping a thread that user C++ code started ends the pool
   with the internal error status instead of SIGABRT and a core dump
 * A Python record literal is a dict, not an OrderedDict
 * A command starts only the language pools it calls, not every pool in
   its program
 * A failed send to a pool names its reason (OS error, peer ended, or
   stalled)

Typing
 * Eq and Ord carry all six comparisons as methods, and a type with no
   instance gets derived ones where it is compared; comparing values that
   hold a function, handle, stream or table is a compile-time error
 * Each use of a class method selects exactly one instance. A class
   argument left an unsolved type variable is an error at the use, so
   adding an instance elsewhere never changes what a module means
 * Every signed definition and instance method of every module is checked
   against its signature, used or not; an unsigned top-level definition is
   checked where it is defined
 * An unsigned top-level definition is generalized, Haskell 98 style with
   no monomorphism restriction. Integer literals are any Integral type and
   real literals any Numeric type, defaulting to Int and Real
 * A constraint on a variable its signature's type never mentions is an
   error; a literal at a constrained variable of an export is no longer
   defaulted to Int
 * A signature's row and string variables are held rigid in its body
 * Whether the caller or the function chooses a length is decided by
   polarity: any argument occurrence makes it the caller's, so a callback
   may be handed a length the callee chooses
 * `a -> (b -> c)` is `a -> b -> c` everywhere, through aliases too, so the
   lengths of such arguments are checked on the command line
 * A top-level name that collides with a class method in scope is refused
   instead of silently bypassing the method
 * A recursive type whose nesting grows (`Nest [a]`, `Perfect (a, a)`) is
   refused instead of exhausting memory; a recursive type holding packed
   values is refused where its packer would run only at the top level
   (Python, R, user-mapped records), while generated C++ and Rust records
   holding them now cross between languages
 * A native form whose parameter list is out of order or repeats a name,
   or whose `$N` names nothing, is refused where it is declared
 * A per-language form declared for specialized arguments
   (`type R => (Map Str b) = ...`) holds only at those arguments
 * `Tuple<k>` names are reserved and must be applied to k types; a user
   type whose name starts with "Tuple" is no longer taken for a tuple
 * An intrinsic given extra arguments applies its result to them, giving a
   located type error instead of an internal error
 * A where-binding used twice is one value to the length checks: the row
   count its call chooses is the same at every use
 * A program's own source of a term shadows an imported module's source of
   it in the same language, instead of being ambiguous
 * A length a call chooses at run time that a body cannot rely on is
   reported as such (DIM-10), not as a signature failure naming `?n`

Performance
 * Typechecking is linear in a definition's method uses, checks a
   polymorphic definition once instead of at every use, and no longer
   realizes generic exports: installing a library of generic functions
   took over 2.8 GB
 * Long let chains compile in linear time
 * R pools start by parsing the whole file: a 16,600-line pool started in
   12.6 s and now takes 0.4 s. Long `&&` and `||` chains no longer stall an
   R function's first call
 * Calls into Python and R keep their connections open, and schemas are
   parsed once per process
 * Python and R calls passing values of tens of KiB are 13-24% faster
   (fork-pool workers keep heap headroom; `MORLOC_FORK_HEAP_PAD` sets it)
 * C++ parallel maps run on a persistent worker pool, so small maps no
   longer pay thread startup
 * Short runs end about 20 ms sooner, and runs with output streams up to
   100 ms sooner
 * Generated C++ and Rust copy far less: values move at their last use, a
   packed value is unpacked once rather than once per field (a C++ packed
   list was unpacked twice per element), and a fold step takes its
   accumulator rather than a copy, which was quadratic in the batch count
 * `@fold` keeps its accumulator native in the pool running the step, and
   a whole-list `@collect` gathers in memory when its handler is in the
   same pool
 * `@write` batches are encoded straight into the output buffer in every
   language; `@save`, voidstar output and IFile slices avoid whole copies
 * Reading a compressed stream uses about a quarter less CPU: decoding
   ahead of the reader runs on at most two threads instead of every frame
   worker, with the same wall time
 * A Python `@load` of a whole list decodes the file where it lies, about
   14% faster
 * Shared-memory volumes are sized to the request, and on Linux a large
   block's pages are given back when it is freed

Fixes
 * Long guard chains and `&&`/`||` chains no longer exceed the nesting
   limits of R (about 60 guards), Python (100) or the nexus manifest (128)
 * Several threads may write one stdout or stderr stream, and forked
   producers (multiprocessing, mclapply) may stream to stdout; batches were
   dropped while the command exited 0
 * A sequential fold keeps its order, a failed sink put fails the command,
   and C++ threads folding through a Python pool work
 * A reused connection to a pool no longer fails a call as the pool's
   death (on macOS as "Socket is not connected")
 * A forked C++ or R child ends at the call it was forked in instead of
   running on into later calls
 * Fix a C++ memory leak in programs that pass function values (141 MiB
   over 4000 calls)
 * A stale shared-memory reference is refused instead of read or freed
 * Decoding a record whose last field is a unit through JSON or msgpack no
   longer corrupts a string or leaks a block
 * An out-of-range enum tag in data read from outside is refused instead
   of dropped or passed on
 * A malformed packet stream on stdin is an input error instead of an
   abort
 * The HTTP server no longer routes a long command or binding name by its
   first 255 bytes
 * Function values over packed types cross between languages
 * A value passes through a pool that has no native form for it
 * A user instance over a list is called instead of being bypassed by the
   nexus's native list handling
 * Sourced Python files differing only in `-`/`_` or case get separate
   bindings, and files with uppercase names or in dotted directories load;
   a Python source with no file reaches only a real builtin
 * A sourced function may share a name with a generated local
 * One foreign function may implement several terms
 * An instance at a function type receives converted callbacks
 * A specialized type form or alias binds each variable to its own
   argument (`P Int Real` printed 2 for a stored 2.75)
 * A function called with one variable for two parameters builds
 * Generated code no longer reuses a variable name
 * IFile field walks over files of several sub-packets return complete,
   correct results
 * Records and `data` types with Nat parameters, phantom parameters, fields
   through an alias, packed arms, or nesting at their own arguments build
   in C++ and Rust
 * A generated record with a field of alias type builds as a record
   literal in C++ and Rust; generated Rust records derive Debug, PartialEq
   and Default where their fields allow it, and generated C++ records
   compare with ==
 * A sourced file may name any generated type of a module it is compiled
   with, used by the program or not
 * Rust: operators on borrowed operands, generic optional and tuple
   arguments, `.[i]` and `.[i].field` on an IFile, binds over non-Clone
   payloads, and user records written by intrinsics build; a runtime panic
   is no longer taken for a user panic, or the reverse
 * C++: Bool streams on macOS, patterns returning function values, and
   newtype forms over records build; a Str newtype held as a byte vector is
   checked for UTF-8
 * Python writes -2^63 and similar integers in their shortest form, and an
   integer too large for a Real field is an error, not -1.0
 * Under `MORLOC_SKIP_UTF8_CHECK`, raw stdout and render actions on a
   streamed command write the exact bytes the program built instead of
   failing them as "data read from outside"
 * `morloc install` refuses a module that fails to typecheck, naming it,
   instead of installing it with no exports
 * A refused or malformed package.yaml is reported as an error naming the
   file, not as a Haskell exception
 * An error at an export of a `(*)` module names the module instead of
   reading as a compiler bug
 * A docstring error such as a reserved `@render` long name is reported
   alone, without a misleading hint about where parsing stopped
 * A Python `@load` of a list whose elements hold an enum no longer crashes
   the pool, and a single enum value saved with `@save` loads back with
   `@load`
 * Two builds sourcing the same Python file no longer fail on its stale
   bytecode

0.112.0 [2026-11-01]
--------------------

New features
 * A command's input is checked against the dimensions its type states
   before the command runs: shared vector lengths, label values, lengths
   written as expressions (`Vector (n + 1) a`), matrix and tensor headers
   and table row counts. A mismatch is bad input naming the argument (exit
   1 on the command line, HTTP 400 over the API)
 * A newtype's representation may label its header integers with its Nat
   parameters: `newtype Matrix (m :: Nat) (n :: Nat) a = ((m@Int, n@Int),
   Vector (m * n) a)`
 * `morloc make --debug` also checks the lengths of values passed between
   pools; other builds no longer do
 * `morloc make -X py:check=on` compiles each sourced Python file and fails
   the build on a syntax error

Changed
 * A program refuses to run when a Python or R file it sources has changed
   or gone since it was built, naming the file; rebuild it with `morloc
   make`
 * `morloc install --force` rebuilds the installed programs whose sourced
   files the install changed; `--no-rebuild` lists them instead
 * A label inside a type other than a whole signature argument or a newtype
   header is an error; it was silently ignored
 * The length of a run-time value, or a label whose argument is not a
   literal or the caller's own label, must meet every condition a body puts
   on it for all its values; state the relation in a signature, e.g.
   `w@Int -> Vector (m + w - 1) Int`, and the input is checked for it
 * A dimension that only a signature's result names (`sliceRows :: ... ->
   Table n r -> Table m r`) is one the function chooses: two calls no
   longer share it, and a body may not claim it equals another length
 * A label on an unsigned type (`n@U64`) is known to be non-negative, so
   `width :: n@U64 -> Int` may pass `n` where a dimension is expected
 * A dotless import (`import m`) names only an installed module; import a
   local module with a leading dot (`import .m`). When no module is
   installed and a local file has the name, the build fails suggesting both
   fixes rather than downloading a registry package of that name
 * A match that misses a value is an error naming what it misses; a clause
   that can never run is a warning
 * A tuple or record pattern must fit its value, also where the value's
   type is inferred: a tuple of exactly the pattern's width, a record with
   its keys. `\(a, b)` applied to a triple is an error
 * A binding whose computation needs its own value (`a = b + 1; b = a + 1`)
   is an error; a value in the `where` block of a recursive function is
   accepted
 * Several implementations of one term are rejected only where they
   provably differ
 * `\'` and `\"` are valid escapes in every string literal

Syntax and typing fixes
 * A block opened mid-line ends before a `,`, `;`, `:`, `|` or `where` that
   belongs to the enclosing construct: `(do f x, 1)`,
   `t x = do f x where ...`
 * String literals: escapes after an interpolation hole are decoded, every
   multiline literal is dedented, and a brace inside a nested string or
   record in a hole no longer ends the hole
 * A getter on a value whose type is inferred keeps every field and tuple
   slot it reads: a caller passing a record without one is rejected, naming
   the field, instead of failing at run time
 * Fix crashes on cyclic value bindings and on comparing a lambda
   implementation with an alias
 * An `@rsize` that leaves no argument for the last call group is rejected
   at the source declaration

Diagnostics
 * User errors that have only a source position, parse errors among them,
   are no longer reported as compiler bugs
 * A duplicate constructor in a file with no `module` header is reported as
   one

Fixes
 * A sourced Python file edited within a second of its last run, keeping its
   size, no longer runs as its old version after a rebuild, and no longer
   caches the old version's results under the new build

0.111.1 [2026-10-27]
--------------------

New features
 * The realizer places calls minimize crosses between language pools; ties
   prefer C++, Rust, Futhark, Python, R
 * `morloc typecheck --realize` lists where each call is placed

Changed
 * Functions passed to or returned by foreign functions are called with all
   their arguments at once, however parenthesized; only `rsize` splits calls
 * A function made by foreign code stays in its language; sending one to
   another language is refused at build
 * Retire the old `<field>:` style docstring syntax
 * In Python a list is always a Python `list`, `[U8]` and lists of
   constructors without fields included, whether built or received; a
   compact byte buffer is `Vector n U8` (a numpy uint8 array). Declaring
   another Python form for a list is an error
 * In Python a numpy array that a literal builds or a pool receives is
   read-only; call `.copy()` to change one
 * In R a `Vector n D` of constructors without fields is `raw`, like
   `Vector n U8`; `[D]` stays a factor
 * A Packable instance gives a language both `pack` and `unpack`, or
   neither, where the type has a form of its own there

Docstrings and diagnostics
 * Docstrings above items of a `source (...)` list, above `%inline` items
   and above operator items are read instead of silently dropped
 * A docstring that documents nothing is warned about (in your own modules)
 * `@name` above an item that already names its foreign function, or two
   docstring blocks above one item, is an error
 * `morloc typecheck` and `morloc dump` print warnings
 * Scripts without a module header report errors at the right line

Fixes
 * A function passed through a Morloc function into another language's
   higher-order function (e.g. `pmapWith` in parallel-rust) no longer fails
   to compile with a compiler bug
 * A C++ or Rust function that returns one of its arguments no longer fails
   to compile (C++) or frees it twice (Rust) when the argument is reached
   through a let or a foreign call
 * An R pool that receives many tables within one request collects them as
   they pile up (`MORLOC_R_GC_BUDGET`)
 * In strict conda mode, `morloc make` refuses a compiler or cargo from
   outside the environment, naming it, instead of failing deep in a build
 * Recursive functions returning functions, Rust closures returned after an
   effect, and some `--debug` and cache builds no longer hit compiler bugs
 * A literal has exactly the form of the same value received from another
   language: in Python a Vector has its exact numpy dtype (uint8, int32,
   float32, ...), and in R a list of scalars is an atomic vector (U8 `raw`,
   I64 `integer64`, ...) where it was an R list; an element out of range is
   an error
 * `@read`, `@load` and `@unpack` give a nested Packable value its form at
   every level (`[Set Int]` reads as a list of sets), and C++ compiles lists
   of records holding a Packable field
 * A list field marked `@many` in an `@unroll` record takes several values
   after one flag (`--lang r py`) or a repeated flag
 * An `@unroll` record passed to a function written only in Morloc no longer
   fails with "record source must be a JSON object"

0.110.1 [2026-10-23]
--------------------

New features
 * `@form table` reads a headed CSV, TSV, Arrow or Parquet file into records or
   a Table, binding columns by name; the delimiter comes from the header, not
   the file extension
 * `tool-deps` in package.yaml declares external programs (conda/bioconda)
   that a module runs; they are solved into the environment and put on PATH
 * Daemon, MCP and front-end calls take arguments by name and fill defaults
   exactly as the command line does
 * Every interface selects output actions the same way: MCP can run every
   action, a bare call runs `@default`, and `@render` output is raw bytes
 * `@mime`-typed values are written as their bytes on the command line
   unless `-f`/`-p` is given
 * Labels (`lab@f`) wrap exactly one call or run, and SLURM dispatch works
 * Command help lists output actions in their own section and marks the
   `@default` one; `--json-help` carries `@epilogue` blocks
 * Newtypes get `unpack` for free, `deriving (Packable)` adds `pack`, and
   `deriving (Eq, Ord, Show, Hashable)` builds instances that agree in every
   language

Language and typing
 * `|` clauses, `match` and refutable `<-` binds can match fixed-length lists:
   `[]`, `[x]`, `[0, y]`
 * Type aliases are fully interchangeable with their expansions (constructor
   patterns, higher kinds, Nat slots, recursive aliases over data types)
 * Alias declarations are checked: no free type variables, no duplicate
   declarations, argument kinds and arity must match
 * Dimension equations must have a natural-number solution (`m + 1 = 0` is an error)
 * A type variable nothing determines is a located error, not a crash
 * A term has one signature; a local signature for an imported name replaces
   the imported term instead of mixing implementations
 * Numeric literals inside lists, tuples and nested calls wait for their type
   (`pair 7 (toR n)`, `pair [7] [half]`)
 * Effect-polymorphic recursion works (a pure base case no longer closes the row)
 * A record literal may be the first statement of a `do` block
 * Rust host code holds morloc function values as plain
   `Arc<dyn Fn(&A..) -> R + Send + Sync>`, so closures, partial applications
   and recursive values can run on threads (breaking: `MorlocFnN` and
   `.callN` are removed)
 * `&&` and `||` short-circuit in every language and cannot be redefined
 * A package's local imports resolve from the package itself, so an installed
   package with submodules can be imported
 * A record meets an anonymous record type only in the same field order
   (fields were matched by key and silently swapped)
 * Brackets index only lists, `IFile`s and types with an indexing instance
   (a newtype over a list needs its own)
 * Two commands may not share a name, even in different groups
 * `@datafile` takes a literal path and resolves to the same absolute path
   in the nexus and in pools
 * Sourced names no longer collide with the pool's own names in Python, R
   and Rust; names starting `__mm_` or `__morloc` are reserved

Removed
 * Julia support
 * `@savem`; at an optional text type `@load` reads `null` as Null
 * C++: a sourced function may not take an argument by non-const `T&`, and
   every mapped type must be a value (no pointers, references or views)

Errors
 * A conflicting type declaration error shows every declaration in conflict
 * Every error reply carries a class; a top-level `Err` fails the call on
   every interface, and oversized requests get 413
 * Error traces list only morloc functions, at their definitions, with
   repeats collapsed; `--debug` frames name sourced functions and their call
   sites

Security and robustness
 * A daemon serves eval, typecheck and bind only with `--eval`, and over HTTP
   only with a token
 * Malformed call bodies are rejected instead of running with no arguments
 * Served calls cannot read the server's stdin; streaming to stdout over a
   daemon or MCP fails instead of losing output
 * `/health` needs no token
 * Calls through the front end are no longer cut off after 60 s
 * A caller no longer waits forever on a callee that died
 * A closed stdout pipe ends the run with status 141, not "run failed"
 * Python pools always use forked workers (`MORLOC_PY_POOL=thread` is gone);
   Python and R share one pool scheduler
 * Served calls refuse any path that reaches the server's stdio
   (`/proc/<pid>/fd/1`, a link to `/dev/stdout`, ...)
 * A C++ pool ends (status 70) when the machinery between pools fails, even
   if user code catches `std::exception`

Performance
 * Connections into C++ and Rust pools are reused (Python -> C++ call 53 -> 32 us);
   Python workers accept their own connections
 * Idle pool workers stay for 60 s before retiring
 * A starting pool is seen ready as soon as it answers
 * Daemon HTTP requests parse in bulk (trivial request 840 -> 350 us)
 * Output streams are written by one writer in the nexus; compression and
   decompression run as parallel frames on every core, and `@next` decodes
   batches in place
 * Total memory queued by a process's output streams is bounded at 1 GiB
 * Rust copies numeric vectors in bulk; the Python encoder is faster
 * MCP over HTTP and the front end serve calls concurrently
 * Rust no longer clones values unwrapped from a fresh `Try`, and `Ok`/`Err`
   unwraps move instead of copy
 * Recursion written in morloc reaches the language's own maximum depth in
   C++, Rust and Python, and 80% of it in R (C++ 14x, Rust 11x, R 15x and
   Python 2x deeper than before); failure traces no longer cost a handler
   or an extra frame per call
 * C++ and Rust pool workers get the main thread's stack (`ulimit -s`,
   8 MiB by default), so sourced recursion goes 4x deeper
 * Rust loops over user-mapped data types no longer copy the rest of the
   value on every step
 * A Rust tail loop that walks into a value it was given no longer copies
   the value first, and a Rust function that keeps an argument takes it from
   its caller instead of copying it, so deep values take no extra stack
 * C++ data types hold their constructors in plain `std::shared_ptr<const T>`,
   and a deep value morloc builds is still released in bounded stack;
   `mlc::rec_ptr` is removed
 * C++ and Rust move a value into what keeps it (a let, loop slot, record,
   closure or by-value argument) at its last read instead of copying it
 * Large list arguments to pure commands load in linear time (320k strings
   7.5 -> 0.44 s)

Fixes
 * JSON floats round trip exactly; an out-of-range F32 is an error
 * A host function sourced twice with different signatures is called by the
   right one
 * An alias of a top-level constant no longer crashes the compiler or calls itself
 * Rust pools build online when the lock does not pin every crate
   (`CARGO_NET_OFFLINE` still forces offline)
 * A record with a phantom parameter mapped to one Rust struct builds
 * A shared definition realized in another language no longer breaks its Python caller
 * Class methods in record literal fields resolve their instance
 * A Rust record field can be read from a struct with its own `Drop`; the
   struct must hold exactly the record's fields
 * A compressed packet under 1 MiB is checked against the requested type on
   load, and a packet named `.json` or `.mpk` loads as a packet
 * `view --pattern` group projections (`.[0:2].(.0;.1)`) read the right fields
 * A pool keeping a large argument the daemon read no longer reads freed memory
 * Rust pools build with typed tables, and merging pools keeps the
   environment's Cargo lock consistent
 * R: integers outside R's range fail at the boundary instead of corrupting;
   the R shim builds against R 4.5+

0.109.0 [2026-10-07]
--------------------

New features
 * Add `@parse` docstring entry to specify a formatter 
 * Output actions take a path (`--fasta=out.fa`) and there can be multiple
 * `@collect` handlers can fold a stream
 * Tables: `-f jsonl` and `-f tsv` output, CSV/TSV piped in on stdin, and table
   commands served over MCP
 * New table helpers: `addCol`, elementwise vector arithmetic, and a `|>` pipe operator
 * `@parse` streams `IStream` arguments while the command runs, so a huge or
   endless input can be consumed (or sampled) as it is parsed

Language and typing
 * Instances can declare contexts
 * Records are nominal, and field order is part of the type, so a column reorder
   is caught when you compile
 * Function, effect and optional type aliases work anywhere, including inside row operators
 * Class methods are resolved from the argument's type, so `unpack v` no longer needs a signature
 * Each argument and each `where`/`let` value is evaluated once, not once per mention
 * A type name means the declaration in scope where it is written: an imported
   function's signature may name types the importer never imports, and two
   modules may each declare a type of the same name (shown as `lib.P` where
   they overlap)
 * A type name that is neither declared nor imported is an error; a type given
   only per-language forms needs a general declaration (`newtype Map a b`)
 * Importing a type and also declaring one of that name is an error
 * Effectful functions are adapted for host languages wherever they are built
   (inside records, lists, callbacks, recursive helpers), not only when
   written as a literal lambda in the host call
 * Function values returned by patterns or computed by intrinsics can be applied

Security and robustness
 * The daemon's HTTP listener binds loopback by default; any other address
   (`--http-host`) requires a bearer token unless `--allow-no-auth` is passed
 * Remote MCP and daemon clients are bounded by request deadlines and
   connection caps; sockets, logs and the binding store live in a private
   per-user directory
 * The daemon refuses internal commands at `/call`
 * A panic in user Rust code fails only that call (catchable with `@try`), like
   an exception in C++ or Python; an internal error in any morloc process ends
   it with exit status 70
 * C, C++ and Rust source names must be identifiers (`a::b` allowed); any other
   string is refused instead of being pasted into the pool
 * Pools end with their nexus however it dies (SIGKILL included), and shared
   memory and temp files are reclaimed after crashed or forked processes
 * macOS: pools, streams and shared-memory cleanup now work and are tested in CI

Performance
 * Deeply nested definitions build and typecheck in linear time and memory instead of exponential
 * Shared memory is freed as soon as a value is read, so long loops and multi-table pipelines stay flat
 * Tail-recursive loops call functions from their own pool directly (100k iterations: 5 s -> 0.2 s)
 * Stream compression runs in parallel behind the writer, and streams copy each batch less often
 * Generated C++ and Rust code no longer copies values it only reads or moves
 * C++ and Rust pools no longer grow with the number of cross-language calls

Fixes
 * Point-free and computed commands now return correct results in C++, Rust, Python and R
 * Values that would overflow on narrowing (e.g. F32, compression level, UInt64)
   now raise an error instead of silently wrapping
 * Stream reads no longer corrupt pointer-bearing values; stdout streams read back as `IFile`
 * Terminal actions work on imported, aliased and branching commands
 * Shared-memory allocation is now safe across processes; stray pointers fail
   instead of reading memory
 * Memory leaks fixed: BigInt JSON, stream/`IFile` reads, C++/Rust packet handling
 * `where` bindings are lexically scoped and no longer capture names at the call site
 * Sum-type naming fixed in C++ function types and records
 * Bug in R codegen caused by R laziness
 * a `data` value whose constructor holds a function, or a custom-packed
   type, crosses between languages (non-recursive types only)
 * a function-typed `@throw` bound by name (`f = @throw "..."`) builds and
   raises when applied
 * a parameterized `data` mapped to one unparameterized C++ or Rust name and
   used at two types is a compile error rather than a crash
 * Rust sourced functions can run named morloc functions on threads
 * `@stream` on an `IFile [a]` yields elements of type `a`
 * A failed refutable bind on a `Try` throws the `Err` message
 * Python can source a file whose path lies outside the program directory
 * `morloc init -f` keeps the installed runtime if the new build fails
 * Clearer errors for an unreadable `IFile` argument (names the argument and
   path) and for a record declaration missing from a pool; the `-o` file is
   not created when arguments fail to parse


0.108.1 [2026-09-18]
--------------------

Fix signal handling in macos

0.108.0 [2026-09-18]
--------------------

Fix many issues with recursion

   * schema recursive labels now are uniquely indexed
   * recursive libmorloc functions are now iterative with recursive depth bound
     only by memory
   * fix quadratic case with unnecessary serialization
   * partial solution to pure nexus recursion, still runs in a pool

0.107.1 [2026-09-16]
--------------------

 * local deps fixes

0.107.0 [2026-09-16]
--------------------

 * `morloc make --install` and `morloc install --build` provision declared
   dependencies and languages inside a managed environment, as `morloc make` does
 * a sourced Python file is one module under its own dotted name: user code
   importing it (`from app.main import x`) shares its globals, and relative
   imports inside a sourced package file work

0.106.1 [2026-09-15]
--------------------

 * fix a worker race condition

0.106.0 [2026-09-15]
--------------------

 * tier generated-program help by repeating -h (-h, -hh, -hhh)
 * harden the bare `Table`
   - CSV columns bind to a declared schema by header name, not position
   - a JSON table literal whose numbers do not fit the declared width is refused
   - a `Str` column accepts numeric data, rendered as text
   - `@cache` works over tables, and a closure may capture one
   - a damaged Arrow, Parquet or CSV file is refused instead of ending the pool
   - a declared table column must be a primitive, `Str`, or an optional of one

0.105.2 [2026-09-14]
--------------------

 * speed up Rust builds and better workflow caching

0.105.1 [2026-09-14]
--------------------

 * macos-specific bug fix
 * add benchmark for deep data recursion

0.105.0 [2026-09-14]
--------------------

 * heavy testing and debugging of cross-pool closure codegen
 * slightly better table support
   - support snappy/zstd compressed Parquet files
   - zero copy cross-table immutable table support (copy on change)
     - `MORLOC_ARROW_NO_BORROW=1` disables this
     - `MORLOC_ARROW_STATS=1` reports bytes copied
   - table schemas are enforced at every pool boundary
 * other bug fixes

0.104.0 [2026-09-13]
--------------------

 * correct doctrine for effects
 * allow `@epilogue` for commands, not just programs
 * fix Futhark build issue
 * many bug and formatting fixes

0.103.2 [2026-09-12]
--------------------

 * Pin <2 for conda cxx-compilers

0.103.1 [2026-09-12]
--------------------

 * a Python source file named after a standard-library module (`ast.py`,
   `json.py`) no longer answers later imports of that module in the pool
 * `@try` around a handle-returning intrinsic (`@open`, `@stream`) builds
   in a C++ pool under clang, so the same program compiles on macOS

0.103.0 [2026-09-12]
--------------------

Sum types
 * `data` declares a closed set of alternatives, and a constructor is a value
   of that type: `data Color = Red | Green | Blue`. Constructors may carry
   fields: `data Shape = Circle Real | Rect Real Real | Dot`
 * A value is eliminated by pattern matching, in a `|` clause set or in a
   `match` expression; clauses are checked for exhaustiveness and redundancy,
   and a constructor pattern nests inside another. A getter into a
   payload-bearing type is rejected, since which fields exist depends on the
   tag
 * A `data` type may be recursive, through a container (`data Rose a = Tip a |
   Branch a [Rose a]`) or mutually with another `data`, and a record may sit
   on such a cycle, so an abstract syntax tree is declared as it is written
 * A `data` type takes parameters, and its per-language form is a template
   instantiated per use (`Box Int` is `MyBox<int>`); a non-regular type is
   reported rather than expanded without end
 * Constructors travel with their type across module boundaries: exporting
   `Color` carries `Red`, `Green` and `Blue`, a selective import brings them,
   a re-export passes them on, and one imported under a namespace is written
   `p.Red` in expressions and patterns alike
 * Every backend has a native form, generated when the declaration names
   none. An argument-free type is an int-backed enumeration in Python, an
   ordered factor in R, a scoped enumeration in C++ and an enum in Rust, and
   comparing or ordering its values agrees with the declaration in every
   language; a payload-bearing type is a generated variant in C++ and Rust
 * A constructor may carry a docstring, shown in terminal help under a `Data
   Types` block, in the `--json-help` glossary, and in the MCP tool's argument
   description
 * On the command line a bare token names a constructor without regard to
   case; the help lists the constructors an argument accepts; a `data`-typed
   option may default to a bare constructor and a `@many` option takes them.
   `@unroll` on a `data` argument gives one mutually exclusive option per
   constructor: a bare flag for an argument-free constructor, exactly as many
   values as fields for the rest
 * The wire form: an argument-free type is one byte, so an array of them is
   a byte buffer; a payload-bearing type is a tag and a pointer to its fields.
   The tag is the constructor's position in the declaration, so appending an
   alternative keeps every existing value valid and reordering does not
 * Constructors are unique across a program, which is what lets a bare
   constructor be typed without annotation; two constructors of one type may
   not differ only in case, and a constructor named `help` or `version`
   cannot be unrolled

Failure is a value: `Try` replaces the `Err` effect
 * The standard library declares `data Try e a = Err e | Ok a`, and every
   fallible intrinsic (`@read`, `@load`, ...) returns `Try Str a` instead of
   carrying an `<Err>` effect. Nothing about it is built into the compiler:
   it obeys the same constructor, wire and matching rules as any other `data`
 * `@try e` replaces `@catch`: it takes any expression, runs it with native
   exceptions caught, and yields `Ok` or `Err` with the message. A parse that
   may fail can now be mapped over a list rather than confined to a do-block
 * A result is consumed with `match e | (Ok x) = ... | (Err m) = ...`, or
   with a refutable bind in a do-block, `Ok x <- @load path`
 * A do-block statement whose `Try` result goes unbound fails fast on `Err`;
   binding it, to a name or to `_`, opts out. A failed export writes its
   message to stderr and exits nonzero rather than printing an error value
   as a success
 * A function with an effectful return type may return a plain value, and an
   effectful conditional compiles whether it is forced or returned
 * Breaking: every fallible signature changes shape, and `<Err>`, `@catch`
   are gone. A fallible intrinsic or `@try` requires `import root`, which
   brings `Try`. `@throw` takes a string only

Benchmarks
 * A labeled group may carry `benchmark: true`. Where `log: true` reports
   every call, a benchmark reports one row per label at end of run through
   the program-wide `benchmark-template` (`summary` subfield) with `{count}`,
   `{mean}`, `{min}`, `{max}`, `{total}` and `{stddev}` of every successful
   call; rows are ordered by `(group, name, lang)` so runs compare. Rust
   pools now honor labels, and a labeled cross-pool call bound in a non-tail
   let keeps its label

Generated command line interfaces
 * An optional argument may be left off the command line, which passes null;
   a required positional may no longer follow an optional one
 * Breaking: every machine-readable view (`--json-help`, MCP, HTTP) publishes
   one name per argument, computed once and stored in the manifest: the
   author's `@name` or the position. A name colliding across categories is a
   build error rather than a silently dropped tool
 * The help defines every named type it prints, including one reached only
   through another type's field, and publishes no wire form for a type the
   command never packs
 * A second `@default` terminal action is a compile error rather than
   silently ignored
 * Prose in a docstring reaches the help as written; an ordinary sentence
   beginning `Word:` no longer warns, and a misspelled directive names the
   one it resembles
 * `morloc list -v` shows a grouped command as it must be typed, and the
   shell completions offer every subcommand

Other
 * A setter naming several fields writes each value to the field it was
   written at, not to the next declared field; a record keeps its field order
   through a getter or setter; a setter may write a plain value into an
   optional field; a selector naming both a field and a tuple slot reports an
   error instead of crashing
 * `@append` starts a stream file that is not there yet; `@concat` leaves its
   destination alone when a merge fails and accepts a destination that is
   also one of its sources; a stream whose elements have a named type can be
   appended to and piped between processes again
 * Results crossing pools in shared memory are handed off with their
   reference, so a daemon under concurrent load no longer reads zeros or
   another request's payload; the allocator claims a block under its lock
   and refuses to acquire a dying one
 * Shared-memory leaks closed: a retired worker's deferred blocks, a payload
   a pool expanded for itself, a table held for the life of the process, a
   Rust pool that never released what it received, a C++ pool freeing a
   borrowed schema, and the eval arena double-freeing registry-owned blocks
 * A record of fixed-width fields is copied and hashed as one block
 * A Rust pool no longer prints a panic and aborts after answering, and
   captures an effect thunk by value only when it escapes the frame
 * A temp file made on a worker thread belongs to the call that made it
 * A value sent over the HTTP API is encoded, not quoted, so a string with a
   quote or backslash arrives intact
 * A type error against an alias defined in another module says the alias
   has to be imported alongside the term
 * The stdin framing error names the flag to add (`-f packet`) and where
 * `morloc init` takes a lock, so two runs no longer race each other's
   destructive steps; built artifacts are renamed into place atomically
 * The runtime test suites run on macOS
 * ABI version 1 -> 2: a prebuilt runtime or nexus from before this release
   is refused rather than silently mismatched

0.102.1 [2026-09-05]
--------------------

Many bug fixes and better stress test coverage

0.102.0 [2026-09-05]
--------------------

 - a serve refuses to start when a module's pools cannot run
 - a served eval asks for a bearer token even when the rest does not
   - it is not advertised until it can answer
   - waive it with `--eval-allow-no-auth` or `MORLOC_EVAL_ALLOW_NO_AUTH`
 - a serve asked to run unauthenticated off loopback says so at startup

0.101.0 [2026-09-05]
--------------------

Module dependency management
 * `morloc make` now installs missing imported modules on demand
   (`--offline` opts out); `typecheck`, `dump` and `eval` never install
 * Rename the `morloc-dependencies` package.yaml key to `morloc-deps`; the old
   key still works and warns
 * An environment's `$MORLOC_STATE/snapshots/` is an authoritative module-pin
   table (`name hash` per line): resolution fetches the pinned commit and
   errors on a hash conflicting with what the environment already holds
   (`--force` migrates). Unpinned imports fall back to package pins, then latest
 * Installs are concurrency-safe: a per-module lock serializes same-module
   installs, and clones are validated (module name, morloc version) before an
   atomic rename
 * Progress output while modules are being fetched
 * Publish the stdlib `stdlib-snapshot.txt` release asset

Breaking changes
 * `@save` takes the file before the value: `@save 0 path value`
 * A language-specific declaration must bind the type's parameters, e.g.
   `type Py => (IFile a) = "int" a`. An unbound parameter is now an arity error
   naming the type rather than a silently wrong wire form

Generated command line interfaces
 * Render the module description and `@epilogue` block in help, in both the
   short and long registers, including for single-command programs
 * Label positional arguments with their `@metavar` name, not the index alone
 * `@false` delivers both its short and long spelling, and the negation is
   shown in help rather than hidden
 * Accept `-` for standard input on an argument declared `@source file`
 * Define every type the help names: a record by its fields, a table by its
   columns, a Packable-backed type by the wire form it serializes to
 * Report a streaming command's output as the batch that reaches standard
   output rather than the unit it returns
 * The type field holds a type and nothing else; how a token is read moved to
   its own line, transparent aliases resolve in return position as they always
   did in argument position, and a table's columns are spelled out
 * Bind a parameterized type's arguments where it is applied: `Box Int`, not
   `(Box a) Int`
 * A record declared with an explicit constructor now collects its docstrings,
   so its arguments inherit descriptions and metavars like the field-block form
 * `morloc list` and the generated shell completions report only the commands a
   user can invoke, and `-v` prints the return type again
 * `--json-help` gains `short_reverse`, and publishes a wire schema free of the
   hints naming the pool language's own container type

Diagnostics
 * Compiler warnings now print on a successful build; an unrecognized docstring
   directive was silently discarded before
 * Rewrite the docstring diagnostics in the `@keyword value` syntax the manual
   teaches
 * Validate the `rsize` source directive: an unparseable, zero, negative, or
   over-arity value is a sourced error instead of a silent flat call or a
   compiler call stack
 * Diagnose a NUL-bearing string literal at its source position, with a caret,
   for languages that cannot hold one
 * Report an arity mismatch instead of hanging the typechecker forever; a
   signature written `A -> (B -> C)` now checks against a two-parameter
   definition
 * Errors out of an R pool carry their own message alone, matching the C++
   pools, rather than a doubled "Error" and a path into the morloc install

Bug fixes
 * `@catch` with a bare literal fallback typechecks against the expression it
   replaces, so a fixed-width numeric target is usable; an integer literal
   promoted into a real slot is emitted as a real by the pools
 * Cancel a spurious force on an optional-widened `@catch`, and stop
   double-wrapping a pure do-block fallback
 * C++ value-level `?T` coercions are wrapped in `std::make_optional`, fixing a
   run-time abort in any `?[T]`-returning C++ function
 * A newtype keeps its own declared per-language form when its wire parent is a
   leaf, so a foreign function sees the representation its module stated
 * Rework Packable resolution: instances are matched by the type system's
   subsumption order rather than by source order and constructor-name guessing,
   a non-covering instance no longer aborts the build, and two instances that
   disagree about a wire form are rejected at build time
 * Guard the cross-pool boundary against NUL-bearing strings computed inside a
   pool, reporting the access path to the offending slot
 * Sourced Python files load into a reserved namespace from their location, so
   a file may share a name with the pool's generated bindings or with any
   already-imported module
 * C++ pools take their include search path from the import graph, so a header
   included by bare name resolves regardless of which values happen to cross a
   pool boundary
 * A Rust manifold returning a deferred effect names the lifetime its closure
   borrows; such a pool previously failed to compile with E0700
 * A Python pool frees its daemon exactly once at shutdown, without flipping
   signal dispositions mid-teardown
 * Read the C++ standard from one constant, so adding an empty package.yaml no
   longer changes which standard a project declares
 * A local relative-path dependency resolves against the project rather than
   the build's staging directory
 * A launcher states the manifest it points at, so a relocatable build tree can
   be served and not only run
 * Run logging materializes one directory per invocation: a forked pool worker
   inherits the run directory from any ancestor, not just its parent
 * The forked `eval` child is bounded by heap size rather than address space,
   which killed it at startup on hosts with more than about four cores

Other
 * `morloc.h` describes the structs the runtime actually builds again, with a
   layout guard comparing field names, offsets, sizes and alignment against the
   Rust definitions; the expression and pattern kinds a C consumer can name are
   complete
 * Golden tests are discovered from the filesystem; a missing Makefile or
   exp.txt fails instead of vanishing, and a disabled test must record why

0.100.2 [2026-08-30]
--------------------

 - support on-demand language provisioning

0.100.1 [2026-08-30]
--------------------

 - add macos silicon compiler binary

0.100.0 [2026-08-29]
--------------------

 - Add macOS native support
 - Split dev-apt and dev-conda env dependencies

0.99.1 [2026-08-25]
-------------------

Remove absolute paths

0.99.0 [2026-08-24]
-------------------

Dependency management
 * Manage all dependencies for an environment through conda via pixi 
 * New native backend: build, run, and serve without a container (just Linux)
 * Define all language-specific build requirements explicitly
 * Each package declares its source (conda, pypi, cran, crates, pkg, ...)
 * Per-dependency conda channel support (e.g. bioconda)
 * Remove the bundled containerized solutions

New morloc compiler subcommands
 * `morloc versions` - print contracts between the compiler, runtime, and manager
 * `morloc envspec <morloc-file>` - prints the dependencies for a morloc program 
 * `morloc lang-support` - prints supported languages and their dependencies 

Morloc manager (mim) updates
 * Rename `morloc-manager` to `mim` and move it to dedicated repo
 * Expand `mim new` interactive mode to cover all options and add checks
 * Allow creation of dev environments with all morloc build tools
 * `mim doctor` - read-only health checks for an environment
 * Create dev environments with all morloc build tools (`mim new --dev`)
 * Per-environment `$HOME` and `--dotfiles`
 * `mim ... --system-packages foo,bar` - add OS packages to an environment
 * Add `--env` to all 
 * `mim shell` to directly enter an environment shell
 * `mim modify` alter an existing environment without changing morloc version
 * `mim update` alter an environment's morloc version
 * Removed `mim select`, now there is a default


0.98.2 [2026-08-17]
-------------------

More bug fixes

0.98.1 [2026-08-16]
-------------------

Bug fixes

0.98.0 [2026-08-15]
-------------------

Refactor morloc-manager around install/expose/start subcommands
  * `morloc-manager install <src.loc>` - build and install a module
  * `morloc-manager expose`
    * `add <module> --as mcp,api`
    * `rm <module>` 
    * `eval [--allow foo,bar] [--off] [--env <e>]` 
  * `morloc-manager start [<env>]`
    * --mcp 
    * --auth-token
    * --expose
    * --allow-plaintext
    * --allow-no-auth
    * --unsafe

0.97.0 [2026-08-10]
-------------------

Language support
 * Build Rust pools as Cargo projects
 * Allow Rust dependencies to be specified in package.yaml (rust-deps)

Build system
 * Generate `<root-filename>-build` folder rather than `pools`
 * Separate the manifest JSON into a single JSON file in `*-build/manifest.json`
 * Generated executables are now simple shell wrappers around `morloc-nexus`
 * Directly generate daemon and MCP executables from `morloc make`
   * `-o/--cli-out EXE` - name of the CLI executable
   * `--daemon-out EXE` - name of the daemon executable
   * `--mcp-out EXE` - name of the MCP server executable
 * Per-language build parameters
   * `-X lang:key=value` pass to the language-specific compilers

Backends
 * --json-help and --mcp-tool outputs
 * Add `@mime` type docstring annotations -- used in MCP and HTTP
 * Generate MCP Servers
 * Safer `eval`
    * Require module allow-list
    * Ban IO intrinsics in eval expressions
   
Other
 * Fix cross-pool recursion
 * Fix exponential blow-up in realization algorithm
 * Tail-call optimization via native-loop lowering
 * Many bug fixes


0.96.0 [2026-08-02]
-------------------

Language support
 * Orient pools around language families rather than independent languages
 * Add full Rust
 * Add Futhark support as C++ guest

Docstring grammar rewrite
 * `@` as initial sigil, replacing ":"
 * Allow `@default` flag to make a formatter the default output
 * Allow `-f json` to over-ride the default output 
 * Move `render.buffer` and `with.buffer` to `@buffer <flag> @stream`
 * Allow output formatters to be passed arguments, e.g.:
   `--' @render -t/--tabulate=foo(@offset, $1, $3)

Other
 * Full support for passing nested closures between languages
 * Add `@streamLayout` intrinsic for better parallelization design
 * Many bug fixes


0.95.0 [2026-07-23]
-------------------
 
 * Add `stdin: true` docstring field to let positional optionally use STDIN
 * Let `@open` read morloc packets from STDIN
 * Refutable patterns with '|' syntax
 * Streamed output now honors nexus formatting and compression directives
 * New `@collect` intrinsic for marshalling data to stdout
 * New reformatting handles:
   - `with:`
   - `with-buffer:`
   - `render:`
   - `render-buffer:`
 * Allow auto-detected offset to handlers
 * Gradual kinds - allows `Vector a` to be used in place of `Vector n a`. Allows
   `[Vector a]` where each vector may have a different length

0.94.0 [2026-07-15]
-------------------

 * Switch label syntax from ":" to "@"
 * Add `@catch` and `@throw` intrinsics
 * Convert from optional returns in intrinsics to `<Err>` effects
 * Convert fixed size numeric naming convention to Rust style (U8 ... U64 / I8
   ... I64, F32, and F64)
 * Reintroduce `!` as eval-sugar for do-blocks
 * Allow arbitrary infix strings in backticks in import statement
 * Allow docstring forms in records
 * Include names, srcloc, and lang in all tracebacks
 * Fix literal type promotion

0.93.0 [2026-07-11]
-------------------

 * Irrefutable patterns
   - `foo (a, b) = b`
   - `foo {a=x, b=y} = y`
   - `(\(a, b) -> b)`
   - works for tuples and records (but not lists)

 * Cleaner model separating nexus and command args:
   - ALL nexus args are on the left of the separator (@ or subcommand)
   - ALL command args are on the right
   - this include -h, and --help is no longer the special nexus help

 * Several bug fixes

0.92.0 [2026-07-08]
-------------------

 * add `with:` docstring field for terminal action

 * allow stream-packet files as CLI arguments
   - [a] types slurp the packet into memory
   - `IStream a` types open the file for streaming

0.91.0 [2026-07-03]
-------------------

Many bug fixes and morloc-nexus streaming and pattern support

 * switch argument orders in savem, savej and write intrinsics
 * fix several bugs
 * add stream support to `morloc-nexus file`
 * add stream support to `morloc-nexus view`
   - rewrite flags (-s/-d/-p for stream, data, or auto output packets)
   - allow getter patterns to be applied to the view
   - support jsonl output for better streaming
 * in check.path docstring field, replace r/w/c with python-style r/w/x/rw

0.90.0 [2026-07-03]
-------------------

Packet compression, file random access, and streaming 

Packet compression with zstd
 * `-z <level>` morloc-nexus argument with 0 being no compression and 9 max
 * add compression level to `@write` intrinsic as first argument
 * multi-threaded compression and decompression

Add streaming support
 * Add a new morloc streaming packet type
 * No length is specified in the header
 * The streaming type MUST be `[a]`
 * Sub-packets of type `[a]` are written contiguously, a temp footer is updated at
   each write
 * When an output stream closes, a final footer is written with an index for
   looking up sub-packets.
 * New input stream type: `IStream a`
   - open with the intrinsic `@open`, for example:
        `open "path/to/file" :: <IO> IStream Str``
   - type annotations are required (usually) at open time
   - the `@next` intrinsic returns a list of type `[a]` representing all
     elements in one subpacket; it returns an empty list when the end of the
     stream is reached
   - close the input with `@close`
 * New output stream type: `OStream a`
   - open with the intrinsic `@open`, for example:
        `@open "path/to/file" :: <IO> OStream Str``
   - write one or more results to the output stream with `@write c xs`, where
     `c` is the compression level.
   - the `OStream a` output is buffered
   - force the buffer to be written to a subpacket (if non-empty) with `@flush`
   - close the input with `@close`
 * `@concat` intrinsic to concat stream files
 * `@append` to open a stream packet and continue writing to it

Add stdio streaming
 * `@stdin` - open STDIN file and stream morloc packets 
 * `@stdout`/`@stderr` - open STDOUT/STDERR files and write packets to them

Add random-access file support
 * New read-only random-access file type `IFile a`
 * Randomly query data or stream packets via patterns

Docstring shape directives
 * JSON user input as CLI arguments is now exclusively for structured data
   (JSON arrays and objects); strings are now primitives that do not need extra
   JSON quoting.
 * `literal` docstring field is deprecated
 * introduce `source`, `form` and `check.*` fields to direct how data is read in
   (see the new doc section)
 * `@flen` to get the length of a file with type `[a]`
 * `@fschema` to get the file type schema

New utility functions in `morloc-nexus`
 * `morloc-nexus file` - print information about a morloc packet
 * `morloc-nexus view` - convert morloc packets into other forms

Other changes
 * Mostly deprecate MessagePack; compressed voidstar is better
 * Thorough `morloc install` help message


0.89.0 [2026-06-13]
-------------------

Observability
  * add logging for labeled terms with start/pass/fail log entries with ANSI
    coloring syntax support and placeholders
  * add prologue/epilogue logging with ANSI coloring syntax and placeholders
  * add start.json / summary.json sentinels distinguish in-progress, completed, and crashed runs
  * add morloc-nexus options
    * --log-dir / `MORLOC_LOG_DIR` for specifying logging directory
    * --summary FILE for path of summary file
    * --quiet / `MORLOC_QUIET=1` to silence logging
  
Content-addressed caching
  * Opt-in via `cache:true` on a labeled group; calls are memoized to disk.
  * Freshness based on hashes of args, manifold id, and source code
  * Equal return values dedup across labels and across Python/R/C++ pools.
  * Honors `MORLOC_CACHE_BASE`, then `XDG_CACHE_HOME`, then HOME.

Debug traceback dumps

  * `morloc make --debug` to cache arguments on exception in traceback frames 
  * New nexus options
    * `--debug-cache-depth` - how many frames to cache args for
    * `--debug-cache-max` - max size of any cached argument
    * `--debug-recursion-cap` - number of recursive frames to represent

Nexus CLI overhaul
  * switched help text and argv parsing to clap-derive across run/daemon/router
  * daemon and router are now subcommands of morloc-nexus
  * `@` zone separator disambiguates nexus options from user arguments.
  * Single-export programs accept the full set of nexus options (short and long forms).

Argument source handling
  * clean handling of STDIN in arguments through `-`
  * better error messages

0.88.0 [2026-06-07]
-------------------

Slurm support
 - add support for containerized SLURM job submission

Apptainer support
 - add support to `morloc-manager` for Apptainer/Singularity

Slicer syntax
 - add support for array indexing patterns for any type with an Indexable
   instance
 - add support for full Python-style list slicing patterns for any type with a
   Sliceable or SliceableDim instance
 - indices may be any type with an Indexlike instance

Add newtype semantics
 - `newtype` creates a type that may inherit wire format from a parent but does
   not inherit typeclasses or native type relations
 - now `type` creates genuine aliases that are guaranteed to be compatible with
   the parent apart from docstrings

Numerics
 - fix numeric type inference (now `4 + 4.0` typechecks)

Other
 - add `cxx-flags` field to package.yaml
 - propagate cross-pool errors as tracebacks


0.87.0 [2026-05-25]
-------------------

Allow control over data transfer approaches for a build
 - `--no-shm` - completely disable shm
 - `--inline-size` - set the threshold below which data is inlined (default 64k)
 - `--tmpdir` - determine where intermediate files are written

0.86.1 [2026-05-23]
-------------------

Type system
 - allow recursive data types (Rose trees, binary trees, linked lists, etc)

Updated `eval` subcommand
 - make script positional and inline use `-e` flag
 - make `source` fully inaccessible without --allow-local-modules

Error messages
 - check language-specific legality of sourced terms 
 - better error when using the "default" docstring on a positional
 - replace naked `error` calls in Haskell with dedicated throwCompilerBug when
   presumably unreachable expressions are reached (real compiler bugs)
 - add clear error for multi-root modules
 - fix still more error messages that point to the module export line

Effects
 - require explicit effect declarations
 - make effects inescapable (effects always propagate to the return value)
 - allow effects to be explicitly declared as `escapable`
 - remove effect coercion and explicit forcing (the `!` operator)
 - fix parsing of do-blocks within parentheses in expressions

Other
 - allow empty import (e.g., for typeclass instances)
 - fix value checking across instances 
 - fix bug in aliased recursive functions

Installation
 - add a `setup` field to morloc package.yaml files
 - this calls a bash script in the cwd after a module is installed
 - script has access to `MORLOC_HOME`, `MORLOC_MODULE_NAME`,
   `MORLOC_MODULE_VERSION`, `MORLOC_MODULE_DIR`, `MORLOC_PLANE`, and
   `MORLOC_PLANE_DIR`.
 - setup script failure always removes the broken module 

Bugs
 - Fixed many bugs and added many tests for tensors and vectors


0.85.0 [2026-05-12]
-------------------

New behavior:
 * add support for all intrinsics to pure morloc code
 * support ephemeral daemon ports (port=0) and the --port-file option 
 * clearer daemon exit codes

String issues
 * accept NUL as \000 instead of emitting a raw NUL byte
 * allow NUL support to be specified in language yaml files
 * allow NUL checks to be skipped with --unsafe-skip-null-check flag
 * do not trim space in triple-quoted strings

Bug fixes
 * fix bug in nested record patterns
 * fix missing valuecheck in where blocks
 * raise error is where block shadows an input parameter
 * stricter rule for conflicting instances (same lang, diff source)
 * fix representation of `[?a]`
 * fix kind-specific variable substitution in typedef expansion
 * fixed multi-line strings in recursive cases

Shm
 * Fix bug in volume growth algorithm - now back to geometric growth
 * Fix shm memory leaks on foreign calls

0.84.0 [2026-05-10]
-------------------

Numeric handling
 * add float Inf/-Inf/NaN support 
 * add literal int and float overflow error
 * add proper negation operator
 * fix silent integer overflow errors
 * fix errors on illegal hex/oct/bin literals (e.g., "0x4dzzz")

String processing
 * raise error on illegal string escapes

Modules
 * fix parser bug preventing multi-module files
 * allow empty module export lists

SHM
 * inline small data packets (under 64kb)
 * fix leaked shm memory on pool crash
 * in daemon-mode, do full restart of all pools if any crash

Nexus
 * do not write JSON null for Unit of Optional Nothing
 * add --keep-null to nexus to print JSON null
 * fix --output-file argument to properly write files for all output types
 * reject unknown CLI options

Typechecking
 * enforce typechecking of effects
 * propagate effect when `!` is used outside do-block

Other bug fixes
 * fix segfault in pure morloc @load intrinsic
 * fix bugs in pure morloc patter getters/setters
 * fix pure morloc tuple pattern getters
 * fix guards with mixed effects across branches
 * fix bug in parsing guards in do-blocks
 * fix segfault in ?(?x) double optionals
 * raise error on repeated keys in records

0.83.2 [2026-05-07]
-------------------
 * add tensor support through Packable class
 * many fixes to the phantom types
 * open-world Arrow-based table support
   * native CSV, Parquet, Arrow, JSON, and voidstar inputs/outputs
   * Arrow on the wire
   * Nat checking over row number
   * Rec kind for checking/inferring column name/types
 * remove all old table support
 * fix internal quoting and extra newlines in multi-line strings
 * add dimensional validation
 * build type schemas at compile time and cache (performance optimization)
 * add `morloc-dependencies` field to package.yaml for pinning module hashes
 * fix typechecking for aliases of numeric literals
 * bug fixes in let/do-block code gen

0.82.0 [2026-04-26]
-------------------
 * remove parenthesis requirement in binops 
   - can write (< 2) rather than ((<) 2)
 * allow left and right operator sections
   - filter (< 2) [1,2,3] --> [1]
   - filter (2 <) [1,2,3] --> [3]
 * make `Int` variable length
   - represents the default int in any language
   - supports arbitrary sized ints
 * remove holes syntax
 * pretty type printing in `morloc list`
 * fix shared memory leak
 * fix typeclass resolution no respects type hierarchies

0.81.0 [2026-04-22]
-------------------
 * fix type inference for type families
 * extend intrinsic support for language-agnostic code
 * do shell-expansion of flagfile lines in morloc-manager
 * fix loss of pool stderr on crash (maybe?)

0.80.1 [2026-04-21]
-------------------
 * add `morloc-manager new --include <path>` src:dest syntax
 * make stderr/stdout mim principles more consistent

0.80.0 [2026-04-20]
-------------------
 * cleaner morloc-manager
 * fixed --print bug in nexus

0.79.1-5 [2026-04-19]
 * lot's morloc-manager updates

0.79.0 [2026-04-17]
-------------------
 * add @datafile intrinsic for finding installed files
 * default to including all files when installing
   - parse `.morlocignore` to find non-install files
   - allow `include` in package.yaml for strict file inclusion
 * add `morloc-manage doctor` subcommand for health checks
 * add additional `freeze/unfreeze` validation
 * fix unfreezing bugs

0.78.0 [2026-04-17]
-------------------
 * clean up CLI usage statements
 * suppress "null" outpput in Unit-returning CLIs
 * fix string escape bugs
 * fix where parsing after do-block
 * fix many small morloc-manager issues
 * fix paths in installed morloc programs


0.77.1 [2026-04-16]
-------------------
 * resurrected `morloc-manager log` subcommand

0.77.0 [2026-04-15]
-------------------
 * many many deployment fixes

0.76.0 [2026-04-13]
-------------------
 * fix docstring groups
 * add module docstrings
 * fix bug in unfreeze

0.75.0 [2026-04-12]
-------------------
 * allow effectful final do-notation statements
 * lots of bug fixes
 * make changelog version source of truth

0.74.0 [2026-04-06]
-------------------
 * unify morloc-manager env, workspace, and version
 * allow docstrings before declarations
 * allow literal leading spaces in docstrings
 * allow escaped `<word>:` syntax

0.73.0 [2026-04-01]
-------------------
 * fix @load error on missing file
 * fix error reporting on failed `morloc-manager install`

0.72.0 [2026-03-30]
-------------------
 * fix unicode support in comments and literal strings
 * many fixes to the morloc-manager

0.71.0-2 [2026-03-29]
-------------------
 * port morloc-manager to rust

0.70.1 to 0.70.6 [2026-03-29]
-----------------------------
 * fix portability for libmorloc and morloc-nexus on darwin and linux-arm64
 * python flushing face condition

0.70.0 [2026-03-29]
-------------------
 * port libmorloc and morloc-nexus from C to Rust

0.69.0 [2026-03-27]
-------------------
 * port morloc-manager from shell to Haskell
 * share it as a static binary

0.68.0 [2026-03-22]
-------------------
 * remove explicit universal quntifiers
    - before: `id a :: a -> a`
    - now:    `id   :: a -> a`
 * add `morloc uninstall --all` option
 * do not require repeated `let` terms

0.67.1 [2026-03-17]
-------------------
 * add missing Nat kind annotation to root modules
 * better test coverage of Nat kinds
 * add `morloc uninstall --all` option
 * add `stdlib` module that simplifies recursive install of everything

0.67.0 [2026-03-17]
-------------------
 * add Arrow tables with zero-copy between language sharing
 * add tensors and
 * remove explicit qualifiers
   - no more `id a :: a -> a`
   - now `id :: a -> a`
   - this does not require C++ be more explicit in their typing
 * inline when packet data is smaller than 65kb
   - this avoids fragmenting the shared memory with many small single-use values

0.66.0 [2026-03-12]
-------------------
 * fix propagation of errors from crashed pools
 * fix shm memory alignment (inefficiency on x86, crashes on ARM)
 * add `--sanitize` option to `morloc init` for strict memory
 * replace megaparsec with parsec
 * fix label and remote handling

0.65.0 [2026-03-10]
-------------------
 * `morloc eval` for running anonymous morloc expressions
 * add %inline pragma to skip manifold gen
 * allow batch syntax for instances
 * add @show and @read intrinsics
 * add namespaces for morloc imports

0.64.0 [2026-03-03]
-------------------
 * replace thunks with more granular effect system
 * add intrinsics
 * disambiguate local module imports 
 * change null to Null

0.63.0 [2026-02-25]
-------------------
 * add optionals with implicit coercion
 * for `?Str` with `literal: true`, force `default: null`
 * add daemon args to nexus

0.62.0 [2026-02-24]
-------------------
 * term recursion support
 * conditional guards
 * nexus pretty printing option (-p/--print)
 * print defaults in usage statements
 * more bug fixes

0.61.0 [2026-02-21]
-------------------

Build updates
 * make nexus a constant binary (not recreated and recompiled)
 * add install handling and portable scripts
 * add morloc daemon mode accessible through HTTP/TCP and sockets
 * add `morloc install --build` option for installing both executable modules
 * add `morloc uninstall`
 * add `morloc list` with -v option for listing types of all exports

Typesystem updates
 * add let syntax that enforces execution order
 * class constraints (e.g., unique :: Eq a => [a] -> [a])
 * superclasses (e.g., class Semigroup => Monoid a where ...)
 * add effect system for delayed execution
 * add do-syntax for imperative programming with effects

Better errors and UI
 * cleaner error messages
 * error message localization
 * clean `morloc typecheck` output
 * add CLI subcommand tested grouping
 * Add shell TAB-completion
 * fix haddock for future hackage release

Bug fixes
 * cleaned up memory issues in all C code
 * replaced mcparallel in R with forked pool of workers
 * fix bug in `morloc install .`

Testing
 * added stress test for zombies and memory issues
 * added daemon tests

Performance
 * Split the monolithic (~7000 line) morloc.h file
 * Use a libmorloc.so shared library rather than importing all as header
 * Removed all the zombie swarms that where killing heavy morloc projects
 * Remove mcparallel from R, move most of the pool to C, 4X interop speed
 * Compile and reuse a single nexus (reduce compile costs)

Language onboarding
 * Added codegen IR that greatly simplifies new language addition
 * Factor all language-specific material out of main Haskell codebase
 * Move all grammar into template yaml specs
 * Created MessagePack bridge to bypass voidstar, making lang onboard almost
   trivial (at a performance penalty).

Other
 * Transitioned parser from recursive descent to LR1

0.60.0 [2026-02-07]
-------------------
 * add infix operator support

Testing
 * Generate many new tests with Claude
 * Extensive testing of infix operators and module inheritance

Cleanup
 * add formatting with fourmulo
 * add metric and benchmarking

Bug fixes
 * Fix several memory issues in morloc.h and lang bindings
 * Fixed indexing bug in Generator.hs
 * Fix missing space in git module cp
 * Make missing folders in install path
 * Fix `morloc install` deletion of mod folder when install has trailing '/' 
 * Disallow space between sign and number

Performance
 * Fixed exponential case hit on eta resolution
 * Fixed quadratic case in subtype algorithm

Claude memory
 * Added claude memory files

0.59.0 [2026-01-23]
-------------------
 * allow functions in data structures
 * allow source functions to return functions
 * allow application of expressions that evaluate to functions
 * fix bug in C++ bool deserialization

0.58.3 [2026-01-03]
-------------------
 * fix record docstring inheritance

0.58.2 [2025-12-29]
-------------------
 * fix minor bug optional versus positional

0.58.1 [2025-12-28]
-------------------
 * fix minor bug in record unrolling

0.58.0 [2025-12-28]
-------------------
 * add hex, octal, and binary numeric representations
 * new record syntax
 * generate CLI from docstrings
     * resolve records into groups of arguments
     * allow literal strings without the extra JSON quoting
 * change to Apache-2.0

0.57.1 [2025-11-12]
-------------------
 * minor bug fixes

0.57.0 [2025-11-11]
-------------------
 * re-allow underscores in variable names
 * add placeholder syntax / lambda lifting from holes
 * multi-line strings
 * string interpolation
 * getter patterns
 * setter patterns
 * write full Morloc nexus evaluator
 * Fix bug in local installs with "."

0.56.0 [2025-10-08]
-------------------

New file organization
 * Change file layout to conform to XDG spec; 
   replaced `~/.morloc` with `~/.local/share/morloc`
 * Move standard library to `$MORLOC_HOME/src/morloc/plane/default/morloclib`
   * src/ - stores any source code morloc needs, not just modules 
   * morloc/ - stores morloc modules
   * plane/ - stores morloc modules that are part of a plane
   * default/ - the current default plane
   * morloclib/ - the org name for the core modules in the default plane

New `morloc install` subcommand functionality
 * Multiple imports may be chained on one command
 * Source and ref can be included per install, for example:
   * `root` - install a core module
   * `root@hash:abcdef1234` - specific core instance
   * `root@tag:v1.0.0` - specific tag/version
   * `codeberg:weena/calendar@hash:abcdef1234` - 3rd party with source and ref
 * Support for install of local modules
   

0.55.1 [2025-09-29]
-------------------

 * Bug fixes

0.55.0 [2025-09-27]
-------------------

 * Allow general types to be declared and imported/exported
 * Allow undirected dependencies
 * Allow dashes in module names
 * Fix many bugs in native Morloc code handling
 * Fix bug in certain higher order foreign functions
 * Simplify internal unique naming conventions
 * Move all tests to use the new root module (rather than base)
 * Slightly improved error messages

Breaking changes:
 * Move to reverse tree model of dependency handling
 * Allow exactly one type signature for each term and class
 * Require explicit typeclass import/export
 * Fix handling of Python builtin imports
    Now builtins must not be imported from Python source. Instead
    import directly from Python, for example: `source Py ("len")`
 * More efficient Haskell Map usage

0.54.2 [2025-08-09]
-------------------

 * Enforce lowercase module name rule
 * Fix handling of executable file name option
 * Fix record handling

0.54.1 [2025-07-26]
-------------------

 * Fix pickle bug in Python multiprocessing
 * Replace asprintf non-standard C function 
 * Partially fix interop for C structs
 * Fix bug in unqualified imports

0.54.0 [2025-07-13]
-------------------

 * Add full MessagePack and VoidStar IO to nexus
 * Fixed type pretty printing in usage and typechecking output
 * Add nexus option and usage info
 * Add support for one-line command docstrings

0.53.7 [2025-05-31]
-------------------

 * Fix bug in parameterized type definition concrete type inference

0.53.6 [2025-05-31]
-------------------

 * Improve container instructions in README
 * Fix all README examples
 * Make Dockerfiles more portable
 * Fix bug in implicit typeclass instance inheritance

0.53.5 [2025-05-12]
-------------------

 * Fixed unnecessary copying in C libs
 * Fixed double let-binding in code gen

0.53.4 [2025-05-08]
-------------------

 * Replace C daemon forking with thread pooling (4X speedup)
 * Fix bugs related to 0-length array memory allocation

0.53.3 [2025-05-06]
-------------------

 * Fix handling of empty vectors

0.53.2 [2025-05-06]
-------------------

 * Fix bug in JSON parsing

0.53.1 [2025-05-06]
-------------------

 * Update containers
 * Update github actions
 * Fix bug in type scoping (sort of)

0.53.0 [2025-05-04]
-------------------

Unify backend under shared C library

 * Replace python nexus with C nexus
 * Move packets to little-endian format
 * Move all packet handling, binary protocol specs, socket handling, JSON
   parsing from pool code into the shared morloc.h library
 * Replace R `future` parallelism scheme with builtin `parallel` library

Add remote worker and resource management support

 * Add conventions for specifying caching and evaluation strategy
 * Add xxhash hashing for caching
 * Add remote handling with experimental slurm support

Other

 * `morloc` commands now return proper exit codes

0.52.1 [2025-02-16]
-------------------
 * Add python native bytes and bytearray support

0.52.0 [2025-02-09]
-------------------

Type evaluation and specialization
 * Delayed general alias evaluation
 * Add strict numeric types (`int8`, `uint8`, `int16` etc)
 * Allow concrete alias specialization
 * Add type hints allowing concrete type conservation across foreign calls

Bug fixes
 * Fix bug in opening existing shared memory volumes

Language support
  * Add C++ support for std template list-like types (`list`, `forward_list`,
     `deque`, `stack`, and `set` (I know, they're a tad different)
  * Add Python support for `numpy` vectors and arrays
  * Allow raw R vectors to be interpreted as strings
  * Nexus no longer creates python objects from returned data, instead writes
    results directly through C library (`morloc.h`)

0.51.1 [2024-12-04]
-------------------

 * Do not catch STDOUT and STDERR
 * Fix NULL return errors
 * Fix container setup

0.51.0 [2024-12-02]
------------------

Shared memory

 * Allow processes to communicate through shared memory

Setup

 * `morloc init` command will now build the `morloc` ecosystem, writing all
   required headers to `morloc` home and compiling any required shared libraries.

Other

 * Fix cases where morloc stalls when errors are transmitted across languages
 * Moved demos to the dedicated example repo


0.50.0 [2024-11-08]
-------------------

Better installation

 * `morloc install --commit 45d8df12` - for github retrieval by commit hash
 * `morloc install --branch dev` - to retrieve latest from specific branch
 * `morloc install --tag 0.1.0` - to retrieve specific tag

Better containers
 * Use podman rather than docker in Makefile
 * `morloc-tiny:<version>` - everything needed to compile morloc projects
 * `morloc-full:<version>` - an environment for running projects


0.49.0 [2024-11-04]
-------------------

New backend with better performance

 * Mediate inter-process communication with UNIX domain sockets
 * Transmit data with MessagePack rather than JSON
 * Added a benchmarking suite
 * Added `morloc init` command to configure morloc ecosystem

0.48.0 [2024-05-10]
-------------------

Second PeerJ submission (after return by editor for technical reasons)

 * Made type parameters explicit as type arguments:
   `id a :: a -> a`
    rather than either of
   `id :: a -> a`
   `id :: forall a . a -> a`.
 * Pass-by-reference in generated C++ code
 * Simplify generated C++ code by using function template arguments rather
   than type casting.


0.47.2 [2024-04-28]
-------------------

 * made the build static
 * fixed the dockerfile
 * exported the vim-syntax file out to its own repo
 * added a --version option
 * upgraded to LTS 22.18

0.47.2 [2024-04-28]
-------------------

First PeerJ submission

0.47.0 [2024.03.10]
-------------------
 * Add value checker
 * Raise error when implementations have equal score (no arbitrary choice)

0.46.0 [2024.03.06]
-------------------

 * Fix precedence of '@' operator - it binds tightest
 * Update flu demo
 * Fix github actions
 * Fix Dockerfile
 * Address all compiler warnings

0.45.0 [2024.02.14]
-------------------

 * Allow explicit import of polymorphic terms
 * Fix infinite loop bug when two many arguments are applied to a function
 * Synchronise tests with new core libraries type classes

0.44.0 [2024.02.08]
-------------------

Add support for ad hoc polymorphism.
  * Support sources and declarations in classes 
  * Support multiple parameters
  * Support overlapping instances
  * Packers are now implemented through the `Packable` typeclass

Some missing features:
  * No support typeclass constraints in the type signatures.
  * No support for parameterized class variables
  * No support for polymorphic recursion (does anyone want that?)

0.43.0 [2024.01.14]
-------------------

New features
 * Allow a module to explicitly export packers
 * Show pool pseudocode for `typecheck -r` 
 * Add `typecheck dump` subcommand to show expressions and indices
 * Allow nexus inputs to be files
 * Remove concrete type signatures - always infer
 * Make fields in language-specific table decs optional
     Rather than this:
       table (Person a) = Person {name :: Str, info :: a}
       table R (Person a) = "data.frame" {name :: Str, info :: a}
     Allow this:
       table (Person a) = Person {name :: Str, info :: a}
       table R (Person a) = "data.frame"
     Really, I need to totally redo the table/record/object handling.
 * Remove support for anonymous records in type signatures
     I will re-add this possibly at a future time when I refactor

Infrastructure changes
 * Pass all data between pools as files rather than string arguments
 * Raise an error if any general type cannot be translated to a concrete type

Fixes
 * Fix record type inference 
 * Fix bug in collecting packers (missed packers required by root manifold)
 * Fix C++ handling of quotes and special characters in JSON strings

0.42.0 [2023.10.11]
-------------------

 * Infer concrete types from inferred general types when necessary and possible
 * More informative error messages 
 * Fix template resolution in generated C++ code
 * Fix include name shadowing conflict in generated C++ code
 * Partially fix naming conflict in Python and R pools caused by use of "f". My
   solution was name mangling, though we need a more permanent solution to our
   problem.
 * Let user write correct "list" R types for lists, tuples, and records
 * Fix bug in code generation of lets

## Internal
 * For `ForeignInterfaceM` constructor of ExprM, store the full call type, not
   just the return type
 * Parameterize `ExprM` with the type type (e.g., `Maybe TypeP` or `TypeM`)
 * Replace `Argument` and `PreArgument` with a parameterized `Arg` type.
 * Fix broken `ForeignInterfaceM` and `PoolCallM` cases in `typeOfExprM`
 * Refactor backend

 Testing and documentation:
 * Complete flu demo - it builds now, just need to implement the library code
   for align and other functions.


0.41.1 [2023.05.26]
-------------------

 * Print nothing if "null" is returned
 * Fix the import of working directory modules
 * Resolve bug in occur check
 * Streamline github actions script
 * Fix `morloc install` path download for core modules
 * Raise type error for untyped concrete term
 * Fix bug in concrete type synthesis

0.41.0 [2023.04.16]
-------------------

Language updates
 * Add check to avoid infinite typechecker recursion
 * Synthesize concrete types from general types when possible
 * Improve exports
   * Move exports to module list (as in Haskell)
   * Add `*` wildcard to export every top-level named term or type
   * Raise an error if a non-existing term is exported from a module
 * Allow concrete (un)packers to vary in number of generic terms
 * Set functions with empty inputs (e.g., `()`) to have empty lists of arguments
 * Replace the `Null` literal term with `()`


Package updates
 * Default to c++17, rather than c++11
 * Restructure library to avoid name conflicts with pre-existing packages
 * Replace Perl nexus with Python nexus and remove Perl dependencies

Better error messages and logs
 * Resolve "shit output" error message (map index to export name)
 * Tidy up the verbose diagnostics
 * Print general and concrete types for typecheck with -r option
 * Add multiple levels of verbosity (quiet by default)

Bug fixes
 * Typechecking bug in record access
 * Fix bug allowing undefined things in module export lists
 * Fix cousin module imports
 * Fix unparameterized (un)packer serialization
 * Fix error raised when a module exporting a type is compiled 
 * Fix out of order record fields in nexus output

0.40.0 [2023.02.04]
-------------------

 * Infer types of records
 * Fix bug in concrete type inference
 * Fix bugs in foreign higher order function code generation
 * Simplify generator code
 * Add many tests

0.39.0 [2023.01.03]
-------------------

 * Add compose operator
 * Allow eta-reduction

0.38.0 [2022.12.23]
-------------------

 * Choose casing convention
   * camel case for terms (for now, underscore is illegal)
   * pascal case for types
 * Fix sub-module handling
 * Fix import/export of type definitions
 * Better error messages for import/export errors
 * Somewhat formatted `typecheck` subcommand output 
 * Add option to typecheck backend (concrete types and language selection)

0.37.0 [2022.12.11]
-------------------

 * Remove extra space printed at the end of R JSON
 * Clarify error message for missing exports
 * Clarify error message for missing concrete signature
 * Fix exponential time bug in parser
 * Allow prime characters in names after first position
 * Allow '.' to separate namespaces in imports/modules
 * Fix infinite loop bug when module name != import name

0.36.0 [2022.02.17]
-------------------

 * Separate reals from integers
 * Remove global haskell extensions from package.yaml

0.36.0 [2022.02.17]
-------------------

 * Separate reals from integers
 * Remove global haskell extensions from package.yaml

0.35.0 [2021.10.24]
-------------------

Where scoping and a total architecture refactor

 * Fix handling for generic parameterized types
 * Improve whitespace handling
 * Statements are order invariant
 * Thread link from expression to source expression down to generators 
 * Typecheck over final abstract syntax trees rather than expressions
 * Separate general and concrete typechecking
 * Pretty instances for all data types
 * More testing
 * Agonized over deep and wide structures

0.34.0 [2021.03.05]
-------------------

 * Add handling for C++ float primitives
 * Let C++ programs be imported through a header and shared library
 * Remove semicolon requirement
 * Add hie.yaml for compatibility with hsl
 * Update dependency set to LTS-17.4
 * Add subparsers to CLI with pcapriotti/optparse-applicative 
 * Remove brace requirement for modules and `where` statements
 * Add `-o` option to compiler to specify output executable names
 * Acceptable syntax error messages

0.33.0 [2020.11.03]
-------------------

First hackage release

 * Haddock documentation
 * Update README
 * In help statements write universal, not concrete, types
 * Make default containers non-existential (probably a bad decision?)

0.32.0 [2020.11.01]
-------------------

 * Add record/table field access
 * Fix JSON handling in nexus
 * Fix nexus bug necessitated escaping quotations and braces
 * Print general types in nexus help
 * Resolve most GHC warnings

0.31.0 [2020.10.29]
-------------------

 * Fix anonymous records in C++
 * Distinguish 'record', 'object', and 'table'
 * Add object handling
 * Add table handling

0.30.0 [2020.10.23]
-------------------

 * Add `object` keyword for defining record types
 * Add full record serialization handling (C++, py, R)

0.29.0 [2020.10.21]
-------------------

 * Add AST directed (de)serialization framework
 * Add type constructors for parameterized types

0.28.0 [2020.10.12]
-------------------

 * Allow import/export of type aliases
 * Refactor with DAGs all through the parser and typechecker

0.27.0 [2020.10.04]
-------------------

 * Add systematic tests for data serialization
 * Fix bug in C++ serialization
 * Move to serialize to dedicated libraries that require no import

0.26.0 [2020.09.27]
-------------------

Add `type` keyword for defining type aliases

0.25.0 [2020.09.26]
-------------------

No explicit forall. Instead use Haskell convention of generics being lowercase
and non-generics being uppercase. 

 * no more explicit "forall"
 * generics are lowercase in type signatures
 * non-generic types are uppercase
 * normal functions are lowercase
 * class constructors are uppercase (though handling for this is not yet implemented)

0.24.0 [2020.09.22]
-------------------

Allow integration of many instances

0.23.0 [2020.05.14]

Bug fixes and code cleanup

Bug fixes / tests
 - [x] [x] github issue #7 - new Var=> typechecking rule
 - [x] [x] github issue #9 - rewire container type inference
 - [x] [x] github issue #10
 - [x] [x] github issue #11


0.22.0 [2020.04.28]
-------------------

Implement a schema-directed composable serialization system

Major changes
 * Fully composable serialization over containers and primitives
 * Improved C++ support of generic functions
 * Record support for R and Python3 (not C++ yet)
 * Refactor generator - replace old grammar system
 * Allow arguments to be passed to general functions
   (e.g., `foo x = [x]`, where no specific language is needed) 

Minor changes
 * change default python3 interpreter from "python" to "python3"
 * add default library and tmp paths to config handler
 * test composable serialization functions in all supported languages
 * allow wrapped comments in R

Testing - grammar directed testing
 * test record handling
 * remove and replace out-of-date golden tests
 * systematic argument handling tests
 * systematic manifold form tests
 * systematic interop testing

0.21.0 [2020.03.31]
-------------------

Major - add handling and test for many many corner cases
 * Allow export of data statements
 * Allow export of non-functions
 * Allow functions with containers at the root
 * Allow export of 0-argument functions 

Minor
 * proof-of-concept composable serialization functions in C++ (cppbase)
 * add python tests
 * make the test output look pretty (no weird whitespace)

0.20.0 [2020.03.23]
-------------------

 * Add composable default types

0.19.1 [2020.02.22]
-------------------

 * bug fixes

0.19.0 [2020.02.20]
-------------------

Major changes
 * Allow currying
 * Add realization optimizations
 * Refactor generator into series of clear transformations
 * Added handling for dealing with ambiguous ASTs

Minor bug fixes and updates
 * Prettier code generation for C++, Python and R
 * More detailed comments in generated code
 * Allow tags on parenthesized types
 * Fix bug in functions with multiple parameters 
 * Fix bug preventing loading of package metadata 

0.18.1 [2019.11.08]
-------------------

 * Fix travis
 * Use C++11 for C++ builds
 * Make .morloc/config optional
 * Fix bug in parsing unit type: `()`

0.18.0 [2019.11.04]
-------------------

 * Add bidirectional type system
 * Allow parameterized concrete types
 * Allow higher-order functions
 * Allow properties to contain multiple terms 
 * Add many tests
 * Add module system
 * Allow non-primitive types in lists, tuples, and records
 * Removed arq and SPARQL dependency (very fast compilation)

0.17.4 [2019.06.29]
-------------------

 * Add C and C++ handling
 * Define Ord intance for MTypeMeta
 * Allow pools to be called as executables
 * Add type handling to generators
 * Remove redundant SPARQL queries (better performance)
 * New RDF list semantics
 * Use strings to represent concrete types (e.g. "char\*")
 * Write pretty-printed diagnostic files to `$MORLOC_HOME/tmp` 
 * Handling for multiple concrete type signatures (e.g., definition of
   a function in multiple languages).
 * Handling for multiple abstract type signatures
 * Handling for multiple function declarations

0.17.3 [2019.06.14]
-------------------

 * Partial C support
   - execution of sourced functions
   - no composition
   - no foreign calls

 * Partial transition to typed generators
   - bound arguments are still not typed correctly

 * Use integer IDs to identify manifolds in pools and the nexus (can to make
   calls between them) instead of long, mangled names.

 * Replace string names of languages (e.g., "python") with a sum type.

0.17.2 [2019.05.05]
-------------------

  Pycon release

0.17.1 [2019.04.26]
-------------------

 * Fix output serialization in generate code
 * Fix module linking in generated code

0.17.0 [2019.04.16]
-------------------

 * Add morloc home
 * Load modules from `$MORLOCHOME/lib`
 * Create monad stack

0.16.2 [2018.03.05]
-------------------

 * Add Zenodo badge making the project citable
 * Move to `morloc-project/morloc` github repo

0.16.1 [2018.09.24]
-------------------

Minor release consisting of internal refactoring

 * Pruned unnecessary code
 * Pruned unnecessary imports
 * Compliance with stricter compile flags

0.16.0 [2018.09.14]
-------------------

 * Write RDF bools in lowercase ("true", rather than "True"), as per specs
 * Stricter node typing (replace ad hoc names with elements from an ADT)
 * Add very rudimentary typechecking
 * Remove SPARQL server dependency (now there's a sluggish Jena dependency)

0.15.1 [2018.09.10]
-------------------

 * Add error handling and reporting to pools
 * Add type signature comments to generated pools 
 * Richer internal data structures

0.15.0 [2018.09.05]
-------------------

 * Generalize code generators using grammar records
 * Add Python compatibility
 * Replace unit tests with golden tests
 * Use docopt and USAGE template for argument handling
 * Report number of arguments in nexus usage statements
