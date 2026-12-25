#!/usr/bin/env bash
# run-tests.sh -- Rust programs that share one cargo cache get their own code
# (model/runtime/artifacts.md, ART-6 to ART-9).
#
# Usage: ./run-tests.sh
# Two projects are built at one path, as in two containers that mount their
# project at the same place. One build is held at its call of cargo, before or
# after cargo runs, while the other runs from start to end.

set -uo pipefail

if ! command -v cargo > /dev/null 2>&1; then
    echo "SKIP: cargo not found"
    exit 0
fi

WORK="$(mktemp -d "${TMPDIR:-/tmp}/morloc-rust-cache.XXXXXX")"
# The builds killed below leave their crates in the cache.
trap '[[ ! -e "$WORK/start" ]] || { crates_left -delete; dafoo_left -exec rm -rf {} +; }; rm -rf "$WORK"' EXIT
unset _MORLOC_ENV _MORLOC_BUILD_HOOK
STATE="${MORLOC_STATE:-${MORLOC_HOME:-$HOME/.local/share/morloc}}"
AT="$WORK/at"
REAL_CARGO="$(command -v cargo)"
export WORK AT REAL_CARGO

PASSED=0
FAILED=0
pass() { PASSED=$((PASSED + 1)); echo "  ok   $1"; }
fail() { FAILED=$((FAILED + 1)); echo "  FAIL $1: $2"; }
# expect CASE WHAT WANT GOT; the specification cites a case as rust-cache:CASE
expect() { if [[ "$4" == "$3" ]]; then pass "$1: $2"; else fail "$1: $2" "wanted '$3', got '$4'"; fi; }

# The stand-in for cargo: around the first build it is asked for, it lets the
# project in $OTHER be built at the same path. A shared build withholds most
# variables from cargo, so the switches are read from a file.
mkdir -p "$WORK/bin"
echo '#!/usr/bin/env bash' > "$WORK/bin/cargo"
printf 'WORK=%q\n' "$WORK" >> "$WORK/bin/cargo"
cat >> "$WORK/bin/cargo" << 'EOF_CARGO'
. "$WORK/switches"
[[ -z "${PATCH:-}" ]] || set -- --config "patch.crates-io.dafoo-sys.git='file://$PATCH'" "$@"
building=
[[ " $* " != *" build "* ]] || building=1
let_other_build() {
    [[ -n "$building" && "${HOLD:-}" == "$1" && ! -e "$WORK/held" ]] || return 0
    : > "$WORK/held"
    mv "$AT" "$WORK/waiting"
    mv "$OTHER" "$AT"
    (. "$WORK/variables"; cd "$AT" && HOLD="" build_here) > "$WORK/other.log" 2>&1
    mv "$AT" "$OTHER"
    mv "$WORK/waiting" "$AT"
}
let_other_build before
if [[ -n "${HIDE:-}" && " $* " == *" tree "* ]]; then
    "$REAL_CARGO" "$@" | grep -v "^$HIDE "
    exit "${PIPESTATUS[0]}"
fi
if [[ -n "${NO_MESSAGES:-}" && -n "$building" ]]; then
    "$REAL_CARGO" "$@" > /dev/null
    exit
fi
"$REAL_CARGO" "$@" || exit
let_other_build after
[[ -z "${INTERRUPT:-}" || -z "$building" ]] || { kill -INT "$(cat "$WORK/pid")"; sleep 1; }
[[ -z "${KILL_AFTER_BUILD:-}" || -z "$building" ]] || { kill -KILL "$(cat "$WORK/pid")"; sleep 1; }
[[ -z "${FAIL_AFTER_BUILD:-}" || -z "$building" ]] || exit 1
EOF_CARGO
# Build the project in the current directory, with make or as an executable
# of its own.
cat > "$WORK/bin/build_here" << 'EOF_BUILD'
#!/usr/bin/env bash
[[ "$KIND" != alone ]] || export MORLOC_TEST_STANDALONE="$PWD/prog"
echo $$ > "$WORK/pid"
declare -p AT REAL_CARGO > "$WORK/switches"
for v in HOLD OTHER HIDE NO_MESSAGES INTERRUPT KILL_AFTER_BUILD FAIL_AFTER_BUILD PATCH; do
    printf '%s=%q\n' "$v" "${!v:-}" >> "$WORK/switches"
done
export -p > "$WORK/variables"
exec morloc make -o prog -X rust:lto=off main.loc
EOF_BUILD
chmod +x "$WORK/bin/cargo" "$WORK/bin/build_here"
export PATH="$WORK/bin:$PATH"

# at PROJECT COMMAND...: run a command in the project while it is at the path
at() {
    local project="$1" rc
    shift
    mv "$WORK/$project" "$AT"
    (cd "$AT" && "$@")
    rc=$?
    mv "$AT" "$WORK/$project"
    return $rc
}

plain() { # plain PROJECT ANSWER
    mkdir -p "$WORK/$1"
    printf 'module main (answer)\nsource Rust from "code.rs" ("answer")\ntype Rust => Int = "i64"\nanswer :: Int -> Int\n' > "$WORK/$1/main.loc"
    echo "pub fn answer(x: i64) -> i64 { x + $2 }" > "$WORK/$1/code.rs"
}

# crate DIR NAME MORE_OF_THE_MANIFEST [VERSION]
crate() {
    mkdir -p "$1/src"
    printf '[package]\nname = "%s"\nversion = "%s"\nedition = "2021"\n%b' "$2" "${4:-0.1.0}" "${3:-}" > "$1/Cargo.toml"
}

# A project with a local crate that holds its number in four places: its own
# code, a crate of its own beside it, a macro, and a file its build script
# reads. All its files are older than any build.
with_crates() { # with_crates PROJECT N
    local at="$WORK/$1"
    mkdir -p "$at"
    printf 'name: proj\nversion: 0.1.0\nlocal-deps:\n  rust:\n    rc_outer:\n      path: outer\n' > "$at/package.yaml"
    printf 'module proj (answer)\nsource Rust from "code.rs" ("answer")\ntype Rust => Str = "String"\nanswer :: Int -> Str\ntype Rust => Int = "i64"\n' > "$at/main.loc"
    echo 'pub fn answer(_x: i64) -> String { rc_outer::answer() }' > "$at/code.rs"
    crate "$at/outer" rc_outer '[dependencies]\nrc_inner = { path = "../inner" }\nrc_macro = { path = "../macro" }\n'
    echo "pub fn answer() -> String { format!(\"$2 {} {} {}\", rc_inner::N, rc_macro::n!(), env!(\"RC_N\")) }" > "$at/outer/src/lib.rs"
    echo 'fn main() { println!("cargo:rerun-if-changed=n.txt"); println!("cargo:rustc-env=RC_N={}", std::fs::read_to_string("n.txt").unwrap().trim()); }' > "$at/outer/build.rs"
    echo "$2" > "$at/outer/n.txt"
    crate "$at/inner" rc_inner
    echo "pub const N: i64 = $2;" > "$at/inner/src/lib.rs"
    crate "$at/macro" rc_macro '[lib]\nproc-macro = true\n'
    echo "#[proc_macro] pub fn n(_: proc_macro::TokenStream) -> proc_macro::TokenStream { \"$2\".parse().unwrap() }" > "$at/macro/src/lib.rs"
    find "$at" -type f -exec touch -t 202001010000 {} +
}

crates_left() {
    find "$STATE/cache/rust-base" "$WORK"/*/.morloc-rust -type f \
        \( -path '*rc_inner*' -o -path '*rc_outer*' -o -path '*rc_macro*' \) -newer "$WORK/start" "$@" 2> /dev/null
}

pools_left() {
    find "$STATE/cache/rust-base" "$WORK"/*/.morloc-rust -name 'pool_*' -newer "$WORK/start" 2> /dev/null
}

dafoo_left() {
    find "$STATE/cache/rust-base" "${CARGO_HOME:-$HOME/.cargo}/git" -depth -name '*dafoo*' -newer "$WORK/start" "$@" 2> /dev/null
}

# Whether a project has a cache of its own.
own_cache() { if [[ -e "$WORK/$1/.morloc-rust/.lock" ]]; then echo own; else echo shared; fi; }

# Give a project the crates another one compiled, to save time: they are
# Morloc's and depend on neither project.
seed() { # seed FROM TO
    [[ -d "$WORK/$2/.morloc-rust" ]] || cp -a "$WORK/$1/.morloc-rust" "$WORK/$2/.morloc-rust"
    rm -f "$WORK/$2"/.morloc-rust/{.lock,Cargo.lock}
}

build() { # build PROJECT; what the program answers
    at "$1" build_here > "$WORK/build.log" 2>&1 || cat "$WORK/build.log" >&2
    at "$1" ./prog answer 0 2>&1 | head -3
}

echo "rust-cache (state $STATE)"
: > "$WORK/start"

for KIND in pool alone; do
    for HOLD in before after; do
        export KIND HOLD
        t="$KIND, held $HOLD cargo"
        plain "a-$KIND" 100
        plain "b-$KIND" 200
        rm -f "$WORK/held"
        OTHER="$WORK/a-$KIND" at "b-$KIND" build_here > "$WORK/b.log" 2>&1 || cat "$WORK/b.log"
        [[ -e "$WORK/held" ]] || fail "$t" "the build never called cargo"
        expect own-code "$t: the held build has its own code" 200 "$(at "b-$KIND" ./prog answer 0 2>&1)"
        expect own-code "$t: so has the other" 100 "$(at "a-$KIND" ./prog answer 0 2>&1)"
    done
done
unset HOLD
expect shared "a plain program makes no cache of its own" "shared shared shared shared" \
    "$(own_cache a-pool) $(own_cache b-pool) $(own_cache a-alone) $(own_cache b-alone)"

KIND=pool
expect nothing-left "after a build" "" "$(pools_left)"

plain fails 1
if FAIL_AFTER_BUILD=1 at fails build_here > /dev/null 2>&1; then
    fail "failed build" "it succeeded"
else
    expect nothing-left "after a build that fails" "" "$(pools_left)"
fi

if INTERRUPT=1 at fails build_here > /dev/null 2>&1; then
    fail "interrupted build" "it succeeded"
else
    expect nothing-left "after a build that is interrupted" "" "$(pools_left)"
fi

for KIND in pool alone; do
    export KIND
    # One of the paths is spelled another way in a URL.
    [[ "$KIND" == pool ]] || AT="$WORK/a t"
    for n in 1 2; do
        with_crates "crates-$n" "$n"
        [[ "$n" == 1 ]] || { rm -rf "$WORK/crates-2/.morloc-rust"; seed crates-1 crates-2; }
        at "crates-$n" build_here > "$WORK/crates.log" 2>&1 || cat "$WORK/crates.log"
        expect own-crates "$KIND: project $n at the path has its own crates" "\"$n $n $n $n\"" "$(at "crates-$n" ./prog answer 0 2>&1)"
    done
    echo 'pub const N: i64 = 3;' > "$WORK/crates-2/inner/src/lib.rs"
    touch -t 201901010000 "$WORK/crates-2/inner/src/lib.rs"
    CARGO_NET_OFFLINE=true at crates-2 build_here > "$WORK/crates.log" 2>&1 || cat "$WORK/crates.log"
    expect own-crates "$KIND: a crate changed to an older file, without a network" '"2 3 2 2"' "$(at crates-2 ./prog answer 0 2>&1)"
done
KIND=pool AT="$WORK/at"
expect crates-removed "after builds" "" "$(crates_left)"
FAIL_AFTER_BUILD=1 at crates-1 build_here > /dev/null 2>&1 && fail "failed build" "it succeeded"
expect crates-removed "after a build that fails" "" "$(crates_left)"
INTERRUPT=1 at crates-1 build_here > /dev/null 2>&1 && fail "interrupted build" "it succeeded"
expect crates-removed "after a build that is interrupted" "" "$(crates_left)"
expect crates-removed "the program does not hold cargo's messages" "" "$(find "$WORK/crates-1" -name 'cargo-messages*')"

# A crate missing from the list of local crates gets no flag of its own, so
# one that a killed build left in a project's cache passes for the crate that
# is there now.
trade_caches() {
    mv "$WORK/crates-1/.morloc-rust" "$WORK/traded"
    mv "$WORK/crates-2/.morloc-rust" "$WORK/crates-1/.morloc-rust"
    mv "$WORK/traded" "$WORK/crates-2/.morloc-rust"
}
for KIND in pool alone; do
    export KIND
    { HIDE=rc_inner KILL_AFTER_BUILD=1 at crates-1 build_here; } > /dev/null 2>&1 && fail "killed build" "it succeeded"
    find "$WORK/crates-2" -path '*/.morloc-rust' -prune -o -type f -exec touch -t 202001010000 {} +
    trade_caches
    if out="$(HIDE=rc_inner at crates-2 build_here 2>&1)"; then
        fail "guard: $KIND: a crate from before" "the build took it: $(at crates-2 ./prog answer 0 2>&1)"
    else
        expect guard "$KIND: the error names the crate" "'rc_inner'" "$(grep -o "'rc_inner'" <<< "$out" | head -1)"
        expect guard "$KIND: the error says to build again" "again" "$(grep -ow again <<< "$out" | head -1)"
    fi
    HIDE=rc_inner at crates-2 build_here > "$WORK/crates.log" 2>&1 || cat "$WORK/crates.log"
    expect guard "$KIND: the next build has its own crate" '"2 3 2 2"' "$(at crates-2 ./prog answer 0 2>&1)"
done
KIND=pool
expect crates-removed "after builds with a crate not listed" "" "$(crates_left -path "*rc_inner*")"
if out="$(NO_MESSAGES=1 at a-pool build_here 2>&1)"; then
    fail "guard: a build whose messages are lost" "it succeeded"
else
    expect guard "the error of a build whose messages are lost" "did not report" "$(grep -o "did not report" <<< "$out" | head -1)"
fi

expect private "a project that declares crates has its own cache" "own own" "$(own_cache crates-1) $(own_cache crates-2)"

# Programs share the crates of an installed library.
if [[ -e "$STATE/fdb/std.tensor-rust.module" ]]; then
    for p in tensor-1 tensor-2; do
        : > "$WORK/$p.start"
        plain "$p" 5
        printf 'module main (answer)\nimport tensor-rust\n%s\n' "$(tail -n +2 "$WORK/$p/main.loc")" > "$WORK/main.loc"
        mv "$WORK/main.loc" "$WORK/$p/main.loc"
        expect shared "$p, which uses a library with a crate" "5 shared" "$(build "$p") $(own_cache "$p")"
    done
    expect shared "only the first compiles the crate" "" \
        "$(find "$STATE/cache/rust-base" -name '*ndarray*' -newer "$WORK/tensor-2.start" -path '*/fingerprint/*' -name 'lib-*')"
    (cd "$WORK" && morloc eval -e 'import root-rust; import tensor-rust; (ones2 2 3 :: Matrix 2 3 Real) == ones2 2 3') > "$WORK/eval.log" 2>&1
    expect shared "so does an expression that runs in Rust" "true 1 0" \
        "$(tail -1 "$WORK/eval.log") $(grep -c '^\$ cargo build' "$WORK/eval.log") $(grep -c 'apart from the shared' "$WORK/eval.log")"
else
    echo "  skip a library with a crate: tensor-rust is not installed"
fi

# Two projects with their own copy of a library at one path. The crate that
# links it is the same for both, and asks a variable or the path for it.
sys_crate() { # sys_crate VERSION FIND_THE_LIBRARY
    crate "$WORK/dafoo-src" dafoo-sys 'build = "build.rs"\n' "$1"
    echo "fn main() { let d = $2; println!(\"cargo:rustc-link-search=native={}\", d); println!(\"cargo:rustc-link-lib=static=dafoo\"); }" > "$WORK/dafoo-src/build.rs"
    echo 'extern "C" { fn dafoo_answer() -> i64; } pub fn answer() -> i64 { unsafe { dafoo_answer() } }' > "$WORK/dafoo-src/src/lib.rs"
    (cd "$WORK/dafoo-src" && git init -q . && git add . && git -c user.name=t -c user.email=t@example.invalid commit -qm "$1")
}
linking() { # linking PROJECT N: the project's library, older than any build
    mkdir -p "$WORK/$1/lib"
    echo "long dafoo_answer(void) { return $2; }" | cc -x c -c - -o "$WORK/f.o"
    ar rcs "$WORK/$1/lib/libdafoo.a" "$WORK/f.o"
    touch -t 202001010000 "$WORK/$1/lib/libdafoo.a"
    echo 'pub fn answer(x: i64) -> i64 { x + dafoo_sys::answer() }' > "$WORK/$1/code.rs"
}
by_variable='{ println!("cargo:rerun-if-env-changed=DAFOO_LIB_DIR"); std::env::var("DAFOO_LIB_DIR").unwrap_or("/nowhere".into()) }'
export KIND DAFOO_LIB_DIR="$AT/lib" PATCH="$WORK/dafoo-src"
if command -v cc > /dev/null && command -v ar > /dev/null && command -v git > /dev/null && [[ -e "$STATE/fdb/std.tensor-rust.module" ]]; then
    sys_crate 1.0.0 "$by_variable"
    for n in 100 200; do
        plain "declares-$n" "$n"
        linking "declares-$n" "$n"
        printf 'name: main\nversion: 0.1.0\nrust-deps:\n  dafoo-sys: "1"\n' > "$WORK/declares-$n/package.yaml"
        seed crates-1 "declares-$n"
        expect private "a crate the project declares links the library of project $n" "$n" "$(build "declares-$n")"
    done

    # The same crate, declared by an installed library. The state is the real
    # one but for the library and the environment's lock.
    LIBSTATE="$WORK/state"
    mkdir -p "$LIBSTATE/cache" "$LIBSTATE/src/morloc/plane/std/dafoo"
    cp "$STATE/LAYOUT" "$LIBSTATE/"
    cp -r "$STATE/fdb" "$LIBSTATE/fdb"
    sed 's/tensor-rust/dafoo/g' "$STATE/fdb/std.tensor-rust.module" > "$LIBSTATE/fdb/std.dafoo.module"
    ln -s "$STATE/cache/rust-base" "$LIBSTATE/cache/rust-base"
    cp "$STATE"/cache/rust-env*.lock "$LIBSTATE/cache/" 2> /dev/null
    for d in "$STATE"/src/morloc/plane/*; do
        [[ "$(basename "$d")" == std ]] || ln -s "$d" "$LIBSTATE/src/morloc/plane/"
    done
    ln -s "$STATE"/src/morloc/plane/std/* "$LIBSTATE/src/morloc/plane/std/"
    printf 'name: dafoo\nversion: 0.1.0\nrust-deps:\n  dafoo-sys: "1"\n' > "$LIBSTATE/src/morloc/plane/std/dafoo/package.yaml"
    printf 'module dafoo (*)\nsource Rust from "code.rs" ("answer")\ntype Rust => Int = "i64"\nanswer :: Int -> Int\n' > "$LIBSTATE/src/morloc/plane/std/dafoo/main.loc"
    echo 'pub fn answer(x: i64) -> i64 { x + dafoo_sys::answer() }' > "$LIBSTATE/src/morloc/plane/std/dafoo/code.rs"
    for how in variable path; do
        if [[ "$how" == path ]]; then
            sys_crate 1.0.1 "\"$AT/lib\""
            unset DAFOO_LIB_DIR
        fi
        for n in 100 200; do
            linking "$how-$n" "$n"
            rm "$WORK/$how-$n/code.rs"
            printf 'module main (answer)\nimport dafoo\n' > "$WORK/$how-$n/main.loc"
            seed crates-1 "$how-$n"
            expect private "a library's crate that finds its files by a $how links those of project $n" "$n" \
                "$(MORLOC_STATE="$LIBSTATE" build "$how-$n")"
        done
    done
else
    echo "  skip crates that link a library: no cc, ar, git or tensor-rust"
fi
unset PATCH DAFOO_LIB_DIR

# Settings that steer cargo or the compiler.
steered() { # steered NAME WHAT WANT [VARIABLE=VALUE]
    expect private "$2" "1 $3" "$(for v in "${@:4}"; do export "${v?}"; done; build "$1") $(own_cache "$1")"
}
for p in config toolchain flags builddir workspace unrelated tested; do plain "$p" 1; seed crates-1 "$p"; done
mkdir -p "$WORK/config/.cargo"
echo '[build]' > "$WORK/config/.cargo/config.toml"
steered config "a cargo configuration in the project" own
printf '[toolchain]\n' > "$WORK/toolchain/rust-toolchain.toml"
steered toolchain "a toolchain file in the project" own
steered flags "compiler flags that init did not have" own CFLAGS=-DRC_TEST
steered builddir "a build directory for all of cargo" shared "CARGO_BUILD_BUILD_DIR=$WORK/elsewhere"
expect private "nothing is built in that directory" "" "$(ls "$WORK/elsewhere" 2> /dev/null)"
echo '[workspace]' > "$WORK/workspace/Cargo.toml"
steered workspace "a project that is a cargo workspace" shared

steered unrelated "variables that do not steer a build" shared OUT_DIR=results RUST_LOG=debug HOST=here
printf 'name: main\nversion: 0.1.0\ntest-deps:\n  rust-deps:\n    itoa: "1"\n' > "$WORK/tested/package.yaml"
steered tested "a crate declared for the project's tests" own

# The program's own code may read a variable that a shared build withholds.
plain reads 0
seed crates-1 reads
echo 'pub fn answer(x: i64) -> i64 { x + option_env!("RC_NUMBER").unwrap_or("0").parse::<i64>().unwrap() }' > "$WORK/reads/code.rs"
expect private "a variable that is not set" "0 shared" "$(build reads) $(own_cache reads)"
export RC_NUMBER=7
expect private "a variable the program reads is given" "7 own" "$(build reads) $(own_cache reads)"
echo 'pub fn answer(x: i64) -> i64 { x + env!("RC_NUMBER").parse::<i64>().unwrap() }' > "$WORK/reads/code.rs"
expect private "a variable the program must have is given" 7 "$(build reads)"
cat > "$WORK/reads/code.rs" << 'EOF_RS'
const N: &str = match option_env!("RC_NUMBER") { Some(n) => n, None => panic!("set RC_NUMBER to a number") };
pub fn answer(x: i64) -> i64 { x + N.parse::<i64>().unwrap() }
EOF_RS
expect private "a variable that the program's own error asks for is given" 7 "$(build reads)"
unset RC_NUMBER
echo 'pub fn answer(x: i64) -> i64 { x + }' > "$WORK/reads/code.rs"
rm "$WORK/reads/.morloc-rust/.lock"
at reads build_here > /dev/null 2>&1 && fail "code with an error" "it was built"
expect shared "an error in the program's code is reported at once" shared "$(own_cache reads)"

# A cache of another compiler is emptied, and one build waits for another.
echo other > "$WORK/crates-1/.morloc-rust/made-by"
: > "$WORK/crates-1/.morloc-rust/stale"
expect private "a cache of another compiler" '"1 1 1 1"' "$(build crates-1)"
expect private "it was emptied" "" "$(ls "$WORK/crates-1/.morloc-rust/stale" 2> /dev/null)"
mv "$WORK/crates-1" "$AT"
for i in 1 2; do (cd "$AT" && morloc make -o "p$i" -X rust:lto=off main.loc > "$WORK/both-$i.log" 2>&1) & done
wait
expect private "two builds of a project at once" '"1 1 1 1" "1 1 1 1"' "$(cd "$AT" && echo "$(./p1 answer 0 2>&1)" "$(./p2 answer 0 2>&1)")"
mv "$AT" "$WORK/crates-1"

pool_hash() { grep -o '"pool_hash": *"[0-9a-f]*"' "$1/prog-build/manifest.json"; }
before="$(pool_hash "$WORK/a-pool")"
at a-pool build_here > /dev/null 2>&1
if [[ -z "$before" ]]; then fail "pool hash" "none in the manifest"
else expect same-hash "of an unchanged program built again" "$before" "$(pool_hash "$WORK/a-pool")"
fi

echo
echo "rust-cache: $PASSED passed, $FAILED failed"
[[ $FAILED -eq 0 ]]
