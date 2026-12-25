#!/usr/bin/env bash
# run-tests.sh -- Rust programs that share one cargo cache get their own code
# (model/runtime/artifacts.md, ART-6 to ART-8).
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
trap '[[ ! -e "$WORK/start" ]] || crates_left -delete; rm -rf "$WORK"' EXIT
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
# project in $OTHER be built at the same path.
mkdir -p "$WORK/bin"
cat > "$WORK/bin/cargo" << 'EOF_CARGO'
#!/usr/bin/env bash
building=
[[ " $* " != *" build "* ]] || building=1
let_other_build() {
    [[ -n "$building" && "${HOLD:-}" == "$1" && ! -e "$WORK/held" ]] || return 0
    : > "$WORK/held"
    mv "$AT" "$WORK/waiting"
    mv "$OTHER" "$AT"
    (cd "$AT" && HOLD="" build_here) > "$WORK/other.log" 2>&1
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

# crate DIR NAME MORE_OF_THE_MANIFEST
crate() {
    mkdir -p "$1/src"
    printf '[package]\nname = "%s"\nversion = "0.1.0"\nedition = "2021"\n%b' "$2" "${3:-}" > "$1/Cargo.toml"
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
    find "$STATE/cache/rust-build" "$STATE/cache/rust-standalone" -type f \
        \( -path '*rc_inner*' -o -path '*rc_outer*' -o -path '*rc_macro*' \) -newer "$WORK/start" "$@" 2> /dev/null
}

pools_left() {
    find "$STATE/cache/rust-build" "$STATE/cache/rust-standalone" -name 'pool_*' -newer "$WORK/start" 2> /dev/null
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
# one left in the cache by a killed build passes for the project's.
for KIND in pool alone; do
    export KIND
    { HIDE=rc_inner KILL_AFTER_BUILD=1 at crates-1 build_here; } > /dev/null 2>&1 && fail "killed build" "it succeeded"
    find "$WORK/crates-2" -type f -exec touch -t 202001010000 {} +
    if out="$(HIDE=rc_inner at crates-2 build_here 2>&1)"; then
        fail "guard: $KIND: another project's crate" "the build took it: $(at crates-2 ./prog answer 0 2>&1)"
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

pool_hash() { grep -o '"pool_hash": *"[0-9a-f]*"' "$1/prog-build/manifest.json"; }
before="$(pool_hash "$WORK/a-pool")"
at a-pool build_here > /dev/null 2>&1
if [[ -z "$before" ]]; then fail "pool hash" "none in the manifest"
else expect same-hash "of an unchanged program built again" "$before" "$(pool_hash "$WORK/a-pool")"
fi

echo
echo "rust-cache: $PASSED passed, $FAILED failed"
[[ $FAILED -eq 0 ]]
