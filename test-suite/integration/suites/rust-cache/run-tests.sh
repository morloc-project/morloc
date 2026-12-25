#!/usr/bin/env bash
# run-tests.sh -- Rust programs that share one cargo cache get their own code
# (model/runtime/artifacts.md, ART-6 and ART-7).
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
trap 'rm -rf "$WORK"' EXIT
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
"$REAL_CARGO" "$@" || exit
let_other_build after
[[ -z "${INTERRUPT:-}" || -z "$building" ]] || { kill -INT "$(cat "$WORK/pid")"; sleep 1; }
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

pool_hash() { grep -o '"pool_hash": *"[0-9a-f]*"' "$1/prog-build/manifest.json"; }
before="$(pool_hash "$WORK/a-pool")"
at a-pool build_here > /dev/null 2>&1
if [[ -z "$before" ]]; then fail "pool hash" "none in the manifest"
else expect same-hash "of an unchanged program built again" "$before" "$(pool_hash "$WORK/a-pool")"
fi

echo
echo "rust-cache: $PASSED passed, $FAILED failed"
[[ $FAILED -eq 0 ]]
