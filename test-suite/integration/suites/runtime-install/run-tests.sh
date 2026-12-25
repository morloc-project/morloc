#!/usr/bin/env bash
# run-tests.sh -- install the runtime with runtime/install.sh into scratch
# prefixes and check what it leaves behind: libmorloc, the nexus and the
# header from the same source, each renamed into place, and nothing changed
# when the build fails. Then kill a `morloc init` whose install script goes on.
#
# Usage: ./run-tests.sh
# Builds into a cargo target directory of its own, kept under the state root
# between runs, never into the cache `morloc init` builds in.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
SRC="$(cd "$SCRIPT_DIR/../../../../runtime" && pwd -P)"
INSTALL="$SRC/install.sh"

if ! command -v cargo > /dev/null 2>&1; then
    echo "SKIP: cargo not found"
    exit 0
fi

WORK="$(mktemp -d "${TMPDIR:-/tmp}/morloc-runtime-install.XXXXXX")"
cleanup() {
    [[ ! -f "$WORK/pids" ]] || xargs kill -9 < "$WORK/pids" 2> /dev/null || true
    rm -rf "$WORK"
}
trap cleanup EXIT

STATE="${MORLOC_STATE:-${MORLOC_HOME:-$HOME/.local/share/morloc}}"
TARGET="$STATE/cache/rust-build-install-test"

case "$(uname -s)" in
    Darwin) LIB=libmorloc.dylib ;;
    *) LIB=libmorloc.so ;;
esac

PASSED=0
FAILED=0
FAILURES=()

pass() { PASSED=$((PASSED + 1)); echo "  ok   $1"; }
fail() { FAILED=$((FAILED + 1)); FAILURES+=("$1: $2"); echo "  FAIL $1: $2"; }

inode() { ls -i "$1" | awk '{print $1}'; }

artifacts() { echo "$1/lib/$LIB" "$1/bin/morloc-nexus" "$1/include/morloc.h"; }

echo "runtime-install (target $TARGET)"

# A wrong argument count prints the usage and changes nothing.
t=usage
if out=$(bash "$INSTALL" "$WORK/only-one" 2>&1); then
    fail $t "accepted one argument"
elif [[ "$out" != *usage* ]]; then
    fail $t "no usage line: $out"
elif [[ -e "$WORK/only-one" ]]; then
    fail $t "created the prefix"
else
    pass $t
fi

# A fresh prefix gets libmorloc, the nexus and the source's own header, and
# the nexus accepts the libmorloc beside it.
t=fresh
HOME1="$WORK/home1"
if ! bash "$INSTALL" "$HOME1" "$TARGET" > "$WORK/fresh.log" 2>&1; then
    fail $t "install failed: $(tail -5 "$WORK/fresh.log")"
else
    missing=""
    for f in $(artifacts "$HOME1"); do
        [[ -f "$f" ]] || missing="$missing $f"
    done
    if [[ -n "$missing" ]]; then
        fail $t "missing:$missing"
    elif ! cmp -s "$HOME1/include/morloc.h" "$SRC/include/morloc.h"; then
        fail $t "installed header differs from $SRC/include/morloc.h"
    elif ! env -u LD_LIBRARY_PATH -u DYLD_LIBRARY_PATH "$HOME1/bin/morloc-nexus" --build-id > /dev/null 2>&1; then
        fail $t "the installed nexus refuses the installed libmorloc"
    elif [[ -e "$HOME1/.runtime-staging" ]]; then
        fail $t "staging directory left behind"
    elif [[ "$(cat "$HOME1/lib/morloc.build-id.new" 2> /dev/null)" != \
            "$(env -u LD_LIBRARY_PATH -u DYLD_LIBRARY_PATH "$HOME1/bin/morloc-nexus" --build-id)" ]]; then
        fail $t "lib/morloc.build-id.new is not the installed nexus's build id"
    else
        pass $t
    fi
fi

# A second install gives each artifact a new file rather than writing into
# the old one.
t=renamed
if [[ -f "$HOME1/include/morloc.h" ]]; then
    before=""
    for f in $(artifacts "$HOME1"); do before="$before $(inode "$f")"; done
    if ! bash "$INSTALL" "$HOME1" "$TARGET" > "$WORK/again.log" 2>&1; then
        fail $t "reinstall failed: $(tail -5 "$WORK/again.log")"
    else
        same=""
        set -- $before
        for f in $(artifacts "$HOME1"); do
            [[ "$(inode "$f")" == "$1" ]] && same="$same $f"
            shift
        done
        if [[ -n "$same" ]]; then fail $t "overwritten in place:$same"; else pass $t; fi
    fi
else
    fail $t "no fresh install to reinstall over"
fi

# A build that fails after libmorloc is built, at the nexus, leaves an
# existing install exactly as it was.
t=failure-keeps-install
HOME2="$WORK/home2"
mkdir -p "$HOME2/lib" "$HOME2/bin" "$HOME2/include" "$WORK/fakebin"
for f in $(artifacts "$HOME2"); do echo "old $(basename "$f")" > "$f"; done
REAL_CARGO="$(command -v cargo)"
cat > "$WORK/fakebin/cargo" <<EOF_CARGO
#!/bin/sh
case "\$*" in
    *morloc-nexus*) exit 1 ;;
esac
exec "$REAL_CARGO" "\$@"
EOF_CARGO
chmod +x "$WORK/fakebin/cargo"
if out=$(PATH="$WORK/fakebin:$PATH" bash "$INSTALL" "$HOME2" "$TARGET" 2>&1); then
    fail $t "install succeeded with a failing cargo"
else
    changed=""
    for f in $(artifacts "$HOME2"); do
        [[ "$(cat "$f")" == "old $(basename "$f")" ]] || changed="$changed $f"
    done
    if [[ -n "$changed" ]]; then
        fail $t "changed:$changed"
    elif [[ -e "$HOME2/.runtime-staging" ]]; then
        fail $t "staging directory left behind"
    elif [[ "$out" != *"morloc runtime install failed:"*nexus* ]]; then
        fail $t "no error naming the failed step: $out"
    else
        pass $t
    fi
fi

# A morloc init killed while its install script runs: the script goes on, so
# the locks stay held until it ends, and no longer, even if it leaves a
# daemon behind.
HOME3="$WORK/home3"
STATE3="$WORK/state3"
PROJECT="$WORK/project"
mkdir -p "$HOME3/runtime" "$HOME3/lib" "$STATE3" "$PROJECT/.cargo" "$WORK/standin"
echo old > "$HOME3/runtime/old"
echo 0000000000000000 > "$HOME3/lib/morloc.build-id"
: > "$WORK/pids"
cat > "$WORK/standin/cargo" <<EOF_CARGO
#!/usr/bin/env bash
echo "\$PWD CC=\$CC toolchain=\$RUSTUP_TOOLCHAIN" >> "$WORK/cargo.calls"
out=
prev=
for a in "\$@"; do
    [[ "\$prev" != --target-dir ]] || out="\$a"
    prev="\$a"
done
mkdir -p "\$out/release"
case "\$*" in
    *"-p morloc-nexus"*) cp -f "$TARGET/release/morloc-nexus" "\$out/release/" ;;
    *"-p morloc-runtime"*)
        sleep 600 > /dev/null 2>&1 &
        echo \$! >> "$WORK/pids"
        touch "$WORK/started"
        while [[ ! -e "$WORK/go" ]]; do sleep 0.1; done
        cp -f "$TARGET/release/"libmorloc_runtime.* "\$out/release/"
        ;;
esac
EOF_CARGO
# rustup picks a toolchain by the directory it is called from.
cat > "$WORK/standin/rustup" <<EOF_RUSTUP
#!/bin/sh
if [ "\$PWD" = "$PROJECT" ]; then echo "pinned (overridden by a file)"; else echo "stable (default)"; fi
EOF_RUSTUP
chmod +x "$WORK/standin/cargo" "$WORK/standin/rustup"
ln -s "$(command -v "${CC:-gcc}")" "$PROJECT/cc"

init3() {
    cd "$PROJECT" && exec env -u _MORLOC_INIT_INCREMENTAL -u RUSTUP_TOOLCHAIN CC=./cc MORLOC_HOME="$HOME3" MORLOC_STATE="$STATE3" \
        MORLOC_RUNTIME_DIR="$SRC" MORLOC_BIN_LINK=off PATH="$WORK/standin:$PATH" morloc init -f
}
lock_free() {
    python3 -c 'import fcntl, sys; fcntl.flock(open(sys.argv[1]), fcntl.LOCK_EX | fcntl.LOCK_NB)' "$1" 2> /dev/null
}
# wait_for SECONDS COMMAND...
wait_for() {
    local n=$(($1 * 10))
    shift
    while ! "$@"; do
        ((n-- > 0)) || return 1
        sleep 0.1
    done
}

INIT_LOCK="$HOME3/.init.lock"
CACHE_LOCK="$STATE3/cache/rust-build/.morloc.lock"
(init3) > "$WORK/killed.log" 2>&1 &
first=$!
if ! wait_for 60 test -e "$WORK/started"; then
    kill -9 "$first" 2> /dev/null || true
    fail killed-init "the install script never ran cargo: $(tail -5 "$WORK/killed.log")"
else
    kill -9 "$first"
    wait "$first" 2> /dev/null || true

    t=killed-init-keeps-locks
    if lock_free "$INIT_LOCK" || lock_free "$CACHE_LOCK"; then
        fail $t "a lock is free while the install script runs"
    else
        pass $t
    fi

    t=second-init-waits
    (init3) > "$WORK/second.log" 2>&1 &
    second=$!
    echo $second >> "$WORK/pids"
    if wait_for 10 grep -qF "$INIT_LOCK" "$WORK/second.log"; then
        pass $t
    else
        fail $t "no message naming $INIT_LOCK: $(cat "$WORK/second.log")"
    fi
    kill -9 "$second" 2> /dev/null || true
    wait "$second" 2> /dev/null || true

    t=locks-end-with-the-script
    touch "$WORK/go"
    if ! wait_for 60 lock_free "$INIT_LOCK" || ! wait_for 60 lock_free "$CACHE_LOCK"; then
        fail $t "a lock is still held after the install script"
    elif ! kill -0 "$(head -1 "$WORK/pids")" 2> /dev/null; then
        fail $t "the daemon the script started is gone, so this shows nothing"
    else
        pass $t
    fi

    # The new libmorloc is in place and the source beside it is still the
    # old one, so no program may be built on them.
    t=interrupted-init-is-none
    echo 'module main (f)
source Cpp from "f.hpp" ("f")
type Cpp => Int = "int"
f :: Int -> Int' > "$WORK/f.loc"
    echo 'int f(int x) { return x; }' > "$WORK/f.hpp"
    if [[ ! -f "$HOME3/lib/$LIB" || ! -f "$HOME3/runtime/old" ]]; then
        fail $t "the script did not install the runtime, or the source was replaced"
    elif [[ -e "$HOME3/lib/morloc.build-id" ]]; then
        fail $t "a build id is recorded"
    elif out=$(cd "$WORK" && MORLOC_HOME="$HOME3" MORLOC_STATE="$STATE3" morloc make -o f f.loc 2>&1); then
        fail $t "make built a program"
    elif [[ "$out" != *"$HOME3/lib/morloc.build-id"* ]]; then
        fail $t "make failed for another reason: $out"
    else
        pass $t
    fi

    t=init-after-a-killed-one
    if ! (init3) > "$WORK/third.log" 2>&1; then
        fail $t "init failed: $(tail -5 "$WORK/third.log")"
    elif [[ ! -f "$HOME3/lib/morloc.build-id" || -e "$HOME3/lib/morloc.build-id.new" ]]; then
        fail $t "the build id is not recorded"
    elif [[ -e "$HOME3/runtime/old" || -e "$HOME3/runtime.staging" ]]; then
        fail $t "the runtime source was not replaced"
    else
        pass $t
    fi

    # Cargo reads the config files from its working directory upward, so it
    # runs elsewhere; the compilers stay those of the caller's directory.
    t=callers-compilers
    if grep -vF "CC=$PROJECT/cc toolchain=pinned" "$WORK/cargo.calls" > "$WORK/wrong"; then
        fail $t "cargo ran with other compilers: $(head -1 "$WORK/wrong")"
    else
        pass $t
    fi

    t=no-project-config
    if grep -q "^$PROJECT" "$WORK/cargo.calls"; then
        fail $t "init ran cargo in the directory it was called from"
    else
        pass $t
    fi
fi

echo
echo "runtime-install: $PASSED passed, $FAILED failed"
for f in ${FAILURES[@]+"${FAILURES[@]}"}; do echo "  $f"; done
[[ $FAILED -eq 0 ]]
