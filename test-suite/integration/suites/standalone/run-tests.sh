#!/usr/bin/env bash
# Programs that are pure Rust or pure morloc, built as standalone executables
# (model/runtime/standalone.md, SOLO) on this system's C library.
#
#   cases    what only such a program does: exits, crashes, forks, its own
#            children, where its files go, two programs sharing a cache
#   lto      with --static, how a program links under other rust:lto settings
#   ccompiler  with --static, how the C code of crates is built
#   refused  programs `morloc compile` turns down, and what it says of each
#            (model/language/standalone.md, ALONE)
#   goldens  every golden that names no other language, its program replaced
#            by the standalone executable, compared with its expected output
#
#   run-tests.sh [-j N] [--static] [cases|lto|ccompiler|refused|goldens|GOLDEN_PATH]...     default: all
#
# --static builds for musl, as `morloc compile` does; it needs the tools
# that command asks for.

set -uo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
TS="$(cd "$HERE/../../.." && pwd)"
JOBS=4
what=()
while [[ $# -gt 0 ]]; do
    case "$1" in
        -j) JOBS="$2"; shift 2 ;;
        --static) export MORLOC_TEST_STANDALONE_MUSL=1; shift ;;
        *) what+=("$1"); shift ;;
    esac
done
[[ ${#what[@]} -eq 0 ]] && what=(cases lto ccompiler refused goldens)

WORK="$(mktemp -d "${TMPDIR:-/tmp}/mlc-standalone.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
export WORK TS HERE
export MORLOC_REAL="$(command -v morloc)"
# Outside any managed environment, as the goldens run: a case with a store of
# its own could not join one.
unset _MORLOC_ENV _MORLOC_BUILD_HOOK
REAL_STATE="${MORLOC_STATE:-${MORLOC_HOME:-$HOME/.local/share/morloc}}"

build() { # build SOURCE_DIR OUT [LTO]
    local lto="${3:-off}"
    (
        cd "$1" || exit 1
        if [[ -n "${MORLOC_TEST_STANDALONE_MUSL:-}" ]]; then
            "$MORLOC_REAL" compile -o "$2" -X "rust:lto=$lto" main.loc
        else
            MORLOC_TEST_STANDALONE="$2" "$MORLOC_REAL" make -o main -X "rust:lto=$lto" main.loc
        fi
    ) \
        > "$2.log" 2>&1 && [[ -x "$2" ]] || { echo "build failed: $1"; cat "$2.log"; return 1; }
}

pass=0
fail=0
ok() { pass=$((pass + 1)); }
bad() { fail=$((fail + 1)); echo "FAIL $1"; [[ -n "${2:-}" ]] && sed 's/^/    /' <<< "$2" | head -20; }

# check NAME STATUS PATTERN COMMAND...: the exit status, and a line of the
# output that PATTERN matches. Nothing of the run may be left behind.
check() {
    local name="$1" status="$2" pattern="$3" out rc tmp="$WORK/tmp.$1"
    shift 3
    mkdir -p "$tmp"
    out="$(TMPDIR="$tmp" timeout 60 "$@" 2>&1)"
    rc=$?
    if [[ $rc -ne $status ]]; then bad "$name: status $rc, not $status" "$out"
    elif ! grep -qE "$pattern" <<< "$out"; then bad "$name: no line matches $pattern" "$out"
    elif [[ -n "$(ls -A "$tmp")" ]]; then bad "$name: left files" "$(ls -A "$tmp")"
    else ok
    fi
}

# SOLO-7: the fault's own frame and its callers, for a fault in the user's code
# and for one in a routine it calls.
traces() { # traces NAME PROGRAM
    local fn at
    for fn in segfault copies shifts; do
        check trace 139 '^  at \+0x' "$2" $fn 100
        at="$(TMPDIR="$WORK" "$2" $fn 100 2>&1 | grep -oE '^  at \+0x[0-9a-f]+' | cut -d+ -f2)"
        [[ "$(xargs addr2line -fie "$2" <<< "$at")" == *user.rs:*pool_ffi.rs:* ]] && ok || bad "trace: under $1, $fn does not lead from the user's code to the runtime"
    done
}

# SOLO-15: the executable's memory routines are the runtime's, and none of
# the C library's came with them.
linked() { # linked NAME PROGRAM
    local symbols name at
    symbols="$(nm "$2")"
    for name in memcpy memmove memcmp bcmp; do
        at="$(awk -v n="morloc_${name/bcmp/memcmp}" '$3 == n {print $1}' <<< "$symbols")"
        [[ -n "$at" && "$(awk -v n="$name" '$3 == n {print $1}' <<< "$symbols")" == "$at" ]] && ok || bad "linked: under $1, $name is not the runtime's" "$(grep -w "$name" <<< "$symbols")"
    done
    grep -q '__memcpy_fwd' <<< "$symbols" && bad "linked: under $1, holds the C library's memcpy" || ok
    readelf -lW "$2" | grep -qE 'GNU_STACK .* RW +0' && ok || bad "linked: under $1, its stack is executable" "$(readelf -lW "$2" | grep STACK)"
    LC_ALL=C grep -q 'ld-linux' <(head -c 4096 "$2") && bad "linked: under $1, names a loader" || ok
}

# ALONE-10: the executable, /proc and one writable directory are the whole
# file system, and one variable is the whole environment.
in_an_empty_root() {
    if ! unshare -rm true 2> /dev/null; then
        echo "SKIP empty root: this system lets no user make one"
        return
    fi
    local root="$WORK/root" run="$WORK/inroot"
    mkdir -p "$root/proc" "$root/work" "$root/bare/proc"
    cp "$1" "$root/prog"
    cp "$1" "$root/bare/prog"
    cat > "$run" << END
#!/bin/sh
exec env -i PATH="$PATH" TMPDIR=/work sh "$HERE/inroot.sh" "$root" /prog "\$@"
END
    chmod +x "$run"
    check empty-root-help 0 '^Usage:' "$run" -h
    check empty-root-pure 0 '^\[1,2\]$' "$run" twice 1
    check empty-root 0 '^\[0,1,2\]$' "$run" sizes 3
    check empty-root-big 0 '2999999\]$' "$run" sizes 3000000
    check empty-root-caught 0 '^7$' "$run" caught 1
    check empty-root-segfault 139 'SIGSEGV\) while executing segfault' "$run" segfault 8
    check empty-root-stream 0 '^\[10,20,30\]$' "$run" streamed /work/stream
    check empty-root-outputs 0 '^3$' "$run" several 3 --lines=/work/lines --count
    [[ "$(cat "$root/work/lines")" == $'0\n1\n2' ]] && ok || bad "empty-root-outputs: the file"
    check empty-root-table 0 '^2,row$' "$run" -f csv @ rows 3
    check empty-root-parquet 0 '' "$run" -f parquet -o /work/rows.parquet @ table 3
    [[ "$(head -c 4 "$root/work/rows.parquet")" == PAR1 ]] && ok || bad "empty-root-parquet: the file"
    check empty-root-stdin 0 '^6$' sh -c 'echo "[1,2,3]" | "$@"' sh "$run" total -
    check empty-root-closed 0 '^3$' sh -c '"$@" <&-' sh "$run" several 3 --count
    check empty-root-program 1 'NotFound' "$run" runsAProgram hi
    rm -f "$root/work/stream" "$root/work/lines" "$root/work/rows.parquet"
    [[ -z "$(ls -A "$root/work")" ]] && ok || bad "empty-root: left files" "$(ls -A "$root/work")"
    check empty-root-unwritable 1 'no directory for temporary files.*set MORLOC_TMPDIR' env -i PATH="$PATH" sh "$HERE/inroot.sh" "$root/bare" /prog sizes 3
}

# ALONE-11: the same output, errors, status and files as the program `make`
# builds, and each reads the packets of the other.
as_make_does() {
    local p="$1" m="$WORK/made/main" args name
    mkdir "$WORK/same"
    while read -r args; do
        name="$(tr -c 'a-zA-Z0-9\n' _ <<< "$args")"
        # shellcheck disable=SC2086
        (cd "$WORK/same" && TMPDIR="$WORK" timeout 60 "$p" $args 2>&1 > "$name.p" | sed "s|$p|PROGRAM|" > "$name.p.err"; echo "${PIPESTATUS[0]}" >> "$name.p.err")
        # shellcheck disable=SC2086
        (cd "$WORK/same" && TMPDIR="$WORK" timeout 60 "$m" $args 2>&1 > "$name.m" | sed "s|$m|PROGRAM|" > "$name.m.err"; echo "${PIPESTATUS[0]}" >> "$name.m.err")
        if ! cmp -s "$WORK/same/$name.p" "$WORK/same/$name.m"; then bad "as make: '$args' writes something else"
        elif ! diff "$WORK/same/$name.p.err" "$WORK/same/$name.m.err" > "$WORK/same/diff"; then bad "as make: '$args' reports something else" "$(cat "$WORK/same/diff")"
        else ok
        fi
    done << 'END'
sizes 3
sizes x
sizes
panics 1
caught 1
rows 3
twice 1
-f packet @ sizes 3
-f voidstar @ rows 3
-f csv @ rows 3
-f arrow @ table 3
-f parquet @ table 3
-f parquet @ rows 3
several 3 --count
area --circle 2
area --circle x
END
    check reads-made 0 '^3$' "$p" total "$WORK/same/_f_packet___sizes_3.m"
    check made-reads 0 '^3$' "$m" total "$WORK/same/_f_packet___sizes_3.p"
}

run_cases() {
    cp -r "$HERE/cases" "$WORK/cases"
    cp -r "$WORK/cases/cached" "$WORK/cases/cached2"
    sed 's/ADDED/1/' "$HERE/cases/cached/answer.rs" > "$WORK/cases/cached/answer.rs"
    sed 's/ADDED/2/' "$HERE/cases/cached/answer.rs" > "$WORK/cases/cached2/answer.rs"
    # What `morloc compile` does when told nothing.
    local lto=off
    [[ -n "${MORLOC_TEST_STANDALONE_MUSL:-}" ]] && lto=thin
    build "$WORK/cases/user" "$WORK/prog" $lto & local a=$!
    build "$WORK/cases/cached" "$WORK/one" & local b=$!
    build "$WORK/cases/cached2" "$WORK/two" & local c=$!
    cp -r "$HERE/cases/user" "$WORK/made"
    (cd "$WORK/made" && "$MORLOC_REAL" make -X rust:lto=off -o main main.loc) > "$WORK/made.log" 2>&1 & local d=$!
    local built=0
    for job in $a $b $c $d; do wait $job || built=1; done
    [[ $built -eq 0 ]] || { bad "building the cases"; return; }
    local p="$WORK/prog"
    # Nothing beside the executable serves it.
    rm -rf "$WORK/cases"
    cd "$WORK"

    check own-children 0 '^"hi"$' "$p" runsAProgram hi
    check empty-environment 0 '^\[0,1,2\]$' env -i TMPDIR="$WORK/tmp.empty-environment" "$p" sizes 3
    check caught-panic 0 '^7$' "$p" caught 1
    check panic 1 'Rust code panicked: as asked' "$p" panics 1
    check exit-zero 1 'ended the process by calling exit' "$p" leaves 0
    check exit-three 1 'ended the process by calling exit' "$p" leaves 3
    check forked-exit 0 '^5$' "$p" forkedExit 5
    check forked-work 0 '^0$' "$p" forksAndGrows 1000000
    check segfault 139 'fatal signal 11 \(SIGSEGV\) while executing segfault' "$p" segfault 8
    if [[ -n "${MORLOC_TEST_STANDALONE_MUSL:-}" ]]; then
        traces thin "$p"
        linked thin "$p"
    fi
    check overflow 139 'fatal signal 11 \(SIGSEGV\) while executing overflow' "$p" overflow 0
    check shared-memory 0 '^3000000 2999999$' bash -c '"$0" sizes 3000000 | tr -d "[]\n" | tr , "\n" |
        awk "{n++; last = \$1} END {print n, last}"' "$p"
    # No file, a volume included, may pass 4 MB.
    check out-of-memory 1 'shared memory error: Failed to allocate' \
        bash -c 'trap "" XFSZ; ulimit -f 4096; exec "$0" sizes 3000000' "$p"

    # ALONE-13
    check other-installation 0 '^\[0,1,2\]$' env MORLOC_HOME=/nonexistent MORLOC_STATE=/nonexistent MORLOC_NO_SUCH_VARIABLE=1 "$p" sizes 3
    [[ -n "${MORLOC_TEST_STANDALONE_MUSL:-}" ]] && in_an_empty_root "$p"
    as_make_does "$p"

    # SOLO-12
    if unshare -rm true 2> /dev/null; then
        local hide='mount -t tmpfs none /proc; exec "$0" "$@"'
        check no-proc 1 'needs /proc' unshare -rm bash -c "$hide" "$p" sizes 3
        check no-proc-help 0 '^Usage:' unshare -rm bash -c "$hide" "$p" -h
    else
        echo "SKIP no-proc: this system lets no user hide /proc"
    fi
    check outputs 0 '^3$' "$p" several 3 --lines="$WORK/lines" --count
    [[ "$(cat "$WORK/lines")" == $'0\n1\n2' ]] && ok || bad "outputs: the file" "$(cat "$WORK/lines")"
    check child-options 2 'not options of this program' "$p" --mlc-internal x @ sizes 3
    check call-packet 2 'not options of this program' "$p" --call-packet x @
    check nexus-help 0 '^Usage: prog <nexus_options> @' "$p" -h @
    "$p" -h @ | grep -qiE 'mcp|target|morloc-nexus' && bad "nexus-help: offers what the program has not" "$("$p" -h @)" || ok
    check no-daemon 2 'unexpected argument' "$p" --daemon @
    check no-eval 2 'no such command' "$p" eval
    check mcp-config 2 'not options of this program' "$p" --mcp-config
    check mcp-tools 2 'not options of this program' "$p" --mcp-tools @
    check json-help 0 '"sizes"' "$p" --json-help
    check bad-tmpdir 1 "MORLOC_TMPDIR is '/nonexistent'" env MORLOC_TMPDIR=/nonexistent "$p" sizes 3

    # A long base: a socket's path has a limit of about 100 bytes.
    local long="$WORK/$(printf 'x%.0s' $(seq 100))"
    mkdir "$long"
    check long-tmpdir 0 '^3$' env TMPDIR="$long" "$p" several 3 --count --lines="$WORK/lines2"
    [[ -z "$(ls -A "$long")" ]] && ok || bad "long-tmpdir: left files"

    # A failed run leaves the file -o names as it was.
    echo kept > "$WORK/kept"
    check failed-output 1 'calling exit' "$p" -o "$WORK/kept" @ leaves 0
    check crashed-output 139 'SIGSEGV' "$p" -o "$WORK/kept" @ segfault 8
    [[ "$(cat "$WORK/kept")" == kept && -z "$(ls -A "$WORK" | grep '^\.kept')" ]] && ok || bad "failed-output: the file changed"

    # An interrupted run removes what it made, and its signal is its status.
    mkdir "$WORK/tmp.interrupted"
    TMPDIR="$WORK/tmp.interrupted" "$p" nap 30000 & local pid=$!
    for _ in $(seq 100); do [[ -n "$(ls -A "$WORK/tmp.interrupted")" ]] && break; sleep 0.05; done
    sleep 0.3
    kill -TERM $pid
    wait $pid
    local rc=$?
    [[ $rc -eq 143 && -z "$(ls -A "$WORK/tmp.interrupted")" ]] && ok || bad "interrupted: status $rc, left $(ls -A "$WORK/tmp.interrupted")"

    # Killed, it leaves its directory to the next run's sweep.
    mkdir "$WORK/tmp.killed"
    TMPDIR="$WORK/tmp.killed" "$p" nap 30000 & pid=$!
    for _ in $(seq 100); do [[ -n "$(ls -A "$WORK/tmp.killed")" ]] && break; sleep 0.05; done
    sleep 0.3
    kill -KILL $pid
    wait $pid 2>/dev/null
    [[ -n "$(ls -A "$WORK/tmp.killed")" ]] && ok || bad "killed: nothing was there to sweep"
    check killed 0 '^\[0\]$' "$p" sizes 1

    # SOLO-13
    export MORLOC_CACHE_BASE="$WORK/cache"
    check cached-one 0 '^11$' "$WORK/one" answer 10
    check cached-two 0 '^12$' "$WORK/two" answer 10
    check cached-again 0 '^11$' "$WORK/one" answer 10
    unset MORLOC_CACHE_BASE
}

# The checks of a link, for the settings that `cases` does not build with.
run_lto() {
    [[ -n "${MORLOC_TEST_STANDALONE_MUSL:-}" ]] || { echo "SKIP lto: only --static links the C library in"; return; }
    local lto
    for lto in off fat; do
        cp -r "$HERE/cases/user" "$WORK/user-$lto"
        build "$WORK/user-$lto" "$WORK/prog-$lto" $lto &
    done
    wait
    for lto in off fat; do
        [[ -x "$WORK/prog-$lto" ]] || { bad "linked: $lto was not built"; continue; }
        traces $lto "$WORK/prog-$lto"
        linked $lto "$WORK/prog-$lto"
    done
}

# ALONE-14: C code of a crate is built with musl's headers and nothing of this
# system's, and what cannot be built so is refused.
run_ccompiler() {
    [[ -n "${MORLOC_TEST_STANDALONE_MUSL:-}" ]] || { echo "SKIP ccompiler: only --static compiles C for musl"; return; }
    local kind f d="$WORK/ccrate"
    for kind in plain cpp zlib kernel ifunc; do
        mkdir -p "$d/$kind"
        cp -r "$HERE/cases/ccrate/." "$d/$kind"
        # A crate of its own in the shared build directory.
        for f in "$d/$kind"/{package.yaml,code.rs,part/Cargo.toml}; do
            sed "s/part/part_$kind/g" "$f" > "$f.new" && mv "$f.new" "$f"
        done
        mv "$d/$kind/part" "$d/$kind/part_$kind"
    done
    echo 'extern "C" long part_answer(long x) { return x; }' > "$d/cpp/part_cpp/part.cpp"
    printf '#include <zlib.h>\nlong part_answer(long x) { return x; }\n' > "$d/zlib/part_zlib/part.c"
    printf '#include <linux/futex.h>\nlong part_answer(long x) { return x; }\n' > "$d/kernel/part_kernel/part.c"
    cat > "$d/ifunc/part_ifunc/part.c" << 'END'
static long one(long x) { return x; }
static long (*pick(void))(long) { return one; }
long part_answer(long x) __attribute__((ifunc("pick")));
END
    for kind in plain cpp zlib kernel ifunc; do build "$d/$kind" "$WORK/cc-$kind" > "$WORK/cc-$kind.out" & done
    wait
    [[ -x "$WORK/cc-plain" ]] && check c-crate 0 '^2042$' "$WORK/cc-plain" answer 2 || bad "c-crate: not built" "$(tail -30 "$WORK/cc-plain.out")"
    local want
    while read -r kind want; do
        if [[ -e "$WORK/cc-$kind" ]]; then bad "c-refused: accepted the $kind crate"
        elif grep -qE "$want" "$WORK/cc-$kind.out"; then ok
        else bad "c-refused: the $kind crate, for another reason" "$(tail -30 "$WORK/cc-$kind.out")"
        fi
    done << 'END'
cpp morloc compile builds no C\+\+
zlib zlib\.h: No such file
kernel linux/futex\.h: No such file
ifunc functions chosen when a program is loaded
END
    # What build scripts do to learn what the C library has: link a program.
    local cc="$(grep -oE "CC_x86_64_unknown_linux_musl='[^']*'" "$WORK/cc-plain.log" | head -1 | cut -d"'" -f2)"
    printf '#include <stdio.h>\nint main(void) { puts("linked"); return 0; }\n' > "$WORK/links.c"
    printf 'int gnu_get_libc_version(void); int main(void) { return gnu_get_libc_version(); }\n' > "$WORK/absent.c"
    "$cc" "$WORK/links.c" -o "$WORK/links" > "$WORK/links.log" 2>&1 && check c-links 0 '^linked$' "$WORK/links" || bad "c-links: not linked" "$(cat "$WORK/links.log")"
    "$cc" "$WORK/absent.c" -o "$WORK/absent" > /dev/null 2>&1 && bad "c-links: finds what musl has not" || ok
    # A compiler for this system's C library, named as one for musl.
    cd "$d/plain"
    check c-other-library 1 'the headers of another C library' env CC_x86_64_unknown_linux_musl=gcc "$MORLOC_REAL" compile -o "$WORK/no" main.loc
    check c-no-compiler 1 'cannot build a static program' env CC_x86_64_unknown_linux_musl=/nonexistent "$MORLOC_REAL" compile -o "$WORK/no" main.loc
}

# Helpers that each call the one before twice, above one Python function.
deep_program() {
    printf 'module main (run)\nimport root-rust\nsource Py from "code.py" ("one")\none :: Int -> Int\n'
    printf 'f0 :: Int -> Int\nf0 x = one x\n'
    local i sum
    for i in $(seq 1 30); do
        sum="$(printf ' + x * %d' $(seq 1 12))"
        printf 'f%d :: Int -> Int\nf%d x = f%d (f%d x)%s\n' "$i" "$i" "$((i - 1))" "$((i - 1))" "$sum"
    done
    printf 'run :: Int -> Int\nrun x = f30 x\n'
}

# A refused program says each line of its `expect` file, says nothing that a
# line there begun with ! matches, writes nothing, and leaves an executable of
# an earlier build as it was.
run_refused() {
    cp -r "$HERE/cases" "$WORK/refusals"
    local d name out rc before said
    for d in "$WORK"/refusals/refused/*/; do
        name="$(basename "$d")"
        cd "$d"
        echo earlier > out
        before="$(ls -A)"
        out="$(timeout 60 "$MORLOC_REAL" compile -o out main.loc 2>&1)"
        rc=$?
        said=1
        while IFS= read -r line; do
            case "$line" in
                "! "*) grep -qE -- "${line#! }" <<< "$out" && { said=0; bad "refused $name: says ${line#! }" "$out"; } ;;
                *) grep -qE -- "$line" <<< "$out" || { said=0; bad "refused $name: no line matches $line" "$out"; } ;;
            esac
        done < expect
        if [[ $rc -eq 0 ]]; then bad "refused $name: accepted"
        elif [[ "$(cat out)" != earlier || "$(ls -A)" != "$before" ]]; then bad "refused $name: changed files" "$(ls -A)"
        elif [[ $said -eq 1 ]]; then ok
        fi
    done
    # A package whose setup built a library is refused where it is used.
    export MORLOC_STATE="$WORK/refusals/state"
    mkdir "$MORLOC_STATE"
    cp "$REAL_STATE/LAYOUT" "$MORLOC_STATE/"
    cd "$WORK/refusals/package"
    if "$MORLOC_REAL" library add golden github:golden > "$WORK/package.log" 2>&1 && "$MORLOC_REAL" install ./withlib >> "$WORK/package.log" 2>&1; then
        check package-library 1 "the package 'golden/withlib' has shared libraries built by its setup script: libthree.so" "$MORLOC_REAL" compile uses/main.loc
        check package-unused 1 "^'one' has no morloc" "$MORLOC_REAL" compile imports/main.loc
        # The package itself, from its installed copy and from its own tree.
        local installed
        installed="$(find "$MORLOC_STATE" -path '*golden/withlib/main.loc')"
        cd "$(dirname "$installed")"
        check package-itself 1 'has shared libraries built by its setup script: libthree.so' "$MORLOC_REAL" compile -o "$WORK/no" main.loc
        cd "$WORK/refusals/package/withlib"
        check package-tree 1 'has a setup script' "$MORLOC_REAL" compile -o "$WORK/no" main.loc
        cd "$WORK/refusals/package"
        "$MORLOC_REAL" compile imports/main.loc 2>&1 | grep -q withlib && bad "package-unused: names the package" || ok
    else
        bad "package: not installed" "$(cat "$WORK/package.log")"
    fi
    export MORLOC_STATE="$REAL_STATE"
    if build "$WORK/refusals/allocator" "$WORK/allocator" > "$WORK/allocator.out"; then bad "allocator: accepted"
    elif grep -q "sets the process's allocator" "$WORK/allocator.out"; then ok
    else bad "allocator: another error" "$(cat "$WORK/allocator.out")"
    fi
    mkdir "$WORK/refusals/plain"
    cd "$WORK/refusals/plain"
    cp ../refused/code.py .
    deep_program > deep.loc
    check deep 1 "^'one' has no morloc" "$MORLOC_REAL" compile -o deep deep.loc
    cp deep.loc tool
    check output-is-source 1 "would replace the program's source" "$MORLOC_REAL" compile tool
    cmp -s deep.loc tool && ok || bad "output-is-source: the source changed"
    cd "$WORK/refusals/chosen/user"
    check target 1 'accepted platforms are: x86_64-linux' "$MORLOC_REAL" compile --target arm64-darwin main.loc
    check output-directory 1 'its directory does not exist' "$MORLOC_REAL" compile -o none/out main.loc
    if build "$WORK/refusals/chosen/user" "$WORK/chosen"; then
        check chosen 0 '^"rust"$' "$WORK/chosen" which 1
        check chosen-deep 0 '^"rust"$' "$WORK/chosen" whichDeep 1
        check chosen-pure 0 '^\[1,2\]$' "$WORK/chosen" pure 1
    else
        bad "chosen: not built"
    fi
    cd "$WORK"
}

# Goldens that name no language but Rust and build a program, less those the
# golden harness skips and those in exclude.txt.
candidates() {
    local m d g
    find "$TS/golden" -name Makefile | sort | while read -r m; do
        d="$(dirname "$m")"
        g="${d#"$TS/golden/"}"
        [[ -e "$d/SKIP" ]] && continue
        grep -q "^$g:" "$HERE/exclude.txt" && continue
        grep -q 'morloc make' "$m" || continue
        grep -rqE --include='*.loc' --include='*.loc.in' \
            '^import +[a-zA-Z0-9.-]*-(py|cpp|r|c|futhark|jl)\b|[Ss]ource +(Py|Cpp|R|C|Futhark|Julia)\b' "$d" && continue
        echo "$g"
    done
}

# The Rust part of a golden that builds one program per language: its Makefile
# to the end of that part, and that part of what it expects.
rust_part() {
    awk '/^all:/ {inall = 1}
         /^clean:/ {inall = 0; past = 0}
         inall && /echo "---/ {past = 1}
         /nexus-(py|cpp|r)([^a-z]|$)/ {next}
         !past' "$1/Makefile" > "$1/Makefile.new" && mv "$1/Makefile.new" "$1/Makefile"
    awk '/^--- / {on = ($2 == "nexus-rust")} on' "$1/exp.txt" > "$1/exp.new" && mv "$1/exp.new" "$1/exp.txt"
    [[ -s "$1/exp.txt" ]] || echo "no Rust part" > "$1/exp.txt"
}
export -f rust_part

one_golden() {
    local g="$1" d="$WORK/test-suite/golden/$1"
    mkdir -p "$(dirname "$d")"
    cp -r "$TS/golden/$g" "$d"
    # A result that model/runtime/standalone.md gives and a run of several
    # processes does not.
    local other="$HERE/expected/${g##*/}.txt"
    [[ -e "$other" ]] && cp "$other" "$d/exp.txt"
    case "$g" in interop/multi-output-*) rust_part "$d" ;; esac
    cd "$d"
    local began=$SECONDS
    export STANDALONE_BUILT="$d/.built"
    PATH="$HERE/shim:$PATH" timeout 280 make --quiet > .make.log 2>&1 < /dev/null
    if [[ ! -s "$STANDALONE_BUILT" ]]; then
        echo "SKIP $g"
    elif diff exp.txt obs.txt > .diff 2>&1; then
        echo "PASS $g"
    else
        printf 'FAIL %s\n%s\n' "$g" "$({ cat .diff; tail -n 5 ./*.err; } 2>&1 | head -40 | cut -c1-300 | sed 's/^/    /')"
    fi
    echo "$((SECONDS - began))s $g" >> "$WORK/times"
    rm -rf "$d"
}
export -f one_golden

run_goldens() {
    mkdir -p "$WORK/test-suite/golden"
    ln -sfn "$TS/integration" "$TS/fixtures" "$TS/tools" "$WORK/test-suite/"
    local out
    out="$(printf '%s\n' "$@" | xargs -P "$JOBS" -I{} bash -c 'one_golden "$1"' _ {})"
    grep -vE '^(PASS|SKIP) ' <<< "$out"
    pass=$((pass + $(grep -c '^PASS ' <<< "$out")))
    fail=$((fail + $(grep -c '^FAIL ' <<< "$out")))
    echo "slowest: $(sort -rn "$WORK/times" | head -5 | tr '\n' ' ')"
    echo "goldens: $(grep -c '^PASS ' <<< "$out") matched, $(grep -c '^SKIP ' <<< "$out") build no standalone executable"
}

for w in ${what[@]+"${what[@]}"}; do
    case "$w" in
        cases) (run_cases; echo "$pass $fail" > "$WORK/counts"); read -r p f < "$WORK/counts"; pass=$((pass + p)) fail=$((fail + f)) ;;
        lto) (pass=0 fail=0; run_lto; echo "$pass $fail" > "$WORK/counts"); read -r p f < "$WORK/counts"; pass=$((pass + p)) fail=$((fail + f)) ;;
        ccompiler) (pass=0 fail=0; run_ccompiler; echo "$pass $fail" > "$WORK/counts"); read -r p f < "$WORK/counts"; pass=$((pass + p)) fail=$((fail + f)) ;;
        refused) (pass=0 fail=0; run_refused; echo "$pass $fail" > "$WORK/counts"); read -r p f < "$WORK/counts"; pass=$((pass + p)) fail=$((fail + f)) ;;
        goldens)
            gs="$(candidates)"
            before=$pass
            run_goldens $gs interop/multi-output-value interop/multi-output-stream
            # A selection that stopped selecting would pass silently.
            [[ $((pass - before)) -ge 60 ]] || bad "only $((pass - before)) goldens ran standalone" ;;
        *) run_goldens "$w" ;;
    esac
done
echo "standalone: $pass passed, $fail failed"
[[ $fail -eq 0 ]]
