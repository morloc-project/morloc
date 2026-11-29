#!/usr/bin/env bash
# run-all.sh - Run all stress tests across language combinations
#
# Usage: ./run-all.sh [test...]
#   With no arguments, runs all tests. Pass test names to run a subset:
#   ./run-all.sh zombie concurrent
#
# The workload tests (zombie, concurrent, crash, valgrind) run one golden
# program per language combination. deep-recursion builds its own programs
# in every pool language and runs once, after the sweep, as does
# kept-connections, which builds the pool-kept-connections golden.

set -euo pipefail

# Milliseconds since the epoch. GNU date has %N; BSD date, which is what
# macOS ships, does not -- it emits a literal N that then poisons the
# arithmetic it feeds ("value too great for base") and, under errexit,
# takes the suite down before it runs anything. Probe once and fall back to
# python3, which these suites already require.
if [ "$(date +%N 2>/dev/null)" = "N" ]; then
    now_ms() { python3 -c 'import time; print(int(time.time() * 1000))'; }
else
    now_ms() { echo $(( $(date +%s%N) / 1000000 )); }  # portable: used only where the %N probe above passed
fi


SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
GOLDEN="$SCRIPT_DIR/../../../golden"

# Workloads: golden-test-dir + nexus calls
# Cases rather than associative arrays: macOS ships bash 3.2, which has none.
workload_dir() {
    case "$1" in
        cpp)    echo "$GOLDEN/cli/argument-form-1-c" ;;
        py)     echo "$GOLDEN/cli/argument-form-1-py" ;;
        r)      echo "$GOLDEN/cli/argument-form-1-r" ;;
        cpp-py) echo "$GOLDEN/interop/interop-3a-cp" ;;
        cpp-r)  echo "$GOLDEN/interop/interop-3a-rc" ;;
        py-r)   echo "$GOLDEN/interop/interop-3a-pr" ;;
        *)      echo "" ;;
    esac
}
workload_call() {
    case "$1" in
        cpp|py|r)             echo "foo 2" ;;
        cpp-py|cpp-r|py-r)    echo "foo '[1,2,3]'" ;;
        *)                    echo "" ;;
    esac
}

# crash-recovery kills a pool mid-call, so its calls must still be running
# once every pool has started; these sleep in each pool of the combination.
crash_call() {
    case "$1" in
        cpp)    echo "napC 30" ;;
        py)     echo "napP 30" ;;
        r)      echo "napR 30" ;;
        cpp-py) echo "napCP 30" ;;
        cpp-r)  echo "napCR 30" ;;
        py-r)   echo "napPR 30" ;;
        *)      echo "" ;;
    esac
}

WORKLOAD_ORDER=(cpp py r cpp-py cpp-r py-r)

# Restrict the language combinations swept, e.g.
# `MORLOC_TEST_STRESS_WORKLOADS="cpp py-r" ./run-all.sh`. The full sweep runs six
# combinations through every test and takes minutes, which is more than a
# per-push gate can afford; a caller that only needs one single-language and
# one cross-language combination can say so. Unset means all six.
if [[ -n "${MORLOC_TEST_STRESS_WORKLOADS:-}" ]]; then
    read -r -a WORKLOAD_ORDER <<< "$MORLOC_TEST_STRESS_WORKLOADS"
    for w in ${WORKLOAD_ORDER[@]+"${WORKLOAD_ORDER[@]}"}; do
        if [[ -z "$(workload_dir "$w")" ]]; then
            echo "unknown workload: $w (known: cpp py r cpp-py cpp-r py-r)" >&2
            exit 2
        fi
    done
fi

PASSED=0
FAILED=0
SKIPPED=0
FAILURES=()

# Colors (disabled if stdout is not a terminal)
if [[ -t 1 ]]; then
    GREEN=$'\033[32m' RED=$'\033[31m' YELLOW=$'\033[33m' BOLD=$'\033[1m' RESET=$'\033[0m'
else
    GREEN='' RED='' YELLOW='' BOLD='' RESET=''
fi

run_test() {
    local test_script="$1"
    local test_name="$2"
    local workload="$3"
    local dir="${4:-$(workload_dir "$workload")}"
    local call="${5:-$(workload_call "$workload")}"

    printf "%-20s %-8s ... " "$test_name" "[$workload]"

    local output start_time elapsed
    start_time=$(now_ms)
    if output=$("$SCRIPT_DIR/$test_script" "$dir" "$call" 2>&1); then
        elapsed=$(( $(now_ms) - start_time ))
        if (( elapsed >= 1000 )); then
            printf "%sPASS%s (%d.%01ds)\n" "$GREEN" "$RESET" "$((elapsed/1000))" "$(( (elapsed%1000) / 100 ))"
        else
            echo "${GREEN}PASS${RESET} (${elapsed}ms)"
        fi
        PASSED=$((PASSED + 1))
    else
        elapsed=$(( $(now_ms) - start_time ))
        local last_line
        last_line=$(echo "$output" | tail -1)
        if [[ "$last_line" == SKIP* ]]; then
            echo "${YELLOW}SKIP${RESET}"
            SKIPPED=$((SKIPPED + 1))
        else
            echo "${RED}FAIL${RESET}"
            FAILED=$((FAILED + 1))
            FAILURES+=("$test_name [$workload]")
            # Print last 5 lines of output for context
            echo "$output" | tail -5 | sed 's/^/    /'
        fi
    fi
}

# Run a self-contained suite once. It prints its own per-case lines, which
# are shown indented; its exit status is the verdict.
run_suite() {
    local test_script="$1"
    local test_name="$2"

    printf "%-20s %-8s\n" "$test_name" "[all]"

    local output start_time elapsed rc
    start_time=$(now_ms)
    output=$("$SCRIPT_DIR/$test_script" 2>&1); rc=$?
    elapsed=$(( $(now_ms) - start_time ))
    echo "$output" | sed 's/^/    /'
    printf "%-20s %-8s ... " "$test_name" "[all]"
    if [[ $rc -eq 0 ]]; then
        printf "%sPASS%s (%d.%01ds)\n" "$GREEN" "$RESET" "$((elapsed/1000))" "$(( (elapsed%1000) / 100 ))"
        PASSED=$((PASSED + 1))
    elif [[ "$(echo "$output" | tail -1)" == SKIP* ]]; then
        echo "${YELLOW}SKIP${RESET}"
        SKIPPED=$((SKIPPED + 1))
    else
        echo "${RED}FAIL${RESET}"
        FAILED=$((FAILED + 1))
        FAILURES+=("$test_name [all]")
    fi
}

# Determine which tests to run
SELECTED=("$@")
should_run() {
    if [ ${#SELECTED[@]} -eq 0 ]; then return 0; fi
    for s in ${SELECTED[@]+"${SELECTED[@]}"}; do
        if [[ "$1" == *"$s"* ]]; then return 0; fi
    done
    return 1
}

STDERR_LOG="$SCRIPT_DIR/stress-test.log"
> "$STDERR_LOG"

echo "=== Morloc Stress Test Suite ==="
echo "Stderr log: $STDERR_LOG"
echo ""

for workload in ${WORKLOAD_ORDER[@]+"${WORKLOAD_ORDER[@]}"}; do
    if should_run "zombie"; then
        run_test "zombie-stress.sh" "zombie" "$workload"
    fi
    if should_run "concurrent"; then
        run_test "concurrent-stress.sh" "concurrent" "$workload"
    fi
    if should_run "crash"; then
        run_test "crash-recovery.sh" "crash-recovery" "$workload" \
            "$SCRIPT_DIR/crash-workload" "$(crash_call "$workload")"
    fi
    if should_run "valgrind"; then
        run_test "valgrind-check.sh" "valgrind" "$workload"
    fi
done

if should_run "deep"; then
    run_suite "deep-recursion.sh" "deep-recursion"
fi

if should_run "kept"; then
    run_suite "kept-connections.sh" "kept-connections"
fi

echo ""
echo "=== Results ==="
echo "${GREEN}Passed: $PASSED${RESET}, ${RED}Failed: $FAILED${RESET}, ${YELLOW}Skipped: $SKIPPED${RESET}"

if [ -s "$STDERR_LOG" ]; then
    echo "Nexus stderr logged to: $STDERR_LOG"
fi

if (( FAILED > 0 )); then
    echo ""
    echo "${RED}Failures:${RESET}"
    for f in ${FAILURES[@]+"${FAILURES[@]}"}; do
        echo "  ${RED}-${RESET} $f"
    done
    exit 1
fi
echo "${GREEN}${BOLD}ALL PASSED${RESET}"
