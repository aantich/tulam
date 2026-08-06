#!/bin/bash
# Native reference-backend test runner for tulam.
# Compiles once with LLVM and runs all tests in a single execution.
#
# Usage: ./tests/run_native.sh [test_file.tl]

set -euo pipefail

RUN_TIMEOUT="${RUN_TIMEOUT:-30}"
COMPILE_TIMEOUT="${COMPILE_TIMEOUT:-60}"

# cd to project root regardless of where script is invoked from
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$SCRIPT_DIR/.."

source "$SCRIPT_DIR/test_common.sh"
resolve_tulam_compiler "$PWD"

TEST_FILE="${1:-tests/programs/BCTest_Core.tl}"
NATIVE_BIN="${TULAM_NATIVE_BIN:-/tmp/tulam_native}"
RESULTS_FILE="${TULAM_RESULTS_FILE:-}"
EXPECTED_PASS="${EXPECTED_PASS:-}"
if [ -z "$EXPECTED_PASS" ] && [ "$TEST_FILE" = "tests/programs/BCTest_Core.tl" ]; then
    EXPECTED_PASS=120
fi

BOLD='\033[1m'
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
NC='\033[0m'

run_with_timeout() {
    local secs="$1"
    shift
    if command -v timeout >/dev/null 2>&1; then
        timeout "${secs}s" "$@"
    elif command -v gtimeout >/dev/null 2>&1; then
        gtimeout "${secs}s" "$@"
    else
        "$@"
    fi
}

print_failure_excerpt() {
    local label="$1"
    local text="$2"
    echo -e "${RED}${label}${NC}"
    local excerpt
    excerpt=$(printf '%s\n' "$text" \
      | grep -E 'error\[TLC-|Compile error:|Runtime error:|error:|Error:|Monomorphization failed|unresolved implicit dispatch|Type error:|type error\(s\)|command not found' \
      | head -20 || true)
    if [ -n "$excerpt" ]; then
        printf '%s\n' "$excerpt"
    else
        printf '%s\n' "$text" | tail -20
    fi
}

has_fatal_diagnostics() {
    echo "$1" | grep -Eq 'Compile error:|Runtime error:|Monomorphization failed|unresolved implicit dispatch|type error\(s\).*Halting|halting before (type checking|CLM generation)'
}

echo -e "${BOLD}=== Native Reference Test Runner ===${NC}"
echo -e "Test file: $TEST_FILE"
echo -e "Timeouts: compile ${COMPILE_TIMEOUT}s, run ${RUN_TIMEOUT}s"
echo ""

# ─── Native Reference Backend ───
echo -e "${BOLD}--- Native (LLVM) ---${NC}"
echo "Building native entry run_all ..."
NAT_RUN_STATUS=0
set +e
NAT_OUT=$(run_with_timeout "$COMPILE_TIMEOUT" "$TULAM_BIN" build "$TEST_FILE" \
    --backend native --entry run_all --output "$NATIVE_BIN" --color never 2>&1)
NAT_STATUS=$?
set -e
NAT_CLEAN=$(echo "$NAT_OUT" | sed $'s/\x1b\[[0-9;]*m//g')

if [ "$NAT_STATUS" -eq 124 ]; then
    echo -e "${RED}TIMEOUT after ${COMPILE_TIMEOUT}s during native compilation${NC}"
    print_failure_excerpt "Last native diagnostics:" "$NAT_CLEAN"
    NAT_PASS=0
    NAT_FAIL=0
    NAT_DIAG_FAIL=1
elif [ "$NAT_STATUS" -eq 0 ] && [ -x "$NATIVE_BIN" ]; then
    NAT_DIAG_FAIL=0
    set +e
    NAT_RUN=$(run_with_timeout "$RUN_TIMEOUT" "$NATIVE_BIN" 2>&1)
    NAT_RUN_STATUS=$?
    set -e
    if [ "$NAT_RUN_STATUS" -eq 124 ]; then
        echo -e "${RED}TIMEOUT after ${RUN_TIMEOUT}s while running native binary${NC}"
        print_failure_excerpt "Last native runtime diagnostics:" "$NAT_RUN"
        NAT_PASS=0
        NAT_FAIL=0
        NAT_DIAG_FAIL=1
    else
        NAT_RESULTS=$(echo "$NAT_RUN" | grep -E '^\s+(PASS|FAIL):' || true)
        echo "$NAT_RESULTS"
        NAT_PASS=$(echo "$NAT_RESULTS" | grep -c 'PASS:' || true)
        NAT_FAIL=$(echo "$NAT_RESULTS" | grep -c 'FAIL:' || true)
        if has_fatal_diagnostics "$NAT_CLEAN" || has_fatal_diagnostics "$NAT_RUN"; then
            NAT_DIAG_FAIL=1
        fi
        echo ""
        echo -e "Native:   ${GREEN}$NAT_PASS PASS${NC}, ${RED}$NAT_FAIL FAIL${NC}"
    fi
else
    print_failure_excerpt "Native compilation failed:" "$NAT_CLEAN"
    NAT_PASS=0
    NAT_FAIL=0
    NAT_DIAG_FAIL=1
fi

# ─── Summary ───
echo ""
echo -e "${BOLD}=== Summary ===${NC}"
printf "%-15s ${GREEN}%10s PASS${NC} ${RED}%10s FAIL${NC}\n" "Native LLVM" "$NAT_PASS" "$NAT_FAIL"

if [ -n "$RESULTS_FILE" ]; then
    status="pass"
    if [ "$NAT_STATUS" -ne 0 ] || [ "$NAT_RUN_STATUS" -ne 0 ] \
       || [ "$NAT_PASS" -eq 0 ] || [ "$NAT_FAIL" -ne 0 ]; then
        status="fail"
    fi
    printf '{"suite":"native-reference","file":"%s","backend":"native","pass":%s,"fail":%s,"status":"%s"}\n' \
        "$TEST_FILE" "$NAT_PASS" "$NAT_FAIL" "$status" > "$RESULTS_FILE"
fi

# Cleanup
rm -f "$NATIVE_BIN" 2>/dev/null

if [ "$NAT_STATUS" -ne 0 ] || [ "$NAT_RUN_STATUS" -ne 0 ] \
   || [ "$NAT_PASS" -eq 0 ] || [ "$NAT_FAIL" -ne 0 ] \
   || { [ -n "$EXPECTED_PASS" ] && [ "$NAT_PASS" -ne "$EXPECTED_PASS" ]; } \
   || [ "$NAT_DIAG_FAIL" -ne 0 ]; then
    echo -e "${RED}Native reference suite failed.${NC}"
    exit 1
fi
