#!/bin/bash
# AWFY Benchmark Suite: Native LLVM reference backend
#
# Runs all Are-We-Fast-Yet benchmarks on the native reference backend.
# Each benchmark has its own self-timing via clockNanos.
#
# Usage: ./tests/run_awfy.sh

set -euo pipefail
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$SCRIPT_DIR/.."

source "$SCRIPT_DIR/test_common.sh"
resolve_tulam_compiler "$PWD"

NATIVE_BIN="/tmp/tulam_native"
RESULTS_FILE="${TULAM_RESULTS_FILE:-}"
RUN_TIMEOUT="${RUN_TIMEOUT:-120}"

BOLD='\033[1m'
RED='\033[0;31m'
NC='\033[0m'

# AWFY benchmarks. Override for focused diagnosis without weakening the
# default full-suite gate, for example AWFY_BENCHMARKS=Mandelbrot.
BENCHMARKS="${AWFY_BENCHMARKS:-Sieve Queens Bounce Permute Storage Towers List Mandelbrot NBody}"
failures=0

if [ -n "$RESULTS_FILE" ]; then
    : > "$RESULTS_FILE"
fi

cleanup() {
    rm -f "$NATIVE_BIN" 2>/dev/null || true
}
trap cleanup EXIT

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

echo -e "${BOLD}=== AWFY Benchmark Suite: Native LLVM Reference ===${NC}"
echo "Floating-point contraction: off"
echo "Memory profile: balanced (default)"
echo ""

# --- Header ---
printf "${BOLD}%-14s %14s${NC}\n" "Benchmark" "Native LLVM"
printf "%-14s %14s\n" "──────────────" "──────────────"

for bench in $BENCHMARKS; do
    file="tests/awfy/AWFY_${bench}.tl"

    # --- Native ---
    set +e
    NAT_COMPILE=$(run_with_timeout "$RUN_TIMEOUT" "$TULAM_BIN" build "$file" \
        --backend native --entry main --output "$NATIVE_BIN" --color never \
        --fp-contract=off --memory-profile=balanced 2>&1)
    nat_compile_status=$?
    set -e
    nat_run_status=1
    if [ "$nat_compile_status" -eq 0 ] && [ -x "$NATIVE_BIN" ]; then
        set +e
        NAT_OUT=$(run_with_timeout "$RUN_TIMEOUT" "$NATIVE_BIN" 2>&1)
        nat_run_status=$?
        set -e
        nat_avg=$(echo "$NAT_OUT" | sed -n 's/.*average: \([0-9][0-9]*\)us.*/\1/p' | head -1)
        [ -z "$nat_avg" ] && nat_avg=0
    else
        NAT_OUT="$NAT_COMPILE"
        nat_avg=0
    fi
    nat_failed=0
    if [ "$nat_compile_status" -ne 0 ] || [ "$nat_run_status" -ne 0 ] \
       || [ "$nat_avg" -le 0 ] || echo "$NAT_OUT" | grep -q 'ERROR: verification failed'; then
        nat_failed=1
        failures=$((failures + 1))
    fi

    # --- Format times ---
    format_us() {
        local us=$1
        if [ "$us" -ge 1000000 ]; then
            awk "BEGIN { printf \"%.2f s\", $us / 1000000 }"
        elif [ "$us" -ge 1000 ]; then
            awk "BEGIN { printf \"%.1f ms\", $us / 1000 }"
        else
            echo "${us} us"
        fi
    }

    if [ "$nat_avg" -gt 0 ]; then
        nat_str=$(format_us "$nat_avg")
    else
        nat_str="FAILED"
    fi

    printf "%-14s %14s\n" "$bench" "$nat_str"
    if [ "$nat_failed" -eq 1 ]; then
        failure_excerpt=$(printf '%s\n' "$NAT_OUT" \
            | grep -E 'error\[|ERROR:|failed|timed out|signal|Segmentation fault' \
            | head -n 8 || true)
        if [ -z "$failure_excerpt" ]; then
            failure_excerpt=$(printf '%s\n' "$NAT_OUT" | tail -n 8)
        fi
        while IFS= read -r failure_line; do
            printf "  %s\n" "$failure_line"
        done <<< "$failure_excerpt"
    fi
    if [ -n "$RESULTS_FILE" ]; then
        status="pass"
        if [ "$nat_failed" -eq 1 ]; then
            status="fail"
        fi
        printf '{"suite":"awfy","benchmark":"%s","backend":"native","nativeUs":%s,"status":"%s"}\n' \
            "$bench" "$nat_avg" "$status" >> "$RESULTS_FILE"
    fi
done

echo ""
echo -e "${BOLD}Times are per-iteration averages${NC}, self-measured via clockNanos()."
echo "Native timings exclude compiler startup and loading overhead."

if [ "$failures" -ne 0 ]; then
    echo -e "${RED}AWFY failed: ${failures} native benchmark(s) were invalid.${NC}"
    exit 1
fi
