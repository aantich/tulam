#!/bin/bash
# AWFY Benchmark Suite: Bytecode VM vs Native LLVM
#
# Runs all Are-We-Fast-Yet benchmarks on both backends and produces
# a comparison table. Each benchmark has its own self-timing via clockNanos.
#
# Usage: ./tests/run_awfy.sh

set -euo pipefail
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$SCRIPT_DIR/.."

TULAM="stack exec tulam --"
NATIVE_BIN="/tmp/tulam_native"
RESULTS_FILE="${TULAM_RESULTS_FILE:-}"
RUN_TIMEOUT="${RUN_TIMEOUT:-120}"

BOLD='\033[1m'
RED='\033[0;31m'
GREEN='\033[0;32m'
CYAN='\033[0;36m'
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

echo -e "${BOLD}=== AWFY Benchmark Suite: Bytecode VM vs Native LLVM ===${NC}"
echo ""

# --- Header ---
printf "${BOLD}%-14s %14s %14s %10s${NC}\n" "Benchmark" "Bytecode VM" "Native LLVM" "Speedup"
printf "%-14s %14s %14s %10s\n" "──────────────" "──────────────" "──────────────" "──────────"

for bench in $BENCHMARKS; do
    file="tests/awfy/AWFY_${bench}.tl"

    # --- Bytecode ---
    set +e
    BC_OUT=$(printf ':load %s\n:bc run main\n:quit\n' "$file" | run_with_timeout "$RUN_TIMEOUT" stack exec tulam -- 2>&1)
    bc_status=$?
    set -e
    bc_avg=$(echo "$BC_OUT" | sed -n 's/.*average: \([0-9][0-9]*\)us.*/\1/p' | head -1)
    [ -z "$bc_avg" ] && bc_avg=0
    if [ "$bc_status" -ne 0 ] || [ "$bc_avg" -le 0 ] || echo "$BC_OUT" | grep -q 'ERROR: verification failed'; then
        failures=$((failures + 1))
    fi

    # --- Native ---
    set +e
    NAT_COMPILE=$(printf ':load %s\n:compile native main\n:quit\n' "$file" | run_with_timeout "$RUN_TIMEOUT" stack exec tulam -- 2>&1)
    nat_compile_status=$?
    set -e
    nat_run_status=1
    if echo "$NAT_COMPILE" | grep -q 'Compiled:'; then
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
    if [ "$nat_compile_status" -ne 0 ] || [ "$nat_run_status" -ne 0 ] \
       || [ "$nat_avg" -le 0 ] || echo "$NAT_OUT" | grep -q 'ERROR: verification failed'; then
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

    if [ "$bc_avg" -gt 0 ]; then
        bc_str=$(format_us "$bc_avg")
    else
        bc_str="FAILED"
    fi
    if [ "$nat_avg" -gt 0 ]; then
        nat_str=$(format_us "$nat_avg")
    else
        nat_str="FAILED"
    fi

    # --- Speedup ---
    if [ "$nat_avg" -gt 0 ]; then
        speedup=$(awk "BEGIN { printf \"%.0fx\", $bc_avg / $nat_avg }")
        color="$GREEN"
    else
        speedup="--"
        color="$RED"
    fi

    printf "%-14s %14s %14s ${color}%10s${NC}\n" "$bench" "$bc_str" "$nat_str" "$speedup"
    if [ -n "$RESULTS_FILE" ]; then
        status="pass"
        if [ "$bc_status" -ne 0 ] || [ "$bc_avg" -le 0 ] \
           || [ "$nat_compile_status" -ne 0 ] || [ "$nat_run_status" -ne 0 ] \
           || [ "$nat_avg" -le 0 ] \
           || echo "$BC_OUT" | grep -q 'ERROR: verification failed' \
           || echo "$NAT_OUT" | grep -q 'ERROR: verification failed'; then
            status="fail"
        fi
        printf '{"suite":"awfy","benchmark":"%s","bytecodeUs":%s,"nativeUs":%s,"status":"%s"}\n' \
            "$bench" "$bc_avg" "$nat_avg" "$status" >> "$RESULTS_FILE"
    fi
done

echo ""
echo -e "${BOLD}Times are per-iteration averages${NC}, self-measured via clockNanos()."
echo "Both backends exclude startup/loading overhead."

if [ "$failures" -ne 0 ]; then
    echo -e "${RED}AWFY failed: ${failures} backend row(s) were invalid.${NC}"
    exit 1
fi
