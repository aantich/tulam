#!/bin/bash
# =============================================================================
# AWFY Benchmark Runner for tulam
# =============================================================================
# Runs Are We Fast Yet benchmarks across multiple backends and presents
# results in a formatted comparison table.
#
# Usage:
#   ./benchmarks/awfy/run_benchmarks.sh [--backends=cpp,native-balanced] [--iters=N] [--samples=N]
#
# Backends:
#   cpp     — C++ reference implementation
#   hs      — Haskell (GHC -O2 compiled) reference implementation
#   js      — JavaScript (Node.js) reference implementation
#   ghci    — Haskell (runghc interpreted), available only when requested
#   native             — tulam LLVM native compilation (balanced alias)
#   native-balanced    — tulam LLVM native with the default balanced profile
#   native-throughput  — tulam LLVM native with the throughput profile
#
# Adding new backends:
#   1. Add a run_<backend>() function
#   2. It must output "Total Runtime: NNNus" on stdout for the harness to parse
#   3. Add the backend name to DEFAULT_BACKENDS
# =============================================================================

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"
AWFY_DIR="$PROJECT_ROOT/tests/awfy"
REF_JS="$SCRIPT_DIR/reference/js"
REF_CPP="$SCRIPT_DIR/reference/cpp"
REF_HS="$SCRIPT_DIR/reference/haskell"
CPP_HARNESS="${TMPDIR:-/tmp}/tulam_awfy_cpp_harness.$$"
ITERS=1000
SAMPLES=5

BENCHMARKS=(List Queens Permute Sieve Towers NBody Bounce Storage Mandelbrot)
DEFAULT_BACKENDS="cpp,native"

# Inner iterations for JS/C++ reference implementations.
# For most benchmarks: 1 (match tulam's single-call-per-measurement).
# For NBody and Mandelbrot: these are PROBLEM SIZE parameters, not repeat counts.
# The tulam versions have these baked in (NBody=250000 steps, Mandelbrot=500 grid).
get_inner_iters() {
  case $1 in
    NBody)      echo 250000 ;;
    Mandelbrot) echo 500 ;;
    *)          echo 1 ;;
  esac
}

# Per-benchmark iteration count.
# NBody and Mandelbrot are heavy (250000 sim steps / 500x500 grid),
# so use fewer iterations. All backends use the same count for fairness.
get_iters() {
  local bench=$1
  case $bench in
    NBody)      echo 3 ;;
    Mandelbrot) echo 3 ;;
    Storage)    echo 100 ;;
    *)          echo $ITERS ;;
  esac
}

# Parse arguments
BACKENDS="$DEFAULT_BACKENDS"
for arg in "$@"; do
  case $arg in
    --backends=*) BACKENDS="${arg#*=}" ;;
    --iters=*)    ITERS="${arg#*=}" ;;
    --samples=*)  SAMPLES="${arg#*=}" ;;
    --help)
      echo "Usage: $0 [--backends=cpp,native-balanced] [--iters=N] [--samples=ODD]"
      echo "Haskell and JavaScript references remain available via --backends."
      echo "The ghci reference runner is available only when named explicitly."
      exit 0 ;;
  esac
done

if ! [[ "$SAMPLES" =~ ^[1-9][0-9]*$ ]] || [ $((SAMPLES % 2)) -ne 1 ]; then
  echo "ERROR: --samples must be a positive odd integer."
  exit 2
fi

IFS=',' read -ra BACKEND_LIST <<< "$BACKENDS"

for backend in "${BACKEND_LIST[@]}"; do
  if [ "$backend" = "native" ] || [ "$backend" = "native-balanced" ] \
      || [ "$backend" = "native-throughput" ]; then
    source "$PROJECT_ROOT/tests/test_common.sh"
    resolve_tulam_compiler "$PROJECT_ROOT"
    break
  fi
done

# =============================================================================
# Backend runners
# Each returns the average runtime in microseconds via stdout
# =============================================================================

run_cpp() {
  local bench=$1
  local iters=$2
  local inner=$(get_inner_iters "$bench")
  local harness="$CPP_HARNESS"
  if [ ! -x "$harness" ]; then
    echo "SKIP"
    return
  fi
  local output
  if ! output=$("$harness" "$bench" "$iters" "$inner" 2>&1); then
    echo "ERR"
    return
  fi
  if echo "$output" | grep -Eqi 'ERROR:|verification failed|incorrect result|benchmark failed'; then
    echo "ERR"
    return
  fi
  local total
  total=$(echo "$output" | grep "^Total Runtime:" | head -1 | sed 's/[^0-9]//g')
  if [ -n "$total" ] && [ "$total" -gt 0 ] 2>/dev/null; then
    awk -v total="$total" -v iterations="$iters" \
      'BEGIN { printf "%.3f", total / iterations }'
  else
    echo "ERR"
  fi
}

run_js() {
  local bench=$1
  local iters=$2
  if ! command -v node &> /dev/null; then
    echo "SKIP"
    return
  fi
  local output
  local inner=$(get_inner_iters "$bench")
  if ! output=$(cd "$REF_JS" && node harness.js "$bench" "$iters" "$inner" 2>&1); then
    echo "ERR"
    return
  fi
  if echo "$output" | grep -Eqi 'ERROR:|verification failed|incorrect result|benchmark failed'; then
    echo "ERR"
    return
  fi
  local total
  total=$(echo "$output" | grep "^Total Runtime:" | head -1 | sed 's/[^0-9]//g')
  if [ -n "$total" ] && [ "$total" -gt 0 ] 2>/dev/null; then
    awk -v total="$total" -v iterations="$iters" \
      'BEGIN { printf "%.3f", total / iterations }'
  else
    echo "ERR"
  fi
}

run_hs() {
  local bench=$1
  local iters=$2
  local inner=$(get_inner_iters "$bench")
  local binary="/tmp/awfy_hs_${bench}"
  local src="$REF_HS/${bench}.hs"
  if [ ! -f "$src" ]; then
    echo "SKIP"
    return
  fi
  if ! command -v ghc &> /dev/null; then
    echo "SKIP"
    return
  fi
  # Compile if needed (recompile if source is newer)
  if [ ! -x "$binary" ] || [ "$src" -nt "$binary" ]; then
    ghc -O2 -no-keep-hi-files -no-keep-o-files -o "$binary" "$src" > /dev/null 2>&1
    if [ $? -ne 0 ]; then
      echo "ERR"
      return
    fi
  fi
  local output
  if ! output=$("$binary" "$iters" "$inner" 2>&1); then
    echo "ERR"
    return
  fi
  if echo "$output" | grep -Eqi 'ERROR:|verification failed|incorrect result|benchmark failed'; then
    echo "ERR"
    return
  fi
  local total
  total=$(echo "$output" | grep "^Total Runtime:" | head -1 | sed 's/[^0-9]//g')
  if [ -n "$total" ] && [ "$total" -gt 0 ] 2>/dev/null; then
    awk -v total="$total" -v iterations="$iters" \
      'BEGIN { printf "%.3f", total / iterations }'
  else
    echo "ERR"
  fi
}

run_ghci() {
  local bench=$1
  local iters=$2
  local inner=$(get_inner_iters "$bench")
  local src="$REF_HS/${bench}.hs"
  if [ ! -f "$src" ]; then
    echo "SKIP"
    return
  fi
  if ! command -v runghc &> /dev/null; then
    echo "SKIP"
    return
  fi
  local output
  if ! output=$(runghc "$src" "$iters" "$inner" 2>&1); then
    echo "ERR"
    return
  fi
  if echo "$output" | grep -Eqi 'ERROR:|verification failed|incorrect result|benchmark failed'; then
    echo "ERR"
    return
  fi
  local total
  total=$(echo "$output" | grep "^Total Runtime:" | head -1 | sed 's/[^0-9]//g')
  if [ -n "$total" ] && [ "$total" -gt 0 ] 2>/dev/null; then
    awk -v total="$total" -v iterations="$iters" \
      'BEGIN { printf "%.3f", total / iterations }'
  else
    echo "ERR"
  fi
}

run_native_profile() {
  local bench=$1
  local iters=$2
  local profile=$3
  local tlfile="$AWFY_DIR/AWFY_${bench}.tl"
  local binary="/tmp/tulam_awfy_${profile}_${bench}"
  if [ ! -f "$tlfile" ]; then
    echo "SKIP"
    return
  fi
  local rebuild=0
  if [ ! -x "$binary" ] || [ "$tlfile" -nt "$binary" ] \
      || [ "$TULAM_BIN" -nt "$binary" ]; then
    rebuild=1
  elif [ -n "$(find "$PROJECT_ROOT/lib" "$PROJECT_ROOT/runtime/LLVM" \
      -type f \( -name '*.tl' -o -name '*.cpp' -o -name '*.hpp' \) \
      -newer "$binary" -print -quit)" ]; then
    rebuild=1
  fi
  if [ "$rebuild" -eq 1 ]; then
    if ! (cd "$PROJECT_ROOT" && "$TULAM_BIN" build "$tlfile" \
        --backend native --entry main --output "$binary" --color never \
        --fp-contract=off --memory-profile="$profile") \
        > /dev/null 2>&1 || [ ! -x "$binary" ]; then
      echo "ERR"
      return
    fi
  fi
  local output
  if ! output=$("$binary" 2>&1); then
    echo "ERR"
    return
  fi
  if echo "$output" | grep -Eqi 'ERROR:|verification failed|incorrect result|benchmark failed'; then
    echo "ERR"
    return
  fi
  local reported_iters average
  reported_iters=$(echo "$output" | sed -n \
    "s/^${bench}: iterations=\([0-9][0-9]*\) average: [0-9][0-9]*us.*/\1/p" | head -1)
  average=$(echo "$output" | sed -n \
    "s/^${bench}: iterations=[0-9][0-9]* average: \([0-9][0-9]*\)us.*/\1/p" | head -1)
  if [ "$reported_iters" = "$iters" ] && [ -n "$average" ] \
     && [ "$average" -gt 0 ] 2>/dev/null; then
    echo "$average"
  else
    echo "ERR"
  fi
}

run_backend() {
  local backend=$1
  local bench=$2
  local iters=$3
  case "$backend" in
    native|native-balanced) run_native_profile "$bench" "$iters" balanced ;;
    native-throughput) run_native_profile "$bench" "$iters" throughput ;;
    cpp) run_cpp "$bench" "$iters" ;;
    hs) run_hs "$bench" "$iters" ;;
    js) run_js "$bench" "$iters" ;;
    ghci) run_ghci "$bench" "$iters" ;;
    *) echo "ERR" ;;
  esac
}

# Run one full benchmark invocation as a process/JIT warm-up, then report the
# median of independent self-timed samples. Native compilation is cached above
# and is never included in a sample.
run_sampled() {
  local backend=$1
  local bench=$2
  local iters=$3
  local warmup
  warmup=$(run_backend "$backend" "$bench" "$iters")
  if [ "$warmup" = "ERR" ] || [ "$warmup" = "SKIP" ]; then
    echo "$warmup"
    return
  fi
  if ! awk -v value="$warmup" \
      'BEGIN { exit !(value ~ /^[0-9]+([.][0-9]+)?$/ && value > 0) }'; then
    echo "ERR"
    return
  fi

  local values=()
  local sample value
  for ((sample = 0; sample < SAMPLES; sample++)); do
    value=$(run_backend "$backend" "$bench" "$iters")
    if [ "$value" = "ERR" ] || [ "$value" = "SKIP" ]; then
      echo "$value"
      return
    fi
    if ! awk -v result="$value" \
        'BEGIN { exit !(result ~ /^[0-9]+([.][0-9]+)?$/ && result > 0) }'; then
      echo "ERR"
      return
    fi
    values+=("$value")
  done

  printf '%s\n' "${values[@]}" | sort -n | sed -n "$((SAMPLES / 2 + 1))p"
}

# =============================================================================
# Table formatting
# =============================================================================

# Column widths
COL_BENCH=14
COL_RESULT=18

pad_right() {
  printf "%-${1}s" "$2"
}

pad_left() {
  printf "%${1}s" "$2"
}

format_us() {
  local us=$1
  if [ "$us" = "SKIP" ] || [ "$us" = "ERR" ]; then
    echo "$us"
    return
  fi
  awk -v value="$us" 'BEGIN {
    if (value >= 1000000) printf "%.1fs", value / 1000000
    else if (value >= 1000) printf "%.1fms", value / 1000
    else if (value < 10) printf "%.3fus", value
    else printf "%.1fus", value
  }'
}

contains_backend() {
  local needle=$1
  for b in "${BACKEND_LIST[@]}"; do [ "$b" = "$needle" ] && return 0; done
  return 1
}

# =============================================================================
# Main
# =============================================================================

echo ""
echo "===== AWFY Benchmark Suite ====="
echo "Iterations: $ITERS small / 100 Storage / 3 heavy per benchmark"
echo "Sampling:   1 warm-up + median of $SAMPLES runs"
echo "Backends:   ${BACKEND_LIST[*]}"
if contains_backend "native" || contains_backend "native-balanced" \
    || contains_backend "native-throughput"; then
  echo "Tulam FP:  contraction off"
fi
echo ""

if { contains_backend "native" || contains_backend "native-balanced" \
    || contains_backend "native-throughput"; } && [ "$ITERS" -ne 1000 ]; then
  echo "ERROR: --iters cannot change native Tulam's self-timed iteration count."
  echo "Use the canonical 1000 small iterations (100 Storage; 3 heavy), or omit native."
  exit 2
fi

# Build the C++ reference from source for this run. The repository also carries
# a convenience binary, but reusing it would make results depend on when and
# where that executable happened to be built.
for b in "${BACKEND_LIST[@]}"; do
  if [ "$b" = "cpp" ]; then
    echo "Building C++ harness..."
    (cd "$REF_CPP" && clang++ -std=c++17 -O3 -flto -march=native -ffp-contract=off \
      src/harness.cpp src/deltablue.cpp src/memory/object_tracker.cpp src/richards.cpp \
      -o "$CPP_HARNESS" 2>&1) || echo "C++ build failed"
  fi
done

# Results file for ratio computation
RESULTS_FILE=$(mktemp /tmp/awfy_results.XXXXXX)
trap "rm -f $RESULTS_FILE $CPP_HARNESS /tmp/tulam_awfy_*" EXIT

# Comparison ratio columns: tulam backend / reference backend
# Only shown when both sides are present in BACKEND_LIST
RATIO_PAIRS=()
RATIO_LABELS=()
if contains_backend "native" && contains_backend "cpp"; then
  RATIO_PAIRS+=("native:cpp"); RATIO_LABELS+=("nat/cpp")
fi
if contains_backend "native-balanced" && contains_backend "cpp"; then
  RATIO_PAIRS+=("native-balanced:cpp"); RATIO_LABELS+=("bal/cpp")
fi
if contains_backend "native-throughput" && contains_backend "cpp"; then
  RATIO_PAIRS+=("native-throughput:cpp"); RATIO_LABELS+=("thr/cpp")
fi
if contains_backend "native" && contains_backend "hs"; then
  RATIO_PAIRS+=("native:hs"); RATIO_LABELS+=("nat/hs")
fi
if contains_backend "native" && contains_backend "js"; then
  RATIO_PAIRS+=("native:js"); RATIO_LABELS+=("nat/js")
fi
COL_RATIO=10

# Helper: compute ratio string "N.Mx" from two microsecond values
format_ratio() {
  local num=$1
  local den=$2
  if [ "$num" = "SKIP" ] || [ "$num" = "ERR" ] || \
     [ "$den" = "SKIP" ] || [ "$den" = "ERR" ]; then
    echo "-"
    return
  fi
  if ! awk -v value="$den" \
      'BEGIN { exit !(value ~ /^[0-9]+([.][0-9]+)?$/ && value > 0) }'; then
    echo "-"
    return
  fi
  awk -v numerator="$num" -v denominator="$den" \
    'BEGIN { printf "%.2fx", numerator / denominator }'
}

# Print header
printf "$(pad_right $COL_BENCH "Benchmark")"
for b in "${BACKEND_LIST[@]}"; do
  printf "  $(pad_left $COL_RESULT "$b")"
done
if [ ${#RATIO_PAIRS[@]} -gt 0 ]; then
  printf "  │"
  for label in "${RATIO_LABELS[@]}"; do
    printf "  $(pad_left $COL_RATIO "$label")"
  done
fi
echo ""
printf "%s" "$(pad_right $COL_BENCH "--------------")"
for b in "${BACKEND_LIST[@]}"; do
  printf "  %s" "$(pad_left $COL_RESULT "------------")"
done
if [ ${#RATIO_PAIRS[@]} -gt 0 ]; then
  printf "  │"
  for _ in "${RATIO_LABELS[@]}"; do
    printf "  %s" "$(pad_left $COL_RATIO "----------")"
  done
fi
echo ""

# Run benchmarks
invalid_results=0
for bench in "${BENCHMARKS[@]}"; do
  printf "$(pad_right $COL_BENCH "$bench")"
  for b in "${BACKEND_LIST[@]}"; do
    bench_iters=$(get_iters "$bench")
    us=$(run_sampled "$b" "$bench" "$bench_iters" 2>/dev/null || echo "ERR")
    if [ "$us" = "ERR" ] || [ "$us" = "SKIP" ]; then
      invalid_results=$((invalid_results + 1))
    fi
    echo "${bench} ${b} ${us}" >> "$RESULTS_FILE"
    formatted=$(format_us "$us")
    printf "  $(pad_left $COL_RESULT "$formatted")"
  done
  # Ratio columns
  if [ ${#RATIO_PAIRS[@]} -gt 0 ]; then
    printf "  │"
    for pair in "${RATIO_PAIRS[@]}"; do
      local_num="${pair%%:*}"
      local_den="${pair##*:}"
      num_us=$(grep "^${bench} ${local_num} " "$RESULTS_FILE" | awk '{print $3}')
      den_us=$(grep "^${bench} ${local_den} " "$RESULTS_FILE" | awk '{print $3}')
      ratio=$(format_ratio "$num_us" "$den_us")
      printf "  $(pad_left $COL_RATIO "$ratio")"
    done
  fi
  echo ""
done

# Separator
printf "%s" "$(pad_right $COL_BENCH "--------------")"
for b in "${BACKEND_LIST[@]}"; do
  printf "  %s" "$(pad_left $COL_RESULT "------------")"
done
if [ ${#RATIO_PAIRS[@]} -gt 0 ]; then
  printf "  │"
  for _ in "${RATIO_LABELS[@]}"; do
    printf "  %s" "$(pad_left $COL_RATIO "----------")"
  done
fi
echo ""

# Compute the geometric mean of per-benchmark runtime ratios. Invalid rows are
# excluded here only because they are already visible as ERR/SKIP in the table.
geomean_ratio() {
  local numerator=$1
  local denominator=$2
  awk -v numerator="$numerator" -v denominator="$denominator" '
    {
      values[$1 SUBSEP $2] = $3
      benches[$1] = 1
    }
    END {
      count = 0
      sum_logs = 0
      for (bench in benches) {
        n = values[bench SUBSEP numerator]
        d = values[bench SUBSEP denominator]
        if (n ~ /^[0-9]+([.][0-9]+)?$/ &&
            d ~ /^[0-9]+([.][0-9]+)?$/ && n > 0 && d > 0) {
          sum_logs += log(n / d)
          count += 1
        }
      }
      if (count > 0) {
        printf "%.2fx", exp(sum_logs / count)
      } else {
        printf "N/A"
      }
    }
  ' "$RESULTS_FILE"
}

# Print geomean ratio row (relative to first backend)
ref_backend="${BACKEND_LIST[0]}"
printf "$(pad_right $COL_BENCH "vs $ref_backend")"
for b in "${BACKEND_LIST[@]}"; do
  if [ "$b" = "$ref_backend" ]; then
    printf "  $(pad_left $COL_RESULT "1.00x")"
  else
    geomean=$(geomean_ratio "$b" "$ref_backend")
    printf "  $(pad_left $COL_RESULT "$geomean")"
  fi
done
# Geometric-mean ratio columns
if [ ${#RATIO_PAIRS[@]} -gt 0 ]; then
  printf "  │"
  for pair in "${RATIO_PAIRS[@]}"; do
    local_num="${pair%%:*}"
    local_den="${pair##*:}"
    geomean=$(geomean_ratio "$local_num" "$local_den")
    printf "  $(pad_left $COL_RATIO "$geomean")"
  done
fi
echo ""
echo ""

if [ "$invalid_results" -ne 0 ]; then
  echo "AWFY comparison failed: $invalid_results requested result(s) were invalid or unavailable."
  exit 1
fi
