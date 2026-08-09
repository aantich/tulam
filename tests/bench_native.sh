#!/bin/bash
# Benchmark: Native LLVM reference backend
#
# Runs each benchmark N iterations and reports average wall-clock time.
# Usage: ./tests/bench_native.sh [iterations]

set -euo pipefail

ITERS="${1:-3}"
if ! [[ "$ITERS" =~ ^[1-9][0-9]*$ ]]; then
    echo "iterations must be a positive integer" >&2
    exit 2
fi
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$SCRIPT_DIR/.."

NATIVE_BIN="/tmp/tulam_native"
RESULTS_FILE="${TULAM_RESULTS_FILE:-}"

source "$SCRIPT_DIR/test_common.sh"
resolve_tulam_compiler "$PWD"
COMPILER="$TULAM_BIN"

BOLD='\033[1m'
RED='\033[0;31m'
CYAN='\033[0;36m'
NC='\033[0m'

# --- Benchmarks: each is (name, file, entry_function) ---
# We create a dedicated benchmark .tl file that wraps expensive computations
# in loops to get measurable times.

BENCH_FILE="/tmp/tulam_perf_bench.tl"
if [ -n "$RESULTS_FILE" ]; then
    : > "$RESULTS_FILE"
fi
cleanup() {
    rm -f "$NATIVE_BIN" "$BENCH_FILE" 2>/dev/null || true
}
trap cleanup EXIT
cat > "$BENCH_FILE" << 'TULAM_EOF'
/// Performance benchmarks for the native reference backend.
/// Each benchmark runs a tight loop to get measurable time.

/// --- Arithmetic: sum 1..N ---
function bench_sum(n:Int, acc:Int) : Int =
    if n <= 0 then acc else bench_sum(n - 1, acc + n);

function bench_arith_loop(i:Int, acc:Int) : Int =
    if i <= 0 then acc
    else bench_arith_loop(i - 1, acc + bench_sum(1000, 0));

function bench_arithmetic() : Int = bench_arith_loop(2000, 0);

/// --- Fibonacci (exponential, stresses recursion + branching) ---
function bench_fib(n:Int) : Int =
    if n <= 1 then n else bench_fib(n - 1) + bench_fib(n - 2);

function bench_fibonacci() : Int = bench_fib(32);

/// --- List operations (stresses allocation + pattern matching) ---
function bench_make_list(n:Int) : List(Int) =
    if n <= 0 then Nil else Cons(n, bench_make_list(n - 1));

function bench_list_sum(xs:List(Int)) : Int = match xs
    | Nil -> 0
    | Cons(h, t) -> h + bench_list_sum(t);

function bench_list_loop(i:Int, acc:Int) : Int =
    if i <= 0 then acc
    else bench_list_loop(i - 1, acc + bench_list_sum(bench_make_list(500)));

function bench_lists() : Int = bench_list_loop(1000, 0);

/// --- Higher-order functions (stresses closures) ---
function bench_apply_n(f:Int -> Int, n:Int, x:Int) : Int =
    if n <= 0 then x else bench_apply_n(f, n - 1, f(x));

function bench_closure_loop(i:Int, acc:Int) : Int =
    if i <= 0 then acc
    else bench_closure_loop(i - 1, acc + bench_apply_n(fn(x) = x + i, 500, 0));

function bench_closures() : Int = bench_closure_loop(1000, 0);

/// --- Pattern matching (stresses tag dispatch) ---
type BenchTree = BLeaf * val:Int + BBranch * left:BenchTree * right:BenchTree;

function bench_build_tree(depth:Int) : BenchTree =
    if depth <= 0 then BLeaf(1)
    else BBranch(bench_build_tree(depth - 1), bench_build_tree(depth - 1));

function bench_tree_sum(t:BenchTree) : Int = match t
    | BLeaf(v) -> v
    | BBranch(l, r) -> bench_tree_sum(l) + bench_tree_sum(r);

function bench_tree_loop(i:Int, acc:Int) : Int =
    if i <= 0 then acc
    else bench_tree_loop(i - 1, acc + bench_tree_sum(bench_build_tree(15)));

function bench_trees() : Int = bench_tree_loop(100, 0);

/// --- Nat recursion (stresses structural recursion + null/non-null dispatch) ---
function bench_nat_add(a:Nat, b:Nat) : Nat = match a
    | Z -> b
    | Succ(n) -> Succ(bench_nat_add(n, b));

function bench_nat_to_int(n:Nat) : Int = match n
    | Z -> 0
    | Succ(m) -> 1 + bench_nat_to_int(m);

function bench_make_nat(n:Int) : Nat =
    if n <= 0 then Z else Succ(bench_make_nat(n - 1));

function bench_nat_loop(i:Int, acc:Int) : Int =
    if i <= 0 then acc
    else bench_nat_loop(i - 1, acc + bench_nat_to_int(bench_nat_add(bench_make_nat(200), bench_make_nat(200))));

function bench_nats() : Int = bench_nat_loop(200, 0);

/// --- String operations ---
function bench_string_build(n:Int, acc:String) : String =
    if n <= 0 then acc
    else bench_string_build(n - 1, concat(acc, "x"));

function bench_string_loop(i:Int, acc:Int) : Int =
    if i <= 0 then acc
    else bench_string_loop(i - 1, acc + length(bench_string_build(500, "")));

function bench_strings() : Int = bench_string_loop(200, 0);

/// --- Ownership through control-flow joins ---
type BenchJoinBox = BenchJoinBox * stored:Int * delta:Int;

function bench_join_rebuild(flag:Int, acc:Int) : BenchJoinBox =
    let selected = if flag == 0
        then BenchJoinBox(acc, 1)
        else BenchJoinBox(acc, 2) in
    match selected
        | BenchJoinBox(stored, delta) -> BenchJoinBox(stored + delta, delta);

function bench_join_stored(box:BenchJoinBox) : Int = match box
    | BenchJoinBox(stored, _delta) -> stored;

function bench_join_loop(remaining:Int, flag:Int, acc:Int) : Int =
    if remaining <= 0 then acc else
    bench_join_loop(remaining - 1, 1 - flag,
        bench_join_stored(bench_join_rebuild(flag, acc)));

function bench_join_ownership() : Int =
    bench_join_loop(5000000, 0, 0);

/// --- Static effect handler specialization ---
effect BenchIncrement requires Resumption(Linear) = {
    function bench_increment(item:Int) : Int
};

handler BenchIncrementDirect : BenchIncrement = {
    function bench_increment(item) = resume(item + 1)
};

function bench_direct_step_loop(n:Int, acc:Int) : Int =
    if n <= 0 then acc
    else bench_direct_step_loop(n - 1, acc + 1);

function bench_effect_once(item:Int)
    : Eff { increment:BenchIncrement } Int =
    bench_increment(item);

function bench_handled_step(item:Int) : Int =
    handle bench_effect_once(item) with BenchIncrementDirect;

function bench_effect_step_loop(n:Int, acc:Int) : Int =
    if n <= 0 then acc
    else bench_effect_step_loop(n - 1, bench_handled_step(acc));

function bench_effect_direct() : Int =
    bench_direct_step_loop(10000000, 0);

function bench_effect_handled() : Int =
    bench_effect_step_loop(10000000, 0);

/// --- Individual entry points for shell-level timing ---
function run_bench_arithmetic() : Eff { console:Console } Unit = action { let { r = bench_arithmetic() } in putStrLn(show(r)); };
function run_bench_fibonacci()  : Eff { console:Console } Unit = action { let { r = bench_fibonacci() } in putStrLn(show(r)); };
function run_bench_lists()      : Eff { console:Console } Unit = action { let { r = bench_lists() } in putStrLn(show(r)); };
function run_bench_closures()   : Eff { console:Console } Unit = action { let { r = bench_closures() } in putStrLn(show(r)); };
function run_bench_trees()      : Eff { console:Console } Unit = action { let { r = bench_trees() } in putStrLn(show(r)); };
function run_bench_nats()       : Eff { console:Console } Unit = action { let { r = bench_nats() } in putStrLn(show(r)); };
function run_bench_strings()    : Eff { console:Console } Unit = action { let { r = bench_strings() } in putStrLn(show(r)); };
function run_bench_join_ownership() : Eff { console:Console } Unit = action { let { r = bench_join_ownership() } in putStrLn(show(r)); };
function run_bench_effect_direct()  : Eff { console:Console } Unit = action { let { r = bench_effect_direct() } in putStrLn(show(r)); };
function run_bench_effect_handled() : Eff { console:Console } Unit = action { let { r = bench_effect_handled() } in putStrLn(show(r)); };

/// Dummy entry for initial compile
function run_bench() : Eff { console:Console } Unit = action { putStrLn("bench"); };
TULAM_EOF

echo -e "${BOLD}=== tulam Native Performance Benchmark ===${NC}"
echo -e "Iterations: ${CYAN}$ITERS${NC}"
echo ""

# Timing helper (returns milliseconds)
time_ms() {
    local start end
    start=$(python3 -c 'import time; print(int(time.monotonic_ns()))')
    eval "$@" > /dev/null 2>&1
    end=$(python3 -c 'import time; print(int(time.monotonic_ns()))')
    echo $(( (end - start) / 1000000 ))
}

# --- Measure native startup baseline ---
# Compile a no-op entry for baseline
if ! BASE_COMPILE=$("$COMPILER" build "$BENCH_FILE" --backend native \
        --entry run_bench --output "$NATIVE_BIN" --color never 2>&1) \
        || [ ! -x "$NATIVE_BIN" ]; then
    echo -e "${RED}Native baseline compilation failed.${NC}" >&2
    echo "$BASE_COMPILE" >&2
    exit 1
fi
echo -ne "Measuring native startup baseline... "
NAT_BASE_TOTAL=0
for i in $(seq 1 3); do
    ms=$(time_ms "$NATIVE_BIN")
    NAT_BASE_TOTAL=$((NAT_BASE_TOTAL + ms))
done
NAT_BASELINE=$((NAT_BASE_TOTAL / 3))
echo -e "${CYAN}${NAT_BASELINE} ms${NC}"
echo ""

BENCHMARKS="${NATIVE_BENCHMARKS:-arithmetic fibonacci lists closures trees nats strings join_ownership effect_direct effect_handled}"

expected_result() {
    case "$1" in
        arithmetic) echo 1001000000 ;;
        fibonacci) echo 2178309 ;;
        lists) echo 125250000 ;;
        closures) echo 250250000 ;;
        trees) echo 3276800 ;;
        nats) echo 80000 ;;
        strings) echo 100000 ;;
        join_ownership) echo 7500000 ;;
        effect_direct) echo 10000000 ;;
        effect_handled) echo 10000000 ;;
    esac
}

printf "${BOLD}%-16s %14s${NC}\n" "Benchmark" "Native LLVM"
printf "%-16s %14s\n" "────────────────" "──────────────"

effect_direct_ms=""
effect_handled_ms=""

for bench in $BENCHMARKS; do
    entry="run_bench_${bench}"

    # Compile native for this entry point
    if ! COMPILE_OUT=$("$COMPILER" build "$BENCH_FILE" --backend native \
            --entry "$entry" --output "$NATIVE_BIN" --color never 2>&1) \
            || [ ! -x "$NATIVE_BIN" ]; then
        echo -e "${RED}Native compilation failed for ${bench}.${NC}" >&2
        echo "$COMPILE_OUT" >&2
        exit 1
    fi

    expected=$(expected_result "$bench")
    NAT_CHECK=$($NATIVE_BIN 2>&1)
    NAT_ACTUAL=$(echo "$NAT_CHECK" | sed $'s/\x1b\[[0-9;]*m//g' \
        | grep -Eo -- '-?[0-9]+[[:space:]]*$' | tail -1 | tr -d '[:space:]' || true)
    if [ "$NAT_ACTUAL" != "$expected" ]; then
        echo -e "${RED}Native correctness check failed for ${bench}; expected ${expected}, got ${NAT_ACTUAL:-<none>}.${NC}" >&2
        echo "$NAT_CHECK" >&2
        exit 1
    fi

    # Native timing (subtract baseline)
    nat_total=0
    for i in $(seq 1 "$ITERS"); do
        ms=$(time_ms "$NATIVE_BIN")
        adjusted=$((ms - NAT_BASELINE))
        [ "$adjusted" -lt 1 ] && adjusted=1
        nat_total=$((nat_total + adjusted))
    done
    nat_avg=$((nat_total / ITERS))

    case "$bench" in
        effect_direct) effect_direct_ms="$nat_avg" ;;
        effect_handled) effect_handled_ms="$nat_avg" ;;
    esac

    # Format times
    format_time() {
        local ms=$1
        if [ "$ms" -ge 1000 ]; then
            awk "BEGIN { printf \"%.2f s\", $ms / 1000 }"
        else
            echo "${ms} ms"
        fi
    }
    nat_str=$(format_time "$nat_avg")

    printf "%-16s %14s\n" "$bench" "$nat_str"
    if [ -n "$RESULTS_FILE" ]; then
        printf '{"suite":"native-microbenchmarks","benchmark":"%s","backend":"native","iterations":%s,"nativeMs":%s,"expected":"%s","status":"pass"}\n' \
            "$bench" "$ITERS" "$nat_avg" "$expected" >> "$RESULTS_FILE"
    fi
done

echo ""
if [ -n "$effect_direct_ms" ] && [ -n "$effect_handled_ms" ]; then
    effect_ratio=$(awk "BEGIN { printf \"%.2f\", $effect_handled_ms / $effect_direct_ms }")
    max_effect_ratio="${TULAM_MAX_STATIC_HANDLER_RATIO:-5.0}"
    echo -e "Static-handler/direct ratio: ${CYAN}${effect_ratio}x${NC} (gate <= ${max_effect_ratio}x)"
    if ! awk -v ratio="$effect_ratio" -v maximum="$max_effect_ratio" \
            'BEGIN { exit !(maximum > 0 && ratio <= maximum) }'; then
        echo -e "${RED}Static handled-effect overhead exceeded ${max_effect_ratio}x.${NC}" >&2
        exit 1
    fi
fi
echo -e "Native process-start baseline subtracted: ${NAT_BASELINE}ms"
