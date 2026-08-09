#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
MAX_RSS_KB="${TULAM_MEMORY_MAX_RSS_KB:-131072}"
BUILD_DIR="$(mktemp -d "${TMPDIR:-/tmp}/tulam-memory-soak.XXXXXX")"
TOOLCHAIN_MANIFEST="$ROOT_DIR/.tulam-toolchain/manifest.json"
trap 'rm -rf "$BUILD_DIR"' EXIT

source "$SCRIPT_DIR/test_common.sh"
resolve_tulam_compiler "$ROOT_DIR"

if [[ ! -f "$TOOLCHAIN_MANIFEST" ]]; then
  echo "Missing .tulam-toolchain; run tools/build-jit-worker.sh first." >&2
  exit 1
fi
CXX="${TULAM_CXX:-$(python3 -c \
  'import json,sys; print(json.load(open(sys.argv[1]))["clangXX"])' \
  "$TOOLCHAIN_MANIFEST")}" 
"$CXX" -std=c++17 -O2 "$ROOT_DIR/tests/runtime/rss_runner.cpp" \
  -o "$BUILD_DIR/rss-runner"

profiles=(balanced throughput low-latency memory-tight)
for profile in "${profiles[@]}"; do
  native_bin="$BUILD_DIR/memory-soak-$profile"
  output_file="$BUILD_DIR/output-$profile"
  error_file="$BUILD_DIR/error-$profile"
  "$TULAM_BIN" build "$ROOT_DIR/tests/programs/P75_Phase7C_AllocationSoak.tl" \
    --backend native --entry p75_memory_soak --output "$native_bin" \
    --memory-profile="$profile" --color never >/dev/null

  status=0
  "$BUILD_DIR/rss-runner" "$native_bin" \
    >"$output_file" 2>"$error_file" || status=$?
  output=$(tr -d '\r\n' <"$output_file")
  max_rss=$(sed -n 's/^TULAM_MAX_RSS_KB=\([0-9][0-9]*\)$/\1/p' \
    "$error_file" | tail -1)
  if (( status != 0 )); then
    cat "$error_file" >&2
    echo "FAIL: Tulam $profile memory soak exited with status $status" >&2
    exit 1
  fi
  if [[ "$output" != "1252000000" ]]; then
    echo "FAIL: Tulam $profile memory soak returned '$output', expected 1252000000" >&2
    exit 1
  fi
  if [[ ! "$max_rss" =~ ^[0-9]+$ ]] || (( max_rss == 0 )); then
    echo "FAIL: could not sample Tulam $profile memory-soak RSS" >&2
    exit 1
  fi
  if (( max_rss > MAX_RSS_KB )); then
    echo "FAIL: Tulam $profile memory soak reached ${max_rss} KiB RSS (limit ${MAX_RSS_KB} KiB)" >&2
    exit 1
  fi
  echo "PASS: Tulam allocation soak ($profile; peak ${max_rss} KiB)"
done

echo "All ${#profiles[@]} Tulam memory profiles passed the result and bounded-RSS gate."
