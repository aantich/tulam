#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
TOOLCHAIN_MANIFEST="$ROOT_DIR/.tulam-toolchain/manifest.json"

if [[ ! -f "$TOOLCHAIN_MANIFEST" ]]; then
  echo "Missing .tulam-toolchain; run tools/build-jit-worker.sh first." >&2
  exit 1
fi

CXX="${TULAM_CXX:-$(python3 -c \
  'import json,sys; print(json.load(open(sys.argv[1]))["clangXX"])' \
  "$TOOLCHAIN_MANIFEST")}" 
BUILD_DIR="$(mktemp -d "${TMPDIR:-/tmp}/tulam-memory.XXXXXX")"
trap 'rm -rf "$BUILD_DIR"' EXIT

if [[ "${TULAM_MEMORY_SANITIZE:-0}" == "1" ]]; then
  "$CXX" -std=c++17 -O2 \
    -DTULAM_MEMORY_INSTRUMENT=1 \
    -fsanitize=address,undefined -fno-omit-frame-pointer \
    -I"$ROOT_DIR/runtime/LLVM" \
    "$ROOT_DIR/tests/runtime/memory_runtime_test.cpp" \
    "$ROOT_DIR/runtime/LLVM/tlm_runtime.cpp" \
    -o "$BUILD_DIR/memory-runtime-test"
else
  "$CXX" -std=c++17 -O2 \
    -DTULAM_MEMORY_INSTRUMENT=1 \
    -I"$ROOT_DIR/runtime/LLVM" \
    "$ROOT_DIR/tests/runtime/memory_runtime_test.cpp" \
    "$ROOT_DIR/runtime/LLVM/tlm_runtime.cpp" \
    -o "$BUILD_DIR/memory-runtime-test"
fi

"$BUILD_DIR/memory-runtime-test"
