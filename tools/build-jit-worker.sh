#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
PINNED_VERSION="$(tr -d '[:space:]' < "$ROOT/toolchain/llvm-version.txt")"
PROTOCOL_VERSION="$(tr -d '[:space:]' < "$ROOT/toolchain/jit-protocol-version.txt")"
LLVM_ROOT="${TULAM_LLVM_ROOT:-}"
LLD_ROOT="${TULAM_LLD_ROOT:-}"

if [[ -z "$LLVM_ROOT" ]]; then
  echo "TULAM_LLVM_ROOT must point to the pinned LLVM $PINNED_VERSION build." >&2
  exit 1
fi

LLVM_CONFIG="$LLVM_ROOT/bin/llvm-config"
if [[ ! -x "$LLVM_CONFIG" ]]; then
  echo "Missing $LLVM_CONFIG" >&2
  exit 1
fi

ACTUAL_VERSION="$($LLVM_CONFIG --version)"
if [[ "$ACTUAL_VERSION" != "$PINNED_VERSION" ]]; then
  echo "LLVM version mismatch: expected $PINNED_VERSION, found $ACTUAL_VERSION" >&2
  exit 1
fi

OUTPUT_ROOT="${TULAM_TOOLCHAIN_OUTPUT:-$ROOT/.tulam-toolchain}"
mkdir -p "$OUTPUT_ROOT/bin" "$OUTPUT_ROOT/lib" "$OUTPUT_ROOT/share"

LLVM_PARENT="$(cd "$(dirname "$LLVM_ROOT")" && pwd)"
if [[ -z "$LLD_ROOT" ]]; then
  LLD_ROOT="$LLVM_PARENT/lld"
fi
case "$(uname -s)" in
  Darwin)
    PLATFORM="darwin"
    LLD_PATH="$LLD_ROOT/bin/ld64.lld"
    mkdir -p "$OUTPUT_ROOT/lib/platform"
    cp "$ROOT/toolchain/platform/darwin/libSystem.tbd" \
      "$OUTPUT_ROOT/lib/platform/libSystem.tbd"
    COMPILE_ARGUMENTS='["-nostdlib++"]'
    LINK_SEARCH_PATHS='["lib/platform"]'
    LINK_LIBRARIES='[]'
    ;;
  Linux)
    PLATFORM="linux"
    LLD_PATH="$LLD_ROOT/bin/ld.lld"
    COMPILE_ARGUMENTS='[]'
    LINK_SEARCH_PATHS='[]'
    LINK_LIBRARIES='["m"]'
    ;;
  *)
    echo "Unsupported JIT worker platform: $(uname -s)" >&2
    exit 1
    ;;
esac
case "$(uname -m)" in
  arm64|aarch64) ARCHITECTURE="aarch64" ;;
  x86_64|amd64) ARCHITECTURE="x86_64" ;;
  *) ARCHITECTURE="$(uname -m)" ;;
esac
if [[ ! -x "$LLD_PATH" ]]; then
  echo "Missing bundled linker $LLD_PATH" >&2
  exit 1
fi

CXX="$LLVM_ROOT/bin/clang++"
read -r -a CXXFLAGS <<< "$($LLVM_CONFIG --cxxflags)"
LLVM_LINK_FLAGS="$($LLVM_CONFIG --ldflags --system-libs --link-static --libs core orcjit native irreader support passes)"
if command -v pkg-config >/dev/null 2>&1; then
  for package in libzstd libxml-2.0; do
    if package_flags="$(pkg-config --libs-only-L "$package" 2>/dev/null)"; then
      LLVM_LINK_FLAGS="$LLVM_LINK_FLAGS $package_flags"
    fi
  done
fi
read -r -a LDFLAGS <<< "$(printf '%s' "$LLVM_LINK_FLAGS" | tr '\n' ' ')"

"$CXX" "${CXXFLAGS[@]}" -std=c++17 -O2 \
  -DTULAM_JIT_PROTOCOL_VERSION="$PROTOCOL_VERSION" \
  -I"$ROOT/runtime/LLVM" \
  "$ROOT/toolchain/jit-worker/main.cpp" \
  "$ROOT/runtime/LLVM/tlm_runtime.cpp" \
  "${LDFLAGS[@]}" -Wl,-export_dynamic \
  -o "$OUTPUT_ROOT/bin/tulam-jit-worker"

"$CXX" -std=c++17 -O3 -flto -emit-llvm -c \
  "$ROOT/runtime/LLVM/tlm_runtime.cpp" \
  -o "$OUTPUT_ROOT/lib/tlm_runtime.bc"

cat > "$OUTPUT_ROOT/manifest.json" <<EOF
{
  "schemaVersion": 3,
  "llvmVersion": "$PINNED_VERSION",
  "jitProtocol": $PROTOCOL_VERSION,
  "platform": "$PLATFORM",
  "architecture": "$ARCHITECTURE",
  "jitWorker": "bin/tulam-jit-worker",
  "clangXX": "$LLVM_ROOT/bin/clang++",
  "lld": "$LLD_PATH",
  "runtimeArtifact": "lib/tlm_runtime.bc",
  "compileArguments": $COMPILE_ARGUMENTS,
  "linkSearchPaths": $LINK_SEARCH_PATHS,
  "linkLibraries": $LINK_LIBRARIES,
  "developmentBundle": true
}
EOF

echo "Built $OUTPUT_ROOT/bin/tulam-jit-worker"
