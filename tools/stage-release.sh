#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUTPUT="${TULAM_RELEASE_OUTPUT:-}"

if [[ -z "$OUTPUT" ]]; then
  echo "TULAM_RELEASE_OUTPUT is required." >&2
  exit 1
fi
if [[ -e "$OUTPUT" ]]; then
  echo "Refusing to overwrite existing release output: $OUTPUT" >&2
  exit 1
fi

if [[ -n "${TULAM_COMPILER_BIN:-}" ]]; then
  COMPILER_BIN="$TULAM_COMPILER_BIN"
else
  INSTALL_ROOT="$(cd "$ROOT" && stack path --local-install-root)"
  COMPILER_BIN="$INSTALL_ROOT/bin/tulam"
fi
if [[ ! -x "$COMPILER_BIN" ]]; then
  echo "Build tulam first or set TULAM_COMPILER_BIN: $COMPILER_BIN" >&2
  exit 1
fi

mkdir -p "$OUTPUT/bin" "$OUTPUT/lib/tulam" "$OUTPUT/runtime"
cp "$COMPILER_BIN" "$OUTPUT/bin/tulam"
cp -R "$ROOT/lib/." "$OUTPUT/lib/"
cp -R "$ROOT/runtime/LLVM" "$OUTPUT/runtime/LLVM"

TULAM_TOOLCHAIN_OUTPUT="$OUTPUT/lib/tulam/toolchain" \
  "$ROOT/tools/stage-toolchain.sh"

cat > "$OUTPUT/release.json" <<EOF
{
  "format": 1,
  "compilerVersion": "$(sed -n 's/^version:[[:space:]]*//p' "$ROOT/package.yaml")",
  "llvmVersion": "$(tr -d '[:space:]' < "$ROOT/toolchain/llvm-version.txt")"
}
EOF

echo "Staged Tulam release at $OUTPUT"
