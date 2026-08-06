#!/bin/bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"

source "$SCRIPT_DIR/test_common.sh"
resolve_tulam_compiler "$ROOT_DIR"

exec python3 "$SCRIPT_DIR/conformance/run.py" \
  --no-build --tulam-bin "$TULAM_BIN" "$@"
