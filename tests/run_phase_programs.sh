#!/bin/bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$ROOT_DIR"

source "$SCRIPT_DIR/test_common.sh"
resolve_tulam_compiler "$ROOT_DIR"

program_count=$(python3 "$SCRIPT_DIR/conformance/run.py" --list-phase-programs | wc -l | tr -d ' ')
assertion_count=$(python3 "$SCRIPT_DIR/conformance/run.py" --list-phase-programs \
  | awk -F '\t' '{ total += $2 } END { print total + 0 }')

python3 "$SCRIPT_DIR/conformance/run.py" --focused-phase-programs \
  --backend llvm --require-complete \
  --no-build --tulam-bin "$TULAM_BIN" \
  --report "$SCRIPT_DIR/conformance/results/phases-latest.json" "$@"

echo "All $program_count focused phase programs passed ($assertion_count native assertions)."
