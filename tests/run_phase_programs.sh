#!/bin/bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$ROOT_DIR"

program_count=0
assertion_count=0

while IFS=$'\t' read -r file expected; do
  echo ""
  echo "=== Source conformance: $file ==="
  EXPECTED_PASS="$expected" "$SCRIPT_DIR/run_native.sh" "$file"
  program_count=$((program_count + 1))
  assertion_count=$((assertion_count + expected))
done < <(python3 "$SCRIPT_DIR/conformance/run.py" --list-phase-programs)

echo ""
echo "All $program_count focused phase programs passed ($assertion_count native assertions)."
