#!/bin/bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
export EXPECTED_PASS="${EXPECTED_PASS:-13}"
exec "$SCRIPT_DIR/run_backends.sh" tests/programs/BCTest_Classes.tl
