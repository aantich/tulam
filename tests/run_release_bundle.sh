#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
WORK_ROOT=""

cleanup() {
  if [[ -n "$WORK_ROOT" ]]; then
    rm -rf "$WORK_ROOT"
  fi
}
trap cleanup EXIT

if [[ -n "${TULAM_RELEASE_UNDER_TEST:-}" ]]; then
  RELEASE="$TULAM_RELEASE_UNDER_TEST"
else
  if [[ -z "${TULAM_LLVM_ROOT:-}" ]]; then
    echo "Set TULAM_LLVM_ROOT to the pinned LLVM installation." >&2
    exit 1
  fi
  WORK_ROOT="$(mktemp -d -t tulam-release-test.XXXXXX)"
  STAGED="$WORK_ROOT/staged"
  TULAM_RELEASE_OUTPUT="$STAGED" "$ROOT/tools/stage-release.sh"
  RELEASE="$WORK_ROOT/relocated"
  mv "$STAGED" "$RELEASE"
fi

if [[ ! -x "$RELEASE/bin/tulam" ]]; then
  echo "Release bundle does not contain bin/tulam: $RELEASE" >&2
  exit 1
fi

"$ROOT/tools/audit-toolchain.sh" "$RELEASE/lib/tulam/toolchain"

REPL_OUTPUT="$(env -i HOME=/tmp TMPDIR=/tmp PATH=/usr/bin:/bin \
  "$RELEASE/bin/tulam" --verbosity warnings --color never <<'EOF'
6 * 7
:quit
EOF
)"
if ! printf '%s\n' "$REPL_OUTPUT" | grep -q '42'; then
  echo "Relocated release REPL did not execute through bundled ORC." >&2
  printf '%s\n' "$REPL_OUTPUT" >&2
  exit 1
fi

AOT_OUTPUT="$(env -i HOME=/tmp TMPDIR=/tmp PATH=/usr/bin:/bin \
  "$RELEASE/bin/tulam" run "$ROOT/tests/diagnostics/D00_Valid.tl" \
    --verbosity warnings --color never)"
if [[ "$AOT_OUTPUT" != "42" ]]; then
  echo "Relocated release AOT compilation failed: $AOT_OUTPUT" >&2
  exit 1
fi

echo "PASS relocatable self-contained Tulam release (ORC + AOT)"
