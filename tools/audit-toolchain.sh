#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
BUNDLE="${1:-}"
PINNED_VERSION="$(tr -d '[:space:]' < "$ROOT/toolchain/llvm-version.txt")"
PROTOCOL_VERSION="$(tr -d '[:space:]' < "$ROOT/toolchain/jit-protocol-version.txt")"

if [[ -z "$BUNDLE" || ! -f "$BUNDLE/manifest.json" ]]; then
  echo "Usage: $0 TOOLCHAIN_BUNDLE" >&2
  exit 1
fi

for required in bin/tulam-jit-worker bin/clang++ lib/tlm_runtime.bc; do
  if [[ ! -f "$BUNDLE/$required" ]]; then
    echo "Toolchain bundle is missing $required" >&2
    exit 1
  fi
done
if ! "$BUNDLE/bin/clang++" --version | grep -q "$PINNED_VERSION"; then
  echo "Bundled Clang does not match LLVM $PINNED_VERSION" >&2
  exit 1
fi

case "$(uname -s)" in
  Darwin)
    if [[ ! -f "$BUNDLE/lib/platform/libSystem.tbd" ]]; then
      echo "Toolchain bundle is missing its Darwin system ABI interface." >&2
      exit 1
    fi
    AUDIT_TARGETS=(
      "$BUNDLE/bin/tulam-jit-worker"
      "$BUNDLE/bin/clang++"
      "$BUNDLE/bin/ld64.lld"
    )
    while IFS= read -r library; do
      AUDIT_TARGETS+=("$library")
    done < <(find "$BUNDLE/lib" -maxdepth 1 -type f -name '*.dylib' -print)
    for binary in "${AUDIT_TARGETS[@]}"; do
      while IFS= read -r dependency; do
        case "$dependency" in
          /usr/lib/*|/System/*|@rpath/*|@loader_path/*|@executable_path/*) ;;
          *)
            echo "Non-portable dependency in $binary: $dependency" >&2
            exit 1
            ;;
        esac
      done < <(otool -L "$binary" | tail -n +2 | awk '{print $1}')
    done
    LLD="$BUNDLE/bin/ld64.lld"
    LINK_ARGUMENTS=("-nostdlib++" "-L$BUNDLE/lib/platform")
    ;;
  Linux)
    AUDIT_TARGETS=(
      "$BUNDLE/bin/tulam-jit-worker"
      "$BUNDLE/bin/clang++"
      "$BUNDLE/bin/ld.lld"
    )
    while IFS= read -r library; do
      AUDIT_TARGETS+=("$library")
    done < <(find "$BUNDLE/lib" -maxdepth 1 -type f \
      \( -name '*.so' -o -name '*.so.*' \) -print)
    for binary in "${AUDIT_TARGETS[@]}"; do
      if ldd "$binary" 2>&1 | grep -q 'not found'; then
        echo "Bundled Linux executable has an unresolved shared library: $binary" >&2
        exit 1
      fi
    done
    LLD="$BUNDLE/bin/ld.lld"
    LINK_ARGUMENTS=(-lm)
    ;;
  *)
    echo "Unsupported audit platform: $(uname -s)" >&2
    exit 1
    ;;
esac

SMOKE_ROOT="$(mktemp -d -t tulam-toolchain-audit.XXXXXX)"
trap 'rm -rf "$SMOKE_ROOT"' EXIT
cat > "$SMOKE_ROOT/smoke.ll" <<'EOF'
declare void @tlm_print_int(i64)
declare void @tlm_print_newline()
declare void @bzero(ptr, i64)
declare void @__stack_chk_fail()
@__stack_chk_guard = external global ptr
@tulam_stack_chk_fail_reference = global ptr @__stack_chk_fail

define void @tulam_toolchain_smoke() {
entry:
  %buffer = alloca [128 x i8], align 16
  call void @bzero(ptr %buffer, i64 128)
  %guard = load volatile ptr, ptr @__stack_chk_guard
  call void @tlm_print_int(i64 17)
  call void @tlm_print_newline()
  ret void
}

define i32 @main() {
entry:
  call void @tulam_toolchain_smoke()
  ret i32 0
}
EOF

env -i HOME="${HOME:-/tmp}" PATH=/usr/bin:/bin \
  "$BUNDLE/bin/clang++" -O2 -flto \
  "${LINK_ARGUMENTS[@]}" "-fuse-ld=$LLD" \
  "$SMOKE_ROOT/smoke.ll" "$BUNDLE/lib/tlm_runtime.bc" \
  -o "$SMOKE_ROOT/smoke"
if [[ "$(env -i PATH=/usr/bin:/bin "$SMOKE_ROOT/smoke")" != "17" ]]; then
  echo "Bundled Clang/LLD/runtime smoke executable failed." >&2
  exit 1
fi

WORKER_OUTPUT="$SMOKE_ROOT/worker-output"
{
  printf '{"protocol":%s,"id":1,"command":"load-run","modulePath":"%s","entrySymbol":"tulam_toolchain_smoke"}\n' "$PROTOCOL_VERSION" "$SMOKE_ROOT/smoke.ll"
  printf '{"protocol":%s,"id":2,"command":"shutdown"}\n' "$PROTOCOL_VERSION"
} | env -i PATH=/usr/bin:/bin "$BUNDLE/bin/tulam-jit-worker" > "$WORKER_OUTPUT"
if ! grep -q '"kind":"ready"' "$WORKER_OUTPUT" || \
   ! grep -q '"kind":"completed"' "$WORKER_OUTPUT" || \
   ! grep -q '17\\n' "$WORKER_OUTPUT"; then
  echo "Bundled ORC worker smoke request failed." >&2
  cat "$WORKER_OUTPUT" >&2
  exit 1
fi

echo "PASS self-contained toolchain audit"
