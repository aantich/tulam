#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"
source "$ROOT/tests/test_common.sh"
resolve_tulam_compiler "$ROOT"

if [[ ! -x .tulam-toolchain/bin/tulam-jit-worker ]]; then
  echo "REPL acceptance requires a compiler-shipped development toolchain." >&2
  echo "Run: TULAM_LLVM_ROOT=/path/to/llvm ./tools/build-jit-worker.sh" >&2
  exit 1
fi

OUTPUT="$(mktemp -t tulam-repl-transcript.XXXXXX)"
PROJECT_OUTPUT="$(mktemp -t tulam-repl-project.XXXXXX)"
TRACE_OUTPUT="$(mktemp -t tulam-repl-trace.XXXXXX)"
FALLBACK_OUTPUT="$(mktemp -t tulam-repl-fallback.XXXXXX)"
CRASH_OUTPUT="$(mktemp -t tulam-repl-crash.XXXXXX)"
INTERRUPT_OUTPUT="$(mktemp -t tulam-repl-interrupt.XXXXXX)"
TEST_ROOT="$(mktemp -d -t tulam-repl-workers.XXXXXX)"
INTERRUPT_PID=""
cleanup() {
  if [[ -n "$INTERRUPT_PID" ]]; then
    kill "$INTERRUPT_PID" 2>/dev/null || true
  fi
  rm -f "$OUTPUT" "$PROJECT_OUTPUT" "$TRACE_OUTPUT" "$FALLBACK_OUTPUT" \
    "$CRASH_OUTPUT" "$INTERRUPT_OUTPUT"
  rm -rf "$TEST_ROOT"
}
trap cleanup EXIT

"$TULAM_BIN" --verbosity warnings --color never >"$OUTPUT" 2>&1 <<'EOF'
function replScale(x:Int) : Int = x * 4
replScale(6)
function replScale(x:Int) : Int = x * 4 + 1
replScale(6)
function replScale(x:Int) : Int = "invalid"
replScale(6)
:type replScale
:{
function replMultiline(x:Int) : Int = replScale(x) + 2
:}
replMultiline(6)
:load tests/repl/REPL_Library.tl
replFoldChoice(replChoose(True, 10))
replChoose(False, 10)
replTupleTotal({left = 2, middle = 3, right = 4})
putStrLn("repl-effect-output")
:load tests/conformance/programs/C04_StructuresLaws.tl
run_all()
:load tests/conformance/programs/C05_ReprDerive.tl
run_all()
:load tests/programs/BCTest_Classes.tl
run_all()
:load tests/programs/P83_DependentSchemeIdentities.tl
:type p83_left_inverse
run_all()
:worker
:worker restart
replScale(1)
:s optimize off
(20 + 1) * 2
:s optimize on
(20 + 1) * 2
:quit
EOF

assert_contains() {
  local expected="$1"
  if ! rg -F -q "$expected" "$OUTPUT"; then
    echo "REPL transcript did not contain: $expected" >&2
    sed -n '1,240p' "$OUTPUT" >&2
    exit 1
  fi
}

assert_contains "24"
assert_contains "25"
assert_contains "interactive declaration was rejected"
assert_contains "(x:Int) -> Int"
assert_contains "27"
assert_contains "10"
assert_contains "<value : ReplChoice>"
assert_contains "9"
assert_contains "repl-effect-output"
assert_contains "PASS: general structure"
assert_contains "PASS: round trip"
assert_contains "PASS: lexical super dispatch"
assert_contains "(x:Nat) -> PropEq(Nat, p83_backward(p83_forward(x)), x)"
assert_contains "PASS: named dependent scheme identities"
assert_contains "JIT worker: running"
assert_contains "JIT worker stopped"
assert_contains "5"
if [[ "$(rg -F -c '42' "$OUTPUT")" -lt 2 ]]; then
  echo "REPL transcript did not preserve results across optimization modes" >&2
  sed -n '1,260p' "$OUTPUT" >&2
  exit 1
fi

(
  cd tests/projects/basic
  "$TULAM_BIN" --verbosity normal --color never \
    >"$PROJECT_OUTPUT" 2>&1 <<'EOF'
projectAnswer()
:reset
projectAnswer()
:quit
EOF
)

if [[ "$(rg -F -c '42' "$PROJECT_OUTPUT")" -lt 2 ]]; then
  echo "REPL project transcript did not preserve project context across reset" >&2
  sed -n '1,200p' "$PROJECT_OUTPUT" >&2
  exit 1
fi
if ! rg -F -q "loaded project project-basic:app" "$PROJECT_OUTPUT"; then
  echo "REPL project transcript did not load the default project product" >&2
  sed -n '1,200p' "$PROJECT_OUTPUT" >&2
  exit 1
fi

printf '1 + 2\n:quit\n' | "$TULAM_BIN" \
  --verbosity trace --diagnostic-detail detailed --color never \
  >"$TRACE_OUTPUT" 2>&1
for pass in target.plan clm.lower effects.elaborate clm.verify clm.optimize clm.verify-optimized \
    provider.freeze lir.lower llvm.emit jit.module jit.worker.start jit.execute; do
  if ! rg -F -q "name: $pass" "$TRACE_OUTPUT"; then
    echo "REPL trace did not include canonical pass: $pass" >&2
    exit 1
  fi
done

case "$(uname -s)" in
  Darwin)
    PLATFORM=darwin
    LLD_NAME=ld64.lld
    COMPILE_ARGUMENTS='["-nostdlib++"]'
    LINK_SEARCH_PATHS='["lib/platform"]'
    LINK_LIBRARIES='[]'
    ;;
  Linux)
    PLATFORM=linux
    LLD_NAME=ld.lld
    COMPILE_ARGUMENTS='[]'
    LINK_SEARCH_PATHS='[]'
    LINK_LIBRARIES='["m"]'
    ;;
  *)
    echo "Unsupported REPL acceptance platform: $(uname -s)" >&2
    exit 1
    ;;
esac
case "$(uname -m)" in
  arm64|aarch64) ARCHITECTURE=aarch64 ;;
  x86_64|amd64) ARCHITECTURE=x86_64 ;;
  *) ARCHITECTURE="$(uname -m)" ;;
esac
LLVM_VERSION="$(tr -d '[:space:]' < toolchain/llvm-version.txt)"
PROTOCOL_VERSION="$(tr -d '[:space:]' < toolchain/jit-protocol-version.txt)"
REAL_TOOLCHAIN="$ROOT/.tulam-toolchain"
REAL_CLANG="$(sed -n 's/.*"clangXX": "\([^"]*\)".*/\1/p' "$REAL_TOOLCHAIN/manifest.json")"
REAL_LLD="$(sed -n 's/.*"lld": "\([^"]*\)".*/\1/p' "$REAL_TOOLCHAIN/manifest.json")"

make_test_bundle() {
  local bundle="$1"
  local worker="$2"
  mkdir -p "$bundle/bin" "$bundle/lib"
  ln -s "$worker" "$bundle/bin/tulam-jit-worker"
  ln -s "$REAL_TOOLCHAIN/lib/tlm_runtime.bc" "$bundle/lib/tlm_runtime.bc"
  if [[ -d "$REAL_TOOLCHAIN/lib/platform" ]]; then
    ln -s "$REAL_TOOLCHAIN/lib/platform" "$bundle/lib/platform"
  fi
  cat > "$bundle/manifest.json" <<EOF
{
  "schemaVersion": 3,
  "llvmVersion": "$LLVM_VERSION",
  "jitProtocol": $PROTOCOL_VERSION,
  "platform": "$PLATFORM",
  "architecture": "$ARCHITECTURE",
  "jitWorker": "bin/tulam-jit-worker",
  "clangXX": "$REAL_CLANG",
  "lld": "$REAL_LLD",
  "runtimeArtifact": "lib/tlm_runtime.bc",
  "compileArguments": $COMPILE_ARGUMENTS,
  "linkSearchPaths": $LINK_SEARCH_PATHS,
  "linkLibraries": $LINK_LIBRARIES,
  "developmentBundle": true
}
EOF
}

FALLBACK_WORKER="$TEST_ROOT/fallback-worker"
cat > "$FALLBACK_WORKER" <<'EOF'
#!/bin/sh
printf '{"kind":"ready","protocol":999,"workerPid":1}\n'
EOF
chmod +x "$FALLBACK_WORKER"
FALLBACK_BUNDLE="$TEST_ROOT/fallback-bundle"
make_test_bundle "$FALLBACK_BUNDLE" "$FALLBACK_WORKER"
printf '3 + 4\n:quit\n' | TULAM_TOOLCHAIN="$FALLBACK_BUNDLE" \
  "$TULAM_BIN" --verbosity warnings --color never \
  >"$FALLBACK_OUTPUT" 2>&1
if ! rg -F -q "using the isolated AOT correctness fallback" "$FALLBACK_OUTPUT" || \
   ! rg -q '^7$' "$FALLBACK_OUTPUT"; then
  echo "REPL did not execute the AOT fallback after worker startup failure" >&2
  sed -n '1,160p' "$FALLBACK_OUTPUT" >&2
  exit 1
fi

CRASH_STATE="$TEST_ROOT/crash-state"
CRASH_WORKER="$TEST_ROOT/crash-worker"
cat > "$CRASH_WORKER" <<EOF
#!/bin/sh
if mkdir "$CRASH_STATE" 2>/dev/null; then
  printf '{"kind":"ready","protocol":$PROTOCOL_VERSION,"workerPid":1}\\n'
  IFS= read -r request
  exit 70
fi
exec "$REAL_TOOLCHAIN/bin/tulam-jit-worker"
EOF
chmod +x "$CRASH_WORKER"
CRASH_BUNDLE="$TEST_ROOT/crash-bundle"
make_test_bundle "$CRASH_BUNDLE" "$CRASH_WORKER"
printf '1 + 2\n4 + 5\n:quit\n' | TULAM_TOOLCHAIN="$CRASH_BUNDLE" \
  "$TULAM_BIN" --verbosity warnings --color never \
  >"$CRASH_OUTPUT" 2>&1
if ! rg -F -q "isolated JIT execution failed" "$CRASH_OUTPUT" || \
   ! rg -F -q 'λtulam. 9' "$CRASH_OUTPUT"; then
  echo "REPL did not recover with a fresh worker after an isolated crash" >&2
  sed -n '1,180p' "$CRASH_OUTPUT" >&2
  exit 1
fi
if rg -F -q "using the isolated AOT correctness fallback" "$CRASH_OUTPUT"; then
  echo "REPL incorrectly retried a crashed execution through AOT" >&2
  exit 1
fi

INTERRUPT_STATE="$TEST_ROOT/interrupt-state"
INTERRUPT_MARKER="$TEST_ROOT/interrupt-running"
INTERRUPT_WORKER="$TEST_ROOT/interrupt-worker"
cat > "$INTERRUPT_WORKER" <<EOF
#!/bin/sh
if mkdir "$INTERRUPT_STATE" 2>/dev/null; then
  printf '{"kind":"ready","protocol":$PROTOCOL_VERSION,"workerPid":1}\\n'
  IFS= read -r request
  : > "$INTERRUPT_MARKER"
  sleep 30
  exit 71
fi
exec "$REAL_TOOLCHAIN/bin/tulam-jit-worker"
EOF
chmod +x "$INTERRUPT_WORKER"
INTERRUPT_BUNDLE="$TEST_ROOT/interrupt-bundle"
make_test_bundle "$INTERRUPT_BUNDLE" "$INTERRUPT_WORKER"
INTERRUPT_INPUT="$TEST_ROOT/interrupt-input"
mkfifo "$INTERRUPT_INPUT"
TULAM_TOOLCHAIN="$INTERRUPT_BUNDLE" "$TULAM_BIN" \
  --verbosity warnings --color never \
  <"$INTERRUPT_INPUT" >"$INTERRUPT_OUTPUT" 2>&1 &
INTERRUPT_PID=$!
exec 3>"$INTERRUPT_INPUT"
printf '1 + 2\n' >&3
for _ in {1..100}; do
  [[ -f "$INTERRUPT_MARKER" ]] && break
  sleep 0.1
done
if [[ ! -f "$INTERRUPT_MARKER" ]]; then
  echo "REPL interrupt fixture never entered native execution" >&2
  exit 1
fi
kill -INT "$INTERRUPT_PID"
for _ in {1..50}; do
  rg -F -q "Interrupted." "$INTERRUPT_OUTPUT" && break
  sleep 0.1
done
printf '4 + 5\n:quit\n' >&3
exec 3>&-
if ! wait "$INTERRUPT_PID"; then
  echo "REPL exited after interrupt instead of resuming the session" >&2
  sed -n '1,180p' "$INTERRUPT_OUTPUT" >&2
  exit 1
fi
INTERRUPT_PID=""
if ! rg -F -q "Interrupted." "$INTERRUPT_OUTPUT" || \
   ! rg -F -q 'λtulam. 9' "$INTERRUPT_OUTPUT"; then
  echo "REPL did not preserve the session after interrupting native execution" >&2
  sed -n '1,180p' "$INTERRUPT_OUTPUT" >&2
  exit 1
fi

echo "PASS compiled REPL transcripts (interactive, project, trace, fallback, crash, interrupt)"
