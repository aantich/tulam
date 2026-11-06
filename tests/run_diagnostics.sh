#!/usr/bin/env bash
set -u

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
cd "$ROOT"

source "$ROOT/tests/test_common.sh"
resolve_tulam_compiler "$ROOT"

passed=0
failed=0

pass() { printf 'PASS %s\n' "$1"; passed=$((passed + 1)); }
fail() { printf 'FAIL %s\n' "$1"; failed=$((failed + 1)); }

expect_failure() {
  label="$1"
  expected="$2"
  shift 2
  if "$TULAM_BIN" "$@" >"$TMP/out" 2>"$TMP/err"; then
    fail "$label (unexpected exit 0)"
  elif rg -q --fixed-strings "$expected" "$TMP/err"; then
    pass "$label"
  else
    fail "$label (missing $expected)"
    sed -n '1,16p' "$TMP/err"
  fi
}

if "$TULAM_BIN" check tests/diagnostics/D00_Valid.tl --color never \
    >"$TMP/out" 2>"$TMP/err"; then
  pass "valid batch check"
else
  fail "valid batch check"
  sed -n '1,16p' "$TMP/err"
fi

if "$TULAM_BIN" --help >"$TMP/help" 2>"$TMP/err" && \
    rg -q --fixed-strings -- "--fp-contract=off|fast" "$TMP/help"; then
  pass "floating-point contraction policy is discoverable"
else
  fail "floating-point contraction policy is discoverable"
fi

expect_failure "invalid floating-point contraction policy" "TLC-CLI-0001" \
  check tests/diagnostics/D00_Valid.tl --fp-contract=precise --color never

if "$TULAM_BIN" build tests/diagnostics/D00_Valid.tl --backend native \
    --entry main --output "$TMP/fp-fast" --fp-contract=fast \
    --message-format jsonl --verbosity normal --color never \
    >"$TMP/out" 2>"$TMP/fp-events" && \
    python3 - "$TMP/fp-events" <<'PY'
import json, pathlib, sys
values = [json.loads(line) for line in pathlib.Path(sys.argv[1]).read_text().splitlines() if line.strip()]
assert any(
    value.get("kind") == "event"
    and value.get("event") == "target-decision"
    and value.get("fields", {}).get("fpContract") == "fast"
    for value in values
)
PY
then pass "selected floating-point policy emits a structured target decision";
else fail "selected floating-point policy emits a structured target decision"; fi

if "$TULAM_BIN" check tests/diagnostics/D00_Valid.tl --color never \
    --diagnostic-detail detailed --verbosity normal >"$TMP/out" 2>"$TMP/module-detail" && \
    rg -q --fixed-strings "discovered module Core" "$TMP/module-detail" && \
    rg -q --fixed-strings "restored module Core from cache" "$TMP/module-detail" && \
    rg -q --fixed-strings "standard library module load complete" "$TMP/module-detail"; then
  pass "detailed mode reports every library module and cache/compile status"
else
  fail "detailed mode reports every library module and cache/compile status"
  sed -n '1,40p' "$TMP/module-detail"
fi

if "$TULAM_BIN" check tests/diagnostics/D05_StandaloneValid.tl --nostdlib \
    --color never --diagnostic-detail detailed --verbosity normal \
    >"$TMP/out" 2>"$TMP/pass-detail" && \
    rg -q --fixed-strings "finished bidirectional type checking" "$TMP/pass-detail" && \
    rg -q --fixed-strings "pass: types.check" "$TMP/pass-detail" && \
    rg -q --fixed-strings "source: tests/diagnostics/D05_StandaloneValid.tl" "$TMP/pass-detail" && \
    rg -q --fixed-strings "checked and elaborated module tests/diagnostics/D05_StandaloneValid.tl successfully" "$TMP/pass-detail"; then
  pass "detailed successful builds report source-associated pass results"
else
  fail "detailed successful builds report source-associated pass results"
  sed -n '1,80p' "$TMP/pass-detail"
fi

expect_failure "parse diagnostic" "TLC-PARSE-0001" \
  check tests/diagnostics/D01_ParseError.tl --nostdlib --color never
printf 'module InvalidUtf8;\377' >"$TMP/invalid-utf8.tl"
expect_failure "malformed UTF-8 source diagnostic" "TLC-SOURCE-0013" \
  check "$TMP/invalid-utf8.tl" --nostdlib --color never
expect_failure "type diagnostic" "TLC-TYPE-0001" \
  check tests/diagnostics/D02_TypeMismatch.tl --color never
expect_failure "safety diagnostic" "TLC-SAFE-0001" \
  check tests/diagnostics/D04_SafetyCoverage.tl --color never
expect_failure "native target entry diagnostic" "TLC-TARGET-0002" \
  build tests/diagnostics/D03_EntryArity.tl --entry missing --backend native --color never
expect_failure "missing intrinsic target provider diagnostic" "TLC-TARGET-0003" \
  build tests/conformance/programs/C29_MissingIntrinsicValueProvider.tl \
    --entry run_all --backend native --color never

NO_COLOR=1 TERM=dumb "$TULAM_BIN" check tests/diagnostics/D01_ParseError.tl --nostdlib \
  >"$TMP/out" 2>"$TMP/err" || true
if LC_ALL=C rg -q $'\033' "$TMP/err"; then
  fail "NO_COLOR suppresses ANSI"
else
  pass "NO_COLOR suppresses ANSI"
fi

"$TULAM_BIN" check tests/diagnostics/D01_ParseError.tl --nostdlib \
  --message-format jsonl --color always >"$TMP/out" 2>"$TMP/jsonl" || true
if python3 - "$TMP/jsonl" <<'PY'
import json, pathlib, sys
lines = [line for line in pathlib.Path(sys.argv[1]).read_text().splitlines() if line.strip()]
assert lines
for line in lines:
    value = json.loads(line)
    assert value["kind"] in {"diagnostic", "event"}
diagnostics = [value for value in map(json.loads, lines) if value["kind"] == "diagnostic"]
assert diagnostics
for value in diagnostics:
    assert "stage" in value and "category" in value and "primary" in value
    assert "labels" in value and "fixes" in value and "related" in value
PY
then pass "JSON Lines is parseable"; else fail "JSON Lines is parseable"; fi

"$TULAM_BIN" check tests/diagnostics/D01_ParseError.tl --nostdlib \
  --message-format sarif --color always >"$TMP/out" 2>"$TMP/sarif" || true
if python3 - "$TMP/sarif" <<'PY'
import json, pathlib, sys
value = json.loads(pathlib.Path(sys.argv[1]).read_text())
assert value["version"] == "2.1.0"
assert value["runs"][0]["results"]
PY
then pass "SARIF is parseable"; else fail "SARIF is parseable"; fi

"$TULAM_BIN" check tests/diagnostics/D01_ParseError.tl --nostdlib \
  --diagnostic-detail concise --verbosity errors --color never >"$TMP/out" 2>"$TMP/concise" || true
if test "$(wc -l < "$TMP/concise" | tr -d ' ')" -eq 1; then
  pass "concise diagnostics are one line"
else
  fail "concise diagnostics are one line"
fi

"$TULAM_BIN" check tests/diagnostics/D01_ParseError.tl --nostdlib \
  --diagnostic-detail detailed --color never >"$TMP/out" 2>"$TMP/detailed" || true
if rg -q --fixed-strings "help:" "$TMP/detailed"; then
  pass "detailed diagnostics include help"
else
  fail "detailed diagnostics include help"
fi

"$TULAM_BIN" check tests/diagnostics/D01_ParseError.tl --nostdlib \
  --diagnostic-detail explain --color never >"$TMP/out" 2>"$TMP/explain" || true
if rg -q --fixed-strings "explanation:" "$TMP/explain"; then
  pass "explain diagnostics include registered explanation"
else
  fail "explain diagnostics include registered explanation"
fi

"$TULAM_BIN" check tests/diagnostics/D01_ParseError.tl --nostdlib \
  --message-format short --verbosity errors --color always >"$TMP/out" 2>"$TMP/short" || true
if test "$(wc -l < "$TMP/short" | tr -d ' ')" -eq 1 && ! LC_ALL=C rg -q $'\033' "$TMP/short"; then
  pass "short diagnostics are one plain line"
else
  fail "short diagnostics are one plain line"
fi

"$TULAM_BIN" check tests/diagnostics/D01_ParseError.tl --nostdlib \
  --color always >"$TMP/out" 2>"$TMP/color" || true
if LC_ALL=C rg -q $'\033' "$TMP/color"; then
  pass "forced color emits ANSI"
else
  fail "forced color emits ANSI"
fi

if "$TULAM_BIN" check tests/diagnostics/D05_StandaloneValid.tl --nostdlib \
    --verbosity trace --message-format jsonl >"$TMP/out" 2>"$TMP/events" && \
    python3 - "$TMP/events" <<'PY'
import json, pathlib, sys
values = [json.loads(line) for line in pathlib.Path(sys.argv[1]).read_text().splitlines() if line.strip()]
events = [value for value in values if value.get("kind") == "event"]
assert events
assert any(value.get("event") == "pass-started" for value in events)
assert all("stage" in value and "fields" in value for value in events)
PY
then pass "trace events are structured"; else fail "trace events are structured"; fi

if "$TULAM_BIN" build tests/diagnostics/D05_StandaloneValid.tl \
    --backend native --entry main --output "$TMP/trace-native" \
    --verbosity trace --diagnostic-detail detailed --message-format jsonl \
    >"$TMP/out" 2>"$TMP/native-trace" && \
    python3 - "$TMP/native-trace" <<'PY'
import json, pathlib, sys
values = [json.loads(line) for line in pathlib.Path(sys.argv[1]).read_text().splitlines() if line.strip()]
finished = {
    value.get("name"): value
    for value in values
    if value.get("kind") == "event" and value.get("event") == "pass-finished"
}
required = {
    "target.plan", "clm.lower", "effects.elaborate", "clm.verify",
    "clm.optimize", "clm.verify-optimized", "provider.freeze", "lir.lower", "llvm.emit", "toolchain.clang",
    "ownership.verify", "ownership.reuse", "ownership.verify-reuse", "ownership.optimize-lir", "ownership.materialize",
}
assert required <= finished.keys(), required - finished.keys()
assert all(finished[name].get("durationSeconds") is not None for name in required)
names = [value.get("name") for value in values if value.get("event") == "pass-finished"]
for before, after in [
    ("effects.elaborate","clm.verify"), ("clm.verify","clm.optimize"),
    ("clm.optimize","clm.verify-optimized"), ("clm.verify-optimized","provider.freeze"),
    ("ownership.verify","ownership.reuse"), ("ownership.reuse","ownership.verify-reuse"),
    ("ownership.verify-reuse","lir.lower"), ("lir.lower","ownership.optimize-lir"),
    ("ownership.optimize-lir","ownership.materialize"), ("ownership.materialize","llvm.emit"),
]:
    assert names.index(before) < names.index(after), (before,after)

runtime_functions = [
    value for value in values
    if value.get("kind") == "event" and value.get("name") == "runtime-function"
]
assert runtime_functions
assert any("providerDecisions" in value.get("fields", {}) for value in runtime_functions)
provider_plans = [
    value for value in values
    if value.get("kind") == "event" and value.get("name") == "provider-plan"
]
assert provider_plans
assert any(
    value.get("fields", {}).get("status") == "valid"
    and int(value.get("fields", {}).get("representations", "0")) > 0
    and "operations" in value.get("fields", {})
    for value in provider_plans
)
assert not any(value.get("code") == "TLC-DEBUG-0001" for value in values)
PY
then pass "native trace covers forced canonical pass boundaries without IR dumps"; else fail "native trace covers forced canonical pass boundaries without IR dumps"; fi

if "$TULAM_BIN" build tests/diagnostics/D05_StandaloneValid.tl \
    --backend native --entry main --output "$TMP/remarks-native" \
    --remarks all --color never >"$TMP/out" 2>"$TMP/remarks" && \
    rg -q --fixed-strings "TLC-OPT-0003" "$TMP/remarks"; then
  pass "optimization remarks are selectable"
else
  fail "optimization remarks are selectable"
fi

if test ! -s "$TMP/out"; then
  pass "check keeps stdout clean"
else
  fail "check keeps stdout clean"
fi

if "$TULAM_BIN" explain TLC-TYPE-0001 >"$TMP/explain-command" 2>"$TMP/err" && \
    rg -q --fixed-strings "TLC-TYPE-0001" "$TMP/explain-command"; then
  pass "diagnostic explanations are discoverable"
else
  fail "diagnostic explanations are discoverable"
fi

if "$TULAM_BIN" stages >"$TMP/stages" 2>"$TMP/err" && \
    rg -q --fixed-strings $'laziness\tStagePlanned' "$TMP/stages" && \
    rg -q --fixed-strings $'interop\tStageFoundation' "$TMP/stages"; then
  pass "implemented and future stages are discoverable"
else
  fail "implemented and future stages are discoverable"
fi

printf '\nDiagnostics: %s passed, %s failed\n' "$passed" "$failed"
test "$failed" -eq 0
