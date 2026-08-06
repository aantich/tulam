#!/usr/bin/env bash
set -u

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

source "$ROOT/tests/test_common.sh"
resolve_tulam_compiler "$ROOT"
export TULAM_HOME="$ROOT"

cp -R "$ROOT/tests/projects/basic" "$TMP/basic"
cp -R "$ROOT/tests/projects/local-dependency" "$TMP/local-dependency"
mkdir -p "$TMP/git-pinned"
cp -R "$ROOT/tests/projects/git-pinned/app" "$TMP/git-pinned/app"
cp -R "$ROOT/tests/projects/local-dependency/library" "$TMP/git-pinned/library"

git -C "$TMP/git-pinned/library" init -q
git -C "$TMP/git-pinned/library" config user.name "Tulam Project Test"
git -C "$TMP/git-pinned/library" config user.email "project-test@tulam.invalid"
git -C "$TMP/git-pinned/library" add .
git -C "$TMP/git-pinned/library" commit -q -m "Pinned project fixture"
GIT_REVISION="$(git -C "$TMP/git-pinned/library" rev-parse HEAD)"
sed -e "s|__GIT_URL__|$TMP/git-pinned/library|g" \
    -e "s|__GIT_REVISION__|$GIT_REVISION|g" \
    "$ROOT/tests/projects/git-pinned/app/tulam.project.tl" \
    > "$TMP/git-pinned/app/tulam.project.tl"

passed=0
failed=0

pass() { printf 'PASS %s\n' "$1"; passed=$((passed + 1)); }
fail() { printf 'FAIL %s\n' "$1"; failed=$((failed + 1)); }

expect_success() {
  local label="$1"
  shift
  if "$@" >"$TMP/out" 2>"$TMP/err"; then
    pass "$label"
  else
    fail "$label"
    sed -n '1,24p' "$TMP/err"
  fi
}

expect_output() {
  local label="$1"
  local expected="$2"
  shift 2
  if "$@" >"$TMP/out" 2>"$TMP/err" && rg -q --fixed-strings "$expected" "$TMP/out"; then
    pass "$label"
  else
    fail "$label"
    sed -n '1,24p' "$TMP/out"
    sed -n '1,24p' "$TMP/err"
  fi
}

expect_failure() {
  local label="$1"
  local expected="$2"
  shift 2
  if "$@" >"$TMP/out" 2>"$TMP/err"; then
    fail "$label (unexpected exit 0)"
  elif rg -q --fixed-strings "$expected" "$TMP/err"; then
    pass "$label"
  else
    fail "$label (missing $expected)"
    sed -n '1,30p' "$TMP/err"
  fi
}

expect_output "project summary" "product: app [ProductExecutable]" \
  "$TULAM_BIN" project show --project "$TMP/basic" --color never --verbosity errors

expect_output "dependency-first module graph" "App.Main [project-basic] <- App.Math" \
  "$TULAM_BIN" project graph --project "$TMP/basic" --color never --verbosity errors

expect_success "multi-module project check" \
  "$TULAM_BIN" check --project "$TMP/basic" --color never --verbosity errors

if [ -f "$TMP/basic/tulam.lock" ]; then
  pass "project check writes lockfile"
else
  fail "project check writes lockfile"
fi

expect_success "locked offline project check" \
  "$TULAM_BIN" check --project "$TMP/basic" --locked --offline --color never --verbosity errors

expect_success "project native run" \
  "$TULAM_BIN" run --project "$TMP/basic" --color never --verbosity errors

expect_success "declared TestSuite run" \
  "$TULAM_BIN" test --project "$TMP/basic" --color never --verbosity errors

expect_success "declared Benchmark run" \
  "$TULAM_BIN" run benchmark --project "$TMP/basic" --color never --verbosity errors

expect_success "project native build" \
  "$TULAM_BIN" build --project "$TMP/basic" --output "$TMP/basic-app" \
    --color never --verbosity errors
if [ -x "$TMP/basic-app" ]; then
  pass "project build writes executable artifact"
else
  fail "project build writes executable artifact"
fi

if (cd "$TMP/basic/src/App" && "$TULAM_BIN" project show --color never --verbosity errors) \
    >"$TMP/out" 2>"$TMP/err" && rg -q --fixed-strings "project-basic" "$TMP/out"; then
  pass "nearest-parent project discovery"
else
  fail "nearest-parent project discovery"
  sed -n '1,24p' "$TMP/err"
fi

expect_output "local dependency graph" "Project.Math [project-math]" \
  "$TULAM_BIN" project graph --project "$TMP/local-dependency/app" \
    --color never --verbosity errors

expect_success "local dependency native run" \
  "$TULAM_BIN" run --project "$TMP/local-dependency/app" \
    --color never --verbosity errors

expect_success "Library product check" \
  "$TULAM_BIN" check math --project "$TMP/local-dependency/library" \
    --color never --verbosity errors

expect_failure "standalone Library artifact boundary" "TLC-PROJECT-0021" \
  "$TULAM_BIN" build math --project "$TMP/local-dependency/library" \
    --color never --verbosity errors

if python3 - "$TMP/local-dependency/app/tulam.lock" <<'PY'
import json, pathlib, sys
lock = json.loads(pathlib.Path(sys.argv[1]).read_text())
assert lock["version"] == 1
assert lock["project"] == "project-local-app"
assert len(lock["dependencies"]) == 1
dependency = lock["dependencies"][0]
assert dependency["name"] == "project-math"
assert dependency["source"] == "local:../library"
assert len(dependency["contentHash"]) == 64
PY
then pass "lockfile records deterministic dependency identity";
else fail "lockfile records deterministic dependency identity"; fi

expect_success "exact Git dependency acquisition" \
  "$TULAM_BIN" check --project "$TMP/git-pinned/app" \
    --color never --verbosity errors

if python3 - "$TMP/git-pinned/app/tulam.lock" "$GIT_REVISION" <<'PY'
import json, pathlib, sys
lock = json.loads(pathlib.Path(sys.argv[1]).read_text())
dependency = lock["dependencies"][0]
assert dependency["name"] == "project-math"
assert dependency["revision"] == sys.argv[2]
assert dependency["source"].startswith("git:")
assert len(dependency["contentHash"]) == 64
PY
then pass "Git lock records exact revision and content hash";
else fail "Git lock records exact revision and content hash"; fi

expect_success "locked offline Git dependency run" \
  "$TULAM_BIN" run --project "$TMP/git-pinned/app" --locked --offline \
    --color never --verbosity errors

printf '\n// lock invalidation probe\n' >> "$TMP/basic/tulam.project.tl"
expect_failure "stale lock rejection" "TLC-PROJECT-0013" \
  "$TULAM_BIN" check --project "$TMP/basic" --locked --color never --verbosity errors

expect_success "explicit lock refresh" \
  "$TULAM_BIN" lock --project "$TMP/basic" --color never --verbosity errors
expect_success "refreshed lock validates" \
  "$TULAM_BIN" check --project "$TMP/basic" --locked --offline \
    --color never --verbosity errors

expect_failure "effectful manifest rejection" "TLC-PROJECT-0006" \
  "$TULAM_BIN" project show --project "$ROOT/tests/projects/negative/effectful" \
    --color never --verbosity errors
expect_failure "module path mismatch rejection" "TLC-PROJECT-0015" \
  "$TULAM_BIN" project show --project "$ROOT/tests/projects/negative/path-mismatch" \
    --color never --verbosity errors
expect_failure "missing import rejection" "TLC-PROJECT-0017" \
  "$TULAM_BIN" project show --project "$ROOT/tests/projects/negative/missing-import" \
    --color never --verbosity errors
expect_failure "module cycle rejection" "TLC-PROJECT-0018" \
  "$TULAM_BIN" project show --project "$ROOT/tests/projects/negative/cycle" \
    --color never --verbosity errors
expect_failure "duplicate module rejection" "TLC-PROJECT-0016" \
  "$TULAM_BIN" project show --project "$ROOT/tests/projects/negative/duplicate-module" \
    --color never --verbosity errors
expect_failure "standard-library module shadow rejection" "TLC-PROJECT-0016" \
  "$TULAM_BIN" project show --project "$ROOT/tests/projects/negative/stdlib-overlap" \
    --color never --verbosity errors
expect_failure "unpinned Git revision rejection" "TLC-PROJECT-0012" \
  "$TULAM_BIN" project show --project "$ROOT/tests/projects/negative/unpinned-git" \
    --color never --verbosity errors
expect_failure "unknown product rejection" "TLC-PROJECT-0010" \
  "$TULAM_BIN" check missing-product --project "$ROOT/tests/projects/basic" \
    --color never --verbosity errors
expect_failure "missing project rejection" "TLC-PROJECT-0001" \
  "$TULAM_BIN" project show --project "$TMP/no-project" \
    --color never --verbosity errors

printf '\nProject acceptance: %d passed, %d failed.\n' "$passed" "$failed"
if [ "$failed" -ne 0 ]; then
  exit 1
fi
