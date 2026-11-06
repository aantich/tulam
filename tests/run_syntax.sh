#!/bin/bash
set -euo pipefail
ROOT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT_DIR"
TASK_DIR="$(mktemp -d "${TMPDIR:-/tmp}/tulam-syntax.XXXXXX")"
trap 'rm -rf "$TASK_DIR"' EXIT
REPORT_DIR="$ROOT_DIR/tests/syntax/results"
mkdir -p "$REPORT_DIR"
REPORT_PATH="${TULAM_SYNTAX_REPORT:-$REPORT_DIR/latest.json}"
BASELINE_PATH="${TULAM_SYNTAX_BASELINE:-$ROOT_DIR/tests/syntax/legacy-baseline.json.gz}"
REQUIRE_PARITY=0
REFRESH_PATH=""
case "${1:-}" in
    '') ;;
    --require-parity) REQUIRE_PARITY=1 ;;
    --freeze-baseline)
        [[ $# -eq 2 ]] || { echo 'usage: run_syntax.sh --freeze-baseline OUTPUT[.gz]' >&2; exit 2; }
        REFRESH_PATH="$2" ;;
    *) echo 'usage: run_syntax.sh [--require-parity | --freeze-baseline OUTPUT[.gz]]' >&2; exit 2 ;;
esac
if [[ -z "$REFRESH_PATH" && ! -f "$BASELINE_PATH" ]]; then
    echo "Missing pinned legacy baseline: $BASELINE_PATH" >&2
    echo 'Baseline refresh is explicit: run_syntax.sh --freeze-baseline OUTPUT[.gz]' >&2
    exit 2
fi
rg --files -g '*.tl' | LC_ALL=C sort > "$TASK_DIR/corpus.txt"
stack build --test --no-run-tests
if [[ -n "$REFRESH_PATH" ]]; then
    stack exec -- ghc -O2 -package tulam -outputdir "$TASK_DIR/freeze-build" \
        tools/syntax-parity/Freeze.hs -o "$TASK_DIR/freeze"
    "$TASK_DIR/freeze" "$TASK_DIR/corpus.txt" "$TASK_DIR/baseline.json"
    python3 - "$TASK_DIR/baseline.json" "$REFRESH_PATH" <<'PY'
import gzip,pathlib,sys
source,destination=map(pathlib.Path,sys.argv[1:])
content=source.read_bytes()
destination.write_bytes(gzip.compress(content,mtime=0) if destination.suffix=='.gz' else content)
PY
    exit 0
fi
# Reading a pinned baseline never mutates it. A supplied corrupt/stale baseline
# must fail; it is never replaced with the parser being tested.
python3 - "$BASELINE_PATH" "$TASK_DIR/baseline.json" <<'PY'
import gzip,pathlib,sys
content=pathlib.Path(sys.argv[1]).read_bytes()
pathlib.Path(sys.argv[2]).write_bytes(gzip.decompress(content) if content[:2]==b'\x1f\x8b' else content)
PY
stack exec -- ghc -O2 -threaded -rtsopts -package tulam -outputdir "$TASK_DIR/parity-build" \
    tools/syntax-parity/Main.hs -o "$TASK_DIR/parity"
"$TASK_DIR/parity" "$TASK_DIR/corpus.txt" "$TASK_DIR/baseline.json" "$REPORT_PATH" +RTS -T -RTS
stack exec -- ghc -O1 -isrc -outputdir "$TASK_DIR/mutation-build" \
    tools/syntax-parity/VerifyMutations.hs -o "$TASK_DIR/mutations"
"$TASK_DIR/mutations"
# Each public read-only API is checked independently: one expected failure must
# not conceal a different record selector that still permits forgery.
for field in nodeKind strictSyntaxTree snapshotBytes snapshotContentHash snapshotRevision snapshotDocumentId snapshotLineIndex snapshotLocator snapshotRole snapshotOrigin publishedRequest publishedSourceWorld publishedInterfaces sourceWorldFingerprint interfaceId interfaceContentHash; do
    cat > "$TASK_DIR/ForgeSyntax.hs" <<HS
module ForgeSyntax where
import Compiler.Input
import Compiler.Source.Snapshot
import Compiler.Syntax.Tree
import Compiler.Syntax.Verify
forge value replacement = value { $field = replacement }
HS
    if stack exec -- ghc -fno-code -package tulam "$TASK_DIR/ForgeSyntax.hs" > "$TASK_DIR/opacity.log" 2>&1; then
        echo "FAIL: public API permits record-update forgery through $field" >&2
        exit 1
    fi
    if ! rg -q 'not a record selector' "$TASK_DIR/opacity.log"; then
        cat "$TASK_DIR/opacity.log" >&2
        exit 1
    fi
done
if [[ "$REQUIRE_PARITY" == 1 ]]; then
    python3 - "$REPORT_PATH" <<'PY'
import json,sys
report=json.load(open(sys.argv[1]))
gaps=[r['path'] for r in report['rows'] if r['legacyResult']=='accepted' and r['syntaxResult']!='complete']
if gaps:
    print(f'FAIL: {len(gaps)} legacy-accepted files still differ from the canonical grammar',file=sys.stderr)
    sys.exit(1)
# This gates syntax acceptance, not the mandatory successor HIR equivalence.
PY
fi
