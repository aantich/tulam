#!/bin/bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$ROOT_DIR"

programs=(
  "tests/programs/P39_Phase0_Foundations.tl:12"
  "tests/programs/P40_Phase1_ClosedElaboration.tl:15"
  "tests/programs/P40B_Phase1_ClassMethodDispatch.tl:1"
  "tests/programs/P41_Phase2_PiUniverses.tl:9"
  "tests/programs/P41B_Phase2_FirstClassTypeConstructor.tl:1"
  "tests/programs/P42_Phase2_EqualitySubtyping.tl:8"
  "tests/programs/P43_Phase3_TelescopeValues.tl:8"
  "tests/programs/P44_Phase3_DependentTelescopes.tl:8"
  "tests/programs/P45_Phase3_ExistentialPackages.tl:5"
  "tests/programs/P46_Phase3_GADTRefinement.tl:8"
  "tests/programs/P47_Phase3_EqualityRefinement.tl:4"
  "tests/programs/P48_Phase4_EvidenceLaws.tl:8"
  "tests/programs/P49_Phase4_ReprCoherence.tl:8"
  "tests/programs/P50_Phase4_EvidenceResolution.tl:9"
  "tests/programs/P51_Phase4_EvidenceSigma.tl:5"
  "tests/programs/P52_Phase4_LawSafety.tl:5"
  "tests/programs/P53_Phase4_ReprProperties.tl:9"
)

for spec in "${programs[@]}"; do
  file="${spec%:*}"
  expected="${spec##*:}"
  echo ""
  echo "=== Source conformance: $file ==="
  EXPECTED_PASS="$expected" "$SCRIPT_DIR/run_native.sh" "$file"
done

echo ""
echo "All phase source-conformance programs passed (123 native assertions)."
