#!/usr/bin/env python3
"""Run the complete Tulam surface-language conformance catalog."""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
import fnmatch
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import time
from typing import Any


ROOT = Path(__file__).resolve().parents[2]
CATALOG_PATH = ROOT / "tests" / "conformance" / "catalog.json"
MANIFEST_PATH = ROOT / "tests" / "manifest.json"
DEFAULT_REPORT = ROOT / "tests" / "conformance" / "results" / "latest.json"
ANSI_RE = re.compile(r"\x1b\[[0-9;]*m")

FATAL_PATTERNS = (
    r"error\[TLC-[A-Z]+-[0-9]{4}\]",
    r"There were parsing errors",
    r"\[Parse\].*Error",
    r"Error loading .*parse error",
    r"\[TC\].*type error\(s\).*(?:Halting|halting)",
    r"Halting before CLM generation",
    r"halting before (?:type checking|CLM generation)",
    r"Compilation blocked after strict front-end failure",
    r"Compile error:",
    r"Runtime error:",
    r"Monomorphization failed",
    r"unresolved implicit dispatch",
    r"CLM boundary failed",
    r"Target .*invalid expression",
    r"positivity check failed",
    r"coverage check failed",
)
FATAL_RE = re.compile("|".join(FATAL_PATTERNS), re.IGNORECASE | re.DOTALL)


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Run the normative Tulam surface-language acceptance suite."
    )
    parser.add_argument(
        "--backend",
        choices=("all", "frontend", "llvm"),
        default="all",
        help="run only one conformance layer (default: all)",
    )
    parser.add_argument("--case", default="*", help="case id glob")
    parser.add_argument("--family", default="*", help="feature-family id glob")
    parser.add_argument(
        "--implemented-only",
        action="store_true",
        help="run only baseline PASS cases",
    )
    parser.add_argument(
        "--require-complete",
        action="store_true",
        help="return failure while any selected XFAIL remains",
    )
    parser.add_argument("--list", action="store_true", help="list selected cases")
    parser.add_argument(
        "--list-phase-programs",
        action="store_true",
        help=argparse.SUPPRESS,
    )
    parser.add_argument(
        "--focused-phase-programs",
        action="store_true",
        help=argparse.SUPPRESS,
    )
    parser.add_argument("--no-build", action="store_true", help="do not run stack build")
    parser.add_argument("--tulam-bin", type=Path, help="use an existing compiler binary")
    parser.add_argument("--report", type=Path, default=DEFAULT_REPORT)
    parser.add_argument("--timeout", type=int, default=180, help="seconds per compiler step")
    parser.add_argument(
        "--jobs",
        type=int,
        default=min(8, os.cpu_count() or 1),
        help="parallel compiler jobs (default: up to 8)",
    )
    return parser.parse_args()


def load_catalog() -> dict[str, Any]:
    with CATALOG_PATH.open(encoding="utf-8") as stream:
        catalog = json.load(stream)
    validate_catalog(catalog)
    return catalog


def validate_catalog(catalog: dict[str, Any]) -> None:
    if catalog.get("schemaVersion") != 2:
        raise ValueError("catalog schemaVersion must be 2")

    families = {item["id"]: item for item in catalog["families"]}
    features = {item["id"]: item for item in catalog["features"]}
    cases = catalog["cases"]
    cases_by_id = {case["id"]: case for case in cases}
    coverage_policy = catalog.get("coveragePolicy", {})
    minimum_independent = coverage_policy.get(
        "minimumIndependentCasesPerFeature", 2
    )
    case_ids = [case["id"] for case in cases]
    if len(case_ids) != len(set(case_ids)):
        raise ValueError("duplicate conformance case id")
    if len(features) != len(catalog["features"]):
        raise ValueError("duplicate conformance feature id")
    source_files = [case["file"] for case in cases]
    if len(source_files) != len(set(source_files)):
        raise ValueError("each conformance case must use a distinct source program")

    # Syntax-only migration evidence remains visible in the authoritative source
    # inventory. It cannot count as native conformance or waive an existing row.
    syntax_programs = catalog.get("syntaxMigrationPrograms", [])
    for program in syntax_programs:
        if not (ROOT / program["file"]).is_file():
            raise ValueError(f"missing syntax migration source: {program['file']}")
        if program["id"] in case_ids or program["file"] in source_files:
            raise ValueError("syntax migration sources must have distinct inventory identities")
        if any(feature not in features for feature in program["features"]):
            raise ValueError("syntax migration source names an unknown feature")
        acceptance = program.get("plannedAcceptance", {})
        if acceptance.get("syntax") != "strict-complete" or acceptance.get("llvm", {}).get("assertions", 0) <= 0:
            raise ValueError("syntax migration programs must retain planned strict/native acceptance")

    coverage: dict[str, set[str]] = {feature_id: set() for feature_id in features}
    family_cases: dict[str, set[str]] = {family_id: set() for family_id in families}
    for case in cases:
        source = ROOT / case["file"]
        if not source.is_file():
            raise ValueError(f"missing case source: {case['file']}")
        if case["expectation"] not in ("execute", "reject"):
            raise ValueError(f"invalid expectation for {case['id']}")
        if case["baseline"] == "xfail" and "knownGap" not in case:
            raise ValueError(f"xfail case lacks knownGap: {case['id']}")
        if case["baseline"] == "xfail":
            gap = case["knownGap"]
            if not gap.get("observedStage") or not gap.get("observedPattern"):
                raise ValueError(f"xfail case lacks an observed stage/diagnostic pin: {case['id']}")
        output_sequence = case.get("outputSequence", [])
        if (not isinstance(output_sequence, list)
                or any(not isinstance(pattern, str) or not pattern
                       for pattern in output_sequence)):
            raise ValueError(f"invalid output sequence for {case['id']}")
        for pattern in output_sequence:
            try:
                re.compile(pattern)
            except re.error as error:
                raise ValueError(
                    f"invalid output regex for {case['id']}: {error}"
                ) from error
        for feature_id in case["features"]:
            if feature_id not in features:
                raise ValueError(f"unknown feature {feature_id} in {case['id']}")
            coverage[feature_id].add(case.get("independenceGroup", case["id"]))
            family_cases[features[feature_id]["family"]].add(case["id"])

    focused_cases = [case for case in cases if "focusedPhase" in case]
    focused_phases = {case["focusedPhase"] for case in focused_cases}
    declared_phases = [
        gate["phase"]
        for gate_name in ("completedPhaseGates", "plannedPhaseGates")
        for gate in catalog.get(gate_name, [])
    ]
    declared_through = max(declared_phases)
    expected_focused_phases = set(range(declared_through + 1))
    if focused_phases != expected_focused_phases:
        raise ValueError(
            "focused phase programs must cover declared Phases 0 through "
            f"{declared_through}"
        )
    completed_phases = {
        gate["phase"] for gate in catalog.get("completedPhaseGates", [])
    }
    planned_phases = {
        gate["phase"] for gate in catalog.get("plannedPhaseGates", [])
    }
    for case in focused_cases:
        phase = case["focusedPhase"]
        common_invalid = (case["expectation"] != "execute"
                or "llvm" not in case["targets"]
                or "llvm" not in case.get("assertions", {}))
        if common_invalid:
            raise ValueError(
                f"focused phase case {case['id']} must define LLVM execution"
            )
        if phase in completed_phases and case["baseline"] != "pass":
            raise ValueError(
                f"focused completed-phase case {case['id']} must pass LLVM execution"
            )
        if (phase in planned_phases and case["baseline"] == "xfail"
                and case.get("knownGap", {}).get("phase") != phase):
            raise ValueError(
                f"focused planned-phase case {case['id']} has the wrong gap owner"
            )

    undercovered = [
        f"{feature_id} ({len(groups)}/{minimum_independent})"
        for feature_id, groups in coverage.items()
        if len(groups) < minimum_independent
    ]
    if undercovered:
        raise ValueError(
            "features lack independent Tulam programs: " + ", ".join(undercovered)
        )
    for family_id, family in families.items():
        found = len(family_cases[family_id])
        required = family.get("minimumCases", 2)
        if found < required:
            raise ValueError(
                f"family {family_id} has {found} cases; at least {required} required"
            )

    for gate in catalog.get("completedPhaseGates", []):
        phase = gate["phase"]
        positive_ids = gate.get("positiveCases", [])
        negative_ids = gate.get("negativeCases", [])
        if len(set(positive_ids)) < 2 or len(set(negative_ids)) < 2:
            raise ValueError(
                f"completed phase {phase} needs multiple positive and negative programs"
            )
        for case_id in positive_ids:
            case = cases_by_id.get(case_id)
            if case is None:
                raise ValueError(f"completed phase {phase} has unknown case {case_id}")
            if (case["baseline"] != "pass" or case["expectation"] != "execute"
                    or "llvm" not in case["targets"]):
                raise ValueError(
                    f"completed phase {phase} positive case {case_id} must pass LLVM execution"
                )
        for case_id in negative_ids:
            case = cases_by_id.get(case_id)
            if case is None:
                raise ValueError(f"completed phase {phase} has unknown case {case_id}")
            if case["baseline"] != "pass" or case["expectation"] != "reject":
                raise ValueError(
                    f"completed phase {phase} negative case {case_id} must pass rejection"
                )

    for gate in catalog.get("plannedPhaseGates", []):
        phase = gate["phase"]
        positive_ids = gate.get("positiveCases", [])
        negative_ids = gate.get("negativeCases", [])
        minimum_positive = gate.get("minimumPositiveCases", 2)
        minimum_negative = gate.get("minimumNegativeCases", 2)
        if (len(set(positive_ids)) < minimum_positive
                or len(set(negative_ids)) < minimum_negative):
            raise ValueError(
                f"planned phase {phase} needs at least {minimum_positive} positive "
                f"and {minimum_negative} negative programs"
            )
        if (len(positive_ids) != len(set(positive_ids))
                or len(negative_ids) != len(set(negative_ids))
                or set(positive_ids) & set(negative_ids)):
            raise ValueError(f"planned phase {phase} has duplicate or conflicting case ids")
        gate_ids = set(positive_ids) | set(negative_ids)
        for case_id in positive_ids:
            case = cases_by_id.get(case_id)
            if case is None:
                raise ValueError(f"planned phase {phase} has unknown case {case_id}")
            if (case["expectation"] != "execute" or "llvm" not in case["targets"]
                    or not isinstance(case.get("assertions", {}).get("llvm"), int)
                    or case["assertions"]["llvm"] <= 0):
                raise ValueError(
                    f"planned phase {phase} positive case {case_id} must define "
                    "at least one LLVM assertion"
                )
            if (case["baseline"] == "xfail"
                    and case["knownGap"].get("phase") != phase):
                raise ValueError(
                    f"planned phase {phase} case {case_id} belongs to another gap phase"
                )

        coverage_areas = gate.get("coverageAreas", [])
        area_ids = [area["id"] for area in coverage_areas]
        if not coverage_areas or len(area_ids) != len(set(area_ids)):
            raise ValueError(
                f"planned phase {phase} needs uniquely named coverage areas"
            )
        covered_ids: set[str] = set()
        for area in coverage_areas:
            area_case_ids = area.get("cases", [])
            minimum_cases = area.get("minimumCases", 2)
            if len(set(area_case_ids)) < minimum_cases:
                raise ValueError(
                    f"planned phase {phase} coverage area {area['id']} needs "
                    f"at least {minimum_cases} independent programs"
                )
            unknown = set(area_case_ids) - gate_ids
            if unknown:
                raise ValueError(
                    f"planned phase {phase} coverage area {area['id']} references "
                    f"cases outside its gate: {', '.join(sorted(unknown))}"
                )
            covered_ids.update(area_case_ids)
        uncovered = gate_ids - covered_ids
        if uncovered:
            raise ValueError(
                f"planned phase {phase} gate cases lack a coverage area: "
                + ", ".join(sorted(uncovered))
            )

        deferred_interactions = gate.get("deferredInteractions", [])
        deferred_ids = [interaction.get("id") for interaction in deferred_interactions]
        if len(deferred_ids) != len(set(deferred_ids)):
            raise ValueError(f"planned phase {phase} has duplicate deferred interactions")
        for interaction in deferred_interactions:
            owner_phases = interaction.get("ownerPhases", [])
            interaction_ids = interaction.get("cases", [])
            if (not interaction.get("id") or not owner_phases
                    or not interaction.get("status")
                    or not interaction.get("reason")):
                raise ValueError(
                    f"planned phase {phase} has incomplete deferred interaction "
                    f"{interaction.get('id', '<unnamed>')}"
                )
            unknown = set(interaction_ids) - set(cases_by_id)
            if unknown:
                raise ValueError(
                    f"planned phase {phase} deferred interaction "
                    f"{interaction['id']} has unknown cases: "
                    + ", ".join(sorted(unknown))
                )

        blocked_coverage = gate.get("blockedCoverage", [])
        blocked_ids = [blocked.get("id") for blocked in blocked_coverage]
        if len(blocked_ids) != len(set(blocked_ids)):
            raise ValueError(f"planned phase {phase} has duplicate blocked coverage")
        for blocked in blocked_coverage:
            if (not blocked.get("id") or not blocked.get("approvalRequired")
                    or not blocked.get("reason")):
                raise ValueError(
                    f"planned phase {phase} has an incomplete blocked-coverage entry"
                )

        unowned_gaps = {
            case["id"]
            for case in cases
            if case.get("baseline") == "xfail"
            and case.get("knownGap", {}).get("phase") == phase
        } - gate_ids
        if unowned_gaps:
            raise ValueError(
                f"phase {phase} known gaps are absent from its planned gate: "
                + ", ".join(sorted(unowned_gaps))
            )
        for case_id in negative_ids:
            case = cases_by_id.get(case_id)
            if case is None:
                raise ValueError(f"planned phase {phase} has unknown case {case_id}")
            if case["expectation"] != "reject":
                raise ValueError(
                    f"planned phase {phase} negative case {case_id} must reject"
                )
            if (case["baseline"] == "xfail"
                    and case["knownGap"].get("phase") != phase):
                raise ValueError(
                    f"planned phase {phase} case {case_id} belongs to another gap phase"
                )


def run_process(
    command: list[str], *, input_text: str | None = None, timeout: int
) -> tuple[int, str, float]:
    started = time.monotonic()
    try:
        completed = subprocess.run(
            command,
            cwd=ROOT,
            input=input_text,
            text=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            timeout=timeout,
            check=False,
        )
        output = ANSI_RE.sub("", completed.stdout)
        return completed.returncode, output, time.monotonic() - started
    except subprocess.TimeoutExpired as exc:
        partial = exc.stdout or ""
        if isinstance(partial, bytes):
            partial = partial.decode(errors="replace")
        return 124, ANSI_RE.sub("", partial) + "\nTIMEOUT", time.monotonic() - started


def resolve_compiler(args: argparse.Namespace) -> Path:
    requested = args.tulam_bin or (Path(os.environ["TULAM_BIN"]) if "TULAM_BIN" in os.environ else None)
    if requested:
        path = requested if requested.is_absolute() else ROOT / requested
        if not path.is_file():
            raise RuntimeError(f"compiler binary does not exist: {path}")
        print(f"[setup] Using existing compiler: {path}", flush=True)
        return path

    if args.no_build:
        candidates = list((ROOT / ".stack-work" / "install").glob("*/*/*/bin/tulam"))
        if not candidates:
            raise RuntimeError(
                "--no-build requested, but no built Tulam compiler was found; "
                "run stack build once"
            )
        candidate = max(candidates, key=lambda path: path.stat().st_mtime)
        print(f"[setup] Compiler build skipped; using {candidate}", flush=True)
        return candidate

    print(
        "[setup] Building the Tulam compiler with Stack "
        "(GHC may invoke clang while compiling and linking)...",
        flush=True,
    )
    status, output, duration = run_process(
        ["stack", "build"],
        timeout=max(args.timeout, 600),
    )
    if status != 0:
        raise RuntimeError("stack build failed:\n" + tail(output, 30))
    print(f"[setup] Compiler build complete ({duration:.1f}s).", flush=True)

    status, output, _ = run_process(
        ["stack", "path", "--local-install-root"], timeout=args.timeout
    )
    if status != 0:
        raise RuntimeError("could not locate stack install root:\n" + tail(output, 20))
    candidate = Path(output.strip().splitlines()[-1]) / "bin" / "tulam"
    if not candidate.is_file():
        raise RuntimeError(f"compiler binary not found at {candidate}")
    return candidate


def tail(text: str, count: int) -> str:
    return "\n".join(text.rstrip().splitlines()[-count:])


def classify_stage(output: str, status: int, requested: str) -> str:
    lowered = output.lower()
    if status == 124:
        return "timeout"
    if "tlc-parse-" in lowered or "parsing errors" in lowered or "[parse]" in lowered:
        return "parse"
    if "positivity" in lowered:
        return "positivity"
    if "termination" in lowered and "halting" in lowered:
        return "termination"
    if "coverage" in lowered and ("error" in lowered or "halting" in lowered):
        return "coverage"
    if "tlc-type-" in lowered or "[tc]" in lowered or "type error" in lowered or "strict front-end" in lowered:
        return "type"
    if "tlc-target-" in lowered or ("target " in lowered and "invalid expression" in lowered):
        return "target"
    if ("tlc-mono-" in lowered or "tlc-clm-" in lowered
            or "monomorphization" in lowered or "clm boundary" in lowered
            or "implicit dispatch" in lowered):
        return "lowering"
    if ("tlc-llvm-" in lowered or "tlc-tool-" in lowered
            or "compile error:" in lowered or (requested == "llvm" and status != 0)):
        return "backend"
    if ("tlc-run-" in lowered or "runtime error:" in lowered
            or (requested == "llvm" and status != 0)):
        return "runtime"
    return requested


def compiler_input(case: dict[str, Any], target: str) -> str | None:
    return None


def compiler_command(
    compiler: Path,
    case: dict[str, Any],
    target: str,
    native_binary: Path | None,
) -> list[str]:
    feedback = [
        "--diagnostic-detail", "normal",
        "--verbosity", "normal",
        "--color", "never",
    ]
    # The suite already parallelizes independent compiler processes. The
    # executable defaults to -N, so leaving it unchanged multiplies every
    # worker by the host core count and makes the suite slower under load.
    worker_rts = ["+RTS", "-N1", "-RTS"]
    if target == "frontend":
        return [str(compiler), "check", case["file"], *feedback, *worker_rts]
    if target == "llvm" and native_binary is not None:
        return [
            str(compiler),
            "build", case["file"],
            "--backend", "native",
            "--entry", case.get("entry", "run_all"),
            "--output", str(native_binary),
            "--fp-contract=off",
            *feedback,
            *worker_rts,
        ]
    raise ValueError(target)


def observe_case(
    compiler: Path,
    case: dict[str, Any],
    target: str,
    timeout: int,
    native_binary: Path | None,
) -> dict[str, Any]:
    status, compile_output, duration = run_process(
        compiler_command(compiler, case, target, native_binary),
        input_text=compiler_input(case, target),
        timeout=timeout,
    )
    output = compile_output
    run_status: int | None = None
    if (
        target == "llvm"
        and status == 0
        and native_binary is not None
        and native_binary.is_file()
        and not FATAL_RE.search(compile_output)
    ):
        run_status, run_output, run_duration = run_process(
            [str(native_binary)], timeout=timeout
        )
        output += "\n--- native execution ---\n" + run_output
        duration += run_duration

    fatal = bool(FATAL_RE.search(output)) or status not in (0, None) or run_status not in (0, None)
    pass_count = len(re.findall(r"\bPASS:", output))
    fail_count = len(re.findall(r"\bFAIL:", output))
    loaded = (
        "successfully loaded" in output
        or f"[driver] Loading file: {case['file']}" in output
    )
    compiled = target != "llvm" or (
        native_binary is not None and native_binary.is_file()
    )
    return {
        "commandStatus": status,
        "runStatus": run_status,
        "durationSeconds": round(duration, 3),
        "stage": classify_stage(output, run_status if run_status is not None else status, target),
        "fatal": fatal,
        "loaded": loaded,
        "compiled": compiled,
        "passAssertions": pass_count,
        "failAssertions": fail_count,
        "output": output,
    }


def normative_success(case: dict[str, Any], target: str, observed: dict[str, Any]) -> tuple[bool, str]:
    if case["expectation"] == "reject":
        pattern = case.get("diagnosticPattern")
        rejected = observed["fatal"]
        diagnostic_matches = pattern is None or re.search(pattern, observed["output"], re.IGNORECASE | re.DOTALL)
        if rejected and diagnostic_matches:
            return True, "rejected as specified"
        if not rejected:
            return False, "invalid program was accepted"
        return False, "rejected for a different reason"

    expected_assertions = case.get("assertions", {}).get(target)
    if target == "frontend":
        success = observed["loaded"] and not observed["fatal"]
        return success, "loaded and checked" if success else "front end rejected the program"
    output_sequence_matches = matches_output_sequence(
        case.get("outputSequence", []), observed["output"]
    )
    success = (
        not observed["fatal"]
        and observed["failAssertions"] == 0
        and expected_assertions is not None
        and observed["passAssertions"] == expected_assertions
        and output_sequence_matches
        and (target != "llvm" or observed["runStatus"] == 0)
    )
    if success:
        return True, f"{expected_assertions} assertions passed"
    if observed["fatal"]:
        return False, f"failed during {observed['stage']}"
    if not output_sequence_matches:
        return False, "runtime output did not match the required sequence"
    return False, (
        f"expected {expected_assertions} PASS and 0 FAIL; observed "
        f"{observed['passAssertions']} PASS and {observed['failAssertions']} FAIL"
    )


def matches_output_sequence(patterns: list[str], output: str) -> bool:
    offset = 0
    for pattern in patterns:
        match = re.search(pattern, output[offset:], re.MULTILINE)
        if match is None:
            return False
        offset += match.end()
    return True


def result_status(case: dict[str, Any], met_normative: bool, observed: dict[str, Any]) -> tuple[str, str | None]:
    baseline = case["baseline"]
    if baseline == "pass":
        return ("PASS", None) if met_normative else ("FAIL", None)
    if met_normative:
        return "XPASS", None
    pattern = case["knownGap"].get("observedPattern")
    if pattern and not re.search(pattern, observed["output"], re.IGNORECASE | re.DOTALL):
        return "FAIL", "known gap failed with an unrecognized diagnostic"
    stage = case["knownGap"].get("observedStage")
    if stage and observed["stage"] != stage:
        return "FAIL", f"known gap moved from {stage} to {observed['stage']}"
    return "XFAIL", None


def selected_targets(case: dict[str, Any], requested: str) -> list[str]:
    targets = case.get("targets", ["frontend", "llvm"])
    if requested == "all":
        return targets
    return [requested] if requested in targets else []


def case_families(case: dict[str, Any], feature_map: dict[str, Any]) -> set[str]:
    return {feature_map[feature_id]["family"] for feature_id in case["features"]}


def summarize(results: list[dict[str, Any]]) -> dict[str, int]:
    totals = {name: 0 for name in ("PASS", "XFAIL", "FAIL", "XPASS", "SKIP")}
    for result in results:
        totals[result["status"]] += 1
    return totals


def aggregate_features(
    catalog: dict[str, Any], results: list[dict[str, Any]]
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    by_feature: dict[str, list[dict[str, Any]]] = {
        feature["id"]: [] for feature in catalog["features"]
    }
    for result in results:
        for feature_id in result["features"]:
            by_feature[feature_id].append(result)

    feature_rows = []
    for feature in catalog["features"]:
        feature_results = by_feature[feature["id"]]
        statuses = {result["status"] for result in feature_results}
        if not statuses:
            status = "NOT_RUN"
        elif "FAIL" in statuses:
            status = "FAIL"
        elif "XPASS" in statuses:
            status = "XPASS"
        elif "XFAIL" in statuses and "PASS" in statuses:
            status = "PARTIAL"
        elif "XFAIL" in statuses:
            status = "XFAIL"
        else:
            status = "PASS"
        feature_rows.append(
            {
                **feature,
                "status": status,
                "cases": sorted({result["caseId"] for result in feature_results}),
                "targets": sorted({result["target"] for result in feature_results}),
            }
        )

    family_rows = []
    for family in catalog["families"]:
        members = [row for row in feature_rows if row["family"] == family["id"]]
        counts: dict[str, int] = {}
        for member in members:
            counts[member["status"]] = counts.get(member["status"], 0) + 1
        family_rows.append({**family, "featureCounts": counts})
    return feature_rows, family_rows


def check_manifest_contract(
    catalog: dict[str, Any], totals: dict[str, int], result_count: int
) -> list[str]:
    with MANIFEST_PATH.open(encoding="utf-8") as stream:
        manifest = json.load(stream)
    suite = next(
        (item for item in manifest["suites"] if item["name"] == "surface-language-conformance"),
        None,
    )
    if suite is None:
        return ["tests/manifest.json lacks surface-language-conformance"]
    expected = suite["expected"]
    actual = {
        "features": len(catalog["features"]),
        "programs": len(catalog["cases"]),
        "resultRows": result_count,
        "passRows": totals["PASS"],
        "knownGapRows": totals["XFAIL"],
        "failures": totals["FAIL"],
        "unexpectedPasses": totals["XPASS"],
    }
    return [
        f"manifest {key} expected {expected[key]}, observed {actual[key]}"
        for key in actual
        if expected.get(key) != actual[key]
    ]


def print_result(result: dict[str, Any]) -> None:
    status = result["status"]
    label = f"{result['caseId']} [{result['target']}]"
    print(f"{status:5}  {label:48} {result['detail']}", flush=True)
    if result.get("statusDetail"):
        print(f"       {result['statusDetail']}", flush=True)
    if status in ("FAIL", "XPASS"):
        print("       " + tail(result["observed"]["output"], 8).replace("\n", "\n       "), flush=True)


def execute_task(
    compiler: Path,
    case: dict[str, Any],
    target: str,
    timeout: int,
    order: int,
    native_binary: Path | None,
) -> dict[str, Any]:
    observed = observe_case(
        compiler, case, target, timeout, native_binary
    )
    met_normative, detail = normative_success(case, target, observed)
    status, status_detail = result_status(case, met_normative, observed)
    return {
        "_order": order,
        "caseId": case["id"],
        "file": case["file"],
        "target": target,
        "expectation": case["expectation"],
        "baseline": case["baseline"],
        "status": status,
        "detail": detail,
        "statusDetail": status_detail,
        "features": case["features"],
        "knownGap": case.get("knownGap"),
        "observed": observed,
    }


def main() -> int:
    args = parse_args()
    try:
        catalog = load_catalog()
    except (OSError, ValueError, json.JSONDecodeError) as exc:
        print(f"Catalog error: {exc}", file=sys.stderr)
        return 2

    feature_map = {item["id"]: item for item in catalog["features"]}
    if args.list_phase_programs:
        for case in catalog["cases"]:
            if "focusedPhase" in case:
                print(f"{case['file']}\t{case['assertions']['llvm']}")
        return 0

    cases = []
    for case in catalog["cases"]:
        if args.focused_phase_programs and "focusedPhase" not in case:
            continue
        if not fnmatch.fnmatch(case["id"], args.case):
            continue
        if not any(fnmatch.fnmatch(family, args.family) for family in case_families(case, feature_map)):
            continue
        if args.implemented_only and case["baseline"] != "pass":
            continue
        if not selected_targets(case, args.backend):
            continue
        cases.append(case)

    if args.list:
        for case in cases:
            targets = ",".join(selected_targets(case, args.backend))
            families = ",".join(sorted(case_families(case, feature_map)))
            print(f"{case['id']:38} {case['baseline']:5} {targets:18} {families}")
        print(f"\n{len(cases)} selected cases; {len(catalog['features'])} catalogued features")
        return 0
    if not cases:
        print("No conformance cases selected.", file=sys.stderr)
        return 2

    print("=== Tulam Surface Language Conformance ===", flush=True)
    print(f"Catalog:  {CATALOG_PATH.relative_to(ROOT)}")
    print(f"Cases:    {len(cases)} (all selected cases run; no fail-fast)", flush=True)

    try:
        compiler = resolve_compiler(args)
    except RuntimeError as exc:
        print(str(exc), file=sys.stderr)
        return 2

    print(f"Compiler: {compiler}")
    print(f"Workers:  {max(1, args.jobs)} compiler processes, 1 RTS capability each")
    print("\n=== Cases ===", flush=True)

    results: list[dict[str, Any]] = []
    started = time.monotonic()
    tasks = [
        (order, case, target)
        for order, case in enumerate(cases)
        for target in selected_targets(case, args.backend)
    ]
    with tempfile.TemporaryDirectory(prefix="tulam-conformance-") as temp_dir:
        artifact_dir = Path(temp_dir)
        with ThreadPoolExecutor(max_workers=max(1, args.jobs)) as executor:
            pending = {
                executor.submit(
                    execute_task,
                    compiler,
                    case,
                    target,
                    args.timeout,
                    order,
                    artifact_dir / f"{order:03d}-{case['id']}"
                    if target == "llvm" else None,
                ): (order, case, target)
                for order, case, target in tasks
            }
            for future in as_completed(pending):
                result = future.result()
                results.append(result)
                print_result(result)

    target_order = {"frontend": 0, "llvm": 1}
    results.sort(key=lambda result: (result["_order"], target_order[result["target"]]))
    for result in results:
        del result["_order"]

    totals = summarize(results)
    feature_rows, family_rows = aggregate_features(catalog, results)
    feature_totals: dict[str, int] = {}
    for row in feature_rows:
        feature_totals[row["status"]] = feature_totals.get(row["status"], 0) + 1
    gap_phases: dict[str, int] = {}
    for result in results:
        if result["status"] == "XFAIL" and result.get("knownGap"):
            phase = str(result["knownGap"]["phase"])
            gap_phases[phase] = gap_phases.get(phase, 0) + 1
    elapsed = round(time.monotonic() - started, 3)
    full_selection = (
        args.backend == "all"
        and args.case == "*"
        and args.family == "*"
        and not args.implemented_only
    )
    manifest_errors = check_manifest_contract(catalog, totals, len(results)) if full_selection else []
    report = {
        "schemaVersion": 1,
        "catalog": str(CATALOG_PATH.relative_to(ROOT)),
        "compiler": str(compiler),
        "durationSeconds": elapsed,
        "selection": {
            "backend": args.backend,
            "case": args.case,
            "family": args.family,
            "implementedOnly": args.implemented_only,
            "requireComplete": args.require_complete,
        },
        "totals": totals,
        "featureTotals": feature_totals,
        "knownGapRowsByPhase": gap_phases,
        "manifestErrors": manifest_errors,
        "features": feature_rows,
        "families": family_rows,
        "results": results,
    }
    args.report.parent.mkdir(parents=True, exist_ok=True)
    with args.report.open("w", encoding="utf-8") as stream:
        json.dump(report, stream, indent=2)
        stream.write("\n")

    print("\n=== Summary ===")
    print("  ".join(f"{name} {totals[name]}" for name in ("PASS", "XFAIL", "FAIL", "XPASS", "SKIP")))
    print("Features: " + "  ".join(f"{name} {count}" for name, count in sorted(feature_totals.items())))
    if gap_phases:
        phase_order = sorted(gap_phases, key=lambda phase: int(phase))
        print("Known-gap rows: " + "  ".join(f"Phase {phase}: {gap_phases[phase]}" for phase in phase_order))
    if manifest_errors:
        for error in manifest_errors:
            print(f"Manifest mismatch: {error}")
    print(f"Report: {args.report}")
    print(f"Elapsed: {elapsed:.1f}s")

    failed = totals["FAIL"] > 0 or totals["XPASS"] > 0 or bool(manifest_errors)
    if args.require_complete and totals["XFAIL"] > 0:
        failed = True
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
