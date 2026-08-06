# Surface Language Conformance Suite

This suite is the executable acceptance specification for the complete surface
language in `doc/LanguageReference.md`. It intentionally contains both the
implemented language and normative programs for work that has not landed yet.

Run the regression gate:

```bash
./tests/run_conformance.sh
```

The default command first runs `stack build` so the gate cannot accidentally
test a stale compiler binary. On macOS, GHC may invoke `clang` while compiling
and linking that build. The runner reports this as a setup step before case
execution. After building once, skip that setup when no compiler source changed:

```bash
./tests/run_conformance.sh --no-build
```

All programs in `tests/run_phase_programs.sh` are registered directly in this
catalog and therefore run as part of the main command. The phase script is only
a faster focused subset for work on Phases 0-4; it is not an additional
language-acceptance requirement.

The default catalog contains front-end and LLVM native rows. LLVM native is the
sole reference execution target; the legacy bytecode VM is not part of this
gate.

Known conformance gaps are reported as `XFAIL`; regressions and unexpected
successes make the command fail. To make every remaining gap fail the command,
use the completion gate:

```bash
./tests/run_conformance.sh --require-complete
```

Useful focused runs:

```bash
./tests/run_conformance.sh --backend llvm
./tests/run_conformance.sh --family effects
./tests/run_conformance.sh --case 'pi-*'
./tests/run_conformance.sh --implemented-only
./tests/run_conformance.sh --list
```

The planned Phase 5 gate is already executable as a test-first specification:
15 positive programs define 46 required LLVM assertions and 18 negative
programs define required static rejections. Run exactly that 33-case family
while implementing effects with:

```bash
./tests/run_conformance.sh --family effects --no-build
```

`plannedPhaseGates[].coverageAreas` assigns every Phase 5 case to a semantic
obligation. Catalog validation rejects zero-assertion positives, an undersized
positive or negative matrix, unowned Phase 5 gaps, unknown cases, or a gate case
that is not represented in the matrix. Cross-phase laziness, target, and
concurrency interactions remain explicit obligations under
`deferredInteractions` and retain their own implementation-phase ownership.
`blockedCoverage` records contracts that cannot receive honest source programs
until their programmer-visible rule or standard-library API is explicitly
approved; those entries are never counted as covered cases.

The runner builds the compiler unless `--no-build` is supplied. It writes a
machine-readable report to `tests/conformance/results/latest.json` by default
and always runs every selected case instead of stopping at the first failure.
Front-end and LLVM rows share the same worker pool; each LLVM row gets an
isolated temporary artifact, so native compilation is safe to run in parallel.
The default is two workers. Override it when appropriate for the machine:

```bash
./tests/run_conformance.sh --no-build --jobs 4
```

## Result meanings

| Result | Meaning |
|--------|---------|
| `PASS` | Current behavior satisfies the normative expectation. |
| `XFAIL` | A catalogued implementation gap was reproduced. |
| `FAIL` | A behavior expected to work regressed or failed differently. |
| `XPASS` | A known gap now works and its catalog entry must be promoted. |
| `SKIP` | The case does not apply to the selected backend or required tool. |

`catalog.json` separately records the normative expectation and the current
baseline. A valid future program is still normatively `execute` even when its
baseline is `xfail`. Likewise, removed syntax is normatively `reject` even when
the current parser still accepts it.

## Adding a feature

1. Update `doc/LanguageReference.md` first.
2. Add the feature to the catalog and associate it with at least two independent
   real `.tl` cases. Copied or renamed scenarios share an `independenceGroup`
   and count once.
3. Add positive execution, invalid rejection, and backend cases appropriate to
   the feature's semantics.
4. Use `baseline: "xfail"` only for a named item in
   `doc/ImplementationPlan.md`, with an observed stage and diagnostic pattern.
5. Run the default and `--require-complete` gates and inspect the JSON report.

A completed phase must also be listed in `completedPhaseGates`, with multiple
passing LLVM execution cases and multiple pinned rejection cases. Haskell tests
do not substitute for either side of that gate.

Before implementation begins, register the same matrix in
`plannedPhaseGates`. Planned positive cases must already target LLVM and declare
at least one assertion; planned negative cases must already expect rejection.
Each planned case must belong to an enforced coverage area. This makes the
completion boundary executable before compiler work can shift it.

Do not change a normative expectation to preserve an implementation quirk.
