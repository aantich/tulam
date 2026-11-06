# Lossless syntax migration checks

Run `./tests/run_syntax.sh` from the repository. It builds the registered syntax
entry point, compares the old module parser against the checked-in
`tests/syntax/legacy-baseline.json.gz`, checks the lossless parser over the same
bytes, tests malformed tree mutations, and confirms that public read APIs cannot
forge snapshots, published inputs, nodes, or `StrictSyntax` through record updates.
`stack test` also runs grammar, range, revision, recovery-edit, and cancellation
tests in `test/SyntaxSpec.hs`.

Normal runs only read the baseline and fail if it is absent. Baseline capture is
an explicit maintenance operation:
`./tests/run_syntax.sh --freeze-baseline /absolute/path/candidate.json.gz`.
Review the candidate against the retained baseline before replacing the pin;
never refresh it merely to make a changed parser result pass. Gzip output is
deterministic. The November 2026 extension preserves all 371 historical records
exactly and adds only the two new source fixtures.
Duplicate baseline records or a changed corpus path set also fail comparison.

Use `TULAM_SYNTAX_BASELINE=/absolute/path/baseline.json[.gz]` to compare against a
different retained result. The harness checks source hashes and the full old
parser output/diagnostic; it never refreshes the baseline during a check.
`TULAM_SYNTAX_REPORT` selects the output JSON path. Default reports are under
`tests/syntax/results/` and are ignored by Git.

The corpus protocol deliberately uses `ModuleEntry` for both parsers on every
file, including manifest fixtures. `ExpressionEntry`, `DeclarationEntry`, and
`TypeEntry` have separate grammar tests. This avoids comparing a legacy module
parse against a replacement expression parse and mistaking the difference for
semantic progress.

The ordinary run fails on structural violations, byte loss, changed baseline
results, cancellation, or exhausted work. It records every canonical/legacy
acceptance difference. `--require-parity` also fails while any legacy-accepted
file is not complete canonical syntax. Neither mode claims semantic equivalence:
that requires the successor HIR contract and remains mandatory before replacing
the production parser.

`catalog.json` registers the list/vector literal-pattern programs separately in
`syntaxMigrationPrograms`. Their canonical module syntax must be complete in
every ordinary run. Their planned LLVM assertion counts do not count as native
passes or XFAIL rows: production still uses the legacy parser, and syntax-only
acceptance cannot complete a surface feature or the SF migration.

The report records canonical construction plus fully completed verification time, allocated
bytes, work counters, source-shaped node kinds, raw operator/literal lexemes,
and structured diagnostics with revision-bound byte ranges. Legacy timing
includes rendering the old AST to force and freeze its result; it is not an
apples-to-apples performance comparison. Corpus report construction and explicit
allocation-sampling collections are outside the canonical stage timing.
Verification evaluates its predicates and violation spine inside cancellable IO;
the artifact outcome is forced before ending the timer. Work is polled throughout
tree numbering, diagnostic attachment, and verification, including the final seal.
Whole-compiler clean-time/RSS budgets must be measured at the production switch.

`VerifyMutations.hs` compiles privately with `-isrc` into a temporary output
directory. `Compiler.Syntax.Internal` is hidden from library consumers. No
production caller may import it to construct or repair syntax.

The temporary old/new comparison is a harness only. Production remains on the
existing parser until HIR and the remaining canonical-switch gates are ready;
there is no choice between parsers at runtime and no fallback conversion.

For generated-input measurements, build `Benchmark.hs` with `stack exec -- ghc
-O2 -threaded -rtsopts -package tulam -outputdir /tmp/tulam-syntax-benchmark-build
tools/syntax-parity/Benchmark.hs -o /tmp/tulam-syntax-benchmark`, then run
`/tmp/tulam-syntax-benchmark /tmp/syntax-benchmark.json +RTS -T`.
It exercises small input, 10,000 declarations, 20,000 operators, a 2 MiB comment,
a 512 KiB literal, and an adversarial deep edit. Allocation sampling includes
explicit collections outside the timed stage. Peak live bytes are process-wide
high-water marks, not per-workload RSS.
