# Compiler Diagnostics and Feedback Design

This document is the normative contract for compiler diagnostics, compiler
events, optimization remarks, source provenance, and machine-readable output.
It refines the pipeline and tooling rules in `LanguageDesign.md`,
`TargetDesign.md`, `CompilerArchitecture.md`, and `ImplementationPlan.md`; it
does not define language syntax or static semantics.

## 1. Goals

tulam must make every compiler stage understandable at four scales:

1. **concise** output for a programmer who wants the failure and next action;
2. **normal** source-oriented output for daily development;
3. **detailed** output with notes, candidates, constraints, target decisions,
   and fixes;
4. **explain** output with the complete diagnostic explanation and causal
   context available to the compiler.

The same compiler facts must drive terminal output, editor integrations, test
snapshots, CI annotations, JSON Lines consumers, and SARIF reports. Rendering
is a presentation concern. A producer must never encode ANSI control sequences,
terminal layout, or prose-only stage identity into the semantic diagnostic.

## 2. Two Output Streams

### 2.1 Diagnostics

A diagnostic reports a source-program problem, portability concern, missed
optimization, runtime failure, toolchain failure, or compiler defect. It has a
stable identity and can affect success status.

Every diagnostic contains:

- stable code;
- severity;
- compiler stage;
- category;
- short title;
- primary source span when available;
- zero or more labeled secondary spans;
- explanatory message;
- notes and help;
- zero or more structured fixes with applicability;
- related diagnostics and causal chain;
- target identity when target-specific;
- an explicit marker while emitted by a legacy producer.

Diagnostics are written to stderr in command-line operation. Program output is
written to stdout. A source-program error in batch operation produces a nonzero
exit status even when diagnostic rendering is disabled.

### 2.2 Compiler Events

An event reports progress, timing, cache behavior, artifacts, summaries, and
target-placement decisions. Events never change success status. They contain a
kind, registered stage, name, message, optional duration, and structured fields.

Events are controlled by verbosity, independently from diagnostic detail:

| Verbosity | Events |
|-----------|--------|
| quiet/silent | none |
| errors/warnings | none |
| normal | module and build summaries |
| verbose | completed passes, timings, cache and artifact decisions |
| trace | bounded pass start/end, real pass timings, and internal decision traces |

Verbose mode must not dump whole compiler environments. Explicit inspection
commands own full IR and environment dumps. `trace` is operational telemetry:
registered native pass boundaries force the result whose duration they report,
so lazy thunk construction cannot produce a false near-zero timing. Potentially
large RuntimeCore/IR dumps require the separate shell debug control and are
never enabled merely by selecting trace verbosity.

## 3. Severity

The ordered severities are:

- `error`: compilation or execution cannot satisfy the requested contract;
- `warning`: compilation can continue, but behavior, portability, or policy
  deserves attention;
- `advice`: actionable improvement that is not a correctness concern;
- `note`: supporting fact or summary;
- `remark`: optimization, target, or lowering feedback;
- `debug`: implementation-level fact requested by the programmer;
- `trace`: fine-grained ordered compiler event or decision.

Safety policies may promote or demote their diagnostics, but the diagnostic
code and stage remain stable. Warning policy may independently allow, warn, or
deny a code or category in a later policy layer.

## 4. Stable Codes

Codes use the `TLC-AREA-NNNN` form. Areas include `CLI`, `PARSE`, `ENV`,
`SAFE`, `TYPE`, `ELAB`, `MONO`, `SPEC`, `CLM`, `OPT`, `TARGET`, `LLVM`,
`TOOL`, `RUN`, and `INTERNAL`.

A code denotes one semantic problem family. Message wording, labels, and help
may improve without changing the code. A semantic split receives new codes.
Every public code has an explanation registered with the compiler and is
available through `tulam explain CODE` and the shell `:explain CODE` command.

`TLC-LEGACY-0001` is transitional. It preserves structured stage and source
provenance for an old producer, but it may not be introduced by new compiler
code. Tests track and reduce its use.

## 5. Source Provenance

`SourceSpan` is the compiler-wide location type. It contains a file and a
half-open start/end range. Existing `SourceInfo` values remain a compact binary
interface format and convert to point spans.

Each semantic transformation may record an origin relation:

- **preserved**: output corresponds directly to one source span;
- **derived**: output was generated from one primary and optional secondary
  spans;
- **synthetic**: output has no direct source, but names the generating pass and
  enclosing declaration.

Origins flow through lossless syntax, source HIR, resolved HIR, the elaboration
database, closed Stage-R, RuntimeCore, target IR, LLVM debug maps, and runtime
stack frames. A pass must not silently replace a known origin with
`SourceInteractive`.

`RuntimeCoreProgram.runtimeOrigins` carries the complete Stage-R `ElabOrigin`,
not only its primary `SourceInfo`. Creating a specialized declaration appends a
deterministic child semantic identity while preserving the original source.
Verification and target-lowering diagnostics use that source as their primary
location and retain the specialization chain as structured notes. Optimization
may remove code but must not rewrite the surviving declaration's origin chain.
Exact expression ranges, LLVM PC maps, and runtime stacks remain later layers
over this declaration-level contract.

Until exact expression ranges are migrated, declaration-level point locations
are valid foundation data. Backends must accept richer spans without changing
their public diagnostic contracts.

## 6. Architecture and Execution Registry

`Compiler.Stage` is the machine-readable inventory of compiler stages, passes,
analyses, gates, queries, and providers. Its categories and dependency rules
are defined by `CompilerArchitecture.md`.
Every stage has:

- stable ID and display label;
- declared predecessor/output contract and pipeline order;
- owner module/provider;
- status: `implemented`, `foundation`, or `planned`.

Every executable pass has a stable pass ID, stage, kind, owner, and status.
Pipeline execution uses `runRegisteredPass`; an unknown ID emits an internal
diagnostic. Registry validation runs in unit tests and the batch-driver startup
boundary. Kinds distinguish stage transitions, transforms, analyses,
verification gates, compiler queries, and providers. Each entry declares typed
input/output contracts and predecessors. Contract identities, representation
owners, and predecessor edges are declared explicitly; neither descriptor list
order nor a generated name defines the dependency graph. Validation rejects
unknown nodes, backward representation edges, cycles, disconnected contracts,
and kind/output mismatches. Every nonexternal input must be supplied by a
declared predecessor. Reordering the inventory cannot change its meaning.
An operation may carry an earlier input through explicitly, but may not create
an earlier representation alongside an otherwise valid later output.
The stage commands and trace events expose these fields.

An operation's display/diagnostic stage is distinct from the stage owning its
input/output representation. LIR ownership passes consume LIR after lowering;
shared optimizer passes independently consume verified RuntimeCore. Rechecking
optimized RuntimeCore or reuse-adjusted NativeCore does not move backward in the
representation graph. Separate gates (`clm.verify-optimized` and
`ownership.verify-reuse`) distinguish those invocations from their initial
verification gates. A registry entry remains `foundation` when its intended
boundary is still embedded in a transitional operation rather than executed
independently through `runRegisteredPass`.

The immutable input boundary runs `input.normalize`, `input.acquire`,
`input.publish`, and `input.verify` as distinct registered operations.
Publication failures use stable `TLC-SOURCE-0001` through
`TLC-SOURCE-0012` identities for duplicate, absent, unplanned, stale,
misclassified, ambiguously owned, invalid-interface, duplicate package-manifest,
and acquisition failures. `TLC-SOURCE-0013` reports malformed UTF-8 when a
syntax consumer decodes exact snapshot bytes. All source acquisition and
decoding failures are input-stage diagnostics, including standalone and
standard-library compilation.
Canonical snapshot ranges are revision-bound byte ranges; legacy
`SourceInfo` point locations remain a temporary adapter until lossless syntax
adopts `DocumentSpan` throughout diagnostics. The lossless syntax boundary
already carries revision-bound byte spans, expected categories/spellings, actual
token kinds, recovery actions, and enclosing syntax IDs in `SyntaxDiagnostic`;
its data-only JSON serialization preserves those fields. Other legacy producers
remain subject to the same migration.

Every analysis and gate likewise has a stable ID, owner, input contract, output
certificate/capability, and status. Registry validation rejects a dependency
edge that points backward in the architecture DAG or a provider that declares
a source/HIR/elaboration input.

`foundation` means the stage contract, diagnostic identity, provider boundary,
and test hook exist, while some intended behavior or provenance is incomplete.
`planned` means the insertion point and ownership contract are reserved but no
compiler behavior claims support.

Future effect, laziness, concurrency, interop, target-provider, and debug-map
modules register before entering a pipeline. This guarantees consistent
timing, events, errors, output formats, and tests without duplicating logging.

## 7. User Controls

Controls are orthogonal:

```text
--diagnostic-detail concise|normal|detailed|explain
--verbosity silent|errors|warnings|normal|verbose|trace
--remarks off|summary|optimization|missed|all
--message-format human|short|jsonl|sarif
--color auto|always|never
--max-errors N
--explain CODE
```

Shell equivalents live under `:set`, with `:explain CODE` and `:report` for
inspection. `NO_COLOR` disables color in `auto` mode. `auto` also disables ANSI
when stderr is not a terminal or `TERM=dumb`. `always` and `never` are explicit
overrides. Machine formats never contain ANSI.

Detail applies to successful compilation as well as failures. At `detailed` or
`explain` detail with `normal` verbosity, module loading names every discovered
source, distinguishes cache restoration from source compilation, confirms each
module result, and emits source-associated pass completion/timing for the
requested program. `verbose` additionally expands pass results inside standard
library and dependency modules regardless of detail. `trace` adds pass-start
events, bounded per-function lowering progress, forced pass timings, and
internal decision records. Runtime-function records include bounded
`providerDecisions` summaries such as `direct-provider`, `direct-extern`,
`intrinsic-terminal`, `recursive-retained`, or `evidence-retained`; these expose
devirtualization without dumping RuntimeCore. A successful message is emitted
only after the applicable checking and lowering stages complete.

Human color assignments are stable:

- red: error;
- yellow: warning;
- cyan: advice;
- blue: note and stage information;
- green: successful optimization/target remark;
- dim gray: codes, secondary metadata, and trace.

Color is redundant with text labels and is never the only distinction.

## 8. Front End Diagnostics

The parser reports the unexpected token/range, expected grammatical forms, and
the enclosing declaration when known. Recovery diagnostics are related to the
primary parse failure rather than emitted as unrelated cascades.

Environment and module diagnostics identify both declarations for duplicate or
visibility conflicts. Import cycles show the complete cycle. Interface/cache
failures distinguish stale artifacts from invalid source.

Safety diagnostics name the declaration, failed property, policy, and relevant
recursive or constructor path. Type diagnostics carry inferred and expected
types as structured facts, identify the operation that imposed the expectation,
and show candidate evidence or instance rejection reasons in detailed mode.

Typed-reflection diagnostics identify the reflected semantic declaration,
visibility/opacity boundary, code context and universe, invalid constructor or
field transform, and computed declaration name/arity expectation. Derivation
diagnostics identify the algebra, target type, recipe member, traversed
constructor/field path, generated evidence goal, candidates, and whether the
goal was closed, inferred from the instance head, ambiguous, or escaping.
Residual compile-time reflection or `Derivation` operations at RuntimeCore are
compiler invariant failures with their complete generated-origin chain.

The registered public code families are `TLC-REFLECT-0001` (unavailable
semantic shape), `TLC-REFLECT-0002` (invalid code computation or transform),
`TLC-DERIVE-0001` (recipe rejection or ineligible target),
`TLC-DERIVE-0002` (evidence obligations), and `TLC-DERIVE-0003` (malformed or
residual compile-time operations). These codes are stable even when diagnostic
wording and structured notes improve.

## 9. Elaboration and Middle End

Closed Stage-R invariant failures are compiler errors unless caused by a
previously reported source error. Monomorphization and specialization report:

- semantic obligation;
- candidates considered;
- rejection reason for each candidate in explain mode;
- retained residual dispatch and the target contract that permits or forbids it;
- generated specialization identity and source origin.

CLM lowering reports unsupported nodes as compile errors. It must not lower an
unresolved call to a runtime `ERROR` instruction merely to preserve progress.

## 10. Optimization Remarks

Every optimization pass runs under a registered pass ID. It may emit:

- applied remark with transformation and before/after measure;
- missed remark with blocking condition;
- analysis summary with functions visited and changes made.

Remarks are structured and source-associated where possible. `summary` emits
aggregate counts, `optimization` emits successful changes, `missed` emits
blocked opportunities, and `all` emits both. Optimization-off mode remains a
reference path and reports no false applied remarks.

## 11. Targets and Backends

Target planning explains compatibility requirements, candidates, discovery,
estimated transfer/launch costs when available, selected target, and ordered
fallback. A failed candidate is a note when a valid fallback is selected and an
error only when the placement contract cannot be satisfied.

Artifact-wide numerical policies are target decisions. In particular, native
and future providers emit a structured `target-decision` event containing the
selected `fpContract` value before code generation. Normal human output names
whether separate multiply/add operations are preserved or contraction is
permitted; JSON Lines carries the same value as structured metadata.

Backend failures retain the source origin and registered lowering stage.
External tool diagnostics are parsed when a stable parser is available; raw
stderr remains an attached cause in detailed mode rather than the complete
user-facing message.

Native and future provider artifacts carry source maps. Runtime failures report the
current source span and source-mapped stack. Runtime diagnostics use the same
renderers and codes as compile-time diagnostics.

## 12. Machine Formats

JSON Lines emits one diagnostic or event object per line. Each record includes
`kind`; diagnostics include code, severity, stage, title, message, and location.
Additional fields are additive and versioned by the toolchain release.

SARIF mode emits a valid SARIF report at the batch-driver boundary. Individual
renderer results are internal building blocks, not the final document. Codes
map to SARIF rules and fixes map to artifact changes.

Machine modes send no prose banners to stdout and no ANSI to either stream.

## 13. Internal Compiler Errors

The batch driver catches synchronous compiler exceptions at the outer boundary
and emits `TLC-INTERNAL-0001`. Normal mode includes the failed stage and a short
report instruction. Detailed/explain mode includes the exception and available
context. Compiler defects always return nonzero and are never downgraded by
warning policy.

Partial functions in command parsing and compiler pipelines are defects. Shell
usage mistakes receive `TLC-CLI-0001` and leave the session alive.

## 14. Acceptance

The diagnostics workstream is complete only when:

1. all executable passes are registered and no pipeline uses an unregistered
   timing/logging path;
2. all compiler diagnostics carry code, severity, stage, and source origin when
   available;
3. batch parse/static/backend failures return nonzero;
4. human, short, JSON Lines, and SARIF outputs are snapshot/structure tested;
5. `NO_COLOR`, redirected stderr, and explicit color modes are tested;
6. stderr contains diagnostics/events while stdout contains program output;
7. native runtime failures are source-mapped;
8. each major diagnostic family has multiple `.tl` acceptance programs,
   including composition and negative cases;
9. legacy diagnostic count is measured and cannot increase;
10. adding a pass/provider without registry metadata fails a test.

## 15. Implementation Phases and Status

The diagnostics workstream is implemented in dependency order. Status here is
subsystem detail; `ImplementationPlan.md` remains authoritative for project
phase ordering.

| Phase | Scope | Status |
|-------|-------|--------|
| D0 | source/span types, immutable document/input identities, stage/pass registry, stable codes | implemented; legacy point-span deletion waits for lossless syntax |
| D1 | structured diagnostics/events and human/short/JSONL/SARIF renderers | implemented |
| D2 | batch commands, shell controls, ANSI policy, exit status, ICE boundary | implemented |
| D3 | parser, environment, safety, type, elaboration, and CLM producers | implemented; exact expression ranges remain foundation data |
| D4 | optimization applied/missed/summary remarks and pass timing | implemented |
| D5 | target, LLVM, toolchain, and runtime failures | implemented; LLVM debug metadata is planned |
| D6 | source-associated runtime stacks | foundation; declaration origins work, exact PC ranges and native maps remain |
| D7 | recursive registration/code/legacy enforcement and Tulam CLI acceptance | implemented |

`Compiler.Stage` reserves effects, laziness, concurrency, interop, target
planning, and debug-map insertion points. A provider can begin as `planned`,
advance to `foundation` when its boundary and tests exist, and become
`implemented` only when its behavior and diagnostics satisfy this document.
Unknown pass IDs block artifact production, and startup rejects an invalid
stage or diagnostic registry.
