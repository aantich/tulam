# tulam Phased Implementation Plan

## 1. Status and Authority

This is the only authoritative cross-project implementation roadmap. Focused
design documents may contain subsystem checklists, but they do not define phase
ordering or completion status.

The normative language is defined by:

1. [LanguageReference.md](LanguageReference.md) for surface syntax and static
   behavior;
2. [LanguageDesign.md](LanguageDesign.md) for language semantics;
3. [TargetDesign.md](TargetDesign.md) for compilation and execution targets;
4. [CompilerArchitecture.md](CompilerArchitecture.md) for compiler stages,
   representation ownership, dependency direction, and architecture change
   control;
5. focused design documents for subsystem details.

A phase is complete only when its acceptance gate passes. Existing code is a
useful baseline, not a reason to weaken the specification.

### 1.1 Mandatory surface-language approval gate

No implementation phase authorizes an implicit surface-language change. Before
adjusting syntax, desugaring, static semantics, accepted/rejected-program rules,
inference or resolution defaults, or any other programmer-visible language
behavior, stop and obtain the user's explicit approval of that specific change.
The proposal must show the exact surface rule and examples plus compatibility
consequences. Broad approval to proceed with this plan, silence, or an
implementation convenience is not approval for an unlisted adjustment.

Implementing the already approved `LanguageReference.md` contract does not
require renewed approval. If that contract is ambiguous, incomplete,
contradictory, or would need to change for an implementation, stop before
editing the contract or establishing behavior and request explicit approval.
Once approved, update the language reference and all dependent artifacts in the
authority order defined by `DesignIndex.md`.

### 1.2 Generality and root-cause gate

A concrete failure is a reproducer, not the scope of the correction. Every
implementation change must identify the owning general invariant and repair it
at that boundary. Name-, benchmark-, target-, or fixture-specific exceptions
are prohibited when the behavior belongs to a shared mechanism such as
role-directed scheme closure, unification, elaboration, RuntimeCore lowering,
ownership, or provider selection. Acceptance must retain the motivating Tulam
program and add independent cross-feature coverage that would fail under the
same broken invariant.

### 1.3 Mandatory compiler architecture gate

Every compiler change is governed by
[CompilerArchitecture.md](CompilerArchitecture.md). Before implementation, the
change must identify its owning stage, input/output contract, invariant, and
required analyses or capabilities. A stage may not read another stage's mutable
internals, reconstruct an earlier representation, repair a broken upstream
contract, invoke elaboration during planning/lowering, or add a parallel
semantic authority.

If a failure reveals confused representation ownership, fallback conversion,
dependency inversion, provider re-elaboration, or repeated defects across a
boundary, stop local coding. Audit all producers and consumers of the contract,
design the general correction and deletion plan, review it against the complete
architecture, and obtain any required approval before implementation resumes.
A narrow reproducer does not justify a narrow repair to a foundational
invariant.

No future semantic phase begins until its affected stage contracts are explicit
and the preceding foundational migration gate is complete.

## 2. Verified Baseline

Snapshot refreshed on 2026-08-10 from the current worktree.

### 2.1 Working foundations

- The Haskell compiler, module loader, canonical RuntimeCore pipeline, and LLVM
  native provider exist. The old interpreter/bytecode/JavaScript compiler paths
  have been removed. Interactive execution now compiles through the same closed
  RuntimeCore pipeline and isolated native provider as batch artifacts.
- The parser covers the established ADT, product, record, Pi/Sigma, class,
  structure, effect, repr, module, and target-block baseline.
- Strict type checking is the default. The standard library reaches zero strict
  type errors and zero residual type metavariables in the current test suite.
- Declaration-owned scheme quantifiers are serialized in module interfaces and
  instantiated explicitly. Named term applications in dependent signatures
  retain their resolved identities across lookup, polymorphic reuse, the REPL,
  and cross-module project caches. Named open effect-row tails are retained as
  `Row` binders by role-aware scheme closure; lowercase-name scanning is no
  longer a use-site polymorphism mechanism.
- Bidirectional checking, row unification, cumulative universes, positivity,
  termination, coverage, GADT refinement, nominal class subtyping, structure
  constraints, and type elaboration have useful implementations.
- Compiled specialization and evidence closure operate from typed Stage-R;
  Surface fallback is excluded from compiled artifacts. Target-specific
  instance/handler maps support the existing libraries.
- Compiled functions lower directly from closed typed Stage-R into an immutable
  artifact-local `RuntimeCoreProgram`. Stable call/evidence identities,
  explicit call intent, coercions, n-ary telescope layouts, checked runtime
  signatures, entries, and origins remain authoritative through the boundary.
- The shared executable-core pipeline is fixed as effect lowering, verify,
  optimize, verify. Its optimizer is a pure transform over the exact closed
  artifact rather than mutable compiler state. Native then crosses an explicit
  environment-free provider boundary into LIR, LLVM emission, and the
  compiler-shipped toolchain; every production pass is registered and invoked
  through the pass registry.
- Native primitive value/return representations and operation associations are
  declared in `lib/Backend/LLVM/Native.tl`. The native artifact adapter validates
  the complete selected algebra/extern schema, then restricts the immutable
  `TargetProviderPlan` to operations reachable from the verified optimized
  artifact. Post-boundary lowering has no independent Tulam-type-to-LLVM-type
  table or semantic provider lookup. Freezing runs as the registered, traced
  `provider.freeze` pass before native LIR lowering.
- Native `Ref(a)` and `MutArray(a)` layouts now lift the frozen representation
  of `a` automatically. Compact Float32/Bool storage and pointer-valued ADT
  arrays pass independent Tulam programs; no element type-name switch exists in
  LIR lowering. Mutable-array initialization uses width-specialized contiguous
  fills rather than a dynamic per-element copy loop.
- Closed-artifact escape summaries follow safe parameter positions through
  recursive call graphs. Nonescaping mutable references lower to typed stack
  slots even when threaded through closed recursive helpers; LLVM then promotes
  ordinary scalar reference state to registers. Distinct LLVM attribute sets
  also receive exact, deterministic attribute-group identities.
- Instances are coherent typed evidence declarations. `requires`, named
  evidence, first-class dictionaries/closures, law validation, and repr
  selection all have explicit compiler representations and native tests.
  Stage-R witnesses retain structured semantic type terms through
  specialization; rendered specialization keys are never reparsed as nominal
  types, and lexical evidence binders remain aligned with their requirement
  telescopes.
- Phase 5 effect rows, qualified operation identities, deep lexical handlers,
  resumptions, return/finally lifecycle clauses, default-provider precedence,
  mutation providers, and static target-provider lowering pass their completed
  source-language gate on LLVM native.
- Primitive floating division has direct IEEE target providers for Float32 and
  Float64, floating contraction is selected artifact-wide with
  `--fp-contract=off|fast`, and pure intrinsic values participate in typed
  target-provider planning.
- Trace telemetry reports bounded per-function provider decisions. It exposed
  a hot-path regression where an already encoded delegated instance key was
  treated as a fresh method name, retaining evidence dispatch. Delegated keys
  are now normalized against checked Stage-R evidence identities before native
  provider selection, and the behavior is covered by a lowering regression.
- LLVM has a working verified RuntimeCore -> LIR -> LLVM pipeline, arithmetic, constructors,
  pattern matching, mutation intrinsics, closures in selected paths, and class
  construction/field access.
- The no-argument shell supports persistent checked declarations, redefinition
  rollback, multiline input, load/reload/reset, project discovery, type/kind
  queries, inspection, effects, and native expression execution. Expressions
  are hidden checked entries compiled through RuntimeCore and generation-
  namespaced LLVM into a persistent out-of-process ORC worker.
- LLVM 22.1.8, JIT protocol 1, Clang, LLD, runtime bitcode, compiler runtime,
  platform link interfaces, and private shared libraries form one validated,
  relocatable compiler toolchain. Released ORC and AOT execution require no
  host LLVM installation, linker, Apple SDK, or developer tools. The release
  audit exercises the platform ABI symbols needed by full native programs, not
  only a minimal scalar smoke test.
- Interactive and batch file loading share one transactional module-graph
  compiler. A rejected shell load restores the previous checked session, while
  batch `check`, `build`, and `run` retain the same diagnostics and return a
  nonzero process status.
- Every registered nominal type now has a target-neutral semantic descriptor
  with stable identity, visibility, universe, flat parameter/constructor/field
  telescopes, GADT results, and class method metadata. Public interfaces remove
  private descriptors and erase opaque representation shape.
- Typed compile-time reflection uses `TypeRep`, scope/universe-indexed
  `TypeCode`, `TypeView`, `DataShape`, and transformable `DataCode`. Computed
  data declarations materialize before ordinary checking; compile-time handles
  and structural plan operations are rejected if they reach RuntimeCore.
- Algebra-owned derive recipes generate ordinary pattern-matching providers,
  infer field evidence requirements, preserve parameterized specialization,
  and reject missing/ambiguous/escaping evidence. Class `implements` uses
  explicit class-owned methods; explicit structural class derive is restricted
  to sealed leaves.
- `RuntimeTypeRep(a)` provides explicit closed semantic runtime identity without
  exposing provider layout. Generic runtime reflection specializes through the
  canonical Stage-R/artifact pipeline.
- The native provider freezes declarative `LifetimeRep` and checked call-ABI
  facts, lowers the closed artifact through typed `NativeCore`, and verifies
  escape, borrow, ownership, and reuse plans before LIR. LIR then materializes
  path-sensitive retains, releases, owned loads, mutable barriers, and exact
  reuse under a second independent ownership verifier.
- Native counted storage uses compact registered layout descriptors, bounded
  iterative release queues, exact-cell reuse, local/shared/persistent RC states,
  publication promotion, and selective cycle candidates. Balanced, throughput,
  low-latency, and memory-tight policies pass the same Tulam allocation soak
  with bounded RSS.
- Phase 7D physically transfers proved local owned fields and mutable-slot
  edges, scalar-replaces eligible aggregates, propagates acyclic layout facts,
  inlines local ownership hot paths, indexes release/reuse/cycle/allocation
  metadata, returns empty memory-tight arenas, and exposes 22 memory counters.
- Phase 7E restricts lexical-handler runtime workers to genuinely cyclic
  effectful call-graph SCCs. Acyclic handled helpers are expanded through the
  registered target-neutral effect pass and collapse to direct code without
  selector tuples, continuation closures, or handler-specific runtime dispatch.
- Phase 7F reuses independently owned values through pointer joins and
  scalar-replaces immediate aggregates across strictly proved branch joins.
  Borrowed aliases, managed fields, escaping values, loops, and unsupported CFG
  shapes remain on the verified conservative ownership path.
- Portable text is now defined once by scalar-indexed `Textual` semantics.
  `Char` is a checked Unicode scalar, `String` is the target-independent
  semantic text type, and opaque `Utf8` is the validated portable byte
  implementation. Native uses one length-aware UTF-8 allocation with cached
  scalar length and stable hash; `repr String as Utf8` erases to identity only
  because the frozen native provider proves that representation fact.

### 2.2 Known semantic gaps

- Compiler-owned target-refinement declarations are evidence/coherence checked,
  selected during artifact planning, and forced through Stage-R before
  RuntimeCore. Full generic extern-ABI signature checking for those provider
  declarations remains incomplete (notably generic mutation/exception handlers
  and Float32 literals); this is provider validation work, not an alternate
  compiler pipeline. User declarations and canonical runtime signatures remain
  strictly checked.
- Target-refined evidence and repr selection use the current canonical provider
  foundation, but profile-specific planning and fallback cannot be completed
  until the abstract target graph is implemented in Phase 9.
- Explicit `Lazy(a)`/`~expr` call-by-need is not implemented end to end.
- Removed `execute` and call-site `on` forms are rejected. The parser still
  contains transitional target-switch machinery, while declaration placement,
  module defaults, refinement checks, and the target plan graph are incomplete.
- Runtime/backend parity beyond the LLVM reference subset remains incomplete,
  especially for general effect handlers and future target providers.
- Declarative native-provider coverage is not yet complete for aggregate/object
  layouts, constructor and unboxed-Boolean roles, discovery of specialized
  mutable-operation roles, runtime support ABI entries, target data layout, or
  toolchain selection. Mutable element storage itself is provider-derived.
  The remaining items are explicit migration work over the same frozen provider
  plan, not reasons to reintroduce provider access to `Environment` or Surface.
- Immutable `Array(a)` literals and index/slice/update operations use the
  provider-selected element width. Future bulk providers still need to extend
  that representation-polymorphic relational schema.
- `OpenOwned`, scalar replacement, and mutable-edge rebinding are physically
  realized for proved local/final-use patterns. Owned pointer joins and narrow
  immediate aggregate branch joins are optimized. Arbitrary inter-block
  transfer, managed aggregate joins, recursive lifetime regions, and broader
  layout-specialized zero-count drop glue remain native optimization work;
  conservative barriers continue to cover patterns that do not satisfy the
  proof.
- The four memory profiles select arena sizing and release/cycle scheduling.
  Profile-specific target placement and region selection depend on the Phase 9
  abstract target graph. The profiles remain semantics-equivalent policies,
  and throughput is not assumed to win on every workload.
- External allocation, arena ownership, release/reuse, and cycle-candidate hot
  paths are indexed, with reusable trial-deletion scratch and memory-tight arena
  return. Sustained latency distributions, ownership fuzzing, and concurrent
  atomic-traffic qualification remain future acceptance work.
- General lifetime-region placement, foreign pin/finalizer integration, and
  concurrent shared-heap operation remain tied to their later feature phases.
  The single-threaded native ownership and reclamation contract does not depend
  on those integrations.
- Provider type/operation keys currently wrap checked canonical names and
  structural type keys. Phase 9 must propagate existing Stage-R `SemanticId`
  values through region planning and into provider plans directly.
- Structured concurrency, channels, actors, STM, and separate package/artifact
  artifact infrastructure remain designs rather than implemented language
  facilities. The lightweight project, dependency, and lockfile foundation is
  implemented in Phase 6.
- The production compiler does not yet consume the isolated lossless syntax
  foundation described in sections 2.5–2.6. It lacks exact revisioned ranges
  for every semantic source node, a resolved occurrence/scope index,
  or one source-indexed typed elaboration database. Stage-R is closed for
  artifacts, but compatibility annotation, elaboration, completion, and
  parallel environment views still duplicate facts. The mandatory Semantic
  Front-End Foundation Gate is specified in
  [SemanticFrontendImplementationPlan.md](SemanticFrontendImplementationPlan.md).
- Artifact planning still uses Surface-shaped lambdas while discovering some
  specializations, and provider lowering can reconstruct Stage-R by invoking
  `toStageRLambda` on selected Surface provider bodies. This violates the
  approved stage boundary even when the reconstructed term appears equivalent;
  it has already allowed specialized identities to degrade during lowering.
  The correction belongs to the foundational stage redesign and must eliminate
  the path generally rather than patching individual provider calls.
- Fourteen catalogued implementation gaps remain: three owned by Phase 8, three
  by Phase 9, one by Phase 10, two by Phase 12, three by Phase 13, and two by
  Phase 14. No catalogued Phase 7 gap remains. These rows are only the currently
  executable gap inventory; each future phase must populate and approve its
  complete `plannedPhaseGates` matrix before implementation begins.

### 2.3 Test status

LLVM native is the sole reference implementation and current execution backend.
Routine positive execution, correctness, AWFY, and performance gates run native
only; front-end rows remain authoritative for syntax, typing, elaboration,
diagnostics, and rejection.

| Suite | Result | Meaning |
|-------|--------|---------|
| `tests/run_conformance.sh` | 188 PASS, 14 expected XFAIL, 12 FAIL, 0 XPASS across 214 rows (2026-11-06) | every row retains its pre-fix status, including the same 12 failing case IDs. The required zero-failure policy remains red |
| `tests/run_projects.sh` | 31/31 passing | project discovery, all product kinds, manifests, graph validation, local/exact-Git dependencies, locking/offline replay, native products, and rejection paths |
| `stack test` | 945/945 passing (2026-11-06) | includes 54 lossless syntax and 43 immutable-input tests, with new cancellation/eager-verification, local recovery, literal-pattern, dependent-projection, revision-reuse and explicit registry regressions; retains the optimizer, type/effect/evidence, reflection, Stage-R, RuntimeCore, native ownership, ABI, provider, REPL and diagnostics coverage |
| `tests/run_repl.sh` | 6/6 scenarios passing | persistent/project sessions, rollback, n-ary data, classes/evidence/repr/effects, complete registered native trace, optimization equivalence, AOT startup fallback, worker crash recovery, and SIGINT recovery |
| `tests/run_release_bundle.sh` | passing | stages and relocates the compiler/toolchain, audits dependencies, and proves clean-environment ORC plus AOT execution without host LLVM tools or an SDK |
| `tests/run_diagnostics.sh` | 26 checks | real Tulam CLI programs cover exits, detail levels, module/cache status, malformed UTF-8 source failures, source-associated successful pass results, bounded/forced native pass traces, events, remarks, ANSI policy, stream separation, JSON Lines, SARIF, stages, explanations, floating contraction, and missing intrinsic providers |
| standard-library strict check | passing | zero type errors and zero residual metas |
| `tests/run_phase_programs.sh` | current focused inventory is red | the full 2026-09-07 conformance run contains all 59 focused programs: 55 pass and 4 fail; the inventory requires 367 native assertions. P79/P80 handler and P85/P86 text failures remain; the wrapper was not separately rerun |
| `tests/run_native.sh` | last recorded 120/120; current refresh did not complete | the macOS runner advertises a 60-second compile timeout but cannot enforce it without `timeout`/`gtimeout`; the current `BCTest_Core.tl` build remained after target planning for over five minutes and was interrupted, while 184 conformance rows and all native project products completed |
| `tests/run_classes.sh` | passing | 13/13 assertions on LLVM native, including checked downcast success/failure cases |
| `tests/run_memory.sh` | 17/17 passing in normal and ASan/UBSan builds | compact descriptors, exact reuse, bounded release, cycle collection, barriers, publication, acyclic specialization, owned-edge transfer/rebinding, profiles, indexes, and counters pass the native runtime gate |
| `tests/run_memory_tulam.sh` | 4/4 profiles passing | the Phase 7C allocation soak returns the exact result under balanced, throughput, low-latency, and memory-tight policies with bounded RSS |
| `tests/run_awfy.sh` | passing | all nine native workloads verify. One comparable five-backend run on 2026-08-09 used 1 warm-up plus the median of 5 process runs, with 1000 iterations for small workloads, 100 for Storage, and 3 for heavy workloads. Balanced native/C++ ratios: List 1.21x, Queens 1.29x, Permute 0.81x, Sieve 0.96x, Towers 5.58x, NBody 0.49x, Bounce 1.76x, Storage 0.23x, Mandelbrot 1.01x; geometric mean 1.04x. Throughput is 1.14x C++ overall; Node.js is 1.90x and GHC `-O2` is 2.70x. All five columns were sampled in the same loaded-machine window; absolute samples remain scheduler-sensitive. |
| `tests/bench_native.sh 3` | passing | all ten workloads match exact expected results. Static handled effects match the direct loop at the coarse 1 ms timing floor (`1.00x`, with a default `5x` regression gate). The control-flow ownership benchmark improved from a 273 ms pre-Phase-7F baseline to 50 ms in the complete gate (`5.46x`) while preserving its exact result. The process timer is not a latency distribution. |

The executable suite contract is recorded in `tests/manifest.json`. The
surface-language gate is non-fail-fast and records every observation in
`tests/conformance/results/latest.json`. Its default mode accepts only named,
stage-pinned `XFAIL` gaps; `--require-complete` also fails while any gap remains.
Native correctness, AWFY, and custom benchmark runners fail on missing output,
compilation/runtime failure, invalid counts, verification failure, timeout, or
zero timing.

### 2.4 Compiler review maintenance and architecture stop (2026-09-07)

The current maintenance slice corrects existing CLM optimizer scope handling,
callee-free-name capture during inlining, unsafe erasure of strict constructor
field evaluation, native symbol collisions, parameter lookup by emitted spelling,
and silent conflicting-definition removal. Recursive-call exclusion now uses a
scope-aware SCC analysis. The source language and semantic IR representations
are unchanged. See [CompilerReviewFixPlan.md](CompilerReviewFixPlan.md) for the
producer/consumer audit, local-contract classification, and deletion inventory.

Four new Tulam programs contribute 12 passing LLVM assertions. Unit tests pass
889/889; project acceptance passes 31/31, diagnostics 26/26, compiled REPL 6/6,
and native source-memory profiles 4/4. Full source conformance retains exactly
the same 12 failing case IDs as the pre-change review baseline. The manifest
continues to require 200 PASS rows plus 14 explicit XFAIL rows, with zero failures;
no regression was relabeled as a known gap.

Additional optimizer on/off testing exposes a separate closure-capture defect:
C46_LexicalCaptureIdentity's captured local function is misclassified as a global
by native closure conversion when shared optimization is disabled. Its optimized
execution passes, masking the defect. The source and failing unoptimized scenario
are preserved in the correction plan. This recurrence across optimizer and
provider consumers triggers CompilerArchitecture section 12; further local
identity patches have stopped pending the general identity migration.

The lossless syntax contract was subsequently approved; section 2.5 records
its implementation and remaining gates. The RuntimeCore verification, NativeCore ownership, provider
re-elaboration, and other architectural review findings remain open. Historical
phase-completion dates below do not override the current red acceptance gates.
Release relocation, C++ runtime sanitizer, AWFY, and microbenchmark results in
the status table were not refreshed by this maintenance slice.

### 2.5 Approved lossless syntax foundation (2026-09-07)

The user approved [LosslessSyntaxContractProposal.md](LosslessSyntaxContractProposal.md).
The syntax stage now has private token/tree constructors, read-only public views,
exact immutable byte slices, revision/content/entry-bound identities, one
source-shaped grammar, explicit strict/recovering outcomes, bounded recovery and
cancellation, structural verification, and an opaque `StrictSyntax` capability.
Valid strict/recovering parses share identities; differing recovery-policy trees
have separate domains. Parent and byte-position views preserve half-open ranges.

`Compiler.SyntaxPipeline` selects snapshots from published inputs and executes
`syntax.lex`, `syntax.parse`, and `syntax.verify` through `runRegisteredPass`.
Their registry dependencies are explicit. Syntax implementation modules have no
Surface, Environment, State, checker, lowering, or provider dependency.
Diagnostics retain structured expectations, actual token kinds, recovery actions,
enclosing syntax IDs and revision-bound byte spans. Syntax completion grants no
semantic validity or executable capability.

Validation is 935/935 compiler unit tests, including 46 focused syntax tests.
The corpus harness freezes and compares all 371 repository `.tl` files under the
same module entry mode: all 371 round-trip exactly, all 371 old parser results
remain unchanged, and every complete/recovered tree passes structural verification.
There are 261 complete canonical syntax results and 110 recovered results. The
independent mutation harness rejects 11 malformed trees, including cycles, bad
roles, foreign revisions, missing EOF, and orphaned tokens. Public API compile
checks reject node and capability forgery through record updates.
The existing diagnostics acceptance runner passes all 26 checks.

**This is a foundation, not the completed production parser migration.** The
strict syntax parity gate remains red: 98 legacy-accepted files differ from the
canonical grammar. `tests/syntax/migration-observations.json` pins the first
observed blocker per file; [SyntaxMigrationGaps.md](SyntaxMigrationGaps.md) audits
its surface/architecture owner. The ordinary structural harness does not waive
these differences, and `tests/run_syntax.sh --require-parity` fails on them.
The suite manifest registers that strict migration gate with zero permitted
acceptance differences; the observation inventory is not an acceptance waiver.
Neither the old grammar nor its production consumers have been removed yet.
There is no production parser-selection flag or fallback route.

The harness records stage timing, allocation, work counts, literal/operator
lexemes and source shape. Initial generated-input measurements exposed a cost
gap: a 309 KB file containing 10,000 declarations takes 2.73 seconds through
syntax construction/verification and allocates 1.31 GB; a 20,000-operator chain
takes 0.93 seconds and allocates 401 MB. These are single-run development-build
measurements, not a release-performance claim. Subsequent review found deferred
verification outside that timer; section 2.6 supersedes these timing figures.
All ordinary generated workloads
complete, and the deeply nested malformed edit stops at the explicit depth
limit. The benchmark process peaks at 370 MB RSS across all workloads. The
protocol is in `tools/syntax-parity/README.md`; profile and reduce the stage's
allocation and traversal costs before production integration.
Whole-compiler clean-time/RSS migration budgets and
semantic/native parity are not established by these parser measurements. They
remain required before the canonical production switch. Native conformance,
release, AWFY and memory gates were not refreshed by this isolated syntax work;
the previously recorded twelve conformance failures remain open.

The next detailed stage contract is
[SourceHIRContractProposal.md](SourceHIRContractProposal.md), awaiting specific
approval under CompilerArchitecture section 15. HIR construction, indexing,
resolution, semantic elaboration and the original architectural review findings
remain outstanding; this approval is not implied by the syntax-stage approval.

### 2.6 Uncommitted-code review corrections (2026-11-06)

The user authorized all eight concrete input/syntax/registry review findings.
Public snapshot, interface, world and published-input readers now use private
stored fields and ordinary functions, closing record-update forgery around the
smart constructors and publication gate. Disk acquisition uses an input-owned
source-session revision supply throughout standalone, module, library and
project loading; interactive reset preserves it. Equal content can have a new
revision, and retained snapshots/spans cannot alias changed reloads.

Syntax verification checks every kind against an exhaustive role/cardinality/
kind schema and lexical envelope. It evaluates all predicates and its complete
violation spine inside cancellable IO, checks a final cancellation point before
sealing, and bounds traversal of malformed shared/cyclic trees. Parse child-vector
materialization, numbering, diagnostic attachment and trivia lookahead also poll
for cancellation. The registered syntax boundary and both measurement harnesses
force the outcome before ending their timers. Bad separators recover at the
owning list, retaining the valid prefix and later siblings.

The registry declares each contract's representation owner and every operation's
inputs, outputs and predecessors explicitly. Inventory order carries no
dependency meaning. LIR ownership follows LIR lowering; optimizer subpasses share
their verified RuntimeCore prerequisite. Repeated runtime/ownership verification
uses distinct gate IDs and is checked against real native traces. Embedded
Stage-R closure/dispatch boundaries remain marked `foundation` rather than
claiming independently executed registered operations.

The syntax runner reads the checked-in compressed legacy baseline. Capture is a
separate explicit command; normal checks cannot overwrite their oracle. Its
extension preserves all 371 historical records exactly and adds only two new
literal-pattern source programs. Those programs cover already specified list
and vector patterns and are required canonical-syntax cases, with four planned
LLVM assertions recorded separately in the catalog. They do not count as native
passes, XFAIL rows, or completed surface features; execution awaits the canonical
production pipeline.

Validation: 945 unit examples pass; all 373 corpus files round-trip exactly and
preserve their pinned old-parser results; 263 are complete and 110 recovered,
with no invalid trees. The mutation harness rejects 17 malformed trees and public
compile checks reject all 16 exposed-reader record-update attempts. Project
acceptance passes 31/31, diagnostics 26/26, and compiled REPL acceptance 6/6.
Full native/front-end conformance retains exactly the same result for every
case/target pair: 188 PASS, 14 XFAIL, 12 FAIL and no XPASS. The strict syntax
migration gate still has the same 98 legacy-accepted differences, with unchanged
first-blocker observations. Neither red gate is waived or relabeled.

Missing-baseline checks fail before building. A deliberately corrupted baseline
fails on its changed row and remains corrupted; the checked-in pin's SHA-256 is
unchanged after ordinary, strict and negative checks. The original timing
reproducer now reports 0.001 ms deferred work after returning a checked outcome,
instead of roughly 1.1 seconds outside the old stage timer.

Fresh `-O2` generated-input measurements include eager construction and
verification: 10,000 declarations (308,894 bytes) take 748 ms and allocate
1.20 GB; 20,000 operators take 199 ms and allocate 360 MB. The complete benchmark
process peaks at 215 MB RSS, and the deep malformed input stops at the declared
depth limit. These are single development-machine samples. The allocation cost
remains a substantial production-performance gap; the corrections do not establish
whole-compiler budgets or release performance.

The source-HIR contract still awaits specific approval. No HIR implementation,
production parser switch, native closure-identity redesign, or provider
re-elaboration repair is claimed by these corrections. Release relocation,
runtime sanitizer, AWFY and native memory/performance suites were not rerun for
this input/syntax/registry-only correction slice.

## 3. Ordering Principles

The phase order follows these dependencies:

1. restore a trustworthy baseline before changing semantics;
2. close typed elaboration before adding more constructs;
3. make Pi/Sigma/equality/subtyping sound before relying on dependent evidence;
4. make evidence, laws, effects, repr, and runtime boundaries explicit before
   target planning;
5. implement target abstraction before a specific accelerator provider;
6. establish memory/runtime correctness before broad concurrency;
7. establish one source-indexed typed elaboration database and strict module
   seal before adding new semantic dimensions;
8. optimize only behind semantic and differential tests.

Phases may overlap only where their acceptance gates do not depend on one
another. Documentation and conformance tests advance with every phase.

### 3.1 Mandatory source-language acceptance

Compiler-internal tests are necessary but cannot complete a programmer-visible
feature. Every syntax, typing, elaboration, or runtime feature ID must have at
least two independent focused Tulam source programs. Across those programs, the
gate must cover ordinary use, composition, edge cases, and dependent or
higher-order use where relevant. Copied or renamed scenarios count once and
share an `independenceGroup` in the catalog.

`tests/conformance/catalog.json` is the primary feature inventory. Runnable
programs expose `run_all` and execute on every backend claiming support.
Normative invalid programs must fail at the intended stage and diagnostic.
Normative valid programs blocked by unfinished work are `XFAIL`, name their
owning phase, and pin the observed implementation boundary; they are never
described as invalid language programs. An unexpected pass is a gate failure
until the case is promoted and the implementation status is updated.

Phase-local positive and negative programs remain in `tests/programs/`, while
the exhaustive programs live under `tests/conformance/`. Exact executable
counts are registered in `tests/run_phase_programs.sh`, the conformance catalog,
and `tests/manifest.json`. A future phase is first registered in
`plannedPhaseGates`; every positive case must already name its LLVM execution
and assertion count, and every negative case must expect rejection. A completed
phase moves to `completedPhaseGates`: its positive cases must execute through
LLVM native and its negative cases must reject for the pinned reason.
Parser-only checks, Haskell tests, and duplicated source scenarios cannot
complete a phase.

### 3.2 Intermission: complete surface acceptance baseline

The Language Reference has an executable inventory covering every normative
feature family, including Phase 6 top-level values. Every feature has at least
two independent source cases. Remaining named gaps are owned by Phases 7
through 14. No
expected failure weakens the normative rule: valid future
programs still expect execution, and removed or invalid forms still expect
rejection.

The default gate answers whether the compiler regressed relative to this
baseline. The `--require-complete` gate answers whether the entire specified
surface language is implemented. Every later phase must turn its rows from
`XFAIL` into `PASS` without changing the normative expectation to match old
compiler behavior.

### 3.3 Lightweight project foundation

Phase 6 implements the deliberately small, schema-versioned project boundary
defined by [ProjectDesign.md](ProjectDesign.md). A restricted pure Tulam module
checked against `Tulam.Build.V1` owns project identity, source roots, products,
entry points, local or exactly pinned Git dependencies, requested abstract
target profiles, and artifact-wide build settings. The compiler discovers the
nearest manifest, validates a canonical module graph, rejects undeclared
transitive imports, and writes deterministic source-content lock metadata.

Manifest evaluation uses ordinary Tulam values rather than new declaration
keywords, may not perform effects or import project/dependency code, and must
normalize within a bounded compile-time budget. This preserves a non-circular
bootstrap: the compiler reads the manifest before resolving the dependencies
named by it. CLI options may override operational choices, but cannot silently
change source semantics.

This is not a build-script system. There are no arbitrary shell hooks, custom
tasks, dependency version-range solver, or target-specific scripting language.
Placement remains ordinary `TargetPolicy` data from `TargetDesign.md`; the
manifest selects the permitted project/build environment rather than defining a
second placement abstraction. Compiler-generated lock and artifact metadata are
machine data and are not executed as Tulam.

External registries, publication, binary artifacts, semantic interface hashes,
and content-addressed stores remain Phase 14 work. Single-file compiler use is
supported; the no-argument shell loads the same project selection and compiles
interactive expressions through the canonical artifact pipeline.

## 4. Roadmap Summary

| Phase | Deliverable | Depends on |
|-------|-------------|------------|
| 0 | Restore and freeze the baseline | current worktree |
| 1 | Closed typed elaboration (Stage-R) | 0 |
| 2 | Proper Pi, universes, equality, and subtype coercions | 1 |
| 3 | Proper Sigma, existentials, telescopes, and dependent matching | 2 |
| 4 | Explicit evidence, coherence, laws, and repr | 3 |
| 5 | Normative effect rows and deep handlers | 4 |
| 6 | Lightweight project, dependency, profile, and lockfile foundation | 5 |
| 7 | Canonical compiled REPL plus runtime and backend semantic parity | 5, 6 |
| SF | Semantic front-end foundation: lossless source, HIR, elaboration database, strict seal, and compiler services | 7 |
| 8 | Full explicit laziness | SF |
| 9 | Abstract target surface and static planning | 4, 5, 6, 8 |
| 10 | Dynamic target discovery, transfer, fallback, and isolation | 9 |
| 11 | High-performance compute and accelerator providers | 9, 10 |
| 12 | OOP and foreign-platform target providers | 7, 9 |
| 13 | Structured concurrency, channels, actors, and STM | 8, 10 |
| 14 | Separate compilation, artifacts, tooling, and stabilization | all public semantics |

### 4.1 Mandatory Semantic Front-End Foundation Gate

**Status: in progress. The project-input and immutable-document boundary and
isolated lossless syntax foundation are implemented. Canonical production
integration, syntax/semantic/native parity, and subsequent semantic stages remain.**

Before Phase 8 or another new semantic dimension begins, complete the strict
foundation stages SF0 through SF7 in
[SemanticFrontendImplementationPlan.md](SemanticFrontendImplementationPlan.md):

1. immutable document revisions, exact byte ranges, coordinate conversion,
   typed request classification, source providers, and the opaque publication
   gate (**implemented for project, standalone, standard-library, and parser
   snapshot entry paths, including initial REPL installation; exact lexer
   ranges also exist in the isolated syntax foundation**);
   The boundary preserves logical document identity/role/ownership, reports
   malformed UTF-8 structurally, enforces canonical source-root containment,
   fingerprints exact optimization/debug policy, and validates module and
   aggregate caches with SHA-256 snapshot hashes;
2. one lossless CST grammar with strict and recovering policies (**isolated
   foundation implemented; production-switch gates remain open**);
3. source-shaped HIR followed by a separate module/declaration index and
   resolved HIR contract;
4. one bidirectional elaboration stage plus explicit typed semantic analyses;
5. one source-indexed typed elaboration database produced by the shared checker
   kernel;
6. one opaque `CheckedModule` seal as the only input to mechanical Stage-R
   projection;
7. deletion of duplicate annotation, reconstruction, fallback, Stage-R repair,
   and provider re-elaboration paths;
8. architecture tests enforcing the stage DAG and forbidden imports/calls.

SF8 compiler-service queries follows immediately to prove that batch
compilation and tooling consume the same facts. SF9 adds declaration-level
invalidation before Phase 14 productizes serialized interfaces and the LSP
process. The dedicated plan defines deliverables, deletion criteria, tests,
performance budgets, and risks; this document remains the status and ordering
authority.

This gate changes compiler representation and ownership only. It authorizes no
surface-language change. Existing strict behavior and every Tulam acceptance
program remain parity requirements throughout migration.

## 5. Phase 0: Restore and Freeze the Baseline

**Status: complete (2026-08-03).** The acceptance gate is green. The manifest
and hardened runners are the executable baseline contract.

### Goals

- return unit and native-reference correctness suites to green;
- separate genuine regressions from newly asserted conformance failures;
- make test output reproducible and machine-readable;
- remove inaccurate status claims from executable docs and scripts.

### Work

1. Fix native-reference regressions in `BCTest_Core.tl` execution.
2. Fix LLVM emission that uses `null` where an integer/word value is required.
3. Add a compact test manifest containing suite name, expected count, timeout,
   supported backend, and required external tools.
4. Preserve the Stage-R coverage check as an expected red conformance gate or
   split it from the otherwise green unit suite until Phase 1 closes it.
5. Make test scripts fail on compilation failure, zero discovered assertions,
   missing timing output, or a failed benchmark row.
6. Run and record unit, native, class, AWFY, and custom native baselines.
7. Add deterministic seeds, adequate timing resolution/warmup, correctness
   checks, and machine-readable benchmark records.

### Acceptance gate

- all previously supported semantic tests pass on their declared backends;
- expected conformance gaps are isolated and named, not hidden as warnings;
- benchmark scripts complete or report an explicit unsupported dependency;
- CI can distinguish build, semantic, differential, and performance failures.
- `P39_Phase0_Foundations.tl` and the existing core program pass every declared
  backend with exact assertion counts.

## 6. Phase 1: Closed Typed Elaboration

**Status: complete (2026-08-04).** `ESurface` has been removed, all supported
expression families have explicit Stage-R nodes, compiled functions require
valid Stage-R, and LLVM native rejects unresolved dispatch before lowering.
Calls carry deterministic IDs, origins, and explicit direct, semantic, method,
super, handler, intrinsic, or evidence intent. The standard library has zero
Stage-R invariant violations and zero residual metavariables. Semantic dispatch
inside class methods follows the same resolved call path as top-level code.
`P40_Phase1_ClosedElaboration.tl` and
`P40B_Phase1_ClassMethodDispatch.tl` pass LLVM native. Phase 4 subsequently
completed direct Stage-R -> artifact-local RuntimeCore lowering without
reopening the Phase 1 contract.

### Goals

- make Stage-R the single semantic input to specialization and code generation;
- eliminate semantic rediscovery from the surface AST;
- establish strict pass-boundary invariants.

### Work

1. Add stable `BinderId`, `DeclId`, instance, effect, operation, class, method,
   repr, and target-implementation identities.
2. Preserve source spans and origin chains through desugaring and elaboration.
3. Expand `ElabExpr` to cover every currently supported surface family.
4. Represent call intent explicitly: direct, evidence, method, effect/handler,
   and intrinsic.
5. Move obligation creation and resolution into typed elaboration.
6. Remove `ESurface` lowering from `Monomorphize` and `CompileDriver` one family
   at a time.
7. Finalize all type/row/level metavariables or validly generalize them.
8. Add an invariant checker after elaboration and every specialization pass.

### Acceptance gate

- standard library and test programs have zero `ESurface` nodes;
- no unresolved `CLMIAP` reaches a backend;
- no residual metavariable reaches specialization;
- all calls have stable semantic IDs and explicit intent;
- current LLVM native correctness behavior remains unchanged.
- `P40_Phase1_ClosedElaboration.tl` passes on LLVM native and every promoted
  new call family has a focused source program.

## 7. Phase 2: Proper Pi, Universes, Equality, and Subtyping

**Status: complete (2026-08-04).** Pi application substitutes accepted terms
capture-safely; binder metadata tracks explicitness, relevance, and
multiplicity; conversion and nominal subtyping are separate relations; and
nominal subsumption elaborates explicit coercions. Checked `downcast` lowers
portably to class-tag/`Maybe` cases and passes LLVM native.

Definitional equality now uses demand-driven normalization with controlled
unfolding. A declaration is conversion-transparent only when its checked body
is structurally eligible and terminating; intrinsic, effectful, target-specific,
extern, representation-cast, and other opaque bodies do not unfold. Universe
levels generalize and instantiate through schemes, and the residual solver
handles equality, directed bounds, successor inversion, canonical maxima,
self-maximum equations, contradictions, and positive successor cycles. The
conversion audit and negative subtype/conversion regressions satisfy the core
gate. Runtime-reachable first-class type constructors preserve their type-level
argument while erasing it exactly once at the Stage-R -> RuntimeCore boundary.
Declaration schemes now distinguish quantified type/level/index binders from
resolved term references in the unified expression representation. Named
dependent proofs compose exactly like inline proofs, while mismatched helpers
still fail conversion. Scheme metadata survives interface serialization and
cross-module project loading.
`P41_Phase2_PiUniverses.tl`,
`P41B_Phase2_FirstClassTypeConstructor.tl`, and
`P42_Phase2_EqualitySubtyping.tl`,
`P83_DependentSchemeIdentities.tl`, and
`P84_PolymorphicDependentSchemes.tl` pass LLVM native;
`N60_DependentSchemeMismatch.tl` pins the corresponding negative rule.

### Goals

- implement actual dependent functions;
- separate conversion, inference, and nominal subtyping;
- make universe handling predictable and sound.

### Work

1. Introduce capture-avoiding term substitution over typed terms and types.
2. Change Pi application to substitute the accepted argument term.
3. Track explicitness, relevance, and multiplicity on binders.
4. Implement definitional equality with controlled transparency and typed
   normalization.
5. Replace ad hoc universe unification with level constraints and cumulativity.
6. Define which terminating declarations may unfold during checking.
7. Elaborate class subsumption to explicit upcast coercions.
8. Replace class `as` downcasts with checked `downcast` operations; reserve `as`
   for repr conversion.
9. Add alpha-equivalence, capture, higher-universe, and subtype-dependent tests.

### Acceptance gate

- dependent result types retain value arguments, not their types;
- alpha-renaming and substitution are capture safe;
- universe inconsistency is rejected with actionable diagnostics;
- subtype acceptance creates an inspectable coercion node;
- no type checker path uses subtype success as definitional equality.
- Phase 2 positive source programs pass on LLVM native, and the
  bad-`Refl`, opaque-unfolding, subtype-as-equality, and universe-downcast
  programs are rejected in strict mode.

## 8. Phase 3: Proper Sigma and Dependent Data

**Status: complete (2026-08-04).** Product types, tuple and record values,
constructor payloads, calls, and existential packages preserve one explicit
n-ary telescope through checking and Stage-R. Pi and product checking share
left-to-right dependent substitution, stable binder identities, and one
typed-to-runtime slot model. LLVM rejects, rather than truncates, the current
255-retained-field target limit.

Named and numeric projection, projection terms in dependent types, open
structural rows, tuple patterns, dependent construction, and canonical
left-to-right field substitution pass the reference pipeline. Existential
introduction infers hidden witnesses, rejects ambiguity, elaborates explicit
pack/unpack nodes, and enforces witness non-escape. Pattern checking performs
branch-local GADT and `PropEq` index refinement while retaining concrete
mismatch rejection. The telescope layout foundation is established for later
evidence, class-provider, and target-discovery payloads; those later features do
not become implemented merely by sharing the representation.

### Goals

- complete dependent products and existential abstraction;
- use telescopes consistently for constructors, records, evidence, and target
  discovery.

### Work

1. Replace all compiler-generated binary Sigma/row chains for products with one
   canonical n-ary telescope representation.
2. Preserve n-ary lambda parameters, call arguments, products, records,
   constructors, classes, and packages through every semantic pass.
3. Elaborate dependent telescope introduction left to right.
4. Elaborate `unpack` with witness/value binders and escape checking.
5. Define retained versus erased witness layout.
6. Lower retained telescopes to flat runtime fields with stable layout metadata.
7. Integrate dependent pattern refinement with GADT constructor results.
8. Add existential abstraction tests across functions and modules.
9. Add negative tests for escaping witnesses and invalid dependent fields.

### Acceptance gate

- Pi and product telescopes share one binder/substitution implementation;
- no pass-boundary invariant contains a compiler-generated nested pair encoding;
- existential witnesses cannot escape scope;
- erased witnesses affect typing but not runtime layout;
- LLVM native preserves retained telescope representation and stable slots;
- GADT and dependent-record tests pass in strict mode.

### Current executable evidence

- `P43_Phase3_TelescopeValues.tl` exercises anonymous, labelled, nested, and
  composed three-field values on LLVM native;
- `P44_Phase3_DependentTelescopes.tl` exercises dependent construction,
  projection, extension, and higher-order composition on LLVM native;
- `P45_Phase3_ExistentialPackages.tl` exercises witness inference, packaging,
  unpacking, higher-order use, and native layout;
- `P46_Phase3_GADTRefinement.tl` exercises indexed constructors, dependent
  records, and branch-local result refinement;
- `P47_Phase3_EqualityRefinement.tl` exercises equality symmetry,
  transitivity, higher-kinded transport, and arbitrary index rewriting;
- `N04`, `N14`, and `N15` reject escaping or ambiguous existential witnesses
  and concrete GADT index mismatch; the Phase 2 bad-`Refl` negative continues
  to reject definitionally distinct values;
- the promoted `F01`, `F09`, `F18`, `F19`, `F21`, and `F22` programs cover
  existential/quantifier spellings, open records, tuple patterns, and
  projection syntax through LLVM native.

## 9. Phase 4: Evidence, Coherence, Laws, and Repr

**Status: complete (re-audited 2026-08-06).** `requires` constraints elaborate to typed
evidence binders and every resolved semantic call carries a stable witness.
Instances have canonical declaration identities, exact multi-parameter heads,
deterministic specificity and ambiguity rules, explicit named alternatives,
and target overlays that cannot change the selected semantic head. Stage-R
specialization retries concrete obligations without reconstructing dispatch
from untyped syntax, and direct Stage-R -> RuntimeCore lowering preserves evidence,
class, repr, and telescope intent.

Laws are checked propositions with validation tracked independently for each
law/evidence pair. Only proved or compiler-established facts are optimizer-safe
by default; trusted facts require an explicit optimizer policy, while tested or
unchecked declarations never authorize rewrites. Repr declarations validate
conversion and invariant signatures and bodies, reject conflicting defaults,
retain distinct named edges, and resolve `as` only through declared evidence.
The current context permits exactly one canonical default; target-profile
refinement composes with this rule when Phase 9 introduces target plans.

### Goals

- make algebraic abstraction first-class and predictable;
- make law use honest;
- make representation selection explicit and coherent.

### Work

1. Elaborate `requires` to typed implicit evidence Pi binders.
2. Represent instances as evidence values with stable identities.
3. Define lexical, imported, derived, and target-refined coherence rules.
4. Reject ambiguous overlap; support explicit named evidence when needed.
5. Support evidence in fields, returns, higher-order functions, and Sigma values.
6. Remove automatic global morphism-path composition. Provide explicit composed
   bridges/functions where desired.
7. Type each `law` as a proposition and attach declared/tested/proven/trusted or
   compiler-validated status.
8. Add property-test generation and optimizer trust policy.
9. Require repr declarations to provide coherent `Iso` or directional `Embed`
   evidence plus invariants/status.
10. Select one default repr per target profile and specialization context.

### Acceptance gate

- every implicit dispatch in Stage-R names selected evidence;
- ambiguous programs fail deterministically;
- first-class evidence works without monomorphizer reconstruction;
- no optimization assumes an unvalidated law;
- `as` resolves only declared repr evidence;
- repr round-trip/property suites run for standard representations.

### Current executable evidence

- `P48_Phase4_EvidenceLaws.tl` passes eight LLVM assertions covering canonical
  and named evidence, multiple carriers and obligations, returned dictionaries
  and closures, nested types, and higher-order composition;
- `P49_Phase4_ReprCoherence.tl` passes eight LLVM assertions covering default
  and alternate repr edges, both directions, round trips, and edge identity;
- `P50` through `P53` add 28 LLVM assertions for generic/specific and
  multi-parameter evidence, evidence-carrying existential packages, law safety,
  restricted and parameterized repr round trips, and independent repr edges;
- `N16`, `N17`, and `N18` reject invalid repr conversion signatures,
  conflicting defaults, and invalid invariant signatures at the intended
  compiler stage;
- Haskell regressions cover duplicate and overlapping heads, deterministic
  ambiguity, specialization retries, sequential-module evidence resolution,
  per-instance law status, optimizer trust, and repr contract validation;
- `N19` through `N25` additionally pin missing canonical/named evidence,
  incomparable overlap, malformed laws, forbidden repr composition, duplicate
  repr edges, and conversion-body mismatches;
- the complete Phase 0-4 source gate passes 123/123 assertions, and the catalog
  enforces Phase 4's eight positive LLVM programs plus eleven negative programs.

## 10. Phase 5: Effects and Deep Handlers

**Status: complete (2026-08-07).** The target-neutral effect contract and the
declared Phase 5 LLVM gate pass. Phase 7B subsequently completed recursive
lexical-handler lowering through artifact-local CPS workers without changing
the Phase 5 surface contract.

### Goals

- implement the normative row-polymorphic, deep-handler model;
- make resumption cost and safety explicit;
- preserve direct-style performance when handlers are statically known.

### Work

1. Normalize effect rows and make operation IDs explicit in Stage-R.
2. Implement deep handler scope and scoped `resume` bindings.
3. Add `Abort`, `Linear`, `Affine`, and `Many` resumption requirements, keeping
   affine as the default.
4. Enforce multiplicity and prohibit resumption escape unless explicitly typed.
5. Lower known one-shot handlers to direct calls/jumps where valid.
6. Add selective CPS for general resumptions and runtime frames for dynamic
   handlers.
7. Specify exception, cancellation, resource cleanup, and target failure effects.
8. Rebase actions, mutable refs/arrays, Console, FileIO, and State on the same
   effect semantics.

### Acceptance gate

- nested and resumed handlers are observably deep on all supporting backends;
- illegal multi-resume programs fail statically;
- scoped resumptions cannot escape through returned closures;
- default handlers are coherent in one target/deployment context;
- handling subtracts exactly the handled effect and retains handler effects;
- effect rows contain no unresolved labels at artifact boundaries;
- direct known handlers have benchmarked near-direct-call lowering;
- cleanup and exception behavior is differential-tested.

The catalog records this completed gate in `completedPhaseGates`: 33 positive
Tulam programs containing 109 LLVM assertions execute and 29 negative programs
reject for their specified effect diagnostic. Twenty-five enforced coverage
areas exercise closed/open row algebra, normalization,
subsumption and residuals, handler completeness and typing, parameterization,
lexical/deep scope, all four resumption modes, escape analysis, handler result
and effect transformation, defaults, action order, unhandled effects,
exceptions, class/effect composition, exact label-specific installation,
ordered grouped installation, and installation lifecycle scope. Every positive
case has a nonzero assertion count, every Phase 5 known gap belongs to the gate,
and every gate case belongs to a named coverage area.

Interactions whose other half is owned by a later phase are registered as
deferred obligations rather than misreported as covered. Effects with laziness
are owned by Phase 8, target-handler equivalence by Phases 9/12, and async/STM
by Phases 11/13. The formerly blocked Phase 5 contracts are approved: handlers
have contextual identity-by-default `return` clauses, optional contextual deep
`finally` clauses for language-observable unwinding, and row-label-qualified
operation calls and values for otherwise ambiguous operation identities, exact
label-specific handler installation, and ordered flat installation telescopes.
These contracts are covered by positive and negative Tulam programs and
implemented in target-neutral Stage-R before backend-specific lowering.
Phase 7B completed the formerly deferred recursive lexical-handler case through
artifact-local CPS workers. Laziness, target equivalence, and async/STM
interactions remain owned by their later phases.

## 11. Phase 6: Lightweight Project Foundation

**Status: complete (2026-08-06).** The project acceptance suite and top-level
value source gate pass on the LLVM native reference path.

### Goals

- make a directory of Tulam modules directly checkable, runnable, and buildable;
- use typed Tulam data without creating a second configuration language;
- establish deterministic graph, dependency, profile, and lockfile contracts;
- preserve single-file compiler commands.

### Delivered

1. Added the compiler-shipped `Tulam.Build.V1` schema and bounded, pure manifest
   evaluator with ordinary helper values/functions and no effects or project
   imports.
2. Implemented nearest-parent and explicit project discovery, product/profile
   selection, path/module identity, duplicate detection, cycle detection,
   dependency-first ordering, entry validation, and standard-library identity
   protection.
3. Implemented direct-dependency import enforcement, local dependencies, exact
   Git commit dependencies, offline acquisition, deterministic SHA-256 source
   identity, atomic `tulam.lock` updates, and strict `--locked` validation.
4. Added `check`, `run`, `build`, `test`, `lock`, `project show`, and
   `project graph` operations with registered project passes and structured
   diagnostics.
5. Completed ordinary top-level immutable value inference, checking,
   dependency ordering, higher-order use, and native lowering needed by typed
   manifests.
6. Added project fixtures plus positive, compositional, negative, lock, local
   dependency, graph, discovery, and native artifact acceptance checks.

### Acceptance gate

- project manifests are ordinary restricted Tulam values checked against the
  versioned compiler schema;
- malformed/effectful manifests fail before project source is loaded;
- canonical module graphs and direct package dependencies are deterministic;
- lockfiles detect manifest/dependency drift and support offline checks;
- project check/run/build/test use LLVM native and single-file use is unchanged;
- top-level values pass multiple LLVM source programs and negative checks.

## 12. Phase 7: Compiled REPL, Runtime and Backend Semantic Parity

**Status: complete for the current native reference scope (2026-08-09).** Phase
7A delivers the canonical compiled REPL and self-contained native toolchain;
Phase 7B delivers native semantic parity; Phase 7C delivers the verified
ownership, lifetime, reclamation, and safe-reuse foundation; Phase 7D delivers
the first profile-guided ownership and allocator optimization increment; Phase
7E specializes statically handled acyclic effects; and Phase 7F extends verified
ownership optimization through narrow control-flow joins. Later laziness,
foreign-code, and concurrency phases extend this foundation rather than reopen
its single-threaded contract.

### Goals

- make LLVM native a reliable host for the complete semantic core;
- restore a full interactive workflow without creating an interpreter or a
  second executable pipeline;
- establish memory safety before laziness, remote execution, and concurrency.

### Delivered foundations

1. One immutable closed RuntimeCore artifact path feeds shared effect lowering,
   verification, optimization, provider freezing, native LIR, LLVM, and the
   compiler-shipped toolchain.
2. `Backend.LLVM.Native` declaratively selects primitive storage and operation
   associations; `Ref(a)` and `MutArray(a)` lift the selected element storage.
3. Closed-artifact escape summaries stack-promote nonescaping references across
   recursive helper parameters, allowing LLVM scalar promotion.
4. Exact LLVM attribute sets receive deterministic identities, and typed array
   initialization uses width-specialized contiguous fills.
5. Native/C++ AWFY comparison uses amplified workloads, warm-up, repeated
   process samples, and medians. The current default balanced native/C++
   geometric mean is 1.04x; throughput mode is 1.14x.
6. Representation-polymorphic immutable arrays and nullary structural equality
   have independent native acceptance programs over provider-selected storage.
7. Typed semantic reflection, computed `DataCode`, procedural derivation,
   inferred evidence requirements, explicit runtime reflection, and the
   class-owned/structural distinction have complete positive and negative
   Phase 7 source coverage.
8. The compiler handles direct `Derivation` evidence requests and explicit
   recipe rejection before checking generated providers. Reflection and
   derivation failures use registered `TLC-REFLECT-*` and `TLC-DERIVE-*` codes.
9. Structured evidence witness terms preserve parameterized specializations;
   complete provider schemas validate before reachability pruning; direct target
   externs lower without residual evidence dispatch.
10. The native closure word ABI restores typed scalar arguments and materializes
    `Unit` as zero when a direct LLVM `void` result crosses a closure boundary.

### Phase 7A: Canonical Compiled REPL (complete)

The no-argument shell is now an interactive compiler driver over the sole
optimized artifact pipeline. It implements transactional declarations,
redefinition rollback, hidden strict Stage-R expression entries, project-aware
load/reload/reset, exact result types, and generation-namespaced LLVM modules.

A persistent out-of-process LLVM ORC worker loads those modules through a
versioned data-only protocol. It captures output and timing while isolating the
compiler from generated-code faults. Startup/handshake failure uses the same
module through an isolated AOT correctness fallback. A request that has begun
execution is never replayed. Crashes, timeouts, and Ctrl-C discard the worker
while preserving the checked session.

The release toolchain pins LLVM 22.1.8 and ships the worker, Clang, LLD,
runtime bitcode, compiler runtime archive, platform link interface, and private
dynamic-library closure. Schema-3 manifests are platform/architecture checked
and relocatable. Clean-environment release tests prove ORC and AOT operation
after moving the installation prefix, without host compiler tools or SDKs.

The full architecture, failure semantics, and packaging contract is in
[ReplDesign.md](ReplDesign.md).

#### REPL acceptance gate

- architecture tests prove that interactive execution invokes the canonical
  artifact builder and contains no runtime Surface/CLM evaluator fallback;
- transcript tests cover persistent values/functions, redefinition, imports,
  project context, tuples, ADTs, classes, evidence, repr, effects, failures,
  interruption, and worker crashes using real Tulam programs;
- each successful expression reaches strict Stage-R and the registered native
  verify/optimize/provider/toolchain passes, visible in trace output;
- optimization-on and optimization-off sessions are observably equivalent;
- rejected input leaves the previous valid session usable;
- compiler startup is persistent, standard-library work is cached, and
  compilation/execution latency is measured separately.

### Completed Phase 7 work

#### Phase 7B: Native semantic parity (complete)

The Phase 7 planned gate covers literals, closures, recursive lexical handlers,
classes, provider reachability, representation-polymorphic arrays, nullary
derivation, typed reflection/derivation, runtime reflection, and explicit class
derivation mode. Before the Phase 7C additions, its 38 focused programs passed
212 native assertions, and the exhaustive catalog had no Phase 7 XFAIL.
Generated origin chains,
target-aware provider pruning, direct extern lowering, and the uniform closure
transport ABI are exercised in compiler and Tulam tests. This establishes the
complete non-ownership executable core against which Phase 7C inserts lifetime
operations.

#### Phase 7C: Ownership and lifetime correctness (complete for native scope)

The authoritative architecture is
[backends/MemoryManagementDesign.md](backends/MemoryManagementDesign.md). It is
a hybrid provider-driven design: typed ownership is explicit after RuntimeCore,
while each frozen provider layout selects immediate, immortal, counted, region,
host-managed, or foreign lifetime behavior.

1. The frozen provider contract carries `LifetimeRep`, field actions, cycle and
   sharing policy, reuse classes, and checked argument/result ABI facts. Dynamic,
   host-managed, and foreign extern results therefore use checked ownership
   operations without target-side source-name guesses.
2. RuntimeCore lowers to typed provider-owned `NativeCore`; registered escape,
   borrow, ownership insertion, verification, and reuse passes run before LIR.
   LIR materialization has an independent CFG/token verifier.
3. Cleanup is path-sensitive across branches and returns. Reuse requires exact
   layout compatibility, a final owned use, and a definition that dominates the
   replacement allocation; branch-local candidates cannot escape a merge.
4. The runtime has compact registered layout descriptors, iterative bounded
   release queues, local/shared/persistent states, safe publication, exact-cell
   reuse, mutable replacement/take barriers, and budgeted selective cycle work.
5. Six focused Tulam programs cover aliasing/opening, reconstruction/reuse,
   closures/effects, mutable arrays, allocation soak, and class/String ownership.
   At the Phase 7C boundary the suite passed 44 programs and 241 native assertions.
6. At the Phase 7C boundary, normal and ASan/UBSan runtime gates passed 13 checks;
   all four memory policies
   pass the source-level bounded-RSS soak; conformance, unit, native, class,
   project, diagnostic, REPL, release, and performance suites remain green.
7. Future direct-memory operations remain an approved extension point over
   representations, effects, target capabilities, regions, and shape evidence;
   Phase 7C adds no syntax.

#### Phase 7D: Ownership and allocator optimization (complete for native scope)

Phase 7D follows the profile evidence while preserving the verified Phase 7C
contract and adds no syntax:

1. Local nonescaping aggregates support physical strong-field transfer with a
   uniqueness-checked runtime fallback; eligible same-block aggregates are
   scalar-replaced completely.
2. Final-use mutable-array replacements consume ownership tokens. Proved
   read/clear, linked-child replacement, and load/rebuild/rebind patterns fuse
   into ownership transfers while exact array/index and alias checks preserve
   the general barrier fallback.
3. Checked semantic acyclicity reaches provider storage planning and selects
   barriers that omit irrelevant cycle work. Cycle-capable layouts retain
   indexed candidate tracking and reusable trial-deletion scratch.
4. Local ownership and allocation fast paths are inlined; release/reuse queues
   use per-size-class indexes; external and arena allocations use indexed
   lookup; memory-tight mode returns empty arenas.
5. All four policies now choose arena size as well as release/cycle budgets and
   safe-point frequency. Twenty-two counters cover allocation, ownership,
   release/reuse queues, cycles, publication, and arena return.
6. `P77` and `P78` add source-level transfer and aggregate-ownership coverage.
   The full phase gate passes 46 programs and 251 assertions, and normal plus
   ASan/UBSan runtime gates pass 17 checks.
7. The canonical five-way AWFY geometric mean is 1.17x C++ for balanced and
   1.18x for throughput, compared with the preceding 1.28x/1.32x run. Towers
   improves from 275/303 to 108/110 microseconds without benchmark-specific
   recognition; it remains the principal memory-sensitive laggard at about
   5.5x C++.

#### Phase 7E: Static handled-effect specialization (complete)

Phase 7E removes the largest measured compiler-generated effect overhead and
adds no syntax or static-semantic rule:

1. Each lexical handler computes the closed reachable effectful helper graph
   and its strongly connected components. Only self-recursive or mutually
   recursive SCC members enter the target-neutral worker ABI.
2. Acyclic helper chains use the existing hygienic static-expansion path.
   Handler operations, captured continuations, return transformation,
   finalization, and abortive exits are resolved at compile time, after which
   shared RuntimeCore optimization removes administrative applications.
3. Recursive and mutually recursive handlers retain the verified flat-tuple
   selector/success/abort worker. The optimization therefore removes no
   capability and does not weaken deep-handler semantics.
4. The change remains inside the registered `effects.elaborate` pass. No
   backend recognizes handler names or source programs, and all downstream
   RuntimeCore and ownership verifiers remain mandatory.
5. `P79` and `P80` cover independent acyclic chains, repeated requests,
   non-tail continuations, return, `finally`, and abortive exits through LLVM
   native. Unit tests separately assert that acyclic graphs contain no worker
   while recursive graphs still do.
6. The startup-subtracted 10-million-step benchmark now reports static handled
   and direct execution at the same 1 ms timing floor (`1.00x`), versus the
   preceding `472x` ratio. The benchmark fails above `5x` by default, while
   emitted LLVM inspection confirms the selector tuple and worker closures are
   absent rather than merely faster.

#### Phase 7F: Verified control-flow ownership optimization (complete)

Phase 7F extends the native optimization pipeline without adding syntax or a
static-semantic rule:

1. An independently owned pointer selected by a typed ownership phi may feed
   exact-layout reuse. Closed-artifact borrowed-result summaries exclude phis
   whose alternatives retain an alias into another live owner.
2. Immediate aggregates allocated and fully initialized on branch paths may be
   scalar-replaced at a join. The optimizer emits one flat field phi per
   retained field, preserving Tulam's n-ary representation rather than forming
   nested products.
3. The proof accepts direct predecessor blocks and linear unconditional
   single-predecessor trampolines generated by ordinary lowering. It rejects
   managed fields, partial initialization, null alternatives, loops,
   reconvergence, unknown uses, stores, calls, and escaping aggregate results.
4. NativeCore and LIR ownership verification remain mandatory after the
   transformation. Unsupported shapes continue through the existing retain,
   release, and allocation path.
5. `P81` and `P82` cover branch construction/rebuild and borrowed aliases across
   joins through LLVM native. Unit tests distinguish owned-phi reuse from
   borrowed-phi non-reuse and pin positive and negative scalarization shapes.
6. The generic 5,000,000-iteration join benchmark improved from 273 ms before
   the optimization to 50 ms in the complete ten-workload gate (`5.46x`).
   Emitted LLVM confirms that branch allocations and field traffic disappear;
   the returned value remains allocated according to its ownership contract.

### Acceptance gate

- every Phase 7 planned positive case passes on LLVM native and every planned
  negative case rejects for its pinned reason; all completed earlier-phase
  gates remain green, while later-phase XFAILs do not block Phase 7 completion;
- the canonical compiled REPL gate passes without an evaluator fallback;
- long-running allocation tests have bounded memory;
- closure, class, effect, error, and cleanup behavior is equivalent;
- sanitizers/provenance tests show no use-after-free or double-free;
- optimization-off and optimization-on results are equivalent.

Arbitrary-CFG and managed-field ownership propagation, stack/region placement,
sustained latency distributions, and later foreign/lazy/concurrent integrations
remain optimization or future-phase work. They do not weaken the accepted
native ownership safety contract, and each remains behind the same differential
and sanitizer gates.

## 13. Phase 8: Full Explicit Laziness

### Goals

- implement full memoized call-by-need while keeping strict evaluation default;
- make laziness compatible with effects and later threading.

### Work

1. Implement `Lazy(a)`, `delay`, `force`, `~expr`, lazy fields, and lazy binders.
2. Add explicit `EDelay`/`EForce` and runtime-core operations.
3. Implement unevaluated/evaluating/evaluated/failed thunk states.
4. Preserve sharing, black-hole detection, exception memoization, and handler
   scope.
5. Implement demand analysis, worker/wrapper transformation, and safe force
   elimination.
6. Support corecursive streams and cyclic lazy data without making all data lazy.
7. Design atomic thunk ownership/waiting now; activate it in Phase 13.

### Acceptance gate

- forcing occurs at most once in single-threaded execution;
- repeated failure observes the memoized failure policy;
- black holes are diagnosed;
- infinite productive structures work;
- strict programs pay no mandatory thunk allocation cost;
- LLVM native passes the complete lazy/effect interaction tests.

## 14. Phase 9: Abstract Target Surface and Static Planning

### Goals

- implement the unified target abstraction without CPU/GPU hard-coding;
- keep placement optional for ordinary callers;
- make compilation and execution components composable;
- consume the Phase 6 project profiles without creating a second placement
  abstraction.

### Work

1. Remove expression `TargetSwitch` from parser, AST, checker, and CLM.
2. Parse and elaborate declaration `on policy` and module
   `default target policy;` clauses.
3. Define standard `Target`, `Supports`, `Handles`, `Compiles`, `Executes`,
   `Portable`, and related evidence interfaces in the library/compiler contract.
4. Treat policies as ordinary pure ADT values normalized for planning.
5. Expand target blocks to functions/actions/methods, instances, handlers, repr,
   extern metadata, and private helpers.
6. Check every target variant as a refinement of a canonical declaration.
7. Infer capability, effect, representation, ABI, and transfer requirements.
8. Build a typed region-based `CompilationPlan` using canonical semantic IDs.
9. Model LLVM native as the initial target provider, followed by the local
    process/container provider used to prove provider independence.
10. Retire the pre-Phase-9 `ProviderBootstrap` selection path: resolve providers
    from typed profiles and the deployment set, load only the provider modules
    required by selected regions/capabilities, and keep backend-owned bootstrap
    descriptors only as low-level compiler-provider registration metadata.

### Acceptance gate

- ordinary source calls contain no placement ceremony;
- manifest-free single-file commands continue to work, while manifest builds
  resolve the same module graph and product entry points deterministically;
- malformed, effectful, non-normalizing, or dependency-importing manifests fail
  before project code is loaded with structured diagnostics;
- legacy target-switch and call-site placement syntax is rejected;
- variant contract mismatches fail before code generation;
- one canonical function can produce LLVM native and local isolated-process
  variants through the same planning API;
- plan dumps explain selection, requirements, and rejected alternatives.

## 15. Phase 10: Dynamic Targets, Transfer, and Fallback

### Goals

- support live devices, processes, containers, and remote workers uniformly;
- provide safe fallback without hiding transfer or replay semantics.

### Work

1. Implement target discovery as Sigma packages containing profile/handle and
   evidence.
2. Add `Remote(t,a)` residence and explicit `Transfer(a, from, to)` bridges.
3. Derive transfers only for `Portable` values with compatible repr/ABI evidence.
4. Add runtime candidate scoring, availability checks, plan caching, and telemetry.
5. Permit pre-start fallback; require explicit replay/recovery policy after
   observable execution begins.
6. Carry cancellation and target failure through effects.
7. Implement a local process/container target as the first heterogeneous proof,
   then a remote worker target.
8. Fuse adjacent target regions and eliminate redundant round trips.

### Acceptance gate

- discovery is statically typed and uses no dynamic cast escape hatch;
- non-portable values cannot cross target boundaries;
- fallback never duplicates an observable effect without explicit permission;
- local, isolated-process, and remote profiles use the same APIs;
- diagnostics show transfer volume, residence, candidate rejection, and fallback.

## 16. Phase 11: High-Performance Compute and Accelerators

### Goals

- deliver portable high-level math with specialized SIMD/parallel/accelerator
  execution;
- make shape, algebra, and law information useful to optimization.

### Work

1. Finish SIMD vector representations and lane operations on current native
   targets.
2. Define bulk/shape/memory-space structures without backend-specific keywords.
3. Specialize kernels using dependent dimensions and retained shape evidence.
4. Add target variants for matrix, vector, transform, statistics, and collection
   primitives while preserving canonical contracts.
5. Introduce an accelerator target provider only after the abstract contracts
   work for LLVM native and process/container targets.
6. Implement kernel legality checks, fusion, buffer residence, transfer planning,
   asynchronous launch, and compatible general-target fallback.
7. Gate reassociation/vectorization on numeric semantics and validated laws;
   never assume exact Field laws for IEEE floating point.
8. Add numerical tolerance, determinism, transfer-inclusive performance, and
   differential benchmark suites.

### Acceptance gate

- the same library call runs on native scalar, SIMD, and at least one accelerator
  provider through policy selection;
- unavailable accelerators fall back before observable start;
- transfer cost is visible in plans and benchmarks;
- numerical contracts are explicit and tested;
- no accelerator name appears in canonical function signatures unless the API is
  intentionally target-specific.

## 17. Phase 12: OOP and Foreign-Platform Providers

### Goals

- preserve first-class tulam classes while mapping naturally to target object
  systems;
- make interop contract-first and target-specific only in implementation.

### Work

1. Finalize class ABI metadata, virtual slots, nominal identity, and visibility.
2. Complete native C++-compatible class lowering where ABI guarantees permit it.
3. Implement .NET and JavaScript/TypeScript target providers using native class
   models.
4. Build metadata resolvers for assemblies, packages, headers/modules, and Apple
   frameworks.
5. Map nullability, exceptions, async APIs, callbacks, generics, ownership, and
   contained mutation into ordinary types/effects/classes.
6. Keep foreign layouts in target metadata/repr rather than public source
   annotations.
7. Add cross-language subclassing/conformance only where the target ABI can
   preserve tulam's contract.

### Acceptance gate

- ordinary tulam class code maps to native target classes without per-class user
  boilerplate;
- method types, inheritance, override/final rules, and effects remain invariant;
- unsupported ABI mappings fail with focused diagnostics;
- round-trip callback, exception, ownership, and subclass tests pass per target.

## 18. Phase 13: Structured Concurrency, Channels, Actors, and STM

### Goals

- add concurrency as a natural extension of effects, targets, and scope-indexed
  resources;
- avoid unstructured task leaks and unsound lazy/memory behavior.

### Work

1. Implement scope-indexed `Task(scope,a)` and structured spawn/await/cancel APIs.
2. Add nursery/supervisor semantics and deterministic cleanup.
3. Integrate target handles so a task may execute locally or on another selected
   target without changing task semantics.
4. Implement bounded channels with close/backpressure/select behavior.
5. Build actors as a library/runtime layer over tasks and channels.
6. Implement STM with typed `STM(a)`, retry/orElse, validation, and effect
   restrictions.
7. Activate thread-safe thunk forcing and concurrent RC/ownership rules.
8. Add deterministic scheduler mode, race tests, cancellation tests, and stress
   tests.

### Acceptance gate

- tasks cannot outlive their scope without an explicit detached capability;
- cancellation and exceptions preserve cleanup across targets;
- channels and STM have documented fairness/retry semantics;
- lazy values are forced once under contention;
- thread/memory sanitizers pass sustained stress suites.

## 19. Phase 14: Separate Compilation and Product Stabilization

### Goals

- make the language usable as a reproducible multi-target toolchain;
- stabilize interfaces without freezing implementation experimentation.

### Work

1. Emit typed module interfaces with semantic IDs, class/evidence/effect/repr
   contracts, target requirements, and law status.
2. Separate semantic interface hashes from target artifact hashes.
3. Implement incremental and parallel module compilation.
4. Serialize native objects, target plan fragments, and debug maps.
5. Extend the Phase 6 manifest boundary with external content-addressed package
   resolution, complete lockfiles, publication/store tooling, and reproducible
   transitive dependency acquisition.
6. Productize the LSP process, workspace index, and protocol adapters over the
   already implemented compiler-service queries and typed elaboration database.
7. Add formatter, documentation generator, profiler, target-plan inspector, and
   conformance runner.
8. Run fuzzing, differential testing, ABI compatibility, long-running memory,
   and release performance gates.

### Acceptance gate

- unchanged semantic interfaces avoid dependent rechecking;
- target artifact changes do not falsely change semantic identity;
- clean and incremental builds are equivalent and reproducible;
- editor/tooling answers use the same typed facts as compilation;
- a versioned language conformance suite covers every normative reference section.

## 20. Continuous Workstreams

These run through all phases and do not get deferred to a cleanup phase.

### Documentation conformance

- update Language Reference examples before accepting surface syntax changes;
- update focused semantics in the same change as compiler behavior;
- reject undocumented parser forms and stale examples in CI.

### Diagnostics

- `Compiler.Source`, `Compiler.Stage`, and `Compiler.Diagnostic` now define the
  shared source, pass, diagnostic, event, and rendering contracts. Current and
  future passes are inventoried with implemented/foundation/planned status.
- Batch `check`, `run`, `build`, `explain`, and `stages` commands and matching
  shell feedback controls use independent detail, verbosity, remark, format,
  color, and error-limit settings. Diagnostics/events use stderr and program
  results use stdout.
- Human, short, JSON Lines, and aggregated SARIF rendering are implemented.
  Registry validation runs at startup and in tests; recursive source audits
  reject unregistered literal pass IDs/codes, raw tracing, and new legacy
  producers. Optimization passes emit selectable applied, missed, and summary
  remarks.
- Detailed successful builds enumerate discovered modules, distinguish cache
  hits from source compilation, confirm checked/lowered module results, and
  report source-associated pass IDs, owners, status, and timing for the requested
  program. Verbose mode additionally expands passes inside library/dependency
  modules; trace adds pass starts and internal decisions.
- Module cache writers stamp the active interface format version, and the
  diagnostics acceptance gate primes then verifies a real standard-library
  cache restoration. Cache claims therefore cannot pass while every artifact is
  immediately rejected by the matching reader.
- preserve exact source spans and declaration context through Stage-R, CLM,
  target IR, artifacts, and runtime frames; declaration-level point spans are
  the current compatibility foundation;
- the active compiler has zero legacy diagnostic producer sites. Continue to
  enrich inferred/expected types, evidence candidates, effect rows, coercions,
  target requirements, and fallback decisions as those stages mature;
- LLVM debug metadata/native stack mapping and warning allow/warn/deny policy
  remain open foundation work;
- test important diagnostics as stable user-facing behavior. Registry,
  renderer, color, stream-routing, batch-exit, and legacy-count checks are
  continuous gates. See `DiagnosticDesign.md`.

### Testing

- require multiple tulam source programs for every programmer-visible feature;
- run positive programs through the full parser-to-backend pipeline on every
  supported target and assert exact output counts;
- assert negative source programs are rejected for the intended reason, while
  keeping well-typed implementation gaps in a separate suite;
- unit and property tests for local algorithms;
- negative tests for static rejection;
- elaborated/core-shape tests for pass invariants;
- LLVM native target conformance; add differential tests only for explicitly
  promoted reference targets;
- fuzzing for parser, substitution, unification, and serialization;
- benchmark gates with correctness checks and recorded environments.

### Standard-library stabilization

`lib/Base.tl` is the curated stable and executable standard-library facade, not
an inventory of every library contract that Tulam may eventually provide. A
module may be re-exported from `Base` only when every public declaration exposed
through that re-export:

- passes strict checking and closed Stage-R validation;
- has a documented, internally consistent, target-independent contract;
- has a complete implementation for at least one registered compilation target,
  currently the LLVM native reference target;
- compiles, links, and executes through that target;
- has source-language acceptance for ordinary behavior and important failures;
- cannot reach an unimplemented intrinsic, handler, provider operation, or
  external symbol.

Target-provider overlays are selected and loaded by the compiler. They are not
part of the portable `Base` namespace. A wider library surface may remain in
explicit preview or experimental modules, or in design documents before it is
ready to be a source API. Unsupported imported operations must fail during
target planning with a structured diagnostic; a successful compilation may not
defer that failure to the linker.

Until Phase 9, compiler-shipped overlays are discovered through the small
target-neutral `ProviderBootstrap` registry. The registry only maps the current
command/project target name to required and canonical-module-conditional
provider source modules; backend descriptors own those module paths, and the
generic module loader contains no LLVM/native knowledge. This is transitional
discovery plumbing, not the target-selection design. Phase 9 must replace its
string/alias lookup and eager whole-provider loading with typed target-profile,
capability, region, and deployment planning. Bootstrap descriptors may survive
only as compiler-provider registration metadata beneath that planner.

The initial stabilization order is:

1. **Complete:** separate native-provider loading from the `Base` re-export
   graph and remove provider-only and declaration-only future modules from the
   stable facade;
2. **Complete:** redesign portable `String` semantics, its portable UTF-8
   implementation, target representations, native interop boundaries, and
   executable tests;
3. close or remove incomplete stable effects, especially console input, file
   I/O, exception, and state handlers;
4. reconcile numeric laws, primitive edge semantics, literal construction, and
   total versus partial conversion;
5. complete the selected stable collection instance matrix and native behavior;
6. generate deterministic standard-library documentation from checked module
   information and enforce the facade/provider matrix in CI.

### String and UTF-8 stabilization (complete for native scope)

1. `LanguageReference.md` owns Unicode scalar literals, exact `Char` and
   `String` semantics, the complete `Textual` API, stable hashing/showing, and
   checked UTF-8 validation behavior.
2. `lib/String.tl` owns the portable contracts and defaults; `lib/Utf8.tl` owns
   the opaque validated portable implementation; `lib/Str.tl` is compatibility
   re-export only and introduces no second string type.
3. Native freezes declarative `String`/`Utf8` representation and operation
   associations from `lib/Backend/LLVM/Native.tl`. Runtime strings carry byte
   length, scalar length, FNV-1a hash, and embedded-NUL-safe payload bytes.
4. Equality, scalar lexicographic ordering, slicing, indexing, replacement,
   splitting, joining, ASCII transforms, canonical `Show`, and UTF-8 codecs
   have matching compile-time and native implementations.
5. Four independent positive Tulam programs execute 92 LLVM assertions, and
   four negative programs pin surrogate and out-of-range escape rejection.
   Normal and sanitized memory gates, all four memory profiles, native
   correctness, AWFY, and native microbenchmarks remain green.
6. Future providers may represent semantic `String` with a host string class
   while compiling portable `Utf8` alongside it. Both implement `Textual`; a
   provider must adapt host code-unit indexing to Tulam scalar semantics.

### Performance

- measure compile time, runtime, allocation, code size, transfer, and latency;
- retain optimization-off reference modes;
- require semantics-preserving evidence for every transformation;
- keep benchmark-specific tuning out of canonical semantics.

## 21. Immediate Next Work

Phases 0 through 7F are complete for the current LLVM native reference scope.
The approved optimization tranche, `Base` facade/provider split, and portable
String/UTF-8 redesign are complete. The immediate next work is the mandatory
Semantic Front-End Foundation Gate defined in
[SemanticFrontendImplementationPlan.md](SemanticFrontendImplementationPlan.md).
Feature expansion and remaining standard-library semantic work pause while the
compiler gains one exact source model, resolved HIR, typed elaboration database,
strict module seal, and mechanical Stage-R projection.

The gate follows [CompilerArchitecture.md](CompilerArchitecture.md) strictly.
Before implementation of each stage, its complete input/output representation,
owned decisions, forbidden responsibilities, verifier, diagnostics,
incremental lifetime, tests, compatibility adapter, and deletion point are
reviewed and approved. Existing provider re-elaboration and specialization
identity regressions remain pinned architectural reproducers until their owning
contracts replace the violating paths; they are not patched through those
paths first.

After that foundation:

1. resume the standard-library stabilization sequence, including incomplete
   stable effects, over the canonical semantic database;
2. review and approve the complete Phase 8 explicit-laziness design and planned
   Tulam matrix before implementing it;
3. separately decide whether a constrained .NET provider/class-ABI proof should
   precede Phase 8; it must consume the same closed RuntimeCore artifact and
   declarative provider contract rather than introduce another pipeline;
4. continue later with the Phase 9 abstract target graph and direct `SemanticId`
   provider keys, retaining correctness and `--fp-contract=off` as the baseline;
5. before each later phase, approve its complete planned positive/negative
   Tulam matrix and preserve the canonical RuntimeCore/provider boundary.

The complete surface-language conformance catalog is the main acceptance gate
for each later phase. The Phase 0 manifest, Phase 1 invariant checker, focused
phase programs, native reference suites, and benchmarks remain supporting
gates.
