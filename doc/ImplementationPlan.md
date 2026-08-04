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
4. focused design documents for subsystem details.

A phase is complete only when its acceptance gate passes. Existing code is a
useful baseline, not a reason to weaken the specification.

## 2. Verified Baseline

Snapshot taken on 2026-08-04 from the current worktree.

### 2.1 Working foundations

- Haskell compiler, interpreter, REPL, module loader, bytecode VM, and LLVM
  native pipeline all exist.
- The parser covers the established ADT, product, record, Pi/Sigma, class,
  structure, effect, repr, module, and target-block baseline.
- Strict type checking is the default. The standard library reaches zero strict
  type errors and zero residual type metavariables in the current test suite.
- Bidirectional checking, row unification, cumulative universes, positivity,
  termination, coverage, GADT refinement, nominal class subtyping, structure
  constraints, and type elaboration have useful implementations.
- Surface monomorphization and target-specific instance/handler maps support the
  existing libraries.
- Bytecode supports closures, mutable values, effects, and class operations at a
  useful baseline.
- LLVM has a working CLM -> LIR -> LLVM pipeline, arithmetic, constructors,
  pattern matching, mutation intrinsics, closures in selected paths, and class
  construction/field access.

### 2.2 Known semantic gaps

- Stage-R is closed and mandatory for compiled functions, but its lowering
  currently produces the established Surface-shaped input expected by CLM.
  Replacing that compatibility adapter with direct Stage-R -> CLM lowering is
  architectural cleanup; it is not a semantic fallback and cannot admit an
  unelaborated expression.
- Dependent Pi application uses capture-avoiding substitution of the accepted
  term, and nominal subsumption preserves an explicit coercion in the dependent
  result. Definitional conversion is demand-driven and may unfold only
  declarations admitted by termination-based transparency metadata. Universe
  levels are generalized and instantiated, with symbolic equality, successor,
  maximum, cumulativity, contradiction, and positive-cycle solving.
- Sigma parsing and internal nodes exist, but complete dependent introduction,
  elimination, witness scope, erasure, and runtime layout do not.
- Runtime tuple values are flat, but the checker still folds positional tuple
  types into nested binary `Sigma` and closed named values into row chains. This
  violates the tuple-lambda invariant and is the first Phase 3 blocker.
- Stable binder, declaration, call, obligation, and witness identities now
  exist. First-class evidence values, coherence, and higher-order evidence are
  Phase 4 work.
- Laws do not yet have a sound status/evidence model.
- Effects have useful rows and handlers, but not the normative deep-handler,
  scoped-resumption, and qualifier semantics.
- Explicit `Lazy(a)`/`~expr` call-by-need is not implemented end to end.
- Removed `execute` and call-site `on` forms are rejected. The parser still
  contains transitional target-switch machinery, while declaration placement,
  module defaults, refinement checks, and the target plan graph are incomplete.
- Repr mappings are not yet justified and selected through explicit Iso/Embed
  evidence per target profile.
- Dynamic class dispatch and lexical `super` pass bytecode/LLVM parity; general
  effect handlers remain incomplete.
- Class methods that directly perform algebra/structure dispatch can still
  reach the generated CLM method path without a resolved semantic call. The
  minimal reproducer is
  `tests/programs/gaps/gap_phase1_dispatch_inside_class_method.tl`.
- Higher-kinded declarations are checked, but passing a constructor such as
  `Maybe` as a first-class argument to runtime-reachable code is not yet lowered
  end to end. The minimal reproducer is
  `tests/programs/gaps/gap_phase2_first_class_type_constructor.tl`.
- General elimination of `PropEq(a, x, y)` by matching `Refl` does not yet
  refine arbitrary indices. This is part of Phase 3 dependent/GADT matching;
  reflexive elimination and checked `Refl` introduction are supported.
- Structured concurrency, channels, actors, and STM are designs rather than
  implemented language facilities.

### 2.3 Test status

| Suite | Result | Meaning |
|-------|--------|---------|
| `tests/run_conformance.sh` | 26 PASS, 39 expected XFAIL, 0 FAIL/XPASS across 65 target rows | primary acceptance inventory: 100 surface features, 52 programs, front end + bytecode + LLVM |
| `stack test` | 599/599 passing | includes source-level negative rejection, closed Stage-R, dependent substitution, controlled conversion, universe solving, coercions, backend boundaries, diagnostic registry enforcement, and detailed successful-event rendering |
| `tests/run_diagnostics.sh` | 20/20 passing | real Tulam CLI programs cover exits, detail levels, module/cache status, source-associated successful pass results, events, remarks, ANSI policy, stream separation, JSON Lines, SARIF, stages, and explanations |
| standard-library strict check | passing | zero type errors and zero residual metas |
| `tests/run_phase_programs.sh` | passing | four focused Phase 0-2 tulam programs; 43/43 assertions on bytecode and 43/43 on LLVM |
| `tests/run_backends.sh` | passing | 120/120 assertions on bytecode and 120/120 on LLVM |
| `tests/run_classes.sh` | passing | 13/13 assertions on bytecode and 13/13 on LLVM, including checked downcast success/failure cases |
| `tests/run_awfy.sh` | passing | all nine workloads verify and produce positive timings on both backends |
| `tests/bench_backends.sh 3` | passing | all seven workloads match exact expected results on both backends and emit JSONL records |

The executable suite contract is recorded in `tests/manifest.json`. The
surface-language gate is non-fail-fast and records every observation in
`tests/conformance/results/latest.json`. Its default mode accepts only named,
stage-pinned `XFAIL` gaps; `--require-complete` also fails while any gap remains.
Backend, AWFY, and custom benchmark runners fail on missing output,
compilation/runtime failure, invalid counts, verification failure, timeout, or
zero timing.

## 3. Ordering Principles

The phase order follows these dependencies:

1. restore a trustworthy baseline before changing semantics;
2. close typed elaboration before adding more constructs;
3. make Pi/Sigma/equality/subtyping sound before relying on dependent evidence;
4. make evidence, laws, effects, repr, and runtime boundaries explicit before
   target planning;
5. implement target abstraction before a specific accelerator provider;
6. establish memory/runtime correctness before broad concurrency;
7. optimize only behind semantic and differential tests.

Phases may overlap only where their acceptance gates do not depend on one
another. Documentation and conformance tests advance with every phase.

### 3.1 Mandatory source-language acceptance

Compiler-internal tests are necessary but cannot complete a programmer-visible
feature. Every nontrivial syntax, typing, elaboration, or runtime feature must
add at least two focused tulam source programs. Across those programs, the gate
must cover ordinary use, composition, edge cases, and dependent or higher-order
use where relevant.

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
and `tests/manifest.json`.

### 3.2 Intermission: complete surface acceptance baseline

Before Phase 3 proceeds, the Language Reference has an executable inventory of
100 feature IDs across 18 families and 52 Tulam programs. The full run produces
65 target-specific rows: 26 currently satisfy the normative expectation and 39
are named gaps owned by Phases 3 through 13. No expected failure weakens the
normative rule: valid future programs still expect execution, and removed or
invalid forms still expect rejection.

The default gate answers whether the compiler regressed relative to this
baseline. The `--require-complete` gate answers whether the entire specified
surface language is implemented. Every later phase must turn its rows from
`XFAIL` into `PASS` without changing the normative expectation to match old
compiler behavior.

### 3.3 Lightweight project manifest timing

A project manifest is required before abstract target planning, but it is not a
prerequisite for Phases 3 through 7. Until Phase 8, direct `check`, `run`, and
`build` commands continue to take an entry source file; normal source imports
define the module dependency graph.

Phase 8 introduces one deliberately small, schema-versioned project manifest.
Its responsibilities are limited to project identity, source roots, products
and entry points, local or already-pinned dependency roots, requested target
profiles, output/cache locations, and deployment capability constraints. CLI
options may override operational choices, but cannot silently change source
semantics or weaken declared capability restrictions.

The preferred manifest form is a restricted pure Tulam module evaluated against
a compiler-shipped manifest schema. It uses ordinary Tulam values rather than
new declaration keywords, may not perform effects or import project/dependency
code, and must normalize within a bounded compile-time budget. This preserves a
non-circular bootstrap: the compiler can read the manifest before resolving the
dependencies named by it. If that bootstrap proves disproportionate, the same
typed schema may initially use a data-only serialization without changing the
build model.

This is not a build-script system. There are no arbitrary shell hooks, custom
tasks, dependency version-range solver, or target-specific scripting language.
Placement remains ordinary `TargetPolicy` data from `TargetDesign.md`; the
manifest selects the permitted project/build environment rather than defining a
second placement abstraction. Compiler-generated lock and artifact metadata are
machine data and are not executed as Tulam.

External package discovery, content-addressed publication, complete lockfiles,
and registry/store tooling remain Phase 13 work. Single-file compiler use stays
supported when no manifest is present.

## 4. Roadmap Summary

| Phase | Deliverable | Depends on |
|-------|-------------|------------|
| 0 | Restore and freeze the baseline | current worktree |
| 1 | Closed typed elaboration (Stage-R) | 0 |
| 2 | Proper Pi, universes, equality, and subtype coercions | 1 |
| 3 | Proper Sigma, existentials, telescopes, and dependent matching | 2 |
| 4 | Explicit evidence, coherence, laws, and repr | 3 |
| 5 | Normative effect rows and deep handlers | 4 |
| 6 | Runtime and backend semantic parity | 5 |
| 7 | Full explicit laziness | 6 |
| 8 | Lightweight project manifest, abstract target surface, and static planning | 4, 5, 7 |
| 9 | Dynamic target discovery, transfer, fallback, and isolation | 8 |
| 10 | High-performance compute and accelerator providers | 8, 9 |
| 11 | OOP and foreign-platform target providers | 6, 8 |
| 12 | Structured concurrency, channels, actors, and STM | 7, 9 |
| 13 | Separate compilation, artifacts, tooling, and stabilization | all public semantics |

## 5. Phase 0: Restore and Freeze the Baseline

**Status: complete (2026-08-03).** The acceptance gate is green. The manifest
and hardened runners are the executable baseline contract.

### Goals

- return unit and multi-backend correctness suites to green;
- separate genuine regressions from newly asserted conformance failures;
- make test output reproducible and machine-readable;
- remove inaccurate status claims from executable docs and scripts.

### Work

1. Fix the bytecode pattern-match regression in `BCTest_Core.tl` execution.
2. Fix LLVM emission that uses `null` where an integer/word value is required.
3. Add a compact test manifest containing suite name, expected count, timeout,
   supported backend, and required external tools.
4. Preserve the Stage-R coverage check as an expected red conformance gate or
   split it from the otherwise green unit suite until Phase 1 closes it.
5. Make test scripts fail on compilation failure, zero discovered assertions,
   missing timing output, or a failed benchmark row.
6. Run and record unit, backend, class, AWFY, and custom benchmark baselines.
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

**Status: core implementation complete; acceptance reopened (2026-08-04).**
`ESurface` has been removed, all supported
expression families have explicit Stage-R nodes, compiled functions require
valid Stage-R, and both backends reject unresolved dispatch before lowering.
Calls carry deterministic IDs, origins, and explicit direct, semantic, method,
super, handler, intrinsic, or evidence intent. The standard library has zero
Stage-R invariant violations and zero residual metavariables. The focused
`P40_Phase1_ClosedElaboration.tl` program passes both backends; the class-method
semantic-dispatch gap listed in Section 2.2 must close before the phase returns
to fully complete status.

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
- current bytecode and LLVM correctness behavior remains unchanged.
- `P40_Phase1_ClosedElaboration.tl` passes on both backends and every supported
  new call family has a focused source program.

## 7. Phase 2: Proper Pi, Universes, Equality, and Subtyping

**Status: core implementation complete; acceptance reopened (2026-08-04).**
Pi application substitutes accepted terms
capture-safely; binder metadata tracks explicitness, relevance, and
multiplicity; conversion and nominal subtyping are separate relations; and
nominal subsumption elaborates explicit coercions. Checked `downcast` lowers
portably to class-tag/`Maybe` cases and passes both backends.

Definitional equality now uses demand-driven normalization with controlled
unfolding. A declaration is conversion-transparent only when its checked body
is structurally eligible and terminating; intrinsic, effectful, target-specific,
extern, representation-cast, and other opaque bodies do not unfold. Universe
levels generalize and instantiate through schemes, and the residual solver
handles equality, directed bounds, successor inversion, canonical maxima,
self-maximum equations, contradictions, and positive successor cycles. The
conversion audit and negative subtype/conversion regressions satisfy the core
gate. `P41_Phase2_PiUniverses.tl` and
`P42_Phase2_EqualitySubtyping.tl` pass both backends, while first-class runtime
application of higher-kinded constructors remains the tracked reopening item.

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
- Phase 2 positive source programs pass on every supported backend, and the
  bad-`Refl`, opaque-unfolding, subtype-as-equality, and universe-downcast
  programs are rejected in strict mode.

## 8. Phase 3: Proper Sigma and Dependent Data

**Status: in progress (2026-08-04).** Parsing, normalized product types, tuple
inference/checking, dependent left-to-right substitution, CLM, bytecode, and
LLVM now preserve one explicit n-ary telescope/tuple. The VM has a distinct
flat tuple heap value and both concrete backends reject, rather than truncate,
the current 255-retained-field target limit.

Open foundation gaps are numeric positional projection syntax, projection terms
inside dependent type syntax, unified Pi/product binder metadata, typed-to-
runtime erasure maps, and use of the same telescope machinery for every
constructor/class/evidence payload. Canonical label reordering between
structural rows and ordered telescopes also remains incomplete. Proper
existential scope and GADT refinement remain later Phase 3 work.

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
- bytecode and LLVM agree on retained telescope representation;
- GADT and dependent-record tests pass in strict mode.

### Current executable evidence

- `P43_Phase3_TelescopeValues.tl` exercises anonymous, labelled, nested, and
  composed three-field values on bytecode and LLVM;
- `P44_Phase3_DependentTelescopes.tl` exercises dependent construction,
  projection, extension, and higher-order composition on both backends;
- passing conformance programs exercise both helper-mediated and direct
  expected-type dependent telescope introduction on bytecode and LLVM;
- conformance future cases pin positional projection and projection-in-type
  parsing until those normative forms are implemented.

## 9. Phase 4: Evidence, Coherence, Laws, and Repr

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

## 10. Phase 5: Effects and Deep Handlers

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
- effect rows contain no unresolved labels at artifact boundaries;
- direct known handlers have benchmarked near-direct-call lowering;
- cleanup and exception behavior is differential-tested.

## 11. Phase 6: Runtime and Backend Semantic Parity

### Goals

- make bytecode and LLVM reliable hosts for the complete semantic core;
- establish memory safety before laziness, remote execution, and concurrency.

### Work

1. Complete general capturing closures and a stable closure calling convention.
2. Complete class construction, field access, dynamic calls, super calls, and
   target-independent fallback dispatch in LLVM.
3. Implement the Phase 5 handler strategies in both backends.
4. Introduce ownership/provenance analysis before any last-use deallocation.
5. Implement tested RC/drop/reuse or another selected production memory model.
6. Define foreign ownership, pinning, finalization, and callback lifetimes.
7. Preserve stack traces and source maps through specialization.
8. Keep NaN boxing, switch dispatch, unboxing, inlining, and allocation
   optimization behind differential and fuzz tests.

### Acceptance gate

- the full semantic conformance suite passes on bytecode and LLVM;
- long-running allocation tests have bounded memory;
- closure, class, effect, error, and cleanup behavior is equivalent;
- sanitizers/provenance tests show no use-after-free or double-free;
- optimization-off and optimization-on results are equivalent.

## 12. Phase 7: Full Explicit Laziness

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
7. Design atomic thunk ownership/waiting now; activate it in Phase 12.

### Acceptance gate

- forcing occurs at most once in single-threaded execution;
- repeated failure observes the memoized failure policy;
- black holes are diagnosed;
- infinite productive structures work;
- strict programs pay no mandatory thunk allocation cost;
- bytecode and LLVM pass identical lazy/effect interaction tests.

## 13. Phase 8: Abstract Target Surface and Static Planning

### Goals

- implement the unified target abstraction without CPU/GPU hard-coding;
- keep placement optional for ordinary callers;
- make compilation and execution components composable;
- introduce the minimum reproducible project/build boundary needed by target
  planning without creating a general build language.

### Work

1. Implement the schema-versioned lightweight manifest from Section 3.3, root
   discovery, deterministic precedence, validation diagnostics, and manifest-free
   single-file fallback.
2. Remove expression `TargetSwitch` from parser, AST, checker, and CLM.
3. Parse and elaborate declaration `on policy` and module
   `default target policy;` clauses.
4. Define standard `Target`, `Supports`, `Handles`, `Compiles`, `Executes`,
   `Portable`, and related evidence interfaces in the library/compiler contract.
5. Treat policies as ordinary pure ADT values normalized for planning.
6. Expand target blocks to functions/actions/methods, instances, handlers, repr,
   extern metadata, and private helpers.
7. Check every target variant as a refinement of a canonical declaration.
8. Infer capability, effect, representation, ABI, and transfer requirements.
9. Build a typed region-based `CompilationPlan` using canonical semantic IDs.
10. Model current bytecode and LLVM outputs as initial target providers.

### Acceptance gate

- ordinary source calls contain no placement ceremony;
- manifest-free single-file commands continue to work, while manifest builds
  resolve the same module graph and product entry points deterministically;
- malformed, effectful, non-normalizing, or dependency-importing manifests fail
  before project code is loaded with structured diagnostics;
- legacy target-switch and call-site placement syntax is rejected;
- variant contract mismatches fail before code generation;
- one canonical function can produce bytecode and LLVM target variants through
  the same planning API;
- plan dumps explain selection, requirements, and rejected alternatives.

## 14. Phase 9: Dynamic Targets, Transfer, and Fallback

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

## 15. Phase 10: High-Performance Compute and Accelerators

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
   work for bytecode, LLVM, and process/container targets.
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

## 16. Phase 11: OOP and Foreign-Platform Providers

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

## 17. Phase 12: Structured Concurrency, Channels, Actors, and STM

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

## 18. Phase 13: Separate Compilation and Product Stabilization

### Goals

- make the language usable as a reproducible multi-target toolchain;
- stabilize interfaces without freezing implementation experimentation.

### Work

1. Emit typed module interfaces with semantic IDs, class/evidence/effect/repr
   contracts, target requirements, and law status.
2. Separate semantic interface hashes from target artifact hashes.
3. Implement incremental and parallel module compilation.
4. Serialize bytecode, native objects, target plan fragments, and debug maps.
5. Extend the Phase 8 manifest boundary with external content-addressed package
   resolution, complete lockfiles, publication/store tooling, and reproducible
   transitive dependency acquisition.
6. Build language-server queries from the typed elaboration database.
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

## 19. Continuous Workstreams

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
  REPL feedback controls use independent detail, verbosity, remark, format,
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
- bytecode artifacts carry declaration provenance and runtime failures recover
  source and stack context. Exact bytecode ranges, LLVM debug metadata/native
  stack mapping, and warning allow/warn/deny policy remain open foundation work;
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
- bytecode/native/target differential tests;
- fuzzing for parser, substitution, unification, and serialization;
- benchmark gates with correctness checks and recorded environments.

### Performance

- measure compile time, runtime, allocation, code size, transfer, and latency;
- retain optimization-off reference modes;
- require semantics-preserving evidence for every transformation;
- keep benchmark-specific tuning out of canonical semantics.

## 20. Immediate Next Work

Phase 0 is complete. Phases 1 and 2 have green focused programs but were
reopened by the broader source-conformance pass. The highest-value sequence is:

1. establish the canonical n-ary telescope and reject compiler-generated pair
   chains at typed pass boundaries;
2. route semantic dispatch inside class methods through the same closed Stage-R
   and specialization path as top-level functions;
3. finish erasure/specialization for first-class higher-kinded constructor
   arguments, then promote both gap fixtures into passing conformance programs;
4. complete Sigma introduction, elimination, existential escape checks, and
   retained-versus-erased witness representation;
5. use telescopes consistently for dependent constructors, records, evidence,
   and target discovery;
6. replace the Stage-R-to-Surface compatibility adapter with direct Stage-R to
   CLM lowering, preserving the closed Stage-R boundary established in Phase 1;
7. then move evidence, algebra laws, effects, laziness, and target policies onto
   that dependent core in the order specified by Phases 4 through 9.

The complete surface-language conformance catalog is the main acceptance gate
for each later phase. The Phase 0 manifest, Phase 1 invariant checker, focused
phase programs, backend differential suites, and benchmarks remain supporting
gates.
