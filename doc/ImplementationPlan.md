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

Snapshot taken on 2026-08-03 from the current worktree.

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
- Dependent Pi application substitutes inferred/static types in important paths
  instead of the accepted argument term.
- Sigma parsing and internal nodes exist, but complete dependent introduction,
  elimination, witness scope, erasure, and runtime layout do not.
- Stable binder, declaration, call, obligation, and witness identities now
  exist. First-class evidence values, coherence, and higher-order evidence are
  Phase 4 work.
- Laws do not yet have a sound status/evidence model.
- Effects have useful rows and handlers, but not the normative deep-handler,
  scoped-resumption, and qualifier semantics.
- Explicit `Lazy(a)`/`~expr` call-by-need is not implemented end to end.
- The implementation still accepts legacy expression target switching, while
  declaration placement policies and the target plan graph are not implemented.
- Repr mappings are not yet justified and selected through explicit Iso/Embed
  evidence per target profile.
- Dynamic class dispatch and lexical `super` pass bytecode/LLVM parity; general
  effect handlers remain incomplete.
- Structured concurrency, channels, actors, and STM are designs rather than
  implemented language facilities.

### 2.3 Test status

| Suite | Result | Meaning |
|-------|--------|---------|
| `stack test` | 566/566 passing | includes closed Stage-R, stable identity, call-intent, class-dispatch, and backend boundary regressions |
| standard-library strict check | passing | zero type errors and zero residual metas |
| `tests/run_backends.sh` | passing | 120/120 assertions on bytecode and 120/120 on LLVM |
| `tests/run_classes.sh` | passing | 9/9 assertions on bytecode and 9/9 on LLVM |
| `tests/run_awfy.sh` | passing | all nine workloads verify and produce positive timings on both backends |
| `tests/bench_backends.sh 1` | passing | all seven workloads match exact expected results on both backends and emit JSONL records |

The executable suite contract is recorded in `tests/manifest.json`. Backend,
AWFY, and custom benchmark runners fail on missing output, compilation/runtime
failure, invalid counts, verification failure, timeout, or zero timing.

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
| 8 | Abstract target surface and static planning | 4, 5, 7 |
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

## 6. Phase 1: Closed Typed Elaboration

**Status: complete (2026-08-03).** `ESurface` has been removed, all supported
expression families have explicit Stage-R nodes, compiled functions require
valid Stage-R, and both backends reject unresolved dispatch before lowering.
Calls carry deterministic IDs, origins, and explicit direct, semantic, method,
super, handler, intrinsic, or evidence intent. The standard library has zero
Stage-R invariant violations and zero residual metavariables.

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

## 7. Phase 2: Proper Pi, Universes, Equality, and Subtyping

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

## 8. Phase 3: Proper Sigma and Dependent Data

### Goals

- complete dependent products and existential abstraction;
- use telescopes consistently for constructors, records, evidence, and target
  discovery.

### Work

1. Elaborate Sigma introduction against dependent second-component types.
2. Elaborate `unpack` with witness/value binders and escape checking.
3. Define retained versus erased witness layout.
4. Lower retained telescopes to flat runtime fields with stable layout metadata.
5. Integrate dependent pattern refinement with GADT constructor results.
6. Make record/product field dependency use the same telescope machinery.
7. Add existential abstraction tests across functions and modules.
8. Add negative tests for escaping witnesses and invalid dependent fields.

### Acceptance gate

- Pi and Sigma share one binder/substitution implementation;
- existential witnesses cannot escape scope;
- erased witnesses affect typing but not runtime layout;
- bytecode and LLVM agree on retained telescope representation;
- GADT and dependent-record tests pass in strict mode.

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
- make compilation and execution components composable.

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
9. Model current bytecode and LLVM outputs as initial target providers.

### Acceptance gate

- ordinary source calls contain no placement ceremony;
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
5. Add package resolution, lockfiles, capability declarations, and reproducible
   build manifests.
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

- preserve source spans and declaration context;
- explain inferred/expected types, evidence candidates, effect rows, coercions,
  target requirements, and fallback decisions;
- test important diagnostics as stable user-facing behavior.

### Testing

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

Phases 0 and 1 are complete. The highest-value sequence now begins with Phase 2:

1. implement capture-avoiding term substitution for dependent Pi application;
2. separate definitional equality, universe cumulativity, and nominal subtype
   coercion in the checker and elaborated call representation;
3. make strict typing the compiler default and require explicit opt-in for the
   compatibility warning mode;
4. complete Sigma introduction, elimination, existential escape checks, and
   runtime representation;
5. replace the Stage-R-to-Surface compatibility adapter with direct Stage-R to
   CLM lowering, preserving the closed Stage-R boundary established in Phase 1;
6. then move evidence, algebra laws, effects, laziness, and target policies onto
   that dependent core in the order specified by Phases 4 through 9.

The Phase 0 manifest and the Phase 1 invariant checker remain mandatory gates
for each later phase.
