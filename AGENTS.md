# AGENTS.md

This file provides guidance to Codex (Codex.ai/code) when working with code in this repository.

## Project Overview

tulam is a type-theory based functional language compiler written in Haskell. LLVM native is the current reference target; JavaScript and .NET are future providers over the same canonical runtime-core pipeline. The language is built on two primitives: **n-ary tuples/telescopes** and **lambdas**. A telescope is an ordered n-tuple of binders where each field may depend on preceding fields. Compiler-generated nested pair encodings are forbidden in every semantic IR; only explicitly nested source tuples may be nested.

## Documentation Authority

### Mandatory surface-language approval gate

**HARD RULE:** Do not adjust tulam's surface language in any way without the
user's explicit approval of that specific change. Stop before editing code,
grammar, normative language documents, examples, syntax highlighting, or tests
that would establish the proposed behavior. Present the exact proposal,
including programmer-visible examples and compatibility consequences, and wait
for approval. General permission to continue a phase or implement a roadmap is
not approval for an unlisted surface-language change, and silence is never
approval.

This gate includes lexical syntax, reserved or contextual words, grammar,
operators and precedence, desugaring, declaration and expression forms,
accepted/rejected-program rules, static semantics, type/effect/evidence and
coherence rules, inference defaults, and any other programmer-visible language
behavior. Implementing code and tests that conform exactly to an already
approved rule in `doc/LanguageReference.md` is not a new surface-language
adjustment. If the reference is ambiguous, incomplete, or appears to require a
different rule, stop and obtain explicit approval rather than choosing a new
surface contract.

Before changing syntax, static semantics, compiler IR contracts, standard
library abstractions, targets, editor support, or public website copy, read
`doc/DesignIndex.md`. It defines the mandatory authority chain:

1. `doc/LanguageReference.md` owns surface syntax and programmer-visible rules.
2. `doc/LanguageDesign.md` owns core semantics.
3. `doc/TargetDesign.md` owns compilation/execution targets and placement.
4. `doc/ProjectDesign.md` owns project discovery, the manifest schema,
   products, dependencies, lockfiles, and project-driver behavior.
5. `doc/CompilerArchitecture.md` owns compiler stages, representation
   contracts, dependency direction, bidirectional boundaries, and the
   architecture stop gate.
6. `doc/CodegenDesign.md` refines the executable pipeline from closed Stage-R
   through RuntimeCore and target providers.
7. Focused documents refine those contracts without overriding them.
8. `doc/ImplementationPlan.md` alone owns current status, reference-target and
   acceptance-gate policy, and phase ordering.

Compiler diagnostics, events, source provenance, output formats, and pass
registration are governed by `doc/DiagnosticDesign.md`. Every new compiler pass
or target/runtime provider must be registered in `Compiler.Stage` and executed
through `runRegisteredPass`; every new diagnostic must use a stable registered
code and structured payload.

If implementation behavior or historical notes disagree, treat that as a gap;
do not copy the old behavior into tools or documentation.

### Mandatory compiler architecture gate

**HARD RULE:** Every compiler change must conform to
`doc/CompilerArchitecture.md`. Identify the owning stage, input/output contract,
invariant, and required analyses or capabilities before coding. Stages may not
share mutable semantic state, import downstream implementations, reconstruct
earlier representations, repair upstream omissions, invoke elaboration during
planning/lowering, or retain fallback copies of earlier IR.

If a failure reveals confused representation ownership, competing semantic
authorities, a fallback conversion, provider re-elaboration, dependency
inversion, or repeated defects across adjacent passes, stop local implementation
immediately. Preserve the reproducer, audit every producer and consumer of the
affected contract, design the general architectural correction and deletion
plan, critically review it, and obtain any required approval before coding
continues. Do not chase the failure through a sequence of local patches.

Use the architecture taxonomy precisely: a stage changes representation or
establishes a stronger invariant; a pass transforms within one representation;
an analysis produces explicit facts/certificates; a gate verifies and grants an
opaque capability. Only the pipeline orchestrator composes stages. Detailed
stage contracts are approved and implemented strictly in dependency order.

### Generality and root-cause rule

Treat every concrete failing program as evidence about the most general
compiler invariant it exercises. Do not patch a triggering function, effect,
type name, benchmark, or test shape when the defect belongs to scheme closure,
unification, elaboration, lowering, ownership, provider selection, or another
shared abstraction. State the general invariant, implement the correction at
that owning boundary, and add both the motivating Tulam program and independent
cross-feature regressions. A deliberately narrow fix is acceptable only when
the language/design contract itself is narrow; document why it cannot affect
the general mechanism. If the owning boundary or representation contract is
itself defective, the mandatory architecture stop gate applies before any
implementation.

The canonical TextMate grammar is
`editors/vscode-tulam/syntaxes/tulam.tmLanguage.json`; it is derived from the
language reference. After changing it, run `npm run sync-pages-download` from
`editors/vscode-tulam/` and verify with `npm run check-pages-download`. The
generated Pages download lives at `docs/downloads/tulam.tmLanguage.json`.

### Markdown-to-HTML documentation workflow

Markdown is the authoritative source for long-form documentation. In
particular, `doc/LanguageReference.md` owns the language reference and the
multi-chapter user guide belongs under `doc/guide/`. Website HTML is a
generated artifact: never edit `docs/language-reference.html` or generated
`docs/guide/*.html` pages by hand. Change the Markdown, renderer, or shared
styles and regenerate the HTML in the same change.

The standalone renderer is `tools/md-to-html.hs`; its complete usage notes are
in `tools/md-to-html/README.md`. It requires `runghc` and Pandoc but does not
depend on the tulam compiler package. Render the language reference with:

```bash
./tools/md-to-html.hs \
  --output docs/language-reference.html \
  doc/LanguageReference.md
```

Render an ordered guide with:

```bash
./tools/md-to-html.hs \
  --output-dir docs/guide \
  doc/guide/SUMMARY.md \
  doc/guide/[0-9][0-9]-*.md \
  doc/guide/[a-h]-*.md
```

The zero-padded chapter and alphabetical appendix names make shell expansion
match the guide order. Input order controls previous/next navigation. Links
between inputs rendered in one invocation become `.html` links; other
repository links point to their authoritative GitHub sources. When `SUMMARY.md`
is included, it also supplies the full guide sidebar: rendered chapters link
locally, missing planned chapters remain visible, and the current chapter
expands its page headings.
`tools/md-to-html/tulam.xml` is a rendering-only Pandoc syntax definition
derived from the language reference, not a language authority.
`docs/style.css` and `docs/document.css` own website presentation.

After renderer or documentation changes, compile-check the script, regenerate
the relevant pages, and verify the result:

```bash
ghc -fno-code -Wall tools/md-to-html.hs
./tools/md-to-html.hs --output docs/language-reference.html doc/LanguageReference.md
git diff --check
```

For layout or highlighting changes, serve `docs/` locally and visually inspect
the generated page at desktop and mobile widths. Check the sticky/mobile table
of contents, code highlighting, copy controls, local links, horizontal overflow,
and browser console errors. Generated output must be deterministic across
identical invocations.

## Build & Run

```bash
stack build              # Build
stack exec tulam         # Canonical compiled shell over the isolated LLVM ORC worker
stack test               # Run tests (test/Spec.hs)
stack clean              # Clean build artifacts
```

Project directories contain `tulam.project.tl`, a restricted pure Tulam value
checked against `lib/Tulam/Build/V1.tl`. From any directory below the project
root, use `stack exec tulam -- check`, `run`, `build`, or `test`; use
`--project PATH`, `--product NAME`, and `--profile NAME` for explicit
selection. `lock`, `project show`, and `project graph` expose project-specific
operations. `--locked` forbids lockfile updates and `--offline` forbids Git
acquisition. See `doc/ProjectDesign.md`; do not invent a second manifest shape.

The project uses Stack with Hpack (`package.yaml` generates `tulam.cabal`). Edit `package.yaml` for dependency changes, not `tulam.cabal` directly.

## Compiled Shell Commands

The no-argument shell supports persistent checked declarations, expressions,
load/reload/reset, project context, inspection, and feedback controls. Every
expression compiles through strict Stage-R, artifact-local RuntimeCore, shared
verify/optimize/verify, the frozen native provider, namespaced LLVM, and the
isolated ORC worker. It has no evaluator fallback.

### Native LLVM commands
- `:compile native <func>` — Compile to native binary via LLVM (output: `/tmp/tulam_native`)
- `:worker` / `:worker restart` — Inspect or restart the isolated ORC worker

## Testing

### Reference target policy

LLVM native is the sole reference implementation and the only execution target
used by routine acceptance, correctness, AWFY, and performance gates. Front-end
checks remain authoritative for parsing, typing, elaboration, diagnostics, and
negative programs. There is no bytecode or alternate compiler pipeline.

### Primary surface-language acceptance gate
```bash
./tests/run_conformance.sh              # Full front end + LLVM native gate
./tests/run_conformance.sh --require-complete  # Fail while any specified gap remains
```

`tests/conformance/catalog.json` is the executable inventory of every feature
in `doc/LanguageReference.md`. The default gate accepts catalogued `XFAIL`
implementation gaps but fails on regressions, changed failure modes, and
unexpected successes. It writes the complete program, feature, family, phase,
diagnostic, and backend report to
`tests/conformance/results/latest.json`.

### Unit tests (Haskell hspec)
```bash
stack test                     # Compiler unit suite; native remains the reference target
```

### Compiler diagnostics acceptance
```bash
./tests/run_diagnostics.sh     # Batch exits, stages/codes, ANSI, JSONL, SARIF, backend failures
```

### Project-system acceptance
```bash
./tests/run_projects.sh        # Manifests, graphs, dependencies, locks, products, native execution
```

### Compiled REPL and release acceptance
```bash
./tests/run_repl.sh            # Sessions, project context, trace, fallback, crash, SIGINT
./tests/run_release_bundle.sh  # Relocatable ORC+AOT bundle; requires pinned LLVM/LLD to stage
```

### Mandatory surface-language conformance

Any change to syntax, static semantics, elaboration, programmer-visible
behavior, or a language feature must add several programs written in tulam.
Haskell unit tests do not substitute for source-language acceptance tests.

- Add at least two independent focused `.tl` programs for every surface feature
  ID, not merely every family. Together they must cover ordinary use,
  composition with existing features, edge cases, and higher-order/dependent
  use where relevant. Renamed or copied scenarios are one independent case and
  must share an `independenceGroup` in the catalog.
- Put phase-local runnable programs in `tests/programs/` and comprehensive
  catalog programs in `tests/conformance/programs/`; give each a `run_all` and
  execute it through LLVM native. Add other target rows only after that target
  is explicitly promoted to reference status.
- Put catalog invalid programs in `tests/conformance/negative/` (or reusable
  compiler negatives in `tests/programs/neg/`) and assert rejection for the
  intended reason and stage.
- Put specified future-valid programs in `tests/conformance/future/`, mark them
  with a phase-owned `knownGap`, and pin the current observed stage/diagnostic.
- Put well-typed programs blocked by a known implementation gap in
  `tests/programs/gaps/`; never describe those as negative language tests.
- Register every feature and program in `tests/conformance/catalog.json`; the
  catalog validator requires at least two independent cases for every feature
  and enforces phase gates. Before implementation, add a `plannedPhaseGates`
  matrix whose positive cases already target LLVM with assertion counts and
  whose negative cases expect rejection. Move it to `completedPhaseGates` only
  after every positive case passes and every negative case rejects as pinned.
  Keep phase counts in `tests/run_phase_programs.sh` and suite-level policy in
  `tests/manifest.json`.
- A phase or surface feature is not complete until positive programs pass the
  real parser, checker, elaborator, lowering pipeline, and LLVM native, and all
  normative invalid programs fail for the pinned reason. Haskell tests,
  parser-only checks, and duplicated Tulam programs cannot satisfy this rule.

### Native correctness test
```bash
./tests/run_native.sh          # Runs BCTest_Core.tl through LLVM native
```
Tests 27 sections: arithmetic, floats, comparison, conditionals, let, pattern matching, Maybe, recursion, lists, HOF/closures, show, strings, chars, bitwise, abs/signum, enum, named fields, nested patterns, Either, Pair, Nat, Ordering, combinators, morphisms, float comparison, trees, NonEmpty.

### Native memory acceptance
```bash
./tests/run_memory.sh                         # 17 runtime ownership/reclamation checks
TULAM_MEMORY_SANITIZE=1 ./tests/run_memory.sh # Same checks under ASan/UBSan
./tests/run_memory_tulam.sh                   # Four Tulam memory profiles + bounded RSS
```

### AWFY benchmarks (Are We Fast Yet)
```bash
./tests/run_awfy.sh            # Runs 9 AWFY benchmarks on LLVM native
                                # LLVM native only; self-timed, excludes compilation
```
Benchmarks: Sieve, Queens, Bounce, Permute, Storage, Towers, List, Mandelbrot, NBody.

**Website comparison invariant:** the AWFY summary table in `docs/index.html`
must always retain all five result columns from one comparable run: Tulam
`balanced`, Tulam `throughput`, C++, Node.js, and Haskell. Never publish a
subset or update one column from a different protocol. Use
`benchmarks/awfy/run_benchmarks.sh` for the five-way run, preserve the complete
nine-workload table and geometric means, and keep compilation/startup exclusion,
warm-up, repetition counts, floating-point policy, toolchain versions, and
Haskell runtime-input forcing documented with the result.

### Custom performance benchmarks
```bash
./tests/bench_native.sh [N]    # LLVM native; N iterations (default 3), startup-subtracted
```
Benchmarks: arithmetic loops, fibonacci, list ops, closures, tree traversal, Nat recursion, string ops.

### Individual test programs
```bash
# Native:
printf ':load tests/programs/P20_Classes.tl\n:compile native main\n:quit\n' | stack exec tulam --
/tmp/tulam_native
```

### Test file locations
| Path | Content |
|------|---------|
| `test/Spec.hs` | Haskell unit tests (hspec) |
| `tests/conformance/catalog.json` | Complete normative feature and expected-result inventory |
| `tests/conformance/programs/` | Runnable cross-feature acceptance programs |
| `tests/conformance/future/` | Normative valid programs blocked by named implementation phases |
| `tests/conformance/negative/` | Programs that the normative language must reject |
| `tests/programs/BCTest_Core.tl` | 120 assertions across 27 sections |
| `tests/programs/P01-P76_*.tl` | Individual and phase source-conformance programs (numbering is intentionally sparse) |
| `tests/programs/neg/` | Programs that must be rejected by static checking |
| `tests/programs/gaps/` | Well-typed programs documenting known implementation gaps |
| `tests/projects/` | Multi-module project, dependency, lockfile, and invalid-project fixtures |
| `tests/awfy/AWFY_*.tl` | Are-We-Fast-Yet benchmark ports |
| `tests/benchmarks/B01-B05_*.tl` | Micro-benchmarks |
| `tests/run_native.sh` | LLVM native reference correctness runner |
| `tests/run_conformance.sh` | Primary non-fail-fast surface-language acceptance gate |
| `tests/run_phase_programs.sh` | Phase source conformance on LLVM native |
| `tests/run_projects.sh` | Project-system and native product acceptance |
| `tests/run_memory.sh` | Native ownership, reclamation, reuse, cycle, and sanitizer runner |
| `tests/run_memory_tulam.sh` | Source-level four-profile bounded-RSS runner |
| `tests/runtime/` | Native runtime ownership/reclamation checks and RSS helper |
| `tests/run_awfy.sh` | LLVM native AWFY correctness/performance runner |
| `tests/bench_native.sh` | LLVM native custom performance runner |

## Architecture

### Compilation Pipeline

```
Project inputs + immutable DocumentSnapshot
  → lossless syntax
  → source-shaped HIR
  → module/declaration index
  → resolved HIR
  → bidirectional typed declaration elaboration
  → typed semantic analyses
  → source-indexed ElaborationDb
  → opaque CheckedModule seal
  → mechanical closed Stage-R projection + verification
  → semantic linking and reachability
  → typed structural specialization
  → target-region planning and checked provider selection
  → artifact-local RuntimeCoreProgram
  → shared effect lowering
  → shared verify → optimize → verify
  → frozen target-provider plan
  → provider IR (native: NativeCore → LIR → LLVM)
  → link/package/deploy artifact
```

This is the normative destination. Current raw/elaborated/Stage-R environment
maps, annotation reconstruction, Stage-R completion, and provider
re-elaboration are migration gaps, not supported alternate paths. There is no
environment-wide runtime CLM map and no Surface-to-CLM fallback. A compiled
target consumes only verified Stage-R, the closed `RuntimeCoreProgram`, and a
frozen provider plan through the declared contracts.

### Key Modules

| Module | Role |
|--------|------|
| `src/Surface.hs` | Transitional combined source representation and canonical `Telescope` utilities. It is not a permitted cross-stage semantic authority and must not gain new planning/lowering/provider consumers. |
| `src/Parser.hs` | Parsec-based parser. Grammar rules for sum types, records, functions, structures. |
| `src/Lexer.hs` | Tokenizer. Reserved keywords, operators, identifier rules. |
| `src/Pipeline.hs` | Shared front-end desugaring and environment construction only. It contains no executable-core or backend pipeline. |
| `src/CLM.hs` | Core List Machine IR. Simply-typed intermediate form using explicit n-lists. Beta reduction, lambda application. Class nodes: `CLMMCALL`, `CLMSCALL`, `CLMNEW`. |
| `src/State.hs` | Transitional compiler state and parallel environment maps. It is not a canonical stage boundary; the semantic-front-end migration replaces it with immutable stage products and opaque capabilities. Executable RuntimeCore is never stored here. |
| `src/Monomorphize.hs` | Typed Stage-R specialization/evidence closure. Compiled artifacts cannot fall back to Surface lowering. |
| `src/ElabCore.hs` | Stage-R intermediate representation: `ElabLambda`, `ElabExpr`, `ElabCallKind` (DirectCall, SemanticCall, EvidenceCall, HandlerCall, IntrinsicCall). Bridges TC output to monomorphizer. |
| `src/ElabObligation.hs` | `SemanticObligation` (method, class, tag, typeArgs, exprArgs) and `SemanticWitness` (resolved instance key). Carried in `ECall` nodes for structured dispatch. |
| `src/Intrinsics.hs` | Intrinsic function registry. Maps `(funcName, typeName)` to Haskell evaluation functions for Int/Float64 arithmetic and comparison. |
| `src/TypeElaborate.hs` | Transitional annotation/type reconstruction scheduled for deletion by SF7. Do not add new consumers or semantic responsibilities; canonical elaboration must establish these facts once. |
| `src/CaseOptimization.hs` | Current legacy case expansion and safety implementation. Typed pattern analysis and explicit analysis certificates move behind canonical elaboration; no new pre-typed semantic lowering belongs here. |
| `src/TypeCheck.hs` | Current bidirectional checker kernel over unified `Expr`. It is migrated behind the resolved-HIR-to-elaborated-module contract and may not be invoked from planning, RuntimeCore, effects, optimization, or providers. It must preserve canonical n-ary telescopes. |
| `src/Logs.hs` | Error handling with source location tracking. |
| `src/Compiler/Source.hs` | Compiler-wide source positions/spans and legacy SourceInfo compatibility. |
| `src/Compiler/Source/Snapshot.hs` | Canonical logical document/revision identities, exact immutable bytes, content hashes, line indexes, byte/UTF-16 conversion, and revision-bound document spans. |
| `src/Compiler/Source/Provider.hs` | The only source-file byte acquisition implementation; stable binary reads, overlays, and planned snapshot construction. |
| `src/Compiler/Input.hs` | Typed compilation requests, project input plans, immutable source/interface worlds, deterministic fingerprints, publication verification, and stable `TLC-SOURCE-*` violations. |
| `src/Compiler/Stage.hs` | Stable stage/pass/provider registry with implemented/foundation/planned status. |
| `src/Compiler/Diagnostic.hs` | Structured diagnostics/events, codes, renderers, JSON Lines, and SARIF. |
| `src/Compiler/RuntimeCore.hs` | Immutable canonical executable core: exact entry points, CLM bodies, checked runtime signatures, origins, validation, and reference discovery. |
| `src/Compiler/RuntimePipeline.hs` | Shared pure verify→optimize→verify pipeline over one closed runtime-core artifact. |
| `src/Compiler/SemanticType.hs` | Target-neutral semantic type descriptors plus scope-safe `TypeCode`, `TypeView`, `DataShape`, and `DataCode`; contains no target layout. |
| `src/Compiler/TypeComputation.hs` | Bounded pure kernel for computed `DataCode` declarations; materializes ordinary data before static checking. |
| `src/Compiler/Derivation.hs` | Algebra-owned procedural derivation over semantic descriptors, including structural plan expansion and inferred field evidence. |
| `src/Compiler/REPL.hs` | Transactional interactive declarations and expressions over the canonical native artifact pipeline. |
| `src/Compiler/JITProtocol.hs` | Versioned data-only compiler/worker JSON Lines contract. |
| `src/Compiler/JITWorker.hs` | Crash-isolated persistent ORC worker client, timeout, and lifecycle handling. |
| `src/Compiler/Toolchain.hs` | Compiler-shipped LLVM toolchain manifest discovery and validation. |
| `src/Compiler/TargetProvider.hs` | Generic immutable target-provider plan: stable target/type/operation identities, checked representation/operation associations, and provider-only `LayoutRep`/`LifetimeRep`. |
| `src/MetadataResolver.hs` | Stub interface for codegen-time extern class metadata resolution (.NET/JS/native). |
| `src/Project.hs` | Restricted manifest evaluation, project discovery/validation, module/package graph planning, pinned dependency acquisition, hashing, and lockfiles. |
| `src/Backends/LLVM/` | Native LLVM backend: `NativeArtifact.hs` freezes the checked environment into verified optimized runtime core and a checked `ProviderPlan`; `NativeProvider.hs` is the environment-free provider boundary; provider-owned typed `NativeCore` runs verified ownership/placement/reuse before `CLMToLIR.hs`; `LIROwnership.hs` runs the registered scalar/edge-transfer optimization and independently verified physical ownership materialization before `LIRToLLVM.hs` and `NativeCompile.hs` emit/link the artifact. `lib/Backend/LLVM/Native.tl` owns Tulam-to-LLVM representation and operation associations; Haskell owns the closed LLVM vocabulary and encoding. Current parity gaps are tracked in `doc/ImplementationPlan.md`. |
| `runtime/LLVM/` | C++ runtime for native backend: `tlm_runtime.cpp` (arena allocator, string ops, printing, mutable refs/arrays, clock), `tlm_object.hpp` (heap object layout: 8-byte header + fields). |
| `lib/Backend/LLVM/Native.tl` | Native backend stdlib: algebra instances mapping to LLVM inline ops and C runtime calls. Effect handlers for Console, FileIO, Ref, MutArray, Clock. |
| `app/Main.hs` | Haskeline compiled shell, project-aware file loading, inspection, feedback, and native compilation dispatch. |

### Monad Stack

```haskell
type InputTState = InputT IntState           -- Haskeline layer
type IntState = StateT InterpreterState LambdaLoggerMonad  -- State layer
type LambdaLoggerMonad = LoggerMonadIO LogPayload          -- Logging layer
```

### Key Design Decisions

- **Tuple-lambda invariant**: `Telescope [(Maybe Name, Expr)]` is the canonical type of positional, named, and dependent n-tuples. Lambda parameter lists and application argument lists are n-ary telescopes/tuples. Binary Sigma is only the two-field mathematical view. Do not introduce `foldr Sigma`, nested pair encodings, or backend-specific semantic tuple trees. Erasure emits one typed-to-runtime field map.
- **Tuple target limits**: semantic and CLM telescope arity is arbitrary finite. The current LLVM layout encodes at most 255 retained fields and must reject wider tuples explicitly; never truncate arity or treat 255 as a language-level bound.
- **Constructor tags**: Integer tags on tuples for discriminated union pattern matching (needed for .NET/JS targets, unlike GHC's tagless approach). Sum types use `+`-separated constructors (`A + B + C`), with `*` for named fields (`Just * val:a`). Pattern matching uses `match | pat -> expr` syntax.
- **Implicit parameters**: Structure (typeclass) functions generate implicit-parameter functions, e.g. `(+) [a:Type] (x:a,y:a):a`. Instance declarations expand the case body.
- **Dependent computation**: Type-level normalization and erased evidence run at compile time, while value-level dependent functions may execute at runtime. Erasure is determined per binder by relevance, not by whether a Pi type is dependent.
- **Effect installation identity**: Every checked effect request and lexical handler carries an exact `EffectSlotId(label, contract)` through Stage-R and shared effect lowering. `handle computation with { label = Handler, ... }` is one flat ordered installation telescope: fields install left-to-right outer-to-inner, and return/finalization unwinds right-to-left. Unlabelled installation is valid only for one compatible row slot. Handler operation bodies are alpha-renamed whenever expanded into a continuation; reusable clauses must never capture binders from another installation.
- **Expression traversal**: `traverseExpr` (pure) and `traverseExprM` (monadic/stateful) for AST transformations throughout passes.
- **Universe hierarchy**: `U 0` = `Type` (types of values), `U 1` = `Type1` (kinds / type constructors), `U 2` = `Type2`, etc. `pattern Type = U 0` provides backward compatibility. **Cumulativity** is an upward subtype/lift relation; distinct universe levels do not unify definitionally. Type-level computation currently uses `evalCLMPure`; the normative normalization and level-solver direction is in `doc/CoreDesign.md`.
- **Categorical structure vocabulary**: `algebra` (single-type structure, e.g. Monoid) and `morphism` (multi-type structure, e.g. Convertible) specialize `structure`. Functor, Natural, Monad, Category, and Arrow are standard library structures, not present or future declaration keywords. See `doc/CategoricalDesign.md`.
- **Primitive types**: `primitive` keyword declares machine-level types with no constructors (Int, Float64, String, Char). Operations come through algebra instances.
- **Intrinsics**: `intrinsic` keyword marks compiler-provided implementations. Works at instance level (`instance Num(Int) = intrinsic;`) or function level. The registry in `src/Intrinsics.hs` maps `(funcName, typeName)` to compiler implementations. Stage-R specialization resolves intrinsic evidence before RuntimeCore verification; a target provider never performs semantic instance lookup.
- **Repr system**: `repr UserType as ReprType` declares a representation mapping. Stored in `reprMap` in `InterpreterState`. `toRepr`/`fromRepr` are registered as implicit-param wrapper lambdas + instance lambdas. `expr as Type` (`ReprCast`) is resolved during Stage-R-to-RuntimeCore lowering using the repr map.
- **Pi types (dependent functions)**: `a -> b` (non-dependent) and `(x:A) -> B(x)` (dependent) parse in all type positions via `pTypeArrow` (right-associative). `Pi (Maybe Name) Expr Expr` is the current surface node. Proper application capture-safely substitutes the accepted argument term, including an explicit coercion when subsumption is used; only binders marked erased disappear at runtime. Higher-kinded declarations check, but first-class runtime passage of type constructors remains an explicit gap. `Prim`/`PrimCall` are removed (use `Function` + `Intrinsic`).
- **Type checker**: Bidirectional type checking (infer/check) uses unified `Expr` type terms, canonical `Telescope` product types, row polymorphism for genuinely open records, controlled conversion, universe-level constraints, nominal subtyping, and structure-constraint resolution. Declaration-owned type, row, level, and index scheme quantifiers are explicit serialized metadata; use-site instantiation may replace only those binders and must preserve resolved term identities in dependent signatures. Scheme closure is binding- and role-aware because named effect-row tails remain surface `RecordType` markers until normalization. Structure constraints (`CStructure`) are emitted for implicit-param functions and resolved against `instanceLambdas`. Strict checking is mandatory for every compiled artifact.
- **Class system (OOP)**: First-class classes have single inheritance, dynamic method dispatch, and abstract/sealed modifiers. The current CLM uses `CLMNEW`, `CLMMCALL`, and `CLMSCALL`; portable dispatch is tag-based. Target backends may map canonical classes to native .NET/JS/C++ class mechanisms. Nominal subtype acceptance elaborates an explicit upcast coercion and preserves it in dependent Pi results. Checked `downcast(Target, value)` returns `Maybe(Target)` and lowers to portable class-tag cases; `as` is repr-only. `lookupAnyConstructor` checks both ADT and class constructors. See `doc/ClassDesign.md`.

### Design Documents

- `doc/DesignIndex.md` — document authority, ownership, and canonical terminology
- `doc/LanguageDesign.md` — unified normative semantic design
- `doc/TargetDesign.md` — abstract compilation/execution targets, placement, transfer, fallback
- `doc/ProjectDesign.md` — project discovery, typed manifest schema, products, dependencies, lockfiles, and project CLI
- `doc/CompilerArchitecture.md` — normative stage graph, representation ownership, dependency rules, bidirectional boundary, and architecture stop gate
- `doc/CodegenDesign.md` — executable pipeline from closed Stage-R through RuntimeCore and target providers
- `doc/SemanticFrontendImplementationPlan.md` — dedicated stage-by-stage migration plan for the semantic front-end foundation

- `doc/ClassDesign.md` — First-class OOP: classes, inheritance, extern subclassing, 1-1 codegen mapping
- `doc/InteropDesign.md` — .NET/JS/C++ interop: imports, type mapping, null/exception handling
- `doc/CategoricalDesign.md` — Categorical type system design (algebras, morphisms, functors, monads, categories, arrows)
- `doc/ConcurrencyDesign.md` — Effect-based structured concurrency: async/await, channels, STM, actors, parallel combinators
- `doc/DiagnosticDesign.md` — Normative diagnostics, events, source provenance, controls, and pass registration
- `doc/ImplementationPlan.md` — authoritative status, dependency-ordered roadmap, and acceptance gates
- `doc/SigmaDesign.md` — Sigma types & telescopes: dependent pairs, existentials, relationship to existing systems
- `doc/SigmaCoreChanges.md` — Sigma types: detailed CLM and TypeChecker changes required
- `doc/PrimitiveDesign.md` — primitive types, intrinsics, repr, SIMD, and abstract bulk computation
- `doc/ReflectionDesign.md` — typed semantic reflection, scope-safe data codes, procedural derivation, runtime metadata, and the target-layout boundary
- `doc/RecordDesign.md` — Record system design (nominal, structural, spread, functions-as-fields)
- `doc/LanguageReference.md` — Full language reference documentation
- `doc/backends/LLVMBackendDesign.md` — LLVM native code backend: evaluation strategy, memory representation, Perceus RC, monomorphization, unboxing, defunctionalization, SIMD. 1700-line comprehensive design with comparison tables vs GHC/OCaml/MLton/Lean/Koka/Rust.
- `doc/backends/LazinessAndThreadingDesign.md` — Laziness treatment (Lazy(a) type, ~syntax, demand analysis, corecursion detection) and multi-threading options (biased RC, STM, green threads, fork-join). Options exploration, no final decisions. Includes §18 phased strategy (single-threaded first → OS threads → full concurrency).
- `doc/backends/PhaseA1_Design.md` — Detailed implementation design for Phase A.1 (LLVM backend foundation): LIR types, CLM→LIR lowering, LLVM IR emission, C runtime, memory representation, build pipeline, test strategy, implementation order.

### Data Files

- `lib/` — Consolidated library tree. `lib/Base.tl` owns the curated portable facade, target-provider overlays are loaded separately, and `lib/Tulam/Build/V1.tl` is the separate project-manifest schema.
  - `lib/Prelude.tl` — Primitive type declarations only (Int, Float64, String, Char, Int8-64, UInt8-64, Float32, Byte, Array). Loaded first.
  - `lib/Core.tl` — Pure algebraic data types: Bool, Unit, Ordering, Nat, Maybe, Either, List, Pair, NonEmpty, Tree, combinators (id, const, compose, flip, apply). No algebra imports.
  - `lib/Algebra.tl` — General algebra definitions: Semigroup, Monoid, Group, Additive, Multiplicative, Ring, Field, Floating, Absolute, Bits, Eq, Ord, Show, Bounded, Enum, Hashable, and Lattice. Text-specific contracts live in `lib/String.tl`.
  - `lib/Morphism.tl` — Multi-type structures: Convertible, Embed, Iso.
  - `lib/Instances.tl` — Umbrella module re-exporting the type-, numeric-, conversion-, utility-, and categorical-instance submodules under `lib/Instances/`.
  - `lib/Categorical.tl` — Category theory: Category, Arrow, Functor, Applicative, Monad + instances for Maybe/List.
  - `lib/Collection.tl` — Container algebras: Foldable, Sized, Searchable, Filterable, Buildable, Indexable, Traversable, Sortable, Zippable, Sliceable + Array instances.
  - `lib/Reflection.tl` — Typed compile-time semantic reflection/data codes, derivation capability, explicit runtime semantic metadata, and structural derive plan primitives.
  - `lib/Effect.tl` — Effect declarations and handlers: Console, FileIO, Exception, State.
  - `lib/Mutable.tl` — Mutable references: Ref, MutArray.
  - `lib/SIMD.tl` — SIMD vector types and Lane algebra.
  - `lib/Repr.tl` — Representation mappings: Nat as Int.
  - `lib/String.tl` — Unicode scalar utilities, `Textual`, `FromString`, laws, and portable default operations.
  - `lib/Utf8.tl` — Opaque validated canonical UTF-8, structured validation errors, codecs, `Textual` and ordinary algebra instances, and `repr String as Utf8`.
  - `lib/Str.tl` — Compatibility module that re-exports `Utf8`; it defines no second string type.
  - `lib/Base.tl` — Curated portable standard-library facade. It does not re-export target-provider overlays.
- `parsertests.tl` — Parser test cases.

## Language Conventions

- Type and constructor names must start with a capital letter.
- `#` suffix denotes legacy built-in operations (e.g., `print#`). New approach uses `intrinsic` keyword instead.
- **Separator rule**: Semicolons = declaration/statement separators (top-level, structure/instance/class/effect/handler/where/derive/action bodies). Commas = data separators (args, tuples, record fields, let bindings). Trailing semicolons are allowed in declaration blocks.
- Sum types use `+` to separate constructors and `*` to introduce named fields: `type Bool = True + False;`, `type Maybe(a:Type) = Nothing + Just * val:a;`. Implicit constructor: `type Point = x:Float64 * y:Float64;` creates constructor named `Point`.
- Pattern matching uses `match` keyword with pipes: `match | pat1 -> expr1 | pat2 -> expr2`. Inline form: `match expr | pat -> body`.
- `match` is a **reserved word**.
- `on` and `with` are contextual words in placement clauses and
  `handle ... with ...` expressions respectively; they remain valid identifiers
  elsewhere.
- `{ }` braces are used for NTuples (positional `{1,2}` and named `{x=1,y=2}`), record types, and declaration blocks (structures, instances, repr where-clauses).
- `structure` = typeclasses, `instance` = typeclass instances. `record` keyword is removed — use `type` with implicit constructors instead.
- `primitive` = machine-level type declaration, `intrinsic` = compiler-provided implementation body.
- `algebra`/`trait` = single-type structures, `morphism`/`bridge` = multi-type structures.
- `repr UserType as ReprType [default] where { ... }` = representation mapping between a user type and a primitive type. Requires `toRepr` and `fromRepr` function definitions. Optional `invariant`.
- `expr as Type` = explicit repr cast. `as` is a **reserved word** and cannot be used as an identifier. Direction (toRepr vs fromRepr) is resolved automatically from the repr map.
- `default` is a reserved word (used in `repr` declarations to mark the preferred mapping).
- `match` is a reserved word (used for pattern matching expressions).
- `class Name(fields) = { methods }` = OOP class with fields and methods. Methods take explicit `self` parameter.
- `class Child(fields) extends Parent = { ... }` = single inheritance. Child declares only own fields; parent fields are inherited.
- `abstract class` = cannot be instantiated; `sealed class` = all subclasses must be in same module.
- `override`, `final`, `static` = method modifiers inside class body. `super` = reserved for parent method calls.
- `forall a. T` / `∀ a. T` = universal quantification in type annotations. Desugars to `Pi (Just name) (U 0) body`.
- `exists (a:Type). body` / `∃ (a:Type). body` = existential quantification in type definitions. Binders become type params.
- `expr : Type` = expression-level type annotation. Produces `Typed expr type` AST node.
- `unpack e as (a, x) in body` = existential elimination. `unpack` is a **reserved word**.
- `A * B` and `A + B` in type annotations = type-level product/sum operators. Precedence: `forall`/`exists` < `->` < `+` < `*` < type application.
- Two type parser contexts: `concreteType` (full, with `+`/`*` as operators), `fieldType` (stops at bare `+`/`*` which are separators in type defs).
- `ClassName.new(args)` = construction. `obj.method(args)` = method call (dynamic dispatch). `obj.field` = field access.
- `class`, `abstract`, `sealed`, `implements`, `override`, `final`, `static`, `super` are reserved words.
- `implements` creates class-owned algebra evidence from matching explicit methods and structure defaults; it never silently derives. Structural class behavior uses an explicit `instance Algebra(SealedLeaf) = derive`.
- Typed reflection is target-neutral: `TypeRep`, `TypeCode`, `TypeView`, `DataShape`, and `DataCode` are compile-time-only; `RuntimeTypeRep` exposes semantic runtime identity; provider `LayoutRep` is not surface reflection.
- `type Generated(a:Type) = schema(dataCode(reflect(Source(a))));` declares computed data. The pure compile-time expression must return matching scope/universe-indexed `DataCode` and materializes before ordinary checking.
- `infixl N (op);` / `infixr N (op);` / `infix N (op);` = operator fixity declarations. N is precedence 0-9. Default for unknown ops is `infixl 9`. `infixl`, `infixr`, `infix` are reserved words.
- `fn(x) = expr` = anonymous lambda (ML-style). Mirrors named function syntax: `fn(x:Int, y:Int) : Int = x + y`. Supports `fn(x) = match | pat -> body` for pattern matching. `fn` is a **reserved word**.
- `let { x = 1; f(n:Int) : Int = n * 2; y = f(x) } in body` = multi-binding let block with semicolon-separated declarations. Supports simple bindings (`x = 1`), bare local functions (`f(n) = expr`), and explicit local functions (`function f(n) = expr`). Sequential scoping — later bindings see earlier ones. Desugars to nested `let...in`. Single-binding `let x = expr in body` unchanged.
- Per-function `requires` constraints: `function fold(xs:c(a)) : a requires Monoid(a);` — constraints checked at call site by the type checker. Multiple constraints comma-separated: `requires Monoid(a), Ord(b)`. Stored in `Lambda.lamRequires`.
