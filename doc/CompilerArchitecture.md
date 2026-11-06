# Compiler Architecture

## 1. Authority, Scope, and Status

This document is the normative source of truth for Tulam compiler stage
boundaries, representation ownership, dependency direction, stage composition,
and architectural change control. It applies to batch compilation, project
compilation, the compiled shell, compiler services, IDE support, every target
provider, and every future compiler feature.

The language itself remains governed by
[LanguageReference.md](LanguageReference.md) and
[LanguageDesign.md](LanguageDesign.md). Target semantics remain governed by
[TargetDesign.md](TargetDesign.md). The executable IR and provider details after
closed Stage-R are refined by [CodegenDesign.md](CodegenDesign.md). Current
implementation status and migration order remain governed by
[ImplementationPlan.md](ImplementationPlan.md).

This architecture was explicitly approved as foundational on 2026-08-10. It is
not an optional refactoring preference. Existing code that violates it is a
migration gap and cannot be used as precedent for new work.

This document does not authorize a surface-language change. Any visible syntax
or semantic adjustment still requires the explicit approval process in
[DesignIndex.md](DesignIndex.md).

## 2. Fundamental Principle

The compiler is a composition of independent stages connected by explicit,
typed contracts. A stage may depend only on the contract of its predecessor,
not on the predecessor's implementation, mutable state, compatibility views,
or historical representations.

For every stage the architecture must answer:

1. What immutable representation does the stage consume?
2. Which guarantees may the stage assume about that representation?
3. What information does the stage own and establish?
4. What immutable representation does it produce?
5. Which stronger guarantees does that output establish?
6. Which diagnostics, analysis facts, and provenance does it emit?
7. How is the output verified independently?
8. Which later stages may consume it?
9. Which earlier representations are forbidden after the boundary?
10. What tests prove the contract and prevent a fallback path?

If one of these questions has no precise answer, the stage is not ready to be
implemented.

## 3. Stage Taxonomy

The following terms are architectural categories and must not be conflated.

### 3.1 Stage

A **stage** changes representation or establishes a fundamentally stronger
invariant. It has a distinct input type and output type. Crossing a stage
boundary is possible only through the stage's public API.

### 3.2 Pass

A **pass** transforms within one stage representation. It may optimize,
canonicalize, lower one construct family, or simplify data, but it may not
weaken the representation invariant or import an earlier representation as an
escape hatch. Every production pass is registered and observable.

### 3.3 Analysis

An **analysis** reads an immutable representation and produces immutable facts
or a certificate. It does not silently rewrite the input. A transformation
that needs analysis results accepts the result explicitly.

### 3.4 Gate

A **gate** verifies required invariants and grants an opaque capability. The
canonical example is the `CheckedModule` seal. A gate does not repair its
input. It either returns the capability or structured violations.

### 3.5 Query

A **query** derives a result from immutable stage products. Query caching and
incrementality may change when work is recomputed, but never the semantic
result. A query does not become a second compiler pipeline.

## 4. Canonical Stage Graph

```mermaid
flowchart LR
    A["Project inputs and document snapshots"] --> B["Lossless syntax"]
    B --> C["Source-shaped HIR"]
    C --> D["Module and declaration index"]
    D --> E["Resolved HIR"]
    E --> F["Typed declaration elaboration"]
    F --> G["Typed semantic analyses"]
    G --> H["Elaboration database"]
    H --> I["CheckedModule seal"]
    H --> Q["Compiler and IDE queries"]
    I --> J["Closed Stage-R projection"]
    J --> K["Program linking and reachability"]
    K --> L["Typed specialization"]
    L --> M["Target-region planning"]
    M --> N["Artifact-local RuntimeCore"]
    N --> O["Shared effects, verify, optimize, verify"]
    O --> P["Frozen provider plan"]
    P --> R["Provider IR, target emission, link and package"]
```

This graph is one-way. Bidirectional typing describes information flow inside
typed elaboration; it does not create backward compiler-stage edges.

Provider implementation modules written in Tulam cross the same strict front
end:

```text
provider source -> CheckedModule -> closed Stage-R
                                  -> selected by target planning
```

No provider may consume Surface, unresolved HIR, a mutable compiler
environment, or Stage-R reconstructed during lowering.

## 5. Canonical Stage Inventory

This section freezes the top-level ownership split. Detailed representation
contracts are approved one stage at a time before implementation.

### 5.1 Project Inputs and Document Snapshots

Owns project selection, module source identities, immutable document revisions,
source bytes, line indexes, build profiles, target requests, and imported
interface inputs. It produces an immutable compilation request and snapshots.
It does not parse, resolve, type-check, or infer target semantics.

This stage has three explicit internal contracts:

```text
host request -> typed request/project normalization
             -> exact immutable acquisition
             -> verification and publication gate
             -> PublishedCompilationInputs
```

`CompilationRequest` classifies front-end, artifact, target, feedback, and
operational controls. Presentation and operational controls are excluded from
semantic and artifact fingerprints. Environment variables and host defaults
are normalized before publication and cannot be inspected downstream.
Artifact policy preserves every code-generation distinction exactly: O0, O1,
O2, and O3 are separate values, as are no debug information, line tables, and
full debug information. Any option that can change emitted bytes belongs in
the artifact fingerprint; it may not be coalesced into a descriptive profile.
The registered `input.normalize` operation freezes the actual command,
strictness, profile optimization, memory policy, floating contraction policy,
selected canonical target, feedback controls, roots, and offline policy.
`input.acquire` receives that typed request and may validate it against the
selected project, but it cannot invent or replace request policy.

`DocumentId`, `DocumentRevision`, and `ContentHash` are distinct identities.
`DocumentId` is a logical workspace identity, never a canonical path or module
name. `DocumentRevision` is monotonic for one document and rejects stale
overlays. `ContentHash` identifies exact bytes and permits cache reuse between
revisions without conflating their provenance. `SourceLocator` contains disk,
virtual, or bundle display/acquisition information and is excluded from
semantic source-world identity.

`DocumentSnapshot` retains exact bytes, including malformed UTF-8, BOMs,
newlines, trivia, and NUL bytes. Decoding is an explicit fallible operation at
the syntax boundary. A decoding failure is a structured `TLC-SOURCE-0013`
input diagnostic and blocks compilation; it is never an uncaught I/O
exception. Its eager line-start index uses zero-based half-open byte ranges;
line/byte-column and LSP UTF-16 positions are derived views. No newline or
Unicode normalization occurs during acquisition.

`ProjectInputPlan` contains package ownership, logical source roots,
package-relative paths, expected module spellings, selected roots, every
package-manifest hash, the acquired lock hash or explicit absence, and typed
build controls. Duplicate manifest identities for one package are rejected.
An expected module spelling is not a
`ModuleId`; path/header agreement, imports, cycles, declarations, and entry
existence belong to the later module/declaration index.

`PublishedCompilationInputs` is opaque. Its gate rejects duplicate document or
interface identities, absent or unplanned documents, missing document roots,
revision or role mismatches, ambiguous package ownership, invalid revisions,
invalid interface envelopes, and acquisition failures. A complete fingerprint
covers semantic/artifact request policy, the deterministic source-world
fingerprint, manifest/lock identity, and sorted imported-interface identity.

Filesystem acquisition reads a file as binary data and compares size and
modification metadata before and after the read, retrying a bounded number of
times. This guarantees one stable byte sequence per document; it does not make
the false claim that an ordinary filesystem provides a repository-wide atomic
instant. Editor overlays provide explicit revisions and shadow the filesystem
without reading the fallback. Project discovery canonicalizes the project
root, each source root, and every recursively visited directory and source
file. Canonical descendants that escape either containment boundary, including
through symlinks, are rejected before acquisition.

The parser and every later front-end stage consume snapshots, never paths or
mutable buffers. Batch and initial REPL project installation acquire and
publish all sources before the compatibility module-index bridge parses them,
and compile the exact published snapshots. An explicit REPL reload is a new
acquisition and revision, not reuse of an old publication. Root and dependency
manifest snapshots are reused for checking, dependency hashing, and world
identity; lock verification uses the acquired lock snapshot and never reopens
it. Standard-library graph discovery likewise memoizes each snapshot and
validates module and aggregate caches against exact snapshot SHA-256 hashes.
Direct source I/O is confined to the input provider.

Current `SourceInfo` and line/column diagnostic values are a one-way
compatibility representation for the pre-lossless front end. `DocumentSpan`
is the canonical revision-bound byte-range contract. The lossless-syntax stage
must adopt it and then delete point-only canonical provenance; the input stage
does not redesign parser or diagnostic semantics on its own.

### 5.2 Lossless Syntax

Owns lexical tokens, trivia, delimiters, exact ranges, syntax identities,
missing tokens, and recovery nodes. It produces a lossless syntax tree that can
reproduce the source. It knows grammar but no semantic names, types, evidence,
effects, target providers, or runtime layout.

### 5.3 Source-Shaped HIR

Removes purely grammatical wrappers while preserving programmer-recognizable
constructs and origin links. It owns source-level declaration and expression
shape. It does not resolve a spelling to a declaration and does not perform
type-directed desugaring.

### 5.4 Module and Declaration Index

Owns deterministic module, declaration, binder, scope, namespace, import, and
header identities. It collects declarations and establishes the lookup spaces
used by resolution. It does not select overloaded meanings or check term
bodies.

### 5.5 Resolved HIR

Owns occurrence-to-definition identity, fixity resolution, visibility,
qualification, shadowing, member candidates, and complete scope indexes. Every
resolved reference uses a typed semantic identity. It does not infer types,
insert coercions, resolve evidence obligations, or lower executable semantics.

### 5.6 Typed Declaration Elaboration

Owns the language's bidirectional judgments, kind and universe checking,
dependent telescope application, constraint generation and solving,
normalization requests, rows and effects, evidence selection, coercion
insertion, relevance, multiplicity, and elaborated semantic terms. It consumes
only resolved HIR plus immutable imported checked interfaces.

The elaborator produces typed terms and semantic facts together. It does not
mutate a global compiler environment, perform target layout, decide ownership,
or repair previously emitted declarations in a later pass.

### 5.7 Typed Semantic Analyses

Owns analyses that require elaborated types, including positivity,
termination/transparency eligibility, pattern coverage and reachability,
coherence, existential escape, handler/resumption restrictions, and other
language safety properties. Each analysis emits a typed certificate or
structured failure and does not rewrite elaborated terms invisibly.

### 5.8 Elaboration Database

Owns source-indexed semantic facts, scopes, references, inferred and expected
types, effects, evidence decisions, coercions, refinements, diagnostics,
dependencies, and analysis certificates for one immutable revision. It is a
published semantic product, not another elaboration pass.

Compiler and IDE queries read this database. Recovering results may be partial;
their incompleteness is represented explicitly.

### 5.9 CheckedModule Seal

Verifies that all strict compilation invariants and required analysis
certificates hold. Success returns an opaque `CheckedModule` capability.
Failure returns structured violations. The seal never supplies a missing type,
guesses evidence, resolves a name, inserts a coercion, or completes Stage-R.

No partial or recovering semantic database can construct this capability.

### 5.10 Closed Stage-R Projection

Mechanically projects complete checked facts into target-neutral executable
semantics. Stable identities, calls, evidence, coercions, handlers, dependent
arguments, telescope layouts, relevance, and origins are copied from checked
facts rather than rediscovered.

Projection performs no inference, unification, resolution, provider selection,
fallback lookup, or semantic repair. An independent verifier checks its output.

### 5.11 Program Linking and Reachability

Combines checked modules and imported interfaces into one semantic program,
selects roots, computes declaration and evidence reachability, and produces an
immutable linked program. It does not specialize by parsing names or recover
missing declarations from Surface maps.

### 5.12 Typed Specialization

Specializes closed generic Stage-R structurally using typed terms, schemes,
evidence identities, and telescope substitutions. It produces independently
verified specialized Stage-R. Rendered names are artifact labels only and are
never parsed to recover semantic information.

### 5.13 Target-Region Planning

Chooses permitted target profiles and checked provider implementations,
partitions the program into regions, validates fallback and transfer edges, and
produces a typed `ProgramPlan`. Target choices are keyed by semantic IDs and
checked capabilities. The planner does not elaborate provider Surface bodies.

### 5.14 Artifact-Local RuntimeCore

Erases compile-time-only semantics and lowers one planned artifact into a
closed, immutable RuntimeCore program containing exact entries, runtime
signatures, function bodies, and origins. It cannot consult mutable compiler
state or an environment-wide executable map.

### 5.15 Shared Executable-Core Pipeline

Performs shared effect lowering followed by verify, target-neutral optimize,
and verify. Every provider receives exactly this verified optimized artifact.
No provider may run a private semantic effect lowering or bypass a verifier.

### 5.16 Frozen Provider Plan

Validates declarative representation, operation, lifetime, capability, and ABI
associations against a provider's finite vocabulary and freezes them into an
immutable plan. Associations come from checked Tulam provider declarations;
encoding mechanics come from provider code.

### 5.17 Provider IR and Artifact Production

Owns target layout realization, ownership and lifetime mechanics, target IR,
instruction selection, runtime calls, ABI encoding, emission, linking,
packaging, and deployment. It consumes only verified RuntimeCore and a frozen
provider plan. It cannot query ordinary language evidence or Surface syntax.

## 6. Stage Contract Requirements

Every detailed stage design must define all of the following before coding:

```text
StageName
Input type and invariant
Imported immutable capabilities
Output type and invariant
Owned semantic decisions
Forbidden responsibilities
Error and recovery result
Source provenance rule
Determinism and identity rule
Verifier or gate
Allowed dependency imports
Serialization and revision lifetime
Incremental query key and invalidation class
Tracing and diagnostic events
Positive, negative, property, and architecture tests
Compatibility adapter and mandatory deletion point
Performance and memory budget
```

An implementation plan without this contract is incomplete.

## 7. Dependency and Representation Rules

1. Stage dependencies form a directed acyclic graph, except for the explicit
   generated-declaration scheduler described in Section 10.
2. Earlier stages never import later-stage modules.
3. Stage implementation modules are private to their stage.
4. Shared public modules contain only contract types and operations whose
   ownership is explicitly named.
5. Certified output constructors are opaque; only the owning gate may create
   them.
6. Data crosses a boundary as the declared output type, never as an untyped
   tuple, string-keyed map, mutable global record, or compatibility union.
7. A later stage may not invoke an earlier stage on one node to repair its own
   input.
8. A later representation may retain typed source IDs and origins, but not an
   executable fallback copy of an earlier representation.
9. No stage reconstructs semantic identity from rendered text, `show`, encoded
   specialization keys, or map iteration order.
10. No `Maybe` fallback chain is permitted where failure means an upstream
    invariant was violated. Such failure is a structured internal diagnostic.
11. Analyses are explicit inputs to transformations that consume them.
12. Caches and indexes are accelerators, never semantic authorities.
13. Canonical n-ary telescopes are preserved through every semantic IR.
14. Target-specific storage and ABI facts cannot enter source typing.
15. Compatibility adapters are one-way, tested, unavailable to new code, and
    assigned a deletion gate before introduction.

## 8. Bidirectional Elaboration Contract

Bidirectionality is a mode discipline inside one stage. Its canonical judgments
are conceptually:

```text
synth context expression
  -> elaborated term, inferred type, effect row, semantic facts

check context expression expected type
  -> elaborated term, accepted type, effect row, semantic facts
```

The detailed stage design must preserve these principles:

1. Synthesis and checking are distinct APIs with explicit inputs and outputs.
2. Every typing rule is mode-correct: a premise may use only information
   supplied by the conclusion or produced by an earlier premise.
3. Checking changes to synthesis only at a named subsumption boundary.
4. Introduction forms use expected types where the approved language rule
   provides them; elimination forms synthesize enough information to proceed.
5. Definitional equality, unification, subtyping, representation conversion,
   evidence search, row solving, and universe solving are distinct relations
   with separate modules and result types.
6. Successful subtyping produces an explicit coercion term.
7. Representation conversion produces an explicit representation term.
8. Pi and telescope application substitutes the accepted argument term,
   including an inserted coercion, left-to-right through later binders.
9. Solver metavariables and mutable work queues remain private to one isolated
   elaboration transaction.
10. Complete facts are zonked before publication. Unsolved values remain
    explicitly partial and cannot be generalized by spelling heuristics.
11. Evidence output includes the exact obligation, selected semantic identity,
    parent projection, method telescope, and rejected candidates.
12. The elaborator emits the executable semantic term and source-indexed facts
    in one run. No later `TypeElaborate`, annotation reconstruction, or Stage-R
    completion pass is permitted in the final architecture.

## 9. Strict and Recovering Policies

Strict artifact compilation and editor recovery share syntax, resolution,
elaboration rules, normalizers, solvers, and fact schemas. They differ only in
their policy and result capability.

```text
StrictArtifact
  -> complete ElaborationDb
  -> may be submitted to CheckedModule seal

RecoveringEditor
  -> complete/partial/erroneous ElaborationDb
  -> cannot be submitted to CheckedModule seal
```

Recovery values, unresolved references, error types, candidate sets, delayed
constraints, and speculative solver state are compiler-service data. They are
not Stage-R terms and can never reach artifacts.

## 10. Generated Declaration Scheduler

Computed declarations and procedural derivation can create declarations during
compilation. This does not permit stages to call backward or mutate prior
representations.

One orchestration component owns a deterministic work queue of declaration
groups. A generated declaration is a new work item with a typed generator
identity and complete origin chain. It is submitted through the same indexing,
resolution, elaboration, analysis, and sealing contracts as source
declarations.

The scheduler must define:

- the ordering and visibility of generated declarations;
- SCC and recursive-header handling;
- bounded expansion and cycle diagnostics;
- deterministic semantic identities;
- dependency and invalidation edges;
- whether a failed generated declaration invalidates its generator group;
- parity between clean and incremental execution.

No generated Surface body may be inserted directly into checked maps, Stage-R,
RuntimeCore, or provider state.

## 11. Compiler Services and IDE Boundary

Compiler services are read-only queries over document, syntax, HIR, resolution,
and elaboration products. Hover, completion, rename, references, signature
help, diagnostics, hints, fixes, semantic tokens, and future refactorings do not
run a second parser, resolver, or type checker.

Every query is revisioned, cancellable, deterministic for the same inputs, and
explicit about complete, partial, erroneous, or speculative results.
Speculative queries use isolated child solver state and cannot mutate committed
facts.

IDE metadata is a side database keyed by source and semantic identities. It is
not embedded into RuntimeCore or provider IR.

## 12. Architecture Violation Stop Gate

The following observations automatically stop local implementation work:

- a later stage needs to inspect or reconstruct an earlier representation;
- a stage repairs missing information that its input contract should guarantee;
- two representations claim authority for the same semantic fact;
- an identity is inferred from a string or rendered term after resolution;
- a provider invokes parsing, resolution, elaboration, or Surface lowering;
- a compatibility fallback is required to make a new path work;
- a bug recurs across adjacent passes because ownership is unclear;
- a proposed fix adds a special case for a function, type, effect, target, or
  test when the failure belongs to a shared invariant;
- an internal implementation detail of one stage becomes observable to another;
- a new semantic feature has no declared owning stage and fact schema.

When this gate triggers:

1. stop coding the local correction;
2. retain a minimal reproducer and record the violated invariant;
3. inspect every producer and consumer of the affected contract;
4. classify the problem as local implementation, contract defect, or stage
   ownership defect;
5. design the general correction and migration/deletion plan;
6. review it against the complete stage graph, type theory, multi-target
   requirements, incrementality, diagnostics, and performance;
7. present any architectural or surface change for the required approval;
8. implement only after the design is accepted;
9. add architecture tests plus independent semantic regressions.

Passing the original reproducer alone is never sufficient evidence that an
architectural violation is fixed.

## 13. Enforcement

The architecture is enforced in code and tests, not only prose.

Required enforcement includes:

1. a machine-readable operation registry naming stage transition, transform,
   analysis, verification gate, query, or provider kind plus owner, typed input
   and output contracts, status, and allowed predecessors;
2. import-graph tests for forbidden dependency directions;
3. opaque capability constructors for strict gates;
4. invariant verifiers at every semantic and executable boundary;
5. architecture tests forbidding Surface imports below Stage-R projection;
6. tests forbidding elaborator and `toStageR` calls from planning, RuntimeCore,
   effects, optimization, and provider modules;
7. tests forbidding semantic lookup from provider code;
8. tests forbidding new parallel raw/annotated/elaborated authority maps;
9. deterministic identity and map-order property tests;
10. clean-versus-incremental equivalence tests;
11. trace events for every registered pass, analysis, gate, and provider;
12. explicit temporary-adapter inventory with deletion milestones;
13. code review that names the owning stage for every changed semantic type.

Registry validation rejects unknown contracts or predecessors, backward
edges, cycles, disconnected predecessor contracts, gates without capability
outputs, and queries without query-result outputs. `--stages`, `:stages`, and
trace events expose the same graph rather than maintaining a second reporting
model.

Every feature plan must state which stage contracts it extends. If it would
cross a boundary, that contract change is designed and approved before feature
implementation.

## 14. Migration Discipline

Migration is vertical, one-way, and parity-gated:

1. approve one stage's detailed contract;
2. introduce its representation and verifier;
3. adapt exactly one predecessor to produce it;
4. adapt exactly one successor to consume it;
5. run differential, semantic, architecture, performance, and source tests;
6. switch the canonical path;
7. delete the superseded path before moving to the next stage.

The migration may not leave two permanent authorities. New language features
wait until the strict front-end foundation through Stage-R projection has one
canonical path.

## 15. Detailed Design Order

Detailed stage design proceeds strictly in dependency order:

1. project inputs and immutable document snapshots;
2. lossless syntax;
3. source-shaped HIR and origin mapping;
4. module/declaration indexing and identity;
5. resolution and scope indexes;
6. typed declaration elaboration, with bidirectionality reviewed rule family
   by rule family;
7. typed semantic analyses;
8. elaboration database and query model;
9. `CheckedModule` seal;
10. mechanical Stage-R projection;
11. linking, reachability, and specialization;
12. target-region planning;
13. RuntimeCore and shared executable-core passes;
14. provider-plan freezing and provider IR contracts.

No later stage is redesigned in implementation while an earlier required
contract remains unresolved. Discussion may consider later requirements only
to ensure that an earlier contract preserves the necessary information.

## 16. Completion Definition

The architecture migration is complete only when:

1. every production compiler path follows the canonical stage graph;
2. every stage has an approved contract, distinct representation, and verifier;
3. strict and recovering compilation share one semantic implementation;
4. one `ElaborationDb` owns source-indexed semantic facts;
5. one opaque `CheckedModule` gate controls executable projection;
6. Stage-R projection contains no inference, lookup, repair, or fallback;
7. no target provider can access Surface, HIR, mutable compiler state, or
   semantic evidence lookup;
8. generated declarations traverse the ordinary contracts;
9. duplicate annotation, elaboration, Stage-R completion, and provider
   re-elaboration paths are deleted;
10. architecture tests reject every known historical violation class;
11. all semantic, source-language, project, REPL, native, diagnostic, memory,
    and performance gates pass.
