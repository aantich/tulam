# Semantic Front-End Foundation Implementation Plan

## 1. Purpose, Authority, and Status

This document is the dedicated implementation plan for Tulam's source model,
resolved high-level IR, typed elaboration database, and compiler-service query
layer. It refines implementation details only. It does not define surface
syntax, programmer-visible static semantics, compiler phase status, or roadmap
order.

Authority remains with:

1. [LanguageReference.md](LanguageReference.md) for surface syntax and visible
   static behavior;
2. [LanguageDesign.md](LanguageDesign.md) and focused semantic documents for
   language meaning;
3. [CompilerArchitecture.md](CompilerArchitecture.md) for the canonical stage
   graph, representation ownership, dependency direction, bidirectional
   boundary, and architecture stop gate;
4. [CodegenDesign.md](CodegenDesign.md) for executable IR and provider
   boundaries after closed Stage-R;
5. [DiagnosticDesign.md](DiagnosticDesign.md) for source provenance,
   diagnostics, events, and pass registration;
6. [ImplementationPlan.md](ImplementationPlan.md) for scheduling, status, and
   acceptance gates.

The work described here is the Semantic Front-End Foundation Gate in the main
roadmap. **The project-input and immutable-document stage is implemented;
the lossless syntax contract is now approved and its foundation results are
recorded in ImplementationPlan section 2.5. Later semantic stages have not
started.** Detailed
stage contracts are reviewed and approved in dependency order before code
changes. Existing
failures caused by boundary violations are retained as migration reproducers;
they are not patched through the violating path merely to manufacture a green
entry baseline. All gates must be green at the owning stage's exit.

This refactor does not authorize any surface-language change. Strict parsing,
name resolution, typing, effects, evidence, coherence, and rejection behavior
must remain equivalent to the approved language reference. If parity exposes
an ambiguity or appears to require a new visible rule, work stops at the
mandatory surface-language approval gate.

## 2. Why This Work Is Foundational

Tulam already has substantial semantic machinery: bidirectional checking,
dependent substitution, universes, rows, effects, evidence, coercions,
classes, semantic type descriptors, and closed Stage-R. What it lacks is one
source-indexed semantic result that preserves how those facts relate to the
program the user wrote.

The current front end loses or duplicates information in several places:

- ordinary `Expr` nodes lack exact source ranges and stable source-node IDs;
- comments and whitespace are consumed rather than represented losslessly;
- parsing is all-or-nothing, so an incomplete declaration can suppress useful
  analysis of the rest of a document;
- desugaring and case expansion can replace the only source-shaped tree before
  semantic analysis is complete;
- name maps do not provide an occurrence-to-definition or
  definition-to-reference index;
- checker contexts, expected types, solver decisions, rejected evidence, and
  refinements are not retained by source node;
- `types.annotate`, checker elaboration, `TypeElaborate`, Stage-R completion,
  and Stage-R call classification can rediscover overlapping facts;
- several parallel environment maps retain raw, annotated, elaborated, and
  Stage-R views without one sealed module result defining which is canonical.

This makes compiler correctness harder to defend and makes a rich IDE
impossible without duplicating the compiler. Adding laziness, abstract target
requirements, foreign providers, and concurrency before correcting this
boundary would multiply the same problem.

The destination is one front end serving batch compilation, the compiled
shell, diagnostics, project compilation, future interfaces, and editor tools:

```mermaid
flowchart LR
    A["DocumentSnapshot"] --> B["Lossless CST"]
    B --> C["Source-shaped HIR"]
    C --> D["Module and declaration index"]
    D --> E["Resolved HIR and scope index"]
    E --> F["Bidirectional elaboration"]
    F --> G["Typed semantic analyses"]
    G --> H["ElaborationDb"]
    H --> I["Opaque CheckedModule seal"]
    I --> J["Closed Stage-R projection"]
    J --> K["Canonical executable pipeline"]
    H --> Q["CompilerService queries"]
```

## 3. Goals

The foundation must provide:

1. exact, canonical source coordinates for every token and source-shaped node;
2. a lossless tree that retains comments, whitespace, delimiters, missing
   tokens, and recovery nodes;
3. one parser grammar with strict-artifact and recovering-editor policies;
4. stable typed identities for files, revisions, syntax nodes, declarations,
   binders, scopes, and occurrences;
5. a resolved source-shaped HIR that preserves approved surface constructs;
6. an explicit scope graph and bidirectional occurrence index;
7. one elaboration database containing source-indexed semantic facts;
8. one strict `CheckedModule` capability required to construct Stage-R;
9. one recovering semantic mode that can retain useful partial facts but can
   never produce `CheckedModule` or executable IR;
10. compiler-service queries that are ordinary APIs over the same database;
11. declaration dependency and invalidation data suitable for incremental
    compilation;
12. removal of duplicate type reconstruction and semantic rediscovery;
13. no change below the Stage-R boundary except richer provenance.
14. elimination of every provider, planner, or lowering path that invokes the
    elaborator or reconstructs Stage-R from Surface data.

## 4. Non-Goals

This foundation does not itself implement:

- an LSP process, editor extension, or editor UI;
- a formatter or code-action product;
- serialized public module interfaces or cross-workspace indexes;
- full incremental parsing as the first milestone;
- target layout, ownership, ABI, or provider-specific IDE facts;
- new syntax, new inference defaults, typed holes as a surface feature, or any
  other visible language extension;
- a second checker optimized for editor use;
- replacement of Stage-R, RuntimeCore, or the target-provider boundary.

Phase 14 productizes the LSP process, workspace indexing, interface
serialization, formatter, and related tools after this shared semantic
foundation exists.

## 5. Non-Negotiable Invariants

### 5.1 One language implementation

Strict compilation and editor recovery use the same token kinds, grammar,
resolution rules, checker algorithms, normalizer, evidence resolver, and
semantic fact schema. Recovery is a policy for preserving partial results, not
a second language.

### 5.2 Source shape is retained

The lossless CST and source-shaped HIR remain available after checking. `if`,
`let`, action statements, operator chains, source patterns, declarations, and
comments are not destroyed merely because executable lowering uses another
form.

### 5.3 Semantic facts are established once

Resolution establishes identity once. Elaboration establishes inferred and
expected types, effects, evidence, coercions, and refinements once. Stage-R
projects complete checked facts; it does not infer, guess, re-resolve, or
repair them.

### 5.4 Strict sealing is capability-based

Only an opaque, successfully sealed `CheckedModule` can be lowered to Stage-R.
No public constructor may fabricate it from a partial database. Recovery
nodes, unresolved references, error types, unresolved metas, ambiguous
evidence, incomplete coverage, or failed safety analyses prevent sealing.

### 5.5 Recovery cannot leak into artifacts

`RecoveringEditor` may retain error nodes, candidates, delayed constraints,
and partial facts. Those values have no conversion to `CheckedModule`, Stage-R,
RuntimeCore, interfaces, or target artifacts.

### 5.6 Identities are typed data

Compiler identity is never derived from `show expr`, an unqualified string
name, a mutable map insertion order, or a provider-rendered key. Every identity
has a distinct type and declared lifetime.

### 5.7 Source coordinates have one canonical unit

Canonical ranges are half-open UTF-8 byte offsets into an immutable document
revision. Line/column and LSP UTF-16 coordinates are derived through the
revision's `LineIndex`; they are not stored as competing authorities.

### 5.8 Telescopes remain n-ary

HIR, semantic facts, contexts, signatures, dependent application facts, and
Stage-R projection use ordered n-ary telescopes. No compiler-generated nested
pair representation is introduced.

### 5.9 Target facts are overlays

Ordinary source semantics remain target-neutral. Portability, provider
availability, placement, and target requirements are overlays keyed by
semantic IDs. Provider layout and ABI never become ordinary type-hover facts.

### 5.10 Every pass is registered and observable

New parse, HIR, resolution, elaboration, sealing, and query-building passes are
registered in `Compiler.Stage` and run through `runRegisteredPass` where they
participate in the compiler pipeline. New diagnostics use registered stable
codes and structured payloads.

### 5.11 Stage boundaries are independent

Every stage has the input/output contract, dependency direction, verifier, and
forbidden responsibilities required by `CompilerArchitecture.md`. A later
stage cannot invoke an earlier stage on one node, read its mutable internal
state, or retain it as an executable fallback.

### 5.12 Architectural violations stop implementation

If migration exposes reconstruction, repair, competing semantic authorities,
provider re-elaboration, dependency inversion, or another architecture stop
condition, local implementation pauses. The complete producer/consumer
boundary is reviewed and a general correction is designed before coding
continues. Passing one reproducer is not sufficient.

## 6. Representation Boundaries

### 6.1 Document snapshots

```text
FileId
Revision
DocumentSnapshot {
    fileId,
    revision,
    source locator,
    exact bytes,
    content hash,
    LineIndex,
    document role and acquisition origin
}
```

A snapshot is immutable. Every range and source-node identity names a
revision. Results from different revisions cannot be mixed without an explicit
translation step.

`FileId`/`DocumentId` is a logical workspace identity. Canonical and display
paths are locator data and do not participate in semantic source-world
fingerprints. Invalid UTF-8 remains representable so the syntax boundary can
diagnose the exact bytes with `TLC-SOURCE-0013`; decoding cannot escape as an
I/O exception. A snapshot provider receives logical identity, role, and
ownership from its plan and may not derive them from a path. Editor overlays
require a strictly newer revision.
The published project envelope fingerprints every package manifest and the
acquired lockfile state. Later project passes reuse those snapshots and may not
reopen either control document for validation.

Request normalization precedes acquisition and records the actual operation,
roots, front-end strictness, artifact policy, target, feedback, and operational
controls. Acquisition consumes this request as immutable data; it does not
apply CLI defaults or reinterpret build profiles.
Artifact fingerprints distinguish all optimization levels and debug-info
modes. Filesystem plans canonicalize every visited descendant and reject
symlink escapes. Batch compilation and initial REPL project installation both
consume the published snapshots; only an explicit reload starts a new
acquisition. Module and aggregate cache validation uses exact SHA-256 content
hashes rather than process-local hash values.

Initial implementation may reparse the whole snapshot. This is acceptable
provided declaration identities, dependency facts, and semantic invalidation
are designed independently of parser implementation details.

### 6.2 Source ranges and positions

Core types:

```text
ByteOffset
TextRange { start, end }
SourceRange { fileId, revision, textRange }
LineIndex
```

Rules:

- ranges are half-open and validated against snapshot length;
- generated nodes never invent a fake point in `SourceInteractive`;
- LSP positions are converted at API boundaries with explicit out-of-range and
  invalid-surrogate handling;
- diagnostics retain primary and related ranges plus an origin chain;
- legacy `SourceInfo` survives only behind a compatibility adapter during
  migration and is deleted from canonical APIs at the final gate.

### 6.3 Lossless tokens and CST

Every lexeme is represented, including whitespace, line/block comments,
delimiters, malformed tokens, and end of file. The CST uses immutable green
nodes plus lightweight parent/offset views, or an equivalent persistent design
with the same properties.

Required identities:

```text
TokenId
SyntaxId
```

`SyntaxId` is stable within one revision and deterministic for identical input.
Cross-revision mapping is best-effort edit correspondence, not semantic
identity. Semantic declarations and binders receive separate IDs.

Recovery uses explicit missing and error nodes. A missing token has a zero-width
range at its insertion point and a diagnostic; it is not confused with an
actually present token.

### 6.4 Source-shaped HIR

HIR is the first semantic representation. It removes purely grammatical
wrappers but preserves programmer-recognizable forms and exact origin links.

Core identities:

```text
HirId
DefId
BinderId
ScopeId
OccurrenceId
ModuleId
```

HIR nodes refer to CST origins and contain typed IDs rather than source names
after resolution. Generated HIR nodes carry one of:

- `Preserved(SyntaxId)`;
- `Derived([SyntaxId], transformation)`;
- `Synthetic(parentOrigin, reason)`.

Names remain available as spelling data for diagnostics and display, never as
the sole semantic reference.

### 6.5 Scope graph and occurrence index

Resolution produces immutable indexes:

```text
OccurrenceId -> ResolvedRef | UnresolvedRef
DefId/ BinderId -> definition range
DefId/ BinderId -> reference occurrences
ScopeId -> parent/import edges and visible declarations
HirId/position -> active ScopeId
```

The resolver owns import visibility, shadowing, class/member lookup,
constructor namespaces, effect operation qualification, and source labels. It
records candidate sets for diagnostics and recovery but selects exactly the
same winner as strict compilation.

### 6.6 Elaboration database

`ElaborationDb` is immutable for a module revision. Facts are keyed by typed
source/HIR identities and intern large repeated terms.

At minimum, `NodeFacts` contains:

```text
origin and exact range
resolved reference/member/call identity
inferred type
expected type, when checking supplied one
display-normalized type
universe and residual level constraints
effect row and selected effect slots
ordered local dependent context/telescope
evidence obligation and selected witness
rejected or ambiguous evidence candidates
inserted coercion
relevance, multiplicity, and erasure classification
constructor/GADT refinements
pattern and coverage facts
target-neutral target requirements
fact completeness and owning diagnostics
```

The database also stores:

- declaration schemes and explicit quantifier roles;
- declaration dependency edges;
- semantic type descriptors;
- class, evidence, effect, repr, law, and handler indexes;
- structured safety-analysis results;
- module diagnostics and related information;
- a deterministic semantic fingerprint.

Facts distinguish `Complete`, `Partial`, and `Erroneous`. Completeness is not
inferred from the absence of printed diagnostics.

### 6.7 Checked module seal

`CheckedModule` is an opaque value containing or referencing:

- the module revision and semantic fingerprint;
- complete declarations and schemes;
- complete resolution and occurrence indexes;
- complete semantic descriptors;
- complete safety, coverage, effect, evidence, and coherence results;
- the exact facts needed to project Stage-R;
- no target layout or executable provider state.

The seal validates all invariants in one place and returns structured problems.
The only Stage-R module entry point accepts `CheckedModule`.

### 6.8 Closed Stage-R

Stage-R remains the executable semantic IR described by `CodegenDesign.md`.
Projection from `CheckedModule` must be mechanical:

- IDs are copied, not regenerated;
- calls already carry selected call intent and witnesses;
- coercions and handler slots are copied from facts;
- dependent telescopes and accepted terms are copied exactly;
- source origins retain CST/HIR provenance;
- no `UNDEFINED`, meta, recovery, declaration, marker, or target-choice escape
  hatch is accepted.

## 7. Proposed Module Ownership

Names may be adjusted to existing repository conventions, but ownership must
remain explicit:

| Module area | Ownership |
|-------------|-----------|
| `Compiler.Source.Document` | snapshots, revisions, byte ranges, line index |
| `Compiler.Syntax.Token` | token/trivia kinds and token ranges |
| `Compiler.Syntax.CST` | persistent lossless tree and syntax IDs |
| `Compiler.Syntax.Parse` | shared grammar, strict/recovering policies |
| `Compiler.HIR` | source-shaped semantic nodes and origins |
| `Compiler.Resolve` | definitions, binders, scopes, occurrences, visibility |
| `Compiler.Elaboration.Database` | immutable facts and interning |
| `Compiler.Elaboration.Check` | checker integration and fact recording |
| `Compiler.CheckedModule` | strict seal and opaque capability |
| `Compiler.StageR.Project` | mechanical CheckedModule-to-Stage-R projection |
| `Compiler.Service` | compiler-service queries and speculative sessions |

Existing `Lexer`, `Parser`, `Surface`, `TypeCheck`, `TypeElaborate`, `State`,
and `ElabCore` are migrated incrementally. Compatibility adapters are
one-directional and carry removal milestones; they do not become permanent
parallel authorities.

## 8. Parser and Recovery Design

### 8.1 One grammar

The replacement parser has one grammar implementation. It can run with:

- `StrictArtifact`: all required tokens and declarations must be present;
  error/missing nodes make the parse unsuitable for compilation;
- `RecoveringEditor`: synchronization produces explicit error/missing nodes
  and continues at declaration, statement, pattern, field, and delimiter
  boundaries.

The strict AST/HIR result for every currently accepted program must be
semantically equivalent to the current parser before migration. Current
rejections must remain rejections for the same normative reason unless an
already approved reference rule says otherwise.

### 8.2 Fixity and operators

The CST preserves an operator chain exactly as written. Fixity resolution is a
separate HIR operation using the resolved declaration/module fixity table. This
allows exact syntax tooling and dependency invalidation without placing mutable
semantic state inside the grammar.

Changing precedence or associativity is a surface-language change and remains
outside this plan.

### 8.3 Recovery synchronization

Recovery points are grammar-owned and tested. They include top-level
declaration starts, semicolons, braces, tuple/argument delimiters, match arms,
and action statements. Recovery must always consume input or insert one bounded
missing token, preventing infinite loops.

Every recovery diagnostic records:

- expected token/category set;
- actual token and range;
- inserted/deleted/skipped recovery action;
- enclosing syntax identity;
- whether a machine-applicable edit is safe.

## 9. Resolution and Identity Design

Resolution runs over HIR in explicit passes:

1. collect declaration headers and module/import edges;
2. assign `DefId`s independent of hash-map iteration;
3. build lexical/member/effect/evidence namespaces;
4. create scopes and binder IDs in telescope order;
5. resolve occurrences and record candidate sets;
6. validate visibility, duplicate declarations, and shadowing policy;
7. emit declaration dependency edges.

Exported `DefId` identity derives from package/module semantic identity plus a
deterministic declaration identity, not a physical path alone. Local
`BinderId`s and `OccurrenceId`s are revision-scoped. Renaming a declaration is
an intentional semantic identity change unless a future refactoring protocol
records continuity; the compiler must not guess continuity from text shape.

Dependent binders are introduced left-to-right. Later telescope fields refer
directly to preceding `BinderId`s, preserving Tulam's n-ary dependent product
model.

## 10. Elaboration and Recovery Policies

### 10.1 Shared checker kernel

The existing checker algorithms are retained and reorganized around explicit
inputs and a fact sink. The kernel receives:

- resolved HIR;
- immutable imported checked environments/interfaces;
- a policy (`StrictArtifact` or `RecoveringEditor`);
- a cancellable query context;
- an isolated solver state.

It returns an immutable `ElaborationDb` plus diagnostics. It does not mutate the
global compiler environment while answering a node query.

### 10.2 Fact recording

Inference/checking records both directions at the owning `HirId`. Solver terms
are zonked before complete facts are committed. Unsolved internal metas remain
solver data in a partial result; they are never converted to ordinary rigid
names merely to make an executable boundary appear closed.

Evidence recording includes the requested structure/tag/types, selected
declaration identity, projection path through parent structures, exact method
telescope, and rejected candidates. This prevents later phases from
reconstructing a method signature from provider key strings.

### 10.3 Recovering editor mode

Recovery uses explicit internal forms such as `ErrorType(ErrorId)`,
`UnresolvedRef`, and delayed obligations. These are compiler-service data, not
surface terms.

Rules:

- an error value can propagate enough shape to continue analysis but never
  proves equality, subtyping, evidence, coverage, or safety;
- candidate sets and expected types are retained for completion and fixes;
- speculative completion clones solver state and cannot mutate committed
  document facts;
- budget and cancellation checks occur at parser, normalization, evidence,
  and query boundaries;
- partial facts are explicitly marked and cannot pass the strict seal.

## 11. Front-End Consolidation

The migration removes semantic duplication in a controlled order.

Current compatibility sequence:

```text
parse/desugar -> environment -> case expansion/safety
-> types.annotate -> types.check -> types.elaborate -> Stage-R completion
```

Target sequence:

```text
snapshot -> lossless parse -> source HIR -> declaration index -> resolve
-> bidirectional elaborate/facts -> typed semantic analyses
-> ElaborationDb -> CheckedModule seal -> Stage-R projection
```

Required consolidation:

1. preserve source constructs in CST/HIR and move executable desugaring behind
   checked semantic facts;
2. make pattern typing/refinement precede coverage and executable case
   lowering;
3. integrate expected-type propagation into the canonical checker result;
4. delete `types.annotate` after all consumers use elaboration facts;
5. delete `TypeElaborate` reconstruction after parity is proven;
6. delete environment-wide fallback generation of missing Stage-R;
7. delete `completeStageRLambdaTypes` once Stage-R projection receives only
   complete facts;
8. delete call/evidence/projection rediscovery from Stage-R construction;
9. replace parallel raw/elaborated/Stage-R authority maps with a sealed module
   result and explicit compatibility views;
10. delete every planner/provider/lowering call that reconstructs Stage-R from
    Surface or invokes the type elaborator after the seal;
11. retain `RuntimeCore` semantics and provider-owned IR while changing their
    inputs to the approved immutable contracts where required.

Adapters may exist during a migration slice only when:

- direction is explicitly old-to-new or new-to-old;
- the adapter is covered by differential tests;
- no new code depends on it;
- its deletion milestone is named in this plan.

## 12. Compiler-Service API

The initial service is an in-process library API, not an LSP server:

```text
snapshot(fileId, revision)
syntaxAt(position)
factsAt(position)
typeAt(position)
expectedTypeAt(position)
effectAt(position)
scopeAt(position)
visibleSymbolsAt(position)
signatureAt(callPosition, suppliedArguments)
definitionOf(occurrence)
referencesOf(definition)
evidenceExplanationAt(position)
coercionExplanationAt(position)
diagnosticsForDocument(fileId, revision)
semanticTokensForDocument(fileId, revision)
```

Every result includes its `FileId` and `Revision`; stale results are rejected by
the caller. Signature help returns an ordered telescope and substitutes already
accepted arguments into later domains and the result type.

Queries are read-only over committed snapshots. Speculative queries create a
bounded child solver/query session and return facts tagged as speculative.

## 13. Incrementality and Invalidation

The first implementation may parse a complete changed file, but semantic work
must be dependency-aware from the beginning.

### 13.1 Declaration fingerprints

Each declaration records separate hashes for:

- source/HIR body;
- public semantic header/scheme;
- evidence/coherence contribution;
- fixity contribution;
- semantic descriptor;
- target-neutral requirements.

A body-only change need not invalidate dependents when the checked public
semantic fingerprint is unchanged.

### 13.2 Dependency edges

At minimum, record:

- lexical and term references;
- type, universe, and dependent-term references;
- constructor/GADT and pattern dependencies;
- class inheritance/member dependencies;
- evidence selection and coherence-set dependencies;
- effect contract/operation/handler dependencies;
- repr and law dependencies;
- fixity and module visibility dependencies;
- target-neutral target requirement dependencies.

Evidence, orphan/coherence, fixity, import, and open-world class changes can
require wider invalidation. The implementation must encode that explicitly
rather than incorrectly treating every dependency as local.

### 13.3 Concurrency and cancellation

Databases are immutable once published. New revisions build beside old ones and
publish atomically. Queries carry cancellation and resource budgets. No query
observes a partially mutated global environment.

Serialized interfaces and cross-process caches remain Phase 14, but the in-
memory schema must be versioned from its first committed form.

## 14. Delivery Stages

Status for these stages is owned by `ImplementationPlan.md`. They are listed
here in dependency order.

### SF0: Contract freeze and measurements

**Status: architecture contract and input-stage enforcement implemented;
remaining whole-front-end measurements continue before lossless syntax.**

Deliverables:

- inventory every current parser/checker/elaboration/Stage-R entry point;
- record clean build time, stdlib load time, peak RSS, and representative query
  timings;
- freeze strict parser and semantic parity corpora;
- add architecture tests forbidding new `show expr` identities, point-only
  canonical ranges, unregistered passes, and new Stage-R repair paths;
- approve the data-type/API design before production migration.

Exit criteria:

- every current unit, conformance, diagnostics, projects, REPL, native, and
  phase result is recorded and classified; unrelated regressions are green,
  while architecture-boundary reproducers are pinned to their owning migration
  stage and cannot worsen;
- baseline reports are machine-readable;
- no open ownership question remains for IDs, ranges, CST, HIR, facts, the
  strict seal, Stage-R projection, or provider selection inputs.

### SF1: Document and coordinate foundation

**Status: immutable source/input subset implemented and architecture-audited.
Exact lexer token ranges and migration of canonical diagnostics from legacy
`SourceInfo` remain and are part of the next lossless-syntax work.**

Deliverables:

- `FileId`, `Revision`, exact byte ranges, immutable snapshots, and line index;
- logical identity/role/ownership plans, canonical containment, exact artifact
  and SHA-256 cache fingerprints, and structured decoding failures;
- exact lexer token ranges and UTF-16 conversion APIs;
- provenance compatibility adapters for existing diagnostics;
- Unicode and multi-file range tests.

Exit criteria:

- every token has an exact validated range;
- byte/line/UTF-16 round trips pass property tests;
- diagnostics can identify exact expression ranges without changing messages
  or accepted programs.

Deletion: canonical code stops creating zero-length `SourceInfo` points except
for genuinely synthetic command input.

### SF2: Lossless strict CST

Deliverables:

- token/trivia stream and persistent CST;
- deterministic `SyntaxId`s within a revision;
- CST-to-HIR lowering for all currently accepted grammar;
- differential parser parity runner over every `.tl` source and negative.

Exit criteria:

- exact text round-trip, including comments and malformed text;
- all accepted programs produce equivalent strict HIR/legacy Surface meaning;
- all normative negatives remain rejected at their pinned stage/reason;
- no second grammar exists.

### SF3: Recovering parser

Deliverables:

- missing/error nodes and bounded synchronization;
- incremental-document fuzz harness for insert/delete/replace edits;
- structured parse recovery diagnostics and safe fixes.

Exit criteria:

- malformed input never crashes, hangs, or loses unaffected later
  declarations;
- strict mode rejects every recovery node;
- recovery diagnostics are deterministic for identical snapshots.

### SF4: Resolved HIR and source indexes

Deliverables:

- typed semantic IDs, scope graph, occurrence index, definition/reference
  indexes, and import/member visibility;
- preserved/derived/synthetic origin graph;
- resolver parity and shadowing/qualification tests.

Exit criteria:

- every resolved occurrence has one semantic identity and exact range;
- definition/references round-trip for local, module, constructor, class,
  effect, evidence, and named-target declarations;
- no semantic ID depends on pretty-printed expression text or map order.

### SF5: Strict elaboration database

Deliverables:

- fact schema, interning, declaration dependencies, semantic fingerprints;
- instrumentation of bidirectional checking, effects, evidence, coercions,
  dependent contexts, refinements, and safety analyses;
- immutable module-level `ElaborationDb` in strict mode.

Exit criteria:

- every checked HIR expression has inferred facts and checking sites retain
  expected facts;
- dependent call facts preserve ordered telescopes and accepted terms;
- evidence facts preserve selected identity, parent projection, candidates,
  and exact method telescope;
- valid-program checker results are equivalent to the current compiler.

### SF6: CheckedModule seal and Stage-R projection

Deliverables:

- opaque strict seal;
- mechanical CheckedModule-to-Stage-R projector;
- complete invariant verifier before and after projection;
- artifact pipeline changed to require the seal.

Exit criteria:

- no partial/recovering database can produce Stage-R;
- Stage-R contains no unresolved marker, meta, guessed projection, failed
  evidence, or planning escape hatch;
- planning, specialization, RuntimeCore, effect lowering, and provider modules
  cannot invoke parsing, resolution, type elaboration, `toStageRLambda`, or a
  Surface-to-Stage-R adapter;
- all RuntimeCore/native outputs and source assertions remain equivalent;
- Stage-R IDs and source ranges trace back to CST/HIR facts.

### SF7: Front-end consolidation and legacy deletion

Deliverables:

- typed pattern analysis before coverage/executable case lowering;
- removal of duplicate annotate/reconstruct/repair paths;
- collapse of parallel environment authority maps;
- removal of provider and specialization re-elaboration from Surface;
- architecture tests preventing fallback paths from returning.

Exit criteria:

- `types.annotate`, compatibility `TypeElaborate`, missing-Stage-R generation,
  Stage-R type repair, and provider Stage-R reconstruction are deleted;
- every executable declaration has exactly one path from checked HIR facts to
  Stage-R;
- clean compile time and memory are within the approved budgets;
- all compiler and source acceptance gates are green.

This is the minimum gate before adding Phase 8 or another new semantic
dimension.

### SF8: Recovering semantic database and compiler services

Deliverables:

- recovery types/refs/obligations and completeness tracking;
- bounded speculative solver sessions;
- compiler-service query API and query fixtures;
- cancellation, stale-revision, and partial-result tests.

Exit criteria:

- hover/type/scope/signature/definition/references/evidence queries use the
  same facts as strict compilation;
- valid files produce equivalent facts in strict and recovering policies;
- malformed files retain useful unaffected facts;
- no recovery value can cross the strict seal.

### SF9: Declaration-level incrementality

Deliverables:

- declaration fingerprints and dependency invalidation;
- immutable revision publication and bounded database retention;
- project/module invalidation tests and performance telemetry.

Exit criteria:

- body-only changes avoid unrelated dependent checking when public semantics
  are unchanged;
- public, evidence/coherence, import, fixity, and descriptor changes invalidate
  the correct wider set;
- clean and incrementally rebuilt checked facts are deterministic and equal;
- memory remains bounded across sustained edit sequences.

Full incremental parsing, interface serialization, workspace indexing, and the
LSP process may continue in Phase 14.

## 15. Acceptance Strategy

### 15.1 Existing gates remain mandatory

Every delivery stage keeps these green:

- `stack test`;
- `tests/run_conformance.sh`;
- `tests/run_phase_programs.sh`;
- `tests/run_diagnostics.sh`;
- `tests/run_projects.sh`;
- `tests/run_repl.sh`;
- `tests/run_native.sh`;
- architecture checks for the canonical RuntimeCore/provider pipeline.

Native memory and performance gates run whenever executable output, Stage-R
shape, or compilation cost may change.

### 15.2 New test families

Add:

- lossless CST and exact-text golden tests;
- parser differential tests over all repository Tulam files;
- strict/recovery parity tests for valid programs;
- Unicode byte/line/UTF-16 range property tests;
- edit-sequence parser and resolver fuzzing;
- scope, shadowing, imports, member, and occurrence-index tests;
- per-node inferred/expected/effect/evidence/coercion fact tests;
- dependent telescope signature-help tests;
- recovery continuation and strict-seal rejection tests;
- clean versus incremental semantic-database equivalence tests;
- deterministic identity/serialization-shape tests;
- source-to-Stage-R provenance round trips;
- architecture tests that fail if removed compatibility paths return.

Haskell tests do not replace Tulam conformance. If this refactor fixes or
changes any programmer-visible behavior already specified by the language
reference, it must add the mandatory independent Tulam programs and catalog
coverage. An unapproved visible change is not accepted as a refactor side
effect.

## 16. Performance and Resource Budgets

SF0 records the machine and baselines. Final numeric gates are approved from
those measurements, but the initial targets are:

- final clean compiler wall time no slower than the pre-refactor median by more
  than 10 percent on stdlib plus representative projects;
- final peak RSS no higher by more than 15 percent without an approved retained
  fact/value justification;
- warm local hover/type query p95 at or below 50 ms on representative files;
- warm completion/signature query p95 at or below 100 ms;
- cancellation observed within 50 ms at explicit budget checkpoints;
- declaration-local edits recheck only the invalidated declaration closure;
- sustained revision tests retain a bounded configured number of snapshots and
  show bounded RSS;
- batch compilation with compiler-service queries disabled does not eagerly
  materialize display-only normalized forms or full reference lists that are
  never requested.

Facts use interning and lazy derived views where profitable. Exact source and
semantic data remain deterministic; performance caches are not semantic
authorities.

## 17. Diagnostics and Observability

Each stage emits structured registered events with bounded summaries:

- snapshot bytes and line count;
- token/CST/HIR node counts and recovery count;
- declaration/scope/occurrence counts;
- checked/partial/erroneous fact counts;
- dependency edges and invalidated declarations;
- strict-seal failures by invariant category;
- Stage-R projection counts and provenance coverage;
- query latency, cancellation, cache hit/miss, and stale revision rejection.

Trace mode may expose one declaration/query decision path but must not dump an
entire database by default. Explicit inspection commands and machine formats
own full dumps.

## 18. Risks and Mitigations

| Risk | Mitigation |
|------|------------|
| Grammar drift during parser replacement | one grammar, corpus differential runner, strict parity gate before switch |
| A second editor checker appears | shared checker kernel and fact schema; recovery differs only by policy |
| Recovery contaminates compilation | opaque `CheckedModule` capability and compile-time API separation |
| Semantic IDs become unstable | typed lifetimes, deterministic allocation, map-order tests, no text rendering identities |
| CST/facts increase memory excessively | green-tree sharing, interning, lazy display facts, bounded revision retention, RSS gates |
| Coherence changes are under-invalidated | explicit evidence/coherence dependency class with conservative widening |
| Big-bang rewrite stalls development | vertical delivery stages, one-way adapters, parity switch and deletion criteria per stage |
| Duplicate representations become permanent | architecture tests and named removal gates in SF7 |
| Source coordinates disagree | UTF-8 byte range authority and boundary-only conversion APIs |
| Dependent signature help flattens Pi/telescopes | ordered binder facts and accepted-term substitution tests |
| Target data leaks into ordinary semantics | separate target overlay keyed by semantic IDs |
| Query races observe mutable state | immutable revision databases and atomic publication |
| Early serialization freezes a poor schema | version in memory now; defer stable external format to Phase 14 |

## 19. Roadmap Interaction

The strict source, HIR, elaboration database, seal, projection, and consolidation
stages SF0 through SF7 form a mandatory gate before Phase 8 laziness, Phase 9
target planning, Phase 12 foreign providers, or Phase 13 concurrency adds new
semantic facts.

SF8 should follow immediately so compiler-service APIs validate that the facts
are genuinely reusable rather than merely another batch representation. SF9
establishes declaration invalidation before Phase 14 productizes interfaces and
workspace tooling. The main roadmap owns any approved overlap.

Phase 14 remains responsible for:

- the LSP process and protocol adaptation;
- workspace and dependency indexing;
- serialized typed interfaces and cross-process caches;
- parallel compilation productization;
- formatter/refactoring/documentation UI;
- release hardening and compatibility policy.

It no longer owns creation of the typed elaboration database; every intervening
language phase writes its semantic facts into this shared foundation.

## 20. Completion Definition

The foundation is complete only when:

1. source text round-trips losslessly and all nodes have exact revisioned
   ranges;
2. strict and recovering modes share one grammar and checker kernel;
3. every source occurrence, scope, and checked node has an indexed semantic
   identity/fact entry;
4. one opaque strict seal is the only path to Stage-R;
5. Stage-R projection is mechanical and contains no inference or repair;
6. duplicate annotate/elaborate/fallback paths are deleted;
7. compiler-service queries use the same committed facts as batch compilation;
8. declaration invalidation is correct and deterministic;
9. all existing semantic, native, diagnostic, project, and REPL gates pass;
10. source/IDE fuzzing, provenance, strict-seal, and incremental equivalence
    gates pass;
11. compile-time, query-latency, and memory budgets pass;
12. `ImplementationPlan.md` records the foundation gate complete.
