# tulam Design Document Index

This index defines which document owns each part of the language. It is
normative. Design notes may explain alternatives and implementation documents
may describe incomplete code, but neither may introduce competing surface
syntax or semantics.

## Authority Order

When documents overlap, use this order:

1. [LanguageReference.md](LanguageReference.md) is the source of truth for
   surface syntax, static semantics visible to programmers, and desugaring.
2. [LanguageDesign.md](LanguageDesign.md) is the source of truth for core type,
   effect, evidence, object, evaluation, and coherence semantics.
3. [TargetDesign.md](TargetDesign.md) is the source of truth for compilation
   targets, execution targets, placement policies, target implementations,
   transfer, discovery, and fallback.
4. Focused subsystem documents refine those contracts without changing them.
5. [ImplementationPlan.md](ImplementationPlan.md) is the only authoritative
   implementation-status, reference-target, acceptance-gate, and phase-order
   document.

Within that order, [CompilerArchitecture.md](CompilerArchitecture.md) is the
sole authority for compiler stage boundaries, representation ownership,
dependency direction, stage/pass/analysis/gate taxonomy, and architectural
change control. [CodegenDesign.md](CodegenDesign.md) refines the executable
pipeline from closed Stage-R through RuntimeCore and target providers. Backend
documents may refine work after the provider boundary but may not add a second
front end, Surface-to-backend route, mutable global core, or private semantic
optimization pipeline. Historical pass diagrams are superseded by these two
documents even when retained for implementation history.

If code differs from a normative document, that is an implementation gap. It
is not an alternative language rule.

## Surface-Language Change Control

No surface-language adjustment may be made without the user's explicit
approval of that specific change. Work must stop before modifying the parser,
lexer, Surface AST contract, static semantics, normative design text, examples,
syntax grammar, or conformance expectations to establish unapproved behavior.
The proposal must identify the exact programmer-visible rule, show representative
surface examples, and explain compatibility or migration consequences. Approval
of a phase, roadmap, or general implementation direction does not implicitly
approve an unlisted language change; silence does not count as approval.

This rule covers syntax, reserved and contextual words, grammar, fixity and
precedence, desugaring, declaration and expression forms, accepted and rejected
programs, typing, effects, evidence and coherence, inference and resolution
defaults, and all other programmer-visible language semantics. Bringing the
implementation into exact agreement with an already approved rule in
`LanguageReference.md` is implementation work rather than a language change.
When the approved rule is ambiguous, incomplete, or internally inconsistent,
the ambiguity is itself a reason to stop and request explicit approval.

After approval, update `LanguageReference.md` first, then dependent semantic
documents, implementation, source conformance tests, editor grammar, and public
documentation in authority order.

## Normative Documents

| Document | Owns |
|----------|------|
| [LanguageReference.md](LanguageReference.md) | Complete surface language and grammar |
| [LanguageDesign.md](LanguageDesign.md) | Unified semantic architecture |
| [TargetDesign.md](TargetDesign.md) | Abstract target and placement model |
| [CoreDesign.md](CoreDesign.md) | Universes, Pi, Sigma, equality, normalization |
| [CategoricalDesign.md](CategoricalDesign.md) | Structures, algebras, morphisms, evidence, laws |
| [ClassDesign.md](ClassDesign.md) | Classes, nominal subtyping, native object mapping |
| [EffectDesign.md](EffectDesign.md) | Row effects and qualified handlers |
| [PrimitiveDesign.md](PrimitiveDesign.md) | Primitive values, intrinsics, representations, bulk computation |
| [ReflectionDesign.md](ReflectionDesign.md) | Typed semantic reflection, data codes, procedural derivation, runtime metadata |
| [ConcurrencyDesign.md](ConcurrencyDesign.md) | Structured concurrency, STM, channels, and actors |
| [DiagnosticDesign.md](DiagnosticDesign.md) | Compiler diagnostics, events, source provenance, and output formats |
| [ProjectDesign.md](ProjectDesign.md) | Project discovery, manifest schema, products, dependencies, lockfiles, and project CLI |
| [CompilerArchitecture.md](CompilerArchitecture.md) | Canonical stage graph, representation contracts, dependency rules, bidirectional boundary, and architecture stop gate |
| [CodegenDesign.md](CodegenDesign.md) | Closed Stage-R, shared executable core, and backend-provider boundary |
| [ReplDesign.md](ReplDesign.md) | Canonical interactive compilation, isolated ORC execution, and shipped toolchain |
| [ImplementationPlan.md](ImplementationPlan.md) | Current status, reference targets, dependencies, milestones, acceptance tests |

## Supporting Documents

The following documents supply detailed implementation or library design. They
must use the normative surface language and terminology above:

- [SigmaDesign.md](SigmaDesign.md) and
  [SigmaCoreChanges.md](SigmaCoreChanges.md): dependent product implementation.
- [RecordDesign.md](RecordDesign.md): nominal/structural record and projection
  design within the canonical `type` syntax.
- [SurfaceLanguageCompletion.md](SurfaceLanguageCompletion.md): surface
  conformance checklist; grammar lives only in the language reference.
- [UnifiedTypeDesign.md](UnifiedTypeDesign.md): closed typed elaboration
  architecture and pass invariants.
- [SemanticFrontendImplementationPlan.md](SemanticFrontendImplementationPlan.md):
  dedicated source/CST/HIR, typed elaboration database, strict-seal,
  compiler-service, and incremental migration plan. Phase order and status
  remain owned by `ImplementationPlan.md`.
- [LosslessSyntaxContractProposal.md](LosslessSyntaxContractProposal.md):
  approved detailed syntax-stage contract refining CompilerArchitecture.
- [SourceHIRContractProposal.md](SourceHIRContractProposal.md): proposed successor
  source-HIR contract; it is not approved by the syntax-stage approval.
- [LanguageAnalysis.md](LanguageAnalysis.md): resolved design audit and remaining
  research questions.
- [InteropDesign.md](InteropDesign.md), [InteropPattern.md](InteropPattern.md), and
  [AppleInteropDesign.md](AppleInteropDesign.md): foreign-platform integration.
- [CollectionDesign.md](CollectionDesign.md): collection algebra contracts and
  validated law inventory.
- [ReflectionDesign.md](ReflectionDesign.md): the semantic descriptor model,
  scope-safe codes, computed data, derivation protocol, and layout boundary.
- [NetworkingDesign.md](NetworkingDesign.md): effectful networking library and
  target-provider contract.
- [DependencyDesign.md](DependencyDesign.md): content identity and packages.
- [ProjectDesign.md](ProjectDesign.md): the implemented lightweight project,
  product, dependency-root, and lockfile boundary.
- [SeparateCompilationDesign.md](SeparateCompilationDesign.md): typed module
  interfaces, invalidation, and target artifacts.
- [ReplDesign.md](ReplDesign.md): transactional interactive compilation,
  worker protocol, failure boundaries, and relocatable release toolchain.
- [StandardLibrary.md](StandardLibrary.md): generated library API reference; it
  describes current library declarations, not additional language syntax.
- [backends/LLVMBackendDesign.md](backends/LLVMBackendDesign.md): native-provider
  lowering, ABI, and optimization implementation.
- [backends/MemoryManagementDesign.md](backends/MemoryManagementDesign.md):
  authoritative provider-owned lifetime, ownership, reclamation, sharing, and
  future direct-memory architecture.
- [backends/LazinessAndThreadingDesign.md](backends/LazinessAndThreadingDesign.md):
  runtime mechanics for explicit laziness and shared-memory execution.

## Exploratory Design Directions

[FutureDesignDirections.md](FutureDesignDirections.md) is the repository for
cross-cutting, unapproved language and library explorations, especially ideas
that span type theory, categorical structure, proof relevance, representation,
and compiler boundaries. It is not a normative or status document and cannot
establish syntax, semantics, standard-library API, implementation priority, or
conformance expectations.

Use it for questions of the form “could tulam eventually support this?” when a
proposal is not ready for the surface-language approval gate or crosses several
focused designs. Use the nearest focused design document for implementation
alternatives inside an already approved subsystem. Once a proposal is approved,
promote its decisions into the authority chain in order: the language reference
for programmer-visible rules, the appropriate semantic/focused designs, and the
implementation plan for scheduling and acceptance. The exploratory text must
then be marked as promoted or revised so that it does not compete with the
approved contract.

## Historical and Planning Records

The following files preserve useful implementation history or product/library
brainstorming but are not language authorities:

- [backends/PhaseA1_Design.md](backends/PhaseA1_Design.md): original LLVM
  foundation plan.
- [StdlibFixesPlan.md](StdlibFixesPlan.md): historical standard-library audit.
- [MarketingPlan.md](MarketingPlan.md): outreach planning, not technical status.

Any status, syntax, or phase label in a historical record is superseded by the
authority order above.

## Terminology

- **Target** is the only language-level term for a compilation/execution
  environment. A target may be local, accelerated, managed, isolated, or remote.
- **Target profile** is the compile-time description of a target family.
- **Target handle** is a live runtime instance of a target profile.
- **Placement policy** chooses compatible target candidates and fallback order.
- **Target block** supplies implementations; it is not a conditional expression.
- **Representation** maps semantic values to target-suitable storage.
- **Transfer** moves or translates values between target handles.
- **Effect** states what a computation may do; a capability states where it can
  be implemented. These are related by evidence, not conflated.

The language has no separate `realm` concept and no GPU/CPU-specific semantic
constructs. GPU, CPU, browser, container, and service names are provider-level
examples of the general target model.

## Tuple-Lambda Core Invariant

Tulam's semantic core is built from lambdas and explicit n-ary tuples. A
**telescope** is the authoritative typed form of an n-tuple: an ordered sequence
of binders in which each field may depend on all preceding fields.

- An n-tuple is never encoded as a compiler-generated chain of binary pairs.
- Lambda parameters and application arguments remain explicit n-ary binder and
  argument telescopes; target ABI lowering must not change their semantics.
- Products, dependent Sigma values, records, constructor payloads, class fields,
  evidence packages, and target packages share the telescope machinery.
- Binary Sigma is the two-field mathematical view of a telescope, not the
  representation of larger products.
- Only explicitly nested source tuples produce nested tuple structure.
- Erasure produces one stable typed-field-to-runtime-field map. Backends may
  unbox, scalar-replace, or ABI-lower fields, but may not reconstruct semantic
  pair chains.

This invariant applies to every compiler IR and overrides historical comments
or implementations that recursively encode tuple types as `Sigma` or
row-extension chains. `LanguageReference.md` owns its programmer-visible
consequences; `LanguageDesign.md` and `CoreDesign.md` own its semantics.
