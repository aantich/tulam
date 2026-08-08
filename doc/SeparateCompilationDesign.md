# Separate Compilation and Typed Module Interfaces

## 1. Scope

This document refines Phase 14 of [ImplementationPlan.md](ImplementationPlan.md).
It defines module interfaces, invalidation, target artifacts, and linking. It
does not define source syntax or a competing project schedule.

Separate compilation starts from the closed typed elaboration contract in
[UnifiedTypeDesign.md](UnifiedTypeDesign.md) and the semantic/artifact identity
split in [DependencyDesign.md](DependencyDesign.md).

## 2. Goals

1. Check a downstream module without loading or rechecking dependency bodies.
2. Recompile only when an observable semantic dependency changes.
3. Build target artifacts independently from target-neutral interfaces.
4. Support transparent dependent reduction without exposing opaque bodies.
5. Preserve evidence, effects, classes, repr, laws, and target requirements.
6. Permit deterministic parallel builds.
7. Use the same artifacts in batch compilation, the future interactive shell, editors, and
   remote/container target compilation.

## 3. Non-Goals

- Serializing the entire mutable compiler `Environment` as a public ABI.
- Treating source timestamps as semantic identity.
- Hiding target ABI changes behind an unchanged artifact key.
- Allowing warning-invalid declarations into an interface.
- Making private implementation details visible solely for optimizer convenience.

## 4. Artifact Layers

Each module may produce four logically distinct artifacts.

### 4.1 Typed interface (`.tli`)

The public target-neutral contract needed by importers:

```haskell
data TypedInterface = TypedInterface
  { tiFormatVersion      :: FormatVersion
  , tiCompilerSemantics  :: SemanticsVersion
  , tiModuleId           :: ModuleId
  , tiSemanticHash       :: SemanticHash
  , tiImports            :: [InterfaceDependency]
  , tiDeclarations       :: [ExportedDecl]
  , tiSemanticTypes      :: [SemanticTypeDescriptor]
  , tiInstances          :: [ExportedInstance]
  , tiClasses            :: [ExportedClass]
  , tiEffects            :: [ExportedEffect]
  , tiRepresentations    :: [ExportedRepr]
  , tiLaws               :: [ExportedLaw]
  , tiTargetRequirements :: [TargetRequirementSummary]
  , tiSourceMapIndex     :: SourceMapIndex
  }
```

An exported declaration contains its stable semantic ID, normalized type,
binder metadata, visibility, effect row, required evidence, opacity/transparency,
and canonical documentation. It does not contain target-selected layout or code.

`tiSemanticTypes` is the target-neutral descriptor set used by downstream type
checking, typed reflection, computed data, and derivation. Public transparent
data retains parameter/constructor/field codes. Private descriptors are absent;
public opaque descriptors retain nominal identity but remove constructors,
methods, and local representation code. No descriptor contains `LayoutRep`.

### 4.2 Typed implementation (`.tlir` or content-store object)

The closed Stage-R bodies for the module. This artifact supports optimization,
cross-module specialization, interpretation, and generation of new targets. It
contains private declarations but is keyed separately from the public interface.

Opaque definitions may be present for code generation while being unavailable
to downstream definitional equality.

### 4.3 Target plan fragment (`.tlp`)

A checked fragment of `CompilationPlan` for a specific deployment configuration:
selected target variants, handlers, evidence, repr, region boundaries, transfers,
fallbacks, and ABI requirements. It references canonical semantic IDs.

### 4.4 Target artifact (`.tlb`, object, assembly, bundle, or provider format)

Executable code/data for a target profile and ABI. LLVM object files, managed
assemblies, script modules, accelerator kernels, and container payloads are
peers at this layer.

## 5. Identity and Hashing

### 5.1 Semantic interface hash

The semantic hash includes all observable public contracts:

```text
module identity
+ exported stable IDs and normalized types
+ exported semantic type descriptors after visibility/opacity filtering
+ binder explicitness/relevance/multiplicity
+ class inheritance, slots, visibility, and method contracts
+ structure/evidence declarations and coherence-relevant instance headers
+ effect operations and resumption requirements
+ repr contracts and invariants
+ law propositions and trust status
+ transparent bodies needed by definitional equality
+ imported semantic hashes actually referenced by the interface
+ language-semantics version
```

Formatting, private body changes, target selection, debug level, and optimization
flags do not change this hash unless they alter a public semantic contract.

### 5.2 Implementation hash

The implementation hash adds private and exported Stage-R bodies, source-origin
data relevant to diagnostics, and compiler transformation versions.

### 5.3 Target artifact hash

The target artifact hash adds:

```text
implementation hash
+ target profile and provider implementation
+ selected variants/evidence/handlers/repr
+ ABI, runtime, foreign metadata, and toolchain identity
+ deployment/fallback policy that changes emitted code
+ optimization and instrumentation configuration
```

One semantic module can therefore have many target artifacts without pretending
to be many different APIs.

## 6. Exported Contracts

### 6.1 Pi, Sigma, and universes

Interfaces serialize normalized typed terms with stable binder IDs remapped to a
canonical interface-local numbering. They retain binder explicitness, relevance,
and multiplicity. Existential/Sigma abstraction exposes only the witness scope
promised by the public type. Universe levels and unsolved generalized level
parameters remain explicit.

### 6.2 Structures and evidence

An exported structure records member contracts, parent evidence, laws, and
associated default bodies only where publicly usable. Exported instance headers
contain enough information for coherent candidate selection. Private instances
cannot affect downstream implicit resolution.

Selected evidence inside a compiled body is referenced by `InstanceId`; importers
never reconstruct that choice from source names.

### 6.3 Classes

The interface contains nominal `ClassId`, type parameters, inheritance,
abstract/sealed/final state, public fields, method contracts, virtual slot IDs,
and implemented structure contracts. Physical object layout and foreign ABI are
target artifacts unless a public repr contract explicitly exposes them.

Sealed exhaustiveness includes the closed subclass set and changes the semantic
hash when that set changes.

### 6.4 Effects

Effect interfaces include operation IDs, Pi types, effect-row behavior, and
resumption requirements. A default handler is deployment metadata and does not
erase the effect from a public function type.

### 6.5 Representations

Public repr entries contain semantic/repr type IDs, direction, Iso/Embed evidence
identity, invariants, and eligibility constraints. Actual target layout belongs
to target metadata. Changing a default target representation invalidates target
artifacts, but not the semantic interface unless the public ABI exposes it.

### 6.6 Laws

Law propositions and status are exported independently. Raising or lowering law
trust may leave ordinary callers type-compatible but must invalidate artifacts
whose optimizations relied on that law.

### 6.7 Target requirements

Interfaces summarize requirements inferred from exported declarations without
choosing a concrete profile: capabilities, effects that must be handled,
portability/transfer requirements, and foreign metadata families. Declaration
placement policy is preserved in normalized form when it affects callers or
artifact planning.

## 7. Transparency and Dependent Reduction

Dependent checking sometimes needs a body to normalize a type. Each declaration
therefore has one of these interface transparency modes:

- **opaque**: only its type is available downstream;
- **reducible**: a canonical typed body is included for definitional equality;
- **inlineable**: body is available for optimization but reduction remains under
  configured transparency rules;
- **intrinsic**: semantics is identified by a versioned intrinsic contract rather
  than arbitrary backend code.

Changing a reducible body changes the semantic hash even if the printed type is
unchanged. Changing only an opaque implementation changes implementation and
target hashes but not the interface hash.

## 8. Module Compilation Lifecycle

```text
read source
  -> parse module/import graph
  -> load dependency .tli artifacts
  -> resolve names to stable imported IDs
  -> run strict checks and closed typed elaboration
  -> finalize public interface
  -> hash and store .tli
  -> store closed Stage-R implementation
  -> plan requested targets
  -> compile target artifacts
  -> link/package deployment
```

No interface is written when strict checking or elaboration invariants fail.
Atomic temp-file/rename or content-store insertion prevents partial artifacts.

## 9. Dependency Tracking and Invalidation

Dependencies are tracked at declaration granularity when practical:

```haskell
data DependencyUse
  = TypeUse DeclId SemanticHash
  | ReductionUse DeclId BodyHash
  | EvidenceUse InstanceId SemanticHash
  | LawUse LawId LawStatusHash
  | TargetUse TargetImplId ArtifactInputHash
  | ForeignUse ForeignSymbolId MetadataHash
```

An imported module interface change invalidates a dependent only when a recorded
use changed. A conservative module-level invalidation is acceptable initially,
but artifact formats reserve declaration-level edges.

Examples:

- private helper body change: rebuild owner target artifacts only;
- opaque exported body change: rebuild users only if inlined/specialized;
- public Pi type change: recheck all type users;
- new ambiguous instance: invalidate coherence searches in affected scope;
- law status change: rebuild optimizations that used the law;
- foreign SDK metadata change: rebuild affected target artifacts;
- target policy change: replan affected deployment, not unrelated semantics.

## 10. Parallel and Incremental Builds

The module import graph is a DAG after cycle validation. Modules whose dependency
interfaces are available can be checked in parallel because elaboration uses an
immutable `CompileEnv` snapshot, not shared mutation of global compiler
state.

Within a module, target artifacts may compile in parallel after one canonical
Stage-R implementation is finalized. Provider toolchains run in isolated output
directories and publish immutable content-addressed results.

Deterministic output requires:

- stable ordering of declarations, candidates, and diagnostics;
- canonical serialization independent of hash-map iteration;
- explicit compiler/toolchain/provider versions;
- no source absolute paths in semantic hashes;
- deterministic generated IDs and random seeds.

## 11. Linking

The linker resolves stable semantic IDs to selected artifact symbols. It checks:

1. exact interface semantic hashes;
2. target profile and ABI compatibility;
3. runtime version and memory/exception conventions;
4. class slot/layout metadata;
5. effect handler and resumption support;
6. repr and transfer compatibility;
7. foreign symbol/provider metadata versions;
8. fallback graph completeness.

Cross-target deployments link a graph of artifacts plus transfer protocols, not
one flat binary. The deployment manifest records region placement, allowed
profiles, artifact hashes, security policy, and fallback boundaries.

## 12. Interactive Shell and Editor Integration

The future interactive shell maintains an immutable chain of typed
interface/implementation deltas and invokes the same artifact builder as batch
compilation; it has no evaluator-specific compiler path.
Redefinition creates new semantic IDs for changed declarations; older compiled
closures retain references to their original IDs until unreachable.

Editor queries use partially elaborated in-memory modules plus dependency
interfaces. They may report recovery types, but only strict finalized Stage-R is
written to artifacts.

Useful inspection commands should expose:

- why an interface or target artifact was invalidated;
- declaration-level dependencies;
- semantic versus implementation versus artifact hashes;
- selected evidence and laws;
- available target variants and rejected target candidates.

## 13. Artifact Evolution and Security

Every artifact begins with a format version, semantic-version ID, compiler build
ID, checksum, and declared resource bounds. Decoders reject unknown mandatory
fields, malformed binder scopes, duplicate IDs, unresolved references, and
oversized allocations.

Typed artifacts from untrusted stores are verified before use. Native/managed
artifacts additionally require configured signatures or local rebuild policy.
Target compilers and foreign metadata providers are part of the trusted build
boundary and are named in artifact provenance.

## 14. Migration from the Current Compiler

The existing module cache and `Environment` serialization are useful bootstrap
mechanisms but are not the stable format. Migration proceeds through the project
phases in `ImplementationPlan.md`:

1. close Stage-R and introduce stable IDs;
2. create a versioned `TypedInterface` alongside current cache entries;
3. make import checking consume `TypedInterface` instead of merged mutable
   environments;
4. store closed typed implementations separately;
5. route every target provider through target artifact keys;
6. remove legacy whole-Environment public cache serialization;
7. add declaration-level invalidation and parallel builds.

## 15. Conformance Tests

- clean and incremental builds produce equivalent interfaces/artifacts;
- private changes do not invalidate unrelated downstream semantics;
- transparent body changes invalidate dependent reduction users;
- opaque body changes preserve interface identity;
- ambiguous imported evidence is rejected deterministically;
- sealed subclass changes invalidate coverage users;
- law-status changes invalidate dependent optimizations;
- target ABI/provider changes rebuild only affected artifacts;
- corrupted or malicious artifacts fail closed;
- LLVM native behavior is identical before and after cache reuse;
- concurrent builds produce byte-identical canonical artifacts.
