# Multi-Target Code Generation Design

## 1. Scope

This document refines the backend-neutral executable contract from closed
Stage-R through target artifacts and defines how target providers lower
canonical Tulam semantics. The complete compiler stage graph, representation
ownership, dependency rules, and architecture change control are governed by
[CompilerArchitecture.md](CompilerArchitecture.md). Target selection is
specified in [TargetDesign.md](TargetDesign.md). Core semantics are specified
in [LanguageDesign.md](LanguageDesign.md). Implementation ordering is specified
in [ImplementationPlan.md](ImplementationPlan.md).

LLVM/native is the current concrete backend and sole reference target. .NET,
JavaScript/TypeScript, and any future execution system are added as providers
after the same shared executable-core boundary; they do not introduce parallel
compiler pipelines.

## 2. The Canonical Executable Pipeline

This is the executable half of the one valid compiler architecture. It is
normative for every target and begins only after the strict `CheckedModule`
gate defined by `CompilerArchitecture.md`:

```text
CheckedModule
  -> mechanical closed Stage-R projection and verification
  -> semantic program linking and reachability
  -> typed structural specialization
  -> target-region planning and checked provider selection
  -> per-region erasure and transfer decisions
  -> artifact-local closed runtime core
  -> shared effect lowering
  -> runtime-core verification
  -> shared target-neutral runtime-core optimization
  -> runtime-core verification
  -> freeze target-provider representation and lifetime policy
  -> provider-owned typed IR where appropriate (native: NativeCore)
  -> provider-owned ownership/placement/reuse analysis and verification
  -> provider-owned low-level IR where appropriate (native: LIR)
  -> link/package/deploy artifacts
```

Semantic elaboration and strict sealing precede this pipeline. A backend never
repairs an untyped or unresolved source construct. No target may skip Stage-R,
reconstruct Stage-R or executable core from Surface/HIR, read a mutable
environment-wide core map, invoke the elaborator during lowering, or run a
private copy of shared semantic optimizations. A target may omit a
provider-owned low-level IR when its platform does not need one, but it must
consume the verified, optimized `RuntimeCoreProgram` produced by the shared
pipeline.

Checked declaration schemes quantify only registered type, row, level, and
index binders. Binding-aware closure preserves the `Row` role of named open
effect-row tails even before their surface marker is normalized. Use-site
instantiation preserves resolved global term identities inside dependent
signatures. Scheme metadata is part of module interfaces and is finalized
before Stage-R; no later pass may rediscover polymorphism by scanning
identifier spellings.

The two runtime-core verification points are intentional. The first prevents
an optimizer from hiding an illegal residual semantic node; the second proves
that optimization preserved the executable-core contract. Optimization always
receives the exact closed artifact selected by reachability, never the mutable
compiler environment or a separately reconstructed function map.

### 2.1 Enforced ownership invariants

The following are architectural invariants, not migration preferences:

1. The strict front end produces an opaque `CheckedModule`. No earlier
   representation or mutable compiler environment is an executable input.
2. Closed Stage-R is projected mechanically from `CheckedModule`, verified,
   and thereafter remains the sole target-neutral semantic program.
3. Linking, reachability, specialization, and target-region planning consume
   typed Stage-R identities and terms. They cannot reconstruct facts from
   Surface declarations, rendered names, or provider keys.
4. `RuntimeCoreProgram` is created once per requested artifact from closed,
   reachable Stage-R. It is immutable and contains its own entry points,
   signatures, origins, and generated dispatchers.
5. Every target-neutral executable-core transformation is registered and run
   by `Compiler.RuntimePipeline`. Providers receive only its verified output.
6. Provider declarations written in Tulam cross the same `CheckedModule` and
   Stage-R boundaries before target planning can select them. Provider code may
   introduce provider-owned IR and optimizations, but it may not invoke
   parsing, resolution, elaboration, Surface lowering, or semantic evidence
   lookup.
7. Interactive tools must call this exact artifact builder. An
   evaluator, REPL cache, or convenience command is never allowed to become a
   second compiler pipeline.
8. Computed `DataCode` declarations and procedural derivation traverse the
   generated-declaration scheduler and finish before
   closed Stage-R. Compile-time reflection values, derivation operations, and
   structural plan primitives are illegal in RuntimeCore.

The compiled REPL is governed by the same invariant. Its hidden expression
entries must flow through the same stage contracts and artifact builder as
batch native builds. The persistent out-of-process ORC loader consumes only
namespaced target modules and cannot inspect source, HIR, Stage-R, RuntimeCore,
or compiler state. Worker and shipped-toolchain details are defined in
[ReplDesign.md](ReplDesign.md).

Any path that violates one of these invariants is dead code or a compiler bug
and must be removed, not maintained as a compatibility path.

## 3. Authoritative IR Layers

### 3.1 Checked module boundary

`CheckedModule` is the only source-side capability accepted by executable
projection. It contains complete semantic declarations, schemes, descriptors,
identities, provenance, and required typed-analysis certificates. It contains
no recovery values, unresolved obligations, provider layout, or executable
fallback copy of Surface/HIR.

### 3.2 Elaborated IR (Stage-R)

Contains:

- checked expression/type/effect for every node;
- stable declaration, constructor, class, method, effect, and member identities;
- explicit implicit/evidence arguments;
- dependent term applications and substitutions;
- canonical n-ary parameter, argument, product, and payload telescopes;
- explicit subtype coercions;
- Sigma pack/unpack scope;
- handler/resume nodes and continuation qualifiers;
- relevance/multiplicity;
- representation/transfer boundaries requested by source;
- placement metadata and inferred requirements.

Reachable generic `ESurface` fallback is forbidden.

The checked module also carries one `SemanticTypeDescriptor` per nominal
declaration. Descriptors retain semantic IDs, universes, visibility, type
parameters, flat constructor/field telescopes, GADT results, and class method
signatures. They contain no provider layout. Public interfaces remove private
descriptors and erase opaque representation/constructor details before hashing.

Computed data and derivation consume this descriptor layer. Their output is
ordinary checked declarations/evidence represented in Stage-R; the descriptor
itself is metadata, not an executable IR alternative.

### 3.3 CLM

CLM remains a useful strict, flat tuple/constructor/function IR for evaluated code. It
must be produced after typed decisions needed for dependency, evidence, effects,
and erasure are explicit. `CLMEMPTY` represents an intentionally erased value,
not unsupported lowering.

For compiled artifacts, CLM bodies are carried in an immutable
`RuntimeCoreProgram` together with their entry points, checked runtime
signatures, and complete Stage-R origin chains. A specialized declaration
retains its source origin and appends its deterministic specialization identity;
the chain is never collapsed back to an unstructured source point. This
aggregate is the canonical executable-core
boundary. Target providers consume it without consulting Surface declarations,
or mutable compiler state. There is no environment-wide CLM program and no
Surface-to-CLM compatibility converter. Runtime CLM exists only inside the
artifact-local `RuntimeCoreProgram`; compiler-generated dispatchers are inserted
into that same artifact during planning.

CLM and every successor IR preserve semantic n-arity. A target may
scalar-replace or ABI-lower a tuple, but no generic lowering pass may turn it
into nested pairs.

Target encodings may impose a temporary finite field-count limit. Such a limit
is a target capability, not a semantic tuple bound, and must produce an explicit
diagnostic before encoding. The current LLVM object format accepts at most 255
retained fields; CLM itself has no 255-field limit.

### 3.4 LIR

The native provider first lowers RuntimeCore to typed `NativeCore`. `NativeCore`
retains provider layouts and linear ownership resources while escape, borrow,
drop, reuse, sharing, and cycle-candidate analyses run. Each transformation is
verified before the result may lower to LIR. The complete contract is in
[backends/MemoryManagementDesign.md](backends/MemoryManagementDesign.md).

LIR is the native provider's low-level control, storage, arithmetic, closure,
object, and runtime-call IR. Semantic integer widths, failure, and memory
behavior remain explicit.

Managed or source-emitting providers may lower `RuntimeCoreProgram` directly
when LIR would destroy useful high-level constructs. They may not lower Surface
or Stage-R directly and may not bypass shared verification and optimization.

## 4. Compilation Plans

The existing single-target `CompilationPlan` evolves into a graph:

```text
ProgramPlan
  canonical semantic roots
  target regions
  transfer edges
  fallback graph
  exported interfaces
  artifact/link/deployment requirements

TargetRegion
  selected target profile
  reachable specialized declarations
  selected function/instance/handler/class variants
  representation/layout decisions
  effects and target requirements
  entry/exit ABI and transfer contracts
```

The plan contains no unresolved target switch expression. Target blocks are
implementation overlays selected while creating regions.

Target-refinement declarations are compiler/provider inputs, not a second
frontend. Evidence/coherence validation happens during environment construction;
selection happens in the artifact plan; every selected executable body must
cross Stage-R and join the same `RuntimeCoreProgram` before shared optimization.
The backend emitter never consumes a target-block Surface body directly.
Provider extern-ABI signature validation is a target-planning responsibility and
its current native limitations are tracked only in `ImplementationPlan.md`.

Runtime-core construction receives one immutable selected-provider capability
set. Canonical wrappers are devirtualized from their checked Stage-R evidence
identities: delegated instance keys are parsed as identities, not treated as
new method names, and the selected target provider itself crosses Stage-R before
contributing executable code. Trace telemetry records each bounded selection
decision. Retaining evidence is an explicit observed decision, never a silent
fallback caused by losing the provider tag or duplicating an encoded key.

Stage-R evidence witnesses retain their semantic type arguments as structured
type terms. A rendered semantic type key may name a specialization or cache
entry, but it is never reparsed to recover `Maybe(Int)`, a dependent index, or
another parameterized type. Specialization substitutes those terms
structurally, then closes lexical evidence against the specialized requirement
telescope. Hidden evidence binders and witness arguments therefore remain
positionally aligned through specialization and RuntimeCore closure.

### 4.1 Frozen declarative provider plans

Backend libraries own associations; provider implementations own encodings.
For LLVM native, `lib/Backend/LLVM/Native.tl` is the declarative source of truth
for both of these choices:

- canonical Tulam type to LLVM storage descriptor, such as
  `LLVMRepresentation(Int)` selecting `LLVMI64`;
- semantic provider operation to implementation, such as `__add_i64` selecting
  `inline "add"`, or `__sqrt_f64` selecting `llvm "llvm.sqrt.f64"`.

The environment adapter validates the selected target overlay against its
canonical algebra requirements and freezes it as an immutable
`TargetProviderPlan`. The native provider receives that plan alongside the
verified optimized `RuntimeCoreProgram`; it contains no independent
Tulam-type-to-LLVM-type table and performs no semantic instance lookup. Plan
freezing is the registered `provider.freeze` pass between shared optimization
and provider-owned LIR lowering, so diagnostics and tracing apply uniformly to
future providers.

Each selected semantic type/specialization maps to one provider `LayoutRep`
inside this frozen plan. `LayoutRep` records value and result storage plus the
provider ABI facts needed by retained fields and aggregates. It is derived from
semantic identity and checked representation evidence after all compile-time
reflection has finished. Portable `TypeRep`/`DataCode` consumers cannot inspect
it.

The provider still defines the finite vocabulary and mechanics of its target.
For example, it defines how `LLVMI64` is represented by LIR/LLVM, how the
provider operation `add` is emitted, how an LLVM intrinsic declaration is
formed, and how LLVM IR is linked. This is encoding, not association: changing
which Tulam type or operation selects those entries is a backend-library change,
while implementing a new LLVM storage or instruction is provider code.

Unknown storage descriptors, unsupported operations/arity, incomplete
representation instances, and invalid extern kinds fail while the plan is
frozen. A provider must never silently recover a missing declaration using a
source-name heuristic or a second built-in operation registry.

Provider freezing validates the selected target overlay as one complete schema
before artifact reachability removes unused operations. Supporting declarations
may therefore constrain and validate a representation-polymorphic operation
family without becoming executable dependencies. Only after that validation
does the provider plan retain operations referenced by the verified optimized
artifact. A checked direct target extern lowers directly to the corresponding
provider operation; it must not be reconstructed as residual evidence dispatch.

The current native plan covers primitive value/return storage and all reachable
declared extern operations. Native mutable references and homogeneous arrays
lift the selected element value storage automatically: for example,
`LLVMRepresentation(Float32) = LLVMF32` yields `float` reference storage and a
contiguous `float` array payload, while an aggregate element uses the default
pointer representation. The native container encoding is one eight-byte length
header followed by elements at the selected storage width and alignment. It is
provider mechanics, not a second Tulam-type mapping table. Initialization is a
width-specialized contiguous fill, including the compact Boolean and Float32
cases, with one generic fallback for future unusual widths.

Native lowering computes nonescaping parameter positions over the complete
closed artifact, including recursive strongly connected call paths. A mutable
reference allocated locally and used only through those positions becomes a
typed stack slot; ordinary LLVM scalar promotion can then erase the slot. This
analysis never guesses through an unknown call, returned value, stored value,
or captured continuation. Aggregate reuse remains gated on the ownership model
because nonescape alone does not prove uniqueness.

Immutable `Array(a)` operation providers use the same representation discipline.
The canonical `Indexable(Array)` evidence is polymorphic in `a`, so it never
selects a monomorphic `Array(Int)` extern for every specialization. Artifact
planning retains the checked element type, provider freezing derives its storage
descriptor, and the frozen operation ABI carries that descriptor into indexed
load, slice, and update lowering. Literal, parameter, compact scalar, pointer,
nested-array, and closure element representations pass native acceptance.
Future bulk operations must extend this relational schema; source-name
heuristics and target-side Tulam type switches remain forbidden.

The frozen extern ABI also carries lifetime-check bits derived from
`LifetimeRep` for every parameter and result. Opaque values whose selected
lifetime is dynamic, host-managed, or foreign are retained/released through
checked operations after LIR transport; immediate and statically counted values
use their direct operations. This decision is declarative provider data, not a
String- or operation-name heuristic in LLVM lowering.

Aggregate/object layout defaults, constructor roles, unboxed Boolean
constructor identity, discovery of specialized mutable-operation roles, runtime
support ABI entries, target data layout, and toolchain selection are still
provider-owned constants. They must move into checked provider schemas as those
subsystems are generalized; until then they are explicit native limitations,
not claimed as declarative configuration.

The first plan representation wraps the compiler's checked canonical names and
structural type keys. Phase 9 region planning must carry existing Stage-R
`SemanticId` identities into provider plans directly, eliminating the remaining
text-key adapter without changing the provider boundary.

## 5. Reachability, Monomorphization, and Specialization

Reachability starts from exported/entry declarations, target runtime roots,
reflection roots, callbacks, class virtual tables, handlers, and transfer
adapters.

Monomorphization resolves structure evidence and specializes polymorphic calls
where target strategy benefits. It operates on typed obligations, not surface
name/type heuristics. Higher-order functions retain/abstract evidence correctly.

Specialization keys may include:

- semantic type/value arguments;
- dependent dimensions/shapes;
- selected evidence/instance identity;
- target profile and representation;
- effect handler strategy;
- closure environment shape;
- numerical/build-law policy.

Backends may retain generics (managed), erase them (JS), or monomorphize
(native), but observable semantics and canonical interface identity remain.

## 6. Erasure and Layout

One shared erasure pass removes compile-time-only universes, indices, proofs,
evidence, reflection codes, derivation operations, and placement values. It
emits typed-to-runtime layout maps for:

- constructor/telescope fields;
- closure captures;
- class fields/base layout;
- handler/continuation frames;
- lazy environments;
- target transfer/ABI records.

Per-target layout chooses alignment, boxing, packing, unboxing, and object ABI
from the semantic map. Construction, projection, patterns, memory management,
debug metadata, and transfer use the same result.

## 7. Dispatch

### 7.1 Functions and evidence

Resolved direct calls use stable declaration IDs. Evidence calls either inline,
specialize, pass a dictionary, or use a target dispatch table. Unresolved
implicit dispatch is a plan error.

Evidence dispatch is closed from the structured witness terms in Stage-R.
RuntimeCore may contain an explicit retained dictionary call, but it cannot
contain a pretty-printed type reconstructed as a nominal identifier or an
unresolved lexical evidence name after specialization.

### 7.2 Classes

Method calls carry static method ID and dynamic receiver. Providers map to VM
class tables, native object/vtables, CLR virtual methods, or JS classes/prototypes.
Sealed/final analysis permits devirtualization.

### 7.3 Effects

Known handlers specialize to direct code. Linear/affine resumptions can use
direct style, stack frames, or one-shot continuations. Multi-shot handlers use a
provider-supported persistent continuation strategy. Unknown handlers use typed
handler evidence/runtime ABI.

### 7.4 Targets

Target dispatch occurs at placed region boundaries and is cached by target
availability and specialization/shape key. It is not an ordinary function-body
branch and cannot be observed as a semantic target enumeration.

## 8. Primitive and Representation Lowering

Primitive operations lower by semantic intrinsic ID and selected target
representation. The compiler does not infer behavior from source names alone.

Target-qualified `repr` evidence selects physical storage. Conversion is
inserted only at explicit/required boundaries and can be fused/eliminated when
round-trip, lifetime, and effects permit.

Cross-target movement is a `Transfer` edge with effects and ownership, not a
representation conversion.

## 9. Closures

Typed closure conversion records:

- code identity/specialization;
- retained environment fields and layout;
- evidence/handler captures;
- effects and calling convention;
- sendability/target portability;
- relevance/multiplicity and ownership.

Noncapturing closures may become function pointers/static methods. Nonescaping
closures can stack allocate/inline. Escaping closures use target-native
delegates/functions/objects or native closure records.

The current native closure fallback transports each argument, result, and
capture in one machine word and restores provider-selected atomic storage at the
lifted entry. A semantic `Unit` result has no LLVM SSA value, so crossing a
closure boundary materializes its unique payload as the zero transport word.
A lambda expression is always a closure pointer even when historical CLM
annotations describe its codomain; those annotations may guide invocation but
must not coerce the closure object itself.

Portable cross-target closures require explicit portable-function evidence and
capture validation. Arbitrary closures do not move between targets.

## 10. Pattern Matching

Checked pattern trees use constructor/class identities and typed fields. A
decision-tree compiler selects tests, shares projections, and preserves source
case ordering where guards/effects require it.

Sum constructors use target tags/layout. Sealed class patterns can use target
type tests or tags. Open class families retain fallback handling.

No backend re-resolves constructors from text names.

## 11. Effects and Continuations

The target-neutral effect lowering pipeline:

1. normalize rows and resolve handlers;
2. infer/verify resumption multiplicity;
3. specialize known operations/handlers;
4. identify continuation regions;
5. choose direct style, selective CPS, segmented stack, or persistent frames;
6. lower cancellation/failure/resource cleanup edges;
7. verify target support.

Effectful optimization preserves order, handler scope, resume count,
cancellation, and failure. Pure code does not carry a universal handler stack.

For a statically known lexical handler, the compiler computes the closed
reachable effectful call graph. Acyclic helper components are hygienically
expanded into the handler and reduced through the shared pipeline; they must
not acquire a runtime selector, handler frame, or continuation closure merely
because they are effectful. Runtime worker construction is restricted to
cyclic strongly connected components. Acyclic wrappers leading to a cyclic SCC
are expanded until only the cyclic boundary remains.

For a statically known lexical handler whose handled body reaches a recursive
or mutually recursive effectful call graph, shared effect lowering emits one
handler-local recursive worker closure before the target-provider boundary.
The worker ABI is target-neutral:

```text
worker(function-selector, flat-argument-tuple, on-success, on-abort)
```

The selector identifies a member of a closed reachable cyclic SCC. The
argument payload is one canonical flat n-tuple, never a nested pair encoding.
Normal function exits invoke `on-success`; an abortive handler arm invokes
`on-abort`, bypassing every pending success continuation. Only the root success
continuation applies the handler `return` clause. The root abort continuation
does not. The handler `finally` clause encloses the worker invocation once and
therefore runs exactly once on either exit path.

The worker is a lexical RuntimeCore binding, not an environment-wide generated
function or a target-provider special case. Effect reification must preserve
such administrative bindings and their sequential scope. Nested continuations
capture the owning worker closure; only the worker's own recursive reference
uses its closure self parameter. RuntimeCore verification and backend tests
must reject any unbound generated worker reference.

## 12. Laziness

Explicit `Delay` and `Force` survive until demand/escape analysis. A backend can
eliminate a thunk only when termination, failure, sharing, and effects are
preserved. Shared thunks use the runtime state machine specified in
[backends/LazinessAndThreadingDesign.md](backends/LazinessAndThreadingDesign.md).

Managed targets may use a custom once-cell wrapper rather than platform lazy
types if platform failure/reentrancy semantics differ.

## 13. Memory Management

Memory strategy is target-specific behind provider-owned typed IR. A frozen
`LifetimeRep` selects immediate, immortal, counted, region, host-managed, or
foreign lifetime behavior independently of source types. The native counted
model uses verified ownership insertion, bounded release queues, uniqueness
reuse, selective cycle candidates, and local/shared/persistent states. Managed
providers may preserve the same semantic ownership facts while delegating
reclamation to their host.

Representative strategies include:

- native Perceus-style reference counting, uniqueness, reuse, and regions;
- managed runtime GC/handles;
- JavaScript GC;
- foreign ARC/refcount/destructors;
- target-resident buffers and transfer handles.

Ownership analysis handles normal, failure, cancellation, handler resume, lazy
capture, and target transfer paths. Backends cannot leak by design merely because
the current benchmark process exits quickly.

Memory policy is part of a target-region compilation plan, with balanced,
throughput, low-latency, and memory-tight profiles. It changes scheduling and
reclamation budgets, never source semantics. See
[backends/MemoryManagementDesign.md](backends/MemoryManagementDesign.md).

## 14. Native LLVM Provider

### 14.1 Pipeline

```text
TargetRegion
 -> select reachable closed Stage-R declarations and target overlays
 -> Stage-R to runtime core
 -> lower effects with selected native/default providers
 -> verify closed runtime core
 -> shared runtime-core optimization
 -> verify optimized runtime core
 -> freeze native layouts, lifetime policy, and memory profile
 -> native provider: runtime core to typed NativeCore
 -> ownership/escape/borrow/drop/reuse insertion and verification
 -> NativeCore to LIR
 -> registered LIR ownership transfer optimization
 -> LLVM IR emission
 -> compiler-shipped clang++/LLD/runtime link
 -> executable or emitted LLVM artifact
```

The native artifact adapter is the only native layer that may inspect the
checked compiler environment. It freezes the artifact and target capabilities;
the native provider and every later pass receive explicit immutable values.
Verified local `OpenOwned` field transfer, ownership-aware mutable-slot
transfer, owned-pointer-phi reuse, and scalar replacement are implemented as
native provider optimizations. Scalar replacement covers same-block values and
immediate aggregates crossing strictly proved branch joins, including linear
lowering trampolines; borrowed aliases, managed fields, escaping aggregates,
and arbitrary CFGs retain the conservative path. General lifetime-region
placement, unboxing, and broader closure specialization remain native work. All
such transformations stay after the shared verified-core boundary unless their
semantics require a typed Stage-R pass shared by all targets; none may bypass
NativeCore/LIR ownership verification.

### 14.2 Runtime ABI

The runtime provides allocation/RC, strings, arrays, class dispatch support,
effects/continuations, laziness, concurrency/STM, foreign boundaries, target
executor support, and diagnostics. ABI version is in artifact identity.

### 14.3 Optimization

Native optimization includes unboxing, scalar replacement, closure lifting,
decision trees, tail calls, Perceus reuse, vectorization, law-gated bulk fusion,
and target-library calls. Each optimization consumes typed semantic facts.

### 14.4 Interactive and release execution

Batch AOT and interactive ORC compilation share everything through LLVM
emission. AOT invokes the compiler-shipped Clang, LLD, and runtime bitcode.
Interactive execution writes a generation-namespaced LLVM module and sends its
path and entry symbol to the version-matched isolated worker. A worker startup
failure may use AOT as a correctness fallback; an execution failure is never
replayed because the expression may already have performed effects.

Release manifests use relocatable tool paths and carry the private dynamic
library closure. The compiler must not search the host `PATH` for backend
tools. Platform runtime libraries supplied by the operating system remain the
normal executable ABI, not a compiler build dependency.

## 15. .NET Provider

Preferred mappings:

- tulam classes -> CLR classes/structs according to class/value contract;
- methods -> static/instance/virtual methods;
- lambdas -> delegates/closure classes;
- sum types -> generated class/value/tagged layouts;
- structures -> specialized calls or dictionary/interface values;
- effects -> direct handlers, exceptions/tasks, or continuation runtime;
- generics -> retained CLR generics where expressible, specialization otherwise;
- metadata import/export -> resolver/emitted assemblies.

CLR inability to express HKT/dependent indices does not weaken internal checking;
indices erase or specialize while exported wrappers preserve validation.

## 16. JavaScript/TypeScript Provider

Preferred mappings:

- classes -> ES classes/prototypes plus `.d.ts`;
- sum/record values -> tagged/plain objects;
- lambdas -> JS functions;
- generics/dependent indices -> erased after checking, reflected in `.d.ts` where
  TypeScript can express them;
- effects -> specialized direct calls, Promise adapters, or runtime handlers;
- modules -> ESM with tree shaking/bundling;
- primitive semantics -> wrappers/runtime where JS primitives do not match.

The provider must not map full `Int` to imprecise `number` without a restricted
contract or alternate representation.

## 17. Heterogeneous/Isolated Providers

An accelerator, process, container, browser worker, or remote service provider
implements `Compiles`/`Executes`, representations, handlers, transfers, and
capabilities. It consumes target regions, not arbitrary source snippets at call
sites.

Artifact launch and completion integrate with effects/tasks. Data residence can
span regions. Fallback follows the no-duplicate-observable-effects rule.

## 18. Separate Compilation

Module interfaces contain normalized canonical declarations, effects, classes,
instances/evidence, laws/status, target requirements, and exported semantic IDs.
They exclude target artifact bodies while referencing compatible provider
overlays.

Link-time planning combines interfaces, target providers, deployment policy,
reflection roots, and entry points. Cross-module optimization is optional; type
checking does not require loading all source bodies.

## 19. Content and Artifact Identity

Canonical semantic hashes exclude soft placement preference and backend
artifacts. Artifact keys include target profile/ABI, selected variants/evidence,
representations, transfer protocols, specialization, law trust policy,
compiler/runtime versions, and deployment-sensitive dispatch.

There is no `TargetSwitch` node in canonical identity because expression-level
target switching is not a language construct.

## 20. Optimization Validation

Critical transformations support:

- typed verifier checks before/after;
- differential execution with shared optimization enabled and disabled;
- randomized/property inputs including edge values;
- target variant comparison to canonical fallback;
- law-gating negative tests;
- debug mode that disables individual passes;
- IR dumps with semantic IDs and source locations.

Optimization failure cannot silently fall back to ill-typed or opaque code.

## 21. Diagnostics

- reachable opaque elaborated/CLM node;
- unresolved evidence/call/handler/constructor;
- backend lacks a semantic primitive, class, effect, lazy, or continuation form;
- target variant/interface mismatch;
- representation/layout/ABI conflict;
- transfer route or target artifact unavailable;
- ownership path leak/double release;
- target dispatch has no safe fallback;
- emitted metadata cannot represent exported contract;
- artifact semantic/ABI/version mismatch.

## 22. Conformance Matrix

Every backend/provider reports support for:

| Area | Required observations |
|------|-----------------------|
| primitives | widths, overflow, floating behavior, strings |
| data | constructors, telescopes, GADTs after erasure |
| functions | closures, HOF, recursion, tail calls |
| evidence | structures, named instances, specialization |
| classes | identity, fields, inheritance, dispatch, coercions |
| effects | rows, deep handlers, resumption qualifiers |
| lazy | memoization, failure, black holes, sharing |
| memory | ownership, cycles policy, foreign resources |
| targets | variants, representations, transfer, fallback |
| tooling | source maps, diagnostics, artifact identity |

Provider acceptance requires strict canonical tests plus differential suites for
all claimed features. Detailed gates are in [ImplementationPlan.md](ImplementationPlan.md).
