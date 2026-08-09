# Abstract Target, Placement, and Heterogeneous Execution Design

## 1. Purpose

This document defines tulam's unified model for compilation targets, execution
targets, isolated environments, heterogeneous acceleration, runtime target
discovery, transfer, and fallback.

The model is intentionally not named after any concrete processor or platform.
A target can describe native code on the current machine, a managed runtime, a
browser, an accelerator, a container, another process, or a remote service.
Those are providers of one abstraction, not separate language features.

Surface syntax in this document is normative and is duplicated in
[LanguageReference.md](LanguageReference.md). The semantic foundation is
[LanguageDesign.md](LanguageDesign.md). Every compiled target is a provider
after the canonical verified RuntimeCore boundary defined by
[CodegenDesign.md](CodegenDesign.md). Placement and target selection never
authorize a second frontend, Surface-to-provider lowering path, mutable global
core cache, or provider-private copy of a shared optimization.

## 2. Goals

1. Ordinary calls contain no placement ceremony.
2. A library declaration can express preferred execution characteristics and
   fallback once.
3. Compilation and execution targets share one descriptor without pretending
   their internal components are identical.
4. Target support is open: packages can define profiles, capabilities,
   representations, handlers, compilers, executors, and transfers.
5. Runtime target discovery remains statically typed through Sigma packages.
6. Target-specific implementations preserve one canonical source contract.
7. Pure fallback is transparent; effectful retry follows explicit safety rules.
8. High-performance kernels can be specialized without creating a second
   surface language.
9. Target choice does not change the semantic identity of a pure function.

## 3. Terminology

### 3.1 Target

A **target** is a typed environment in which an artifact can execute. Its
profile relates:

- a compiler or artifact producer;
- an executor;
- an ABI and object model;
- supported representations;
- capabilities and effect handlers;
- isolation and trust properties;
- transport and transfer routes;
- failure and availability behavior.

### 3.2 Target profile

A **target profile** is compile-time evidence describing a target family. It is
stable enough to select implementations and build artifacts. Examples may
include a native ABI profile, a browser profile, or an accelerator ISA profile.

### 3.3 Target handle

A **target handle** is a live runtime instance of a profile: a process, device,
container, browser worker, runtime context, or remote endpoint. Handles carry
lifetime, identity, health, and connection state. They are ordinary typed
values and may be effectful to acquire or use.

### 3.4 Capability

A **capability** is a typed property relevant to placement, such as parallel
bulk execution, a vector width, shared memory, DOM access, a particular ABI, or
an effect implementation. Capabilities are open types supplied by libraries.

### 3.5 Placement policy

A **placement policy** is a pure description of target requirements,
preferences, fallback order, and optional scoring. It is not an execution
command. It is attached to declarations and interpreted by compilation,
deployment, and runtime selection.

### 3.6 Target implementation

A **target implementation** is an implementation overlay for a canonical
declaration. It can use target intrinsics, foreign APIs, representations, or
handlers, but must preserve the declaration's public semantics.

## 4. Reused Language Abstractions

The target model introduces no parallel class system or existential system.
Its library foundation uses existing concepts according to their meanings.

### 4.1 Target algebra

`Target(t)` is an algebra on a target profile type:

```tulam
algebra Target(t:Type) = {
    value profile : TargetProfile;
    value identity : TargetIdentity
};
```

The exact standard-library fields can evolve without changing the surface
placement syntax. Compiler-owned reflection can read normalized target evidence
during planning.

### 4.2 Capability relations

Capabilities are general relations, not morphisms:

```tulam
structure Supports(t:Type, capability:Type) = {};
structure Handles(t:Type, effect:Type) = {};
structure Compatible(t:Type, requirement:Type) = {};
```

An empty structure still carries typed evidence. A richer capability may expose
parameters or limits as values.

### 4.3 Compiler and executor components

Compilation and execution are close but separable. Multi-parameter structures
relate them without adding a second target hierarchy:

```tulam
structure Compiles(compiler:Type, target:Type, artifact:Type) = {
    function compile(code:TypedProgram) : Eff { build:Build } artifact
};

structure Executes(executor:Type, target:Type, artifact:Type) = {
    function launch(handle:TargetHandle(target), artifact:artifact)
        : Eff { execute:Execute } Execution
};
```

A local JIT may compile and execute in one process. A cross compiler may produce
an artifact executed elsewhere. Both still describe one target profile.

### 4.4 Representations

`repr` remains the concise compiler-recognized declaration. Semantically it
provides coherent `Representation(a,r)` evidence built on `Iso` or `Embed`.
Target blocks may qualify representation choices.

After semantic checking, each provider freezes an internal `LayoutRep` keyed by
semantic type identity and specialization. It records provider storage for
values and results plus aggregate/ABI and lifetime facts. `LayoutRep` is not `TypeRep`:
portable reflection, computed data, and derivation cannot observe it. A target
may expose an explicit expert diagnostics API for layout, but that API is
target-qualified and does not alter semantic typing.

### 4.5 Transfer bridges

Movement between handles is directional and potentially effectful:

```tulam
bridge Transfer(a:Type, from:Type, to:Type) = {
    function transfer(
        source:TargetHandle(from),
        destination:TargetHandle(to),
        value:Remote(from, a)
    ) : Eff { transfer:TransferIO } Remote(to, a)
};
```

Transfer is not globally auto-composed. A route planner selects a coherent path
using declared costs, effects, security constraints, and policy.

### 4.6 Existential discovery

Runtime discovery uses proper Sigma types:

```tulam
type SomeTarget = (t:Type) * TargetCandidate(t);

type TargetCandidate(t:Type) =
    profile:Target(t)
  * handle:TargetHandle(t)
  * capabilities:CapabilitySet(t);
```

A consumer unpacks `SomeTarget` and receives both the hidden target type and the
evidence required to use it. No special runtime-typed target escape hatch is
needed.

### 4.7 Portability

Values or closures that may cross a target boundary use ordinary algebra
evidence:

```tulam
algebra Portable(a:Type) = {};
```

`Portable(a)` means a valid transfer implementation exists for the requested
boundary; it does not imply cheap transfer or one universal wire format.
Transfer policy and representation remain separate.

## 5. Placement Policies

### 5.1 Policies are ordinary values

There is no `policy` declaration keyword. The standard library defines an
ordinary algebraic data type and constructors/combinators. A representative
shape is:

```tulam
type TargetQuery =
    Current
  + Named * name:String
  + Capability * capability:Type
  + All * queries:List(TargetQuery)
  + Any * queries:List(TargetQuery);

type TargetPolicy =
    Stay
  + Require * query:TargetQuery
  + Prefer * query:TargetQuery * fallback:TargetPolicy
  + Select * query:TargetQuery * score:TargetScore;
```

The precise standard-library constructors are API design, not keywords. Common
combinators keep source concise:

```tulam
value compute : TargetPolicy =
    prefer(capability(ParallelCompute), current);
```

This policy prefers any available target with `ParallelCompute` evidence and
falls back to the current target. It does not mention GPU or CPU.

### 5.2 Static policy, dynamic candidates

The policy expression attached with `on` must be pure and closed after module
elaboration. Its query graph is therefore available to the compiler. Candidate
handles and their availability may remain dynamic.

The compiler builds every reachable target variant permitted by the deployment
set and policy. Runtime selection chooses among the built compatible candidates;
it does not synthesize uncompiled code.

### 5.3 Policy binding and override

The effective policy is chosen in this order:

1. explicit declaration `on` clause;
2. module `default target` declaration;
3. package/deployment binding;
4. `current`.

A deployment binding may bind names, supply handles, remove unavailable
candidates, or reorder soft preferences. It cannot weaken `Require`, bypass a
capability requirement, or replace a canonical function with an incompatible
implementation.

### 5.4 Hard and soft policy

`require(query)` is hard: compilation or deployment fails when no permitted
candidate can satisfy it. `prefer(query, fallback)` is soft and follows its
fallback policy. Scoring changes choice among semantically valid candidates and
does not grant capabilities.

## 6. Normative Surface Syntax

### 6.1 Function placement clause

Named functions, actions, and methods may carry an `on` clause:

```tulam
function matrixMultiply(a:Matrix(f,m,k), b:Matrix(f,k,n))
    : Matrix(f,m,n) on compute =
    portableMatrixMultiply(a, b);
```

With constraints, the canonical clause order is:

```tulam
function name(params) : Result
    requires Constraint1, Constraint2
    on policyExpression = body;
```

`on` is contextual: it is recognized in a declaration header and need not be a
globally reserved identifier. It is not valid on an anonymous lambda or call.

The placement clause is not part of the semantic Pi type or effect result. It is
typed declaration metadata referencing an ordinary `TargetPolicy` value.

### 6.2 Module default

A module may provide one default placement policy:

```tulam
default target compute;
```

This applies to executable declarations in that module without an `on` clause.
It does not affect imported declarations. The declaration must follow imports
and precede ordinary executable declarations.

### 6.3 Ordinary call syntax

Calls never repeat default placement:

```tulam
value result = matrixMultiply(a, b);
```

There is no core `execute`, `runOn`, `runAt`, `@device`, or call-site `on`
syntax. Advanced explicit scheduling is an ordinary effectful library API and
must use typed target handles.

### 6.4 Target implementation blocks

Existing target blocks remain the implementation-overlay construct:

```tulam
target FastAccelerator {
    function matrixMultiply(a, b) = intrinsic;

    repr Matrix(f,m,n) as DeviceMatrix(f,m,n) where {
        function toRepr(x) = intrinsic;
        function fromRepr(x) = intrinsic
    };

    handler DeviceClock : Clock = {
        function clockNanos() = intrinsic
    };
};
```

The target reference identifies a profile or profile family supplied by a
package/build environment. Target references may be qualified names. They are
not restricted to a closed compiler enumeration.

### 6.5 Allowed target declarations

| Declaration | Meaning inside a target block |
|-------------|--------------------------------|
| `function` / `action` / method | optimized variant of a canonical declaration |
| `instance` | target implementation of canonical structure evidence |
| `handler` | target implementation of a canonical effect |
| `repr` | target-qualified representation evidence |
| `extern function` | foreign symbol or inline target operation |
| class/foreign metadata | target object/ABI mapping of a canonical class |
| `private` helper | non-exported support used only by the target overlay |

Public types, structures, algebras, effects, and classes are declared outside
target blocks. A target block cannot introduce an API visible only on one
target. Platform-only APIs are exposed through separately imported modules with
explicit capability/effect requirements.

### 6.6 Refinement checks

A target variant must refer to an existing canonical declaration. Omitted
annotations are inherited from that declaration. The compiler verifies:

1. identical elaborated Pi/Sigma contract;
2. no broader effect row;
3. compatible resumption behavior;
4. satisfied structure and capability requirements;
5. coherent representation boundaries;
6. class override and ABI compatibility;
7. applicable law status for optimizations;
8. no target-only value escaping through a portable type.

The variant body may be `intrinsic`, `extern`, or tulam source. It is not a
second overload visible to normal name resolution.

### 6.7 Target imports

Target-qualified imports remain valid for foreign metadata and provider code:

```tulam
import System.Numerics target dotnet;
```

Such an import contributes only to the named target overlay. A portable module
must not obtain an unguarded dependency on imported target-only types.

### 6.8 Removed construct

Expression-level target switching is not part of the language:

```text
target | js -> expr1 | dotnet -> expr2    // invalid
```

Target-specific behavior belongs in target variants, instances, handlers,
representations, or separate capability-constrained modules. This preserves one
canonical expression and enables independent backend checking.

## 7. Requirement Inference

For each canonical declaration, typed elaboration derives a target requirement
set from:

- primitive and intrinsic operations;
- effect row labels;
- class/object ABI operations;
- representation constraints;
- transfer boundaries;
- allocation, recursion, exception, and continuation requirements;
- explicit structure constraints;
- target-sensitive vector/shape operations;
- closure capture and portability constraints.

Requirements are typed propositions, not strings. Examples such as
`Supports(t,ParallelCompute)` and `Handles(t,Console)` are solved against target
evidence. A provider can introduce a new capability without editing the parser.

Requirements propagate through reachable calls unless a boundary supplies a
different variant or handler. Diagnostics explain the path from placement
declaration to the unsatisfied operation.

## 8. Compilation and Selection Pipeline

### 8.1 Semantic compilation

The front end performs parsing, elaboration, type checking, law checking,
effect inference, and canonical optimization once, independently of target
availability.

### 8.2 Target planning

For every placed reachable declaration, the planner:

1. reads the effective policy;
2. computes typed requirements from the canonical IR;
3. enumerates permitted target profiles from the build/deployment set;
4. rejects profiles without required evidence;
5. selects target variants, handlers, and representations;
6. freezes `LayoutRep` entries and validates every reachable operation ABI;
7. plans transfers between adjacent target regions;
8. estimates cost using provider models and available shape information;
9. forms independently compilable regions;
10. emits artifact requests and runtime dispatch metadata;
11. verifies that every hard policy has at least one valid realization.

### 8.3 Artifact production

The backend-neutral `CompilationPlan` grows from one target name into a graph of
target regions. Each region records canonical semantic IDs, selected evidence,
representations, transfer edges, entry/exit effects, and fallback points.

Concrete compiler providers lower regions into artifacts. A profile may use
ahead-of-time compilation, JIT compilation, source translation, bytecode,
foreign calls, or remote deployment.

### 8.4 Runtime selection

At startup or first use, dispatch:

1. discovers handles allowed by deployment;
2. checks health, version, capability, and artifact compatibility;
3. evaluates policy preference and score;
4. selects and caches a candidate by function specialization and shape;
5. establishes required resources and transfers;
6. launches the artifact;
7. reports target failure through the declared effect model.

Selection can be re-evaluated after invalidation, but stable inputs should not
pay repeated discovery cost.

## 9. Fallback and Failure

### 9.1 Before start

Fallback is transparent while no candidate has begun observable execution. This
includes unavailable targets, rejected capabilities, artifact load failure, and
resource reservation failure.

### 9.2 After start

Once observable effects may have occurred, automatic retry is allowed only when
one of these is established:

- the region is pure;
- operations are idempotent under a declared key;
- execution is enclosed by a transaction that aborts cleanly;
- a handler explicitly authorizes recovery/retry;
- the provider proves no effect became externally visible.

Otherwise failure is returned through the region's failure/effect contract.
The runtime never silently runs the same effectful operation twice.

### 9.3 Cancellation

Fallback and cancellation are different. Cancellation propagates according to
structured concurrency scopes. A policy can choose another candidate only
after the first execution has reached a safe terminal or detached state.

## 10. Representations, Residence, and Transfer

### 10.1 Residence

`Remote(t,a)` denotes an `a` resident behind a target handle of profile `t`.
It is an ordinary indexed library type. A local pointer, device buffer, shared
segment, object reference, and remote object ID can all implement it.

### 10.2 Automatic residence planning

Ordinary pure code normally manipulates semantic `a` values. During target
planning the compiler may keep intermediate values resident across adjacent
regions, eliminate round trips, and select a target representation. Residence
does not surface unless a library API deliberately exposes a handle or remote
value.

### 10.3 Transfer derivation

Structural transfer may be derived for products and sums when every retained
field is transferable and the destination representation is coherent. Derived
transfer is not automatically cheap or failure-free; its cost/effects are
recorded.

Functions are transferable only through an explicit portable-closure type whose
capture set is checked. An arbitrary closure is not portable.

### 10.4 Zero-copy paths

A `Transfer` instance may prove that two handles share compatible storage. The
planner can then use a zero-copy view with lifetime and mutability evidence.
Zero-copy is never inferred from matching type names alone.

## 11. Effects and Handlers

Placement requires each target region to handle its inferred effect row or to
forward operations through a declared transfer/handler boundary. `Handles(t,e)`
is evidence of implementation, not permission to erase `e` from source types.

Target handlers are specialized like target algebra instances. Known one-shot
handlers can become direct calls. Multi-shot handlers require a continuation
representation supported by the target profile.

The elaborated handler contract is target-neutral and includes stable effect,
row-label, and operation identities; continuation multiplicity; normal-return
transformation; residual effects; and deep finalization. Native, C#, JavaScript,
GPU, remote, and future providers may realize that contract with different
mechanisms, including direct calls, native exceptions, tasks/promises, selective
CPS, or runtime frames. Provider mechanics cannot alter observable handler
scope, resumption count, abort behavior, or cleanup.

Recoverable target failure participates in ordinary Tulam unwinding and must
run deep finalizers before propagation. Catastrophic failure that destroys the
runtime or container is not reported as successful finalization; providers must
not claim a guarantee they cannot observe.

A target without `FileIO` may still participate in a pure compute subgraph of a
larger file-processing action. Graph partitioning keeps file effects on a
compatible target and transfers only the required data.

## 12. Classes and Foreign Objects

The canonical class declaration owns nominal identity, subtype relationships,
fields, methods, and effects. A target profile owns its object ABI.

Target mapping follows this order:

1. automatic native class emission where supported;
2. target-qualified class/extern metadata for an existing foreign class;
3. target-qualified `repr` where a wrapper or alternate layout is required;
4. portable tagged-object lowering when the target has no native class model.

Object references may remain resident. Crossing to another target requires
`Transfer` evidence and may produce a proxy rather than copying identity.
Proxy semantics must be explicit in the selected transfer instance.

## 13. High-Performance Computation

### 13.1 Abstract requirements

Numerical libraries express algebraic and shape constraints in their semantic
types and choose abstract policy values such as `compute`, `latencySensitive`,
or `throughput`. They do not mention processor brands in public APIs.

Concrete providers declare capabilities such as:

- scalar and vector element representations;
- parallel bulk maps and reductions;
- shared/local memory limits;
- supported recursion, allocation, effects, and continuations;
- matrix/tensor kernel libraries;
- shape and alignment constraints.

### 13.2 Variant hierarchy

For a placed operation the planner may choose, in order:

1. a target-specific named variant;
2. specialized algebra/handler instances;
3. generated vector/parallel lowering of the canonical body;
4. the canonical portable body on a compatible general target.

The hierarchy provides both excellent library implementations and a reliable
fallback without making every programmer understand placement.

### 13.3 Laws and reassociation

Parallel reduction, fusion, and reassociation require valid law evidence. Exact
laws cannot be assumed for floating point arithmetic. Providers may offer
explicit relaxed algebras or build policies with documented numerical error
bounds. Placement alone never licenses semantic relaxation.

The currently standardized build policy is
`--fp-contract=off|fast`. `off` is the default and requires distinct multiply
and add operations. `fast` grants only permission for implicit fused
multiply-add contraction; it does not grant reassociation or any broader
fast-math contract. A compilation provider maps the policy to its own backend
controls. An execution target selected later must use an artifact variant with
a compatible policy. Because `fast` is permissive, a provider may retain
separate operations; because `off` is a guarantee, an incapable provider is
rejected during target planning.

Primitive `Float32` and `Float64` division is likewise a canonical operation
contract, not a placement choice. Every conforming provider preserves the
observable result of one IEEE division. It may implement that operation with a
native divide, a refined reciprocal sequence, a runtime call, or software, but
it may not expose the extra rounding, overflow, or underflow of the generic
`x * recip(y)` fallback. The floating contraction policy does not relax this
requirement.

Pure intrinsic values use the same provider-selection contract as intrinsic
functions. Their semantic identity includes the declaration/member identity
and instantiated type. A target may supply a literal, generated constant,
foreign symbol, or conforming intrinsic implementation. If no selected target
provider can supply a reachable intrinsic value, artifact planning fails; the
compiler must not invent a zero value, leave an unresolved symbol, or defer the
failure to process startup.

### 13.4 Shape specialization

Dependent dimensions carried by Pi/Sigma types are available to specialization.
Static shapes can select precompiled kernels; dynamic shapes can key cached
dispatch. Shape values remain semantic terms and are not replaced by untyped
compiler annotations.

## 14. Isolated and Remote Targets

Containers, sandboxes, browser workers, processes, and services are target
handles with additional isolation, trust, transport, and lifetime evidence.
No separate container execution syntax is needed.

A remote target normally requires:

- authenticated handle acquisition;
- artifact compatibility or deployment;
- portable inputs/outputs or proxy types;
- transfer and failure effects;
- cancellation and timeout handlers;
- versioned canonical declaration identities.

Security policy restricts which profiles, compilers, artifacts, transfers, and
effects a deployment may use. Source placement preference cannot override it.

## 15. Composition and Graph Planning

Placement is attached to named declarations, but optimization can form larger
regions. The planner may fuse adjacent declarations when:

- their effective policies admit a common target;
- representations are compatible;
- effects and handler scopes permit movement;
- target variants preserve contracts;
- code size and transfer cost justify fusion.

It may split a declaration when a typed subgraph has an independently legal
target implementation and splitting preserves effects, exceptions, laziness,
resource scopes, and object identity.

Categorical `Arrow` and `Category` abstractions remain useful library vocabulary
for explicit pipelines. They are not the mandatory representation of every
placed call and do not replace ordinary functions.

## 16. Artifact Identity and Caching

The canonical function hash excludes soft placement preference. A target
artifact key includes:

```text
semantic declaration/interface IDs
+ selected target profile and ABI
+ selected variants, handlers, and representations
+ specialization and shape key
+ transfer protocol versions
+ trusted-law/build policy
+ compiler and runtime versions
```

Runtime dispatch tables additionally include deployment bindings and compatible
handle constraints. This separation permits reproducible builds and dynamic
availability without changing source identity.

## 17. Diagnostics

Placement diagnostics must explain decisions in programmer terms. A failed plan
reports:

- the declaration and effective policy;
- inferred requirements and where they originated;
- candidates considered;
- missing evidence or incompatible representation/effect;
- available fallback paths;
- whether failure occurred at compile, deployment, discovery, or execution.

An optional explanation mode reports why one valid candidate was preferred and
estimates transfer/launch costs. Ordinary builds remain quiet.

## 18. Surface Examples

### 18.1 Library-defined optional acceleration

```tulam
value bulkCompute : TargetPolicy =
    prefer(capability(ParallelBulk), current);

function sumOfSquares(xs:c(a)) : a
    requires Field(a), Bulk(c)
    on bulkCompute =
    fold((+), zero, fmap(fn(x) = x * x, xs));
```

The caller writes only:

```tulam
value total = sumOfSquares(samples);
```

### 18.2 Hard capability requirement

```tulam
value browserOnly : TargetPolicy = require(capability(DOM));

action mount(view:View) : Eff { dom:DOM } Unit on browserOnly = {
    attach(documentBody(), view)
};
```

### 18.3 Module-wide preference

```tulam
module Math.Tensor;

default target bulkCompute;

function add(a:Tensor(f,s), b:Tensor(f,s)) : Tensor(f,s) = ...;
function multiply(a:Tensor(f,m,k), b:Tensor(f,k,n)) : Tensor(f,m,n) = ...;
```

### 18.4 Target provider

```tulam
module Backend.Accelerator.Fast;

instance Target(FastAccelerator) = { ... };
instance Supports(FastAccelerator, ParallelBulk) = {};
instance Handles(FastAccelerator, Clock) = {};

target FastAccelerator {
    function sumOfSquares(xs) = intrinsic;
    function multiply(a, b) = intrinsic;
    handler FastClock : Clock = { function clockNanos() = intrinsic };
};
```

The public math module does not import this provider directly. Deployment makes
it available, and policy discovers it through evidence.

## 19. Rejected Surface Designs

The following are intentionally not part of tulam:

```text
execute Accelerated { expression }
runOn [GPU] expression
runAt handle expression
@device(gpu)
@device(cpu)
target | js -> expression | dotnet -> expression
marshal(value)
portable(function)
```

Their useful semantics are covered by declaration placement, ordinary policy
values, target blocks, `Portable` evidence, `Transfer` bridges, representations,
and effectful expert APIs. Removing these keywords keeps the common language
small and prevents implementation choices from leaking into every caller.

## 20. Compiler Data Model

The implementation should converge on these conceptual records:

```text
TargetProfile
  profileId, compilerEvidence, executorEvidence, abi,
  capabilities, handlers, representations, objectModel,
  isolation, transferProtocols, failureModel

PlacementMetadata
  policyExpr, source, inferredRequirements

TargetVariant
  canonicalId, profilePattern, elaboratedBody,
  requiredEvidence, effectContract, reprContract

LayoutRep
  semanticTypeId, specialization, valueStorage, resultStorage,
  retainedFieldMap, alignment, aggregateABI, lifetimeRep

TargetRegion
  canonicalNodes, profile, selectedVariants,
  entryReprs, exitReprs, effects, transfers, fallbacks

TargetDispatch
  specializationKey, candidateArtifacts,
  runtimeQueries, cachePolicy, safeFallbackPoints
```

These belong after semantic elaboration. Surface AST nodes should carry parsed
metadata, while the elaborated IR carries resolved evidence and requirements.

### 20.1 Memory and lifetime policy

Each target region freezes a memory profile together with its layouts. The
profile may favor balanced behavior, throughput, low latency, or a tight memory
bound. It controls reclamation budgets, queue draining, cycle work, allocator
caches, and publication strategy; it cannot change observable language
semantics. Different layouts in one region may use immediate, immortal,
counted, region, host-managed, or foreign lifetimes.

Future direct-memory operations remain target-qualified library capabilities.
They compose existing representations, algebras/morphisms, effects,
Sigma/telescope shape evidence, and region ownership instead of defining a
second low-level language. No direct-memory surface spelling is selected here.
The provider contract is specified in
[backends/MemoryManagementDesign.md](backends/MemoryManagementDesign.md).

## 21. Conformance Requirements

A target provider is conforming only if:

1. its profile and capability evidence typecheck strictly;
2. every selected variant refines a canonical declaration;
3. effect handlers obey operation, resumption, return-transformation, residual
   effect, and deep-finalization contracts;
4. representations satisfy their declared direction and validity domain;
5. transfer instances preserve semantic values or state documented proxy
   semantics;
6. fallback does not duplicate observable effects without authorization;
7. target object mapping preserves nominal identity and dispatch;
8. generated artifacts report compatible semantic and ABI identities;
9. unsupported operations fail planning instead of silently changing meaning;
10. backend tests compare canonical and target behavior where observation is
    possible.

Implementation order and acceptance suites are specified only in
[ImplementationPlan.md](ImplementationPlan.md).
