# Multi-Target Code Generation Design

## 1. Scope

This document defines the backend-neutral compilation contract and how target
providers lower canonical tulam semantics. Target selection is specified in
[TargetDesign.md](TargetDesign.md). Core semantics are specified in
[LanguageDesign.md](LanguageDesign.md). Implementation ordering is specified in
[ImplementationPlan.md](ImplementationPlan.md).

The current concrete backends are the bytecode VM and LLVM/native pipeline.
.NET and JavaScript/TypeScript are target providers to be added without changing
the source language.

## 2. Compiler Pipeline

```text
Source
  -> parse and source desugaring
  -> name/module/interface resolution
  -> positivity, required termination, and coverage checks
  -> bidirectional type/effect/elaboration
  -> explicit evidence, coercions, handlers, Pi/telescope terms (Stage-R)
  -> target-neutral optimization
  -> reachability and specialization
  -> placement/target graph planning
  -> per-region representation, erasure, and layout
  -> backend-neutral LIR where appropriate
  -> target provider lowering
  -> link/package/deploy artifacts
```

Semantic elaboration precedes target planning. A backend never repairs an
untyped or unresolved source construct.

## 3. Authoritative IR Layers

### 3.1 Surface AST

Preserves user syntax, declarations, source spans, unresolved implicit
obligations, and parsed placement metadata. It is not consumed directly by a
backend.

### 3.2 Elaborated IR (Stage-R successor)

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

### 3.3 CLM

CLM remains a useful strict, flat tuple/constructor/function IR for evaluated code. It
must be produced after typed decisions needed for dependency, evidence, effects,
and erasure are explicit. `CLMEMPTY` represents an intentionally erased value,
not unsupported lowering.

CLM and every successor IR preserve semantic n-arity. A target may
scalar-replace or ABI-lower a tuple, but no generic lowering pass may turn it
into nested pairs.

Target encodings may impose a temporary finite field-count limit. Such a limit
is a target capability, not a semantic tuple bound, and must produce an explicit
diagnostic before encoding. The current bytecode and LLVM object formats accept
at most 255 retained fields; CLM itself has no 255-field limit.

### 3.4 LIR

LIR represents target-neutral low-level control, storage, arithmetic, closures,
objects, effects/continuations, lazy operations, and runtime calls. Semantic
integer widths, failure, and memory behavior remain explicit.

Source/managed backends may lower elaborated/CLM directly when LIR would destroy
useful high-level constructs, but they obey the same backend contract.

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
evidence, and placement values. It emits typed-to-runtime layout maps for:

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

## 12. Laziness

Explicit `Delay` and `Force` survive until demand/escape analysis. A backend can
eliminate a thunk only when termination, failure, sharing, and effects are
preserved. Shared thunks use the runtime state machine specified in
[backends/LazinessAndThreadingDesign.md](backends/LazinessAndThreadingDesign.md).

Managed targets may use a custom once-cell wrapper rather than platform lazy
types if platform failure/reentrancy semantics differ.

## 13. Memory Management

Memory strategy is target-specific behind ownership-aware IR:

- bytecode VM tagged values and managed heap;
- native Perceus-style reference counting, uniqueness, reuse, and regions;
- managed runtime GC/handles;
- JavaScript GC;
- foreign ARC/refcount/destructors;
- target-resident buffers and transfer handles.

Ownership analysis handles normal, failure, cancellation, handler resume, lazy
capture, and target transfer paths. Backends cannot leak by design merely because
the current benchmark process exits quickly.

## 14. Native LLVM Provider

### 14.1 Pipeline

```text
TargetRegion
 -> CLM/typed lowering
 -> closure conversion and specialization
 -> ownership/reuse analysis
 -> LIR
 -> LLVM IR
 -> runtime/linker
 -> executable/library/object artifact
```

### 14.2 Runtime ABI

The runtime provides allocation/RC, strings, arrays, class dispatch support,
effects/continuations, laziness, concurrency/STM, foreign boundaries, target
executor support, and diagnostics. ABI version is in artifact identity.

### 14.3 Optimization

Native optimization includes unboxing, scalar replacement, closure lifting,
decision trees, tail calls, Perceus reuse, vectorization, law-gated bulk fusion,
and target-library calls. Each optimization consumes typed semantic facts.

## 15. Bytecode VM Provider

The VM is both an execution backend and semantic reference for target-neutral
runtime behavior. It provides:

- register bytecode and verified module format;
- tagged values/objects/closures;
- tail calls and pattern branches;
- class dispatch;
- effect/handler and lazy semantics;
- deterministic concurrency mode;
- source maps, stack traces, and disassembly.

NaN boxing or other value-layout optimization must preserve all semantic values,
including object/target handles and future continuations.

## 16. .NET Provider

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

## 17. JavaScript/TypeScript Provider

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

## 18. Heterogeneous/Isolated Providers

An accelerator, process, container, browser worker, or remote service provider
implements `Compiles`/`Executes`, representations, handlers, transfers, and
capabilities. It consumes target regions, not arbitrary source snippets at call
sites.

Artifact launch and completion integrate with effects/tasks. Data residence can
span regions. Fallback follows the no-duplicate-observable-effects rule.

## 19. Separate Compilation

Module interfaces contain normalized canonical declarations, effects, classes,
instances/evidence, laws/status, target requirements, and exported semantic IDs.
They exclude target artifact bodies while referencing compatible provider
overlays.

Link-time planning combines interfaces, target providers, deployment policy,
reflection roots, and entry points. Cross-module optimization is optional; type
checking does not require loading all source bodies.

## 20. Content and Artifact Identity

Canonical semantic hashes exclude soft placement preference and backend
artifacts. Artifact keys include target profile/ABI, selected variants/evidence,
representations, transfer protocols, specialization, law trust policy,
compiler/runtime versions, and deployment-sensitive dispatch.

There is no `TargetSwitch` node in canonical identity because expression-level
target switching is not a language construct.

## 21. Optimization Validation

Critical transformations support:

- typed verifier checks before/after;
- differential execution against interpreter/VM;
- randomized/property inputs including edge values;
- target variant comparison to canonical fallback;
- law-gating negative tests;
- debug mode that disables individual passes;
- IR dumps with semantic IDs and source locations.

Optimization failure cannot silently fall back to ill-typed or opaque code.

## 22. Diagnostics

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

## 23. Conformance Matrix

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
