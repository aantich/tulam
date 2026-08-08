# Automatic Memory Management Design

## 1. Scope and Authority

This document defines Tulam's automatic memory-management architecture. It
refines the canonical provider boundary in
[../CodegenDesign.md](../CodegenDesign.md), the target model in
[../TargetDesign.md](../TargetDesign.md), effect cleanup in
[../EffectDesign.md](../EffectDesign.md), and the lazy/concurrent runtime in
[LazinessAndThreadingDesign.md](LazinessAndThreadingDesign.md). Project status
and rollout ordering remain owned by
[../ImplementationPlan.md](../ImplementationPlan.md).

This design introduces no surface syntax, ownership annotation, pointer type,
or programmer-visible evaluation rule. Source values remain automatically
managed. A future low-level memory API requires a separate surface proposal and
explicit approval.

## 2. Goals

1. Reclaim unreachable native memory with bounded latency and bounded steady
   state usage.
2. Preserve pure immutable source semantics while enabling compiler-proven
   destructive reuse of unique storage.
3. Avoid routine whole-heap tracing and unbounded stop-the-world pauses.
4. Support strict values, explicit laziness, classes, closures, effects,
   mutation, foreign resources, future concurrency, STM, and target transfer.
5. Keep RuntimeCore target-neutral and immutable.
6. Make type-to-storage and lifetime associations declarative provider facts.
7. Preserve flat n-ary telescope fields through layout, ownership, and drop
   planning.
8. Verify generated ownership independently before emitting target code.

The native reference strategy is a hybrid: precise Perceus-style reference
counting, interprocedural borrow inference, stack/lifetime-region placement,
drop-guided frame-limited reuse, and localized cycle collection for layouts
that can participate in cycles.

## 3. Target-Neutral Contract

`RuntimeCoreProgram` contains semantic computation, not physical ownership
instructions. `dup`, `drop`, reuse tokens, allocator calls, cycle colors, and
host-GC handles are forbidden in RuntimeCore.

Provider freezing extends each selected `LayoutRep` with a `LifetimeRep`. The
finite provider vocabulary distinguishes:

```text
Immediate       no managed allocation
Immortal        process/artifact-lifetime storage
Counted         provider reference-counted storage
Region          storage released with a proven lifetime region
HostManaged     storage managed by the selected host runtime
Foreign         storage governed by checked retain/release/finalize hooks
```

A lifetime representation also records:

```text
cycle policy        Acyclic | CycleCandidate | ExternalCyclePolicy
sharing policy      Local | Shareable | Persistent
flat field actions  Ignore | Strong | Weak | ForeignHook
reuse class         size, alignment, allocation family, eligibility
finalization hook   provider-only, non-resurrecting cleanup
call ABI modes      BorrowForCall | Consume | Retain, plus result ownership
```

The provider library selects atomic and foreign policies. Aggregate policies
are derived from checked semantic descriptors, selected `repr` evidence, and
the flat field telescope. A backend must not enumerate every `List(a)`,
`Array(a)`, tuple, closure, or class specialization by source name.

Managed providers may lower `Counted` obligations to host-GC roots and handles.
Accelerator or isolated targets may lower them to regions, resident buffers,
and transfer handles. The shared compiler never assumes CPU, GPU, ARC, or a
particular collector.

## 4. Canonical Native Pipeline

```text
verified optimized RuntimeCore
-> provider.freeze: storage, layout, lifetime and operation contracts
-> native.core.lower: typed provider-owned control/data-flow IR
-> ownership.escape: stack and lifetime-region eligibility
-> ownership.borrow: interprocedural parameter/call summaries
-> ownership.insert: precise dup/drop/open/publish/barrier operations
-> ownership.verify
-> ownership.reuse: drop-guided frame-limited reuse
-> ownership.verify
-> lir.lower
-> llvm.emit
```

Closure conversion, handler-continuation materialization, class layout, and
container specialization occur before ownership insertion so captures and
stored fields retain exact lifetime information. Word-erased closure ABI
transport occurs only after ownership verification.

All passes are registered in `Compiler.Stage` and execute through
`runRegisteredPass`. Providers receive immutable artifacts and may not read
Surface declarations or mutable compiler state.

## 5. NativeCore and Ownership Resources

`NativeCoreProgram` is the native provider's typed IR between RuntimeCore and
LIR. Every runtime value carries a frozen layout/lifetime identity. It has
explicit control-flow successors for normal return, abort, recoverable failure,
handler cleanup, and cancellation.

Ownership verification interprets counted values as linear resources:

- `dup` consumes one owned token and produces two;
- `move` into a call, return, object field, closure, continuation, or transfer
  consumes one token;
- `drop` consumes one token;
- a borrow permits observation only within the owner's proven lifetime;
- a borrowed value cannot be dropped, stored, returned as an owned alias, or
  captured without first creating ownership;
- a reuse token is linear, cannot be duplicated, and cannot escape its frame;
- every reachable control-flow path balances the same incoming resources.

The verifier is independent of the insertion analysis. A violation is an
internal compiler diagnostic and prevents LIR generation.

### 5.1 Owned n-ary opening

Pattern matching may not load fields, recursively drop the scrutinee, and then
continue using those fields. NativeCore uses one flat `OpenOwned` operation per
constructor telescope:

1. If the object is unique, demanded strong fields move to pattern binders,
   unused strong fields are dropped, and the cell becomes a linear reuse token.
2. If the object is shared, demanded owned fields are duplicated before the
   parent's reference is decremented; no reuse token is produced.
3. If the object is borrowed, projections remain borrowed and the parent stays
   live through their last use.

This rule applies equally to ADTs, n-tuples, records, class fields, existential
packages, and closure environments. It never creates pair chains.

## 6. Borrow and Placement Analysis

Borrow inference solves monotone call constraints over the complete closed
call graph. Recursive strongly connected components are solved to convergence;
there is no arbitrary iteration limit. Unknown calls, storage, escaping
closures, target transfer, and unresolved foreign contracts are conservative
ownership boundaries.

Nonescaping values are considered in this order:

1. scalar replacement;
2. stack allocation;
3. a proven handler/task/request lifetime region;
4. provider-managed heap allocation.

A region may retain external counted values and drops those edges at teardown.
A reference from a longer-lived object into a shorter region is rejected by the
ownership verifier. Initial lowering does not silently copy or promote an
escaping region object.

## 7. Reference Counting and Reuse

Native counted objects use cheap non-atomic operations while local. Publishing
an object to another execution worker promotes the reachable publication
boundary to shared ownership before the release store. Shared counts use atomic
operations. Persistent constants ignore reference-count operations.

The first correct shared implementation uses local/shared/persistent states.
Biased or deferred shared counting is a later optimization over the same
contract, not a different memory model.

Reuse runs after correct ownership insertion. It uses drop-guided,
frame-limited pairing between dead-cell tokens and compatible allocations.
Compatibility requires the same allocation family, sufficient size/alignment,
compatible field/drop layout, no pin, no active cycle-buffer membership, and no
observable finalizer. Reuse first supports exact layouts, then compatible size
classes after differential validation.

Immutable arrays and strings use the same uniqueness information for
copy-on-write updates. Their variable-sized allocation policy remains
provider-specific rather than pretending they are fixed constructor payloads.

## 8. Object Header and Layout Descriptors

The native compact header is eight bytes:

```text
layoutId : u32
rcState  : u32
```

`layoutId` identifies an exact provider layout: specialized constructor,
class, closure environment, string, array element representation, lazy cell,
continuation, or runtime object. `rcState` contains the count and
local/shared/persistent state. Saturation becomes persistent rather than
wrapping.

Batch artifacts assign collision-free layout IDs deterministically. ORC
modules register their descriptor sets with the worker before execution;
module unload is forbidden while code or objects can retain a descriptor.
Registration rejects an ID whose full layout identity disagrees with an
existing registration.

Each descriptor contains size/alignment or variable-layout hooks, semantic
constructor metadata, a flat retained-field plan, specialized drop/open glue,
cycle-edge enumeration, reuse class, and optional foreign finalizer. This
replaces tag-only generic dropping and fixed 64-field bitmaps. The current LLVM
255-retained-field limit remains an explicit target diagnostic, not a semantic
memory-model bound.

## 9. Bounded Reclamation and Memory Policies

Reference counting avoids tracing the complete live heap, but an immediate
recursive drop of a large graph can still cause an unacceptable pause. Native
reclamation is iterative:

1. consume the root reference;
2. reclaim or queue its outgoing decrements using descriptor glue;
3. process at most the configured work budget;
4. retain remaining work in a thread-local release queue;
5. drain queues at allocation and registered safe points.

Provider finalizers are non-observable memory hooks and may follow the queue.
Language-observable resource cleanup is controlled by effect `finally` and
remains synchronous on normal, abort, failure, and cancellation exits.

Memory policy is a target/build-profile setting, not a source construct:

| Policy | Reclamation strategy | Primary tradeoff |
|--------|----------------------|------------------|
| balanced | bounded release and cycle slices, safe aggressive reuse | default compromise |
| throughput | larger batches, fewer safe points, aggressive reuse | best total time, longer local stalls |
| low-latency | tight budgets, background shared-cycle work, heap headroom | lower tail latency, more memory/coordination |
| memory-tight | eager queues and frequent cycle work | low RSS, more CPU/stalls |

The exact manifest/CLI spelling is owned by project/compiler configuration and
does not alter program results. A future deterministic target policy may admit
only preallocated/region-bounded work in a critical target region; hard
real-time claims additionally depend on the OS, scheduler, allocator, and
foreign calls.

## 10. Cycles and Mutable Barriers

Strict immutable layouts proven acyclic need no cycle tracking. Mutable cells,
explicit lazy/corecursive objects, recursive continuation/runtime frames, and
other provider-identified layouts are `CycleCandidate`.

Cycle candidates use localized incremental trial deletion over exact strong
edges supplied by layout descriptors. A decrement that does not reach zero may
buffer the candidate. Collection runs in bounded slices at safe points and may
run in the background for shared heaps. It never scans unrelated acyclic
objects. Per-thread candidate buffers and a shared queue preserve the future
concurrency boundary.

Every mutable strong-edge write performs:

```text
retain/promote new value as required
publish the new edge
release the old edge
notify cycle tracking for the source object
```

The ordering is self-assignment safe. Unboxed fields omit the barrier. STM logs
own speculative values: commit transfers them, abort drops them, and semantic
finalizers never execute inside a retryable attempt.

Weak runtime edges may break implementation cycles such as child-to-parent
cancellation links. A public weak-reference API would require separate surface
approval.

## 11. Effects, Laziness, Concurrency, and Foreign Code

- Linear and affine continuations own their captured environment once.
- Multi-shot continuation copies duplicate every captured duplicable edge;
  affine resources remain prohibited by the checked effect contract.
- Handler `finally` is emitted on all observable exits before memory release.
- A lazy cell releases its unevaluated closure after terminal publication and
  retains exactly one value or failure; corecursive lazy cells are cycle
  candidates.
- Values live across suspension move into task/continuation frames.
- Cross-thread publication promotes reachable local objects before another
  worker can observe them.
- Foreign argument/result contracts distinguish borrowed, consumed, retained,
  newly owned, host-managed, and pinned values. Missing contracts reject
  lowering instead of guessing.
- Foreign finalizers are non-resurrecting and cannot replace scoped effect
  cleanup.
- Target transfer consumes, duplicates, or borrows ownership according to the
  checked transfer edge; it is not a `repr` cast.

## 12. Future Direct Memory Layer

The memory design reserves an extension point for low-level, multi-target
memory without adding syntax now. It reuses existing abstractions:

- `repr` supplies element/storage representation;
- target profiles supply memory spaces and access capabilities;
- algebras describe allocation, load, store, slice, copy, fill, pin, map, and
  atomic operations;
- morphisms describe transfer between memory spaces;
- effects govern mutation, allocation, mapping, and unsafe access;
- Sigma packages hide provider-specific space identities and handles;
- affine lifetime-region capabilities prevent use-after-free.

Safe APIs expose bounded buffers and slices. Raw address arithmetic requires an
explicit unsafe-memory capability. Reinterpretation requires checked size,
alignment, representation, and provenance compatibility. A managed value
exposes an address only through a scoped borrow or pin.

Providers may map the model to native pointers, stack/arena regions, .NET
`Span`/`Memory`, JavaScript typed arrays, WebAssembly linear memory,
accelerator buffers, shared memory, or remote/container transfer buffers.
Concrete surface types and spelling require a separate approved design.

## 13. Diagnostics and Observability

Registered passes report bounded structured data for layout/lifetime planning,
placement, borrowing, inserted/elided ownership operations, owned-open field
transfers, reuse decisions, publication, queue work, foreign contracts, and
verifier failures.

Instrumented builds expose allocation, free, reuse, pending-release,
cycle-candidate, cycle-reclaimed, atomic-RC, peak-live-byte, and maximum-slice
counters. Normal release builds do not pay for detailed counters.

## 14. Acceptance Gates

1. Existing unit, conformance, native, class, project, diagnostics, REPL,
   release-bundle, AWFY, and microbenchmark suites remain green.
2. Multiple Tulam programs cover every ownership interaction, including
   ordinary use, composition, higher-order captures, classes, effects,
   mutation, cycles, and provider-selected element layouts.
3. Long-running list, tree, closure, class, array, string, handler, and mutable
   workloads reach bounded steady-state RSS.
4. Optimization-on/off outputs are identical.
5. ASan, LSan, UBSan, and ownership-audit runs report no leak, use-after-free,
   double-free, overflow, invalid layout, or escaped borrow.
6. Cycle tests reclaim unreachable cycles before Phase 8 explicit laziness.
7. Performance reports allocation throughput, RC traffic, reuse ratio, peak
   RSS, maximum release/cycle slice, p50/p99/p99.9 latency, and shared atomic
   traffic.
8. Default native AWFY geometric mean does not regress by more than five
   percent without an explicit reviewed exception.
9. Low-latency workloads perform no unbounded synchronous reclamation or
   whole-heap stop-the-world collection.
10. ORC descriptor registration and worker restart preserve artifact and
    object-lifetime safety.

## 15. Phase 7C Implementation Order

1. Register acceptance programs, memory stages, diagnostics, and provider
   schema validation.
2. Add frozen lifetime/layout descriptors and typed `NativeCoreProgram`.
3. Implement compact headers, descriptor registration, allocation families,
   specialized drop/open glue, and bounded release queues.
4. Implement ownership insertion, all-exit cleanup, and the independent
   verifier.
5. Add interprocedural borrowing, stack placement, and proven lifetime regions.
6. Add drop-guided frame-limited reuse and unique array/string updates.
7. Add mutable barriers, localized cycle collection, lazy/STM hooks, and
   foreign ownership contracts.
8. Add local/shared/persistent states and publication infrastructure.
9. Complete sanitizer, fuzz, soak, latency, differential, and performance
   gates before marking Phase 7 complete.
