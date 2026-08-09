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
-> ownership.insert: typed lifetime actions and ABI obligations
-> ownership.verify: semantic ownership-plan verification
-> ownership.reuse: drop-guided reuse eligibility
-> ownership.verify
-> lir.lower: expose physical closure, payload and field transport
-> ownership.optimize-lir: scalar replacement and proved edge transfer
-> ownership.materialize: precise retain/release/owned-load/barrier operations
-> ownership.verify: independent CFG token interpretation
-> llvm.emit
```

NativeCore owns the typed lifetime, call-ABI, placement, and reuse plan. The
physical retain/release instructions are materialized after native LIR exposes
word-erased closure, effect-payload, and field transport. This is one ownership
pipeline with two verification boundaries, not a second semantic lowering:
LIR materialization may realize only the already-frozen NativeCore contract,
and its CFG token verifier is independent of both the semantic planner and the
insertion liveness analysis.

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
| throughput | larger batches, fewer safe points, aggressive reuse | favors reclamation throughput and accepts longer local stalls; workload-dependent rather than universally faster |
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

The Phase 7C safety baseline and Phase 7D native optimization increment are
accepted when:

1. Existing unit, conformance, native, class, project, diagnostics, REPL,
   release-bundle, AWFY, and microbenchmark suites remain green.
2. Multiple Tulam programs cover aliasing and opening, reconstruction and
   reuse, higher-order captures and effects, mutation and cycles, bounded
   allocation, classes, strings, and provider-selected element layouts.
3. Every memory profile returns the same source-level result and the allocation
   soak remains below its bounded-RSS threshold.
4. Optimization-on/off outputs are identical.
5. Normal and ASan/UBSan runtime gates reject invalid descriptors and report no
   use-after-free, double-free, overflow, or ownership mismatch.
6. Runtime tests reclaim unreachable cycles before Phase 8 explicit laziness.
7. The canonical AWFY comparison and memory counters report allocation,
   release, reuse, cycle, publication, and peak-live behavior without hiding a
   regression behind process exit.
8. Low-latency policy uses bounded release/cycle slices and never performs a
   whole-heap stop-the-world collection.
9. ORC descriptor registration and worker restart preserve artifact and
   object-lifetime safety.

Later feature phases add their own integration gates: foreign-code work adds
LSan, pinning, callback, and finalizer cases; explicit laziness adds thunk and
black-hole cycles; concurrency adds sustained shared-heap p50/p99/p99.9 and
atomic-traffic qualification. Those gates extend this contract and are not
evidence for bypassing the accepted single-threaded ownership verifier.

## 15. Phase 7C through 7F Implementation Status

Completed for the current LLVM native scope:

1. Registered memory stages, diagnostics, source programs, runtime tests,
   sanitizers, bounded-RSS profiles, and benchmark gates.
2. Frozen `LifetimeRep`/layout descriptors and typed `NativeCoreProgram` with
   escape, borrow, ownership, reuse, and independent verification passes.
3. Compact headers, collision-checked descriptor registration, exact layout
   glue, iterative bounded release queues, counters, and four memory policies.
4. Path-sensitive all-exit cleanup and LIR-level retain/release, checked opaque
   values, owned loads, mutable barriers, publication, and CFG token checking.
5. Exact-layout frame-limited reuse with dominance and final-use checks, plus
   mutable replacement/take barriers that preserve independently owned values.
6. Budgeted selective cycle collection and local/shared/persistent publication
   infrastructure, with hooks reserved for later lazy/STM integrations.

Phase 7D completes the profile-guided native optimization increment:

1. The LIR ownership planner physically moves a once-opened strong field from a
   proved local, nonescaping aggregate. A unique object transfers the edge;
   an unexpected shared alias takes the conservative retaining fallback.
   Same-block scalar replacement removes eligible aggregate allocations and
   field traffic entirely.
2. Final-use replacement values select consuming mutable-array ABIs. Proved
   read/clear, linked-child replacement, and load/rebuild/rebind sequences fuse
   into ownership transfers without compensating retain/release pairs. Exact
   array identity and index, final use, local uniqueness, and ownership-token
   checks guard every fast path; ordinary barriers remain the fallback.
3. Checked semantic layout graphs prove acyclic specializations and carry that
   fact through provider freezing into mutable storage. Acyclic barriers omit
   cycle bookkeeping, while cycle-capable layouts retain the selective
   collector contract.
4. Local retain/release and allocation hot paths are emitted inline. Zero-count
   release work has per-size-class indexes, ready reuse is constant-time on the
   normal path, and a nonzero local decrement does not enter the scheduler.
5. External allocations use a hash index, arena ownership uses an ordered range
   index, cycle candidates use constant-time indexed membership, and trial
   deletion reuses scratch storage. Empty arenas are returned in memory-tight
   mode; arena sizes and reclamation schedules vary by memory profile.
6. Instrumented builds expose 22 aggregate counters, including pending/peak
   release work, queue probes, ready hits, checked ownership, cycle attempts and
   deferments, publication, returned arenas, and ownership transfers.
7. Two focused Tulam programs cover transfer behavior and aggregate ownership.
   The complete phase suite is 46 programs with 251 native assertions. Normal
   and ASan/UBSan runtime gates pass 17 checks, and all four source-level memory
   profiles pass the bounded-RSS soak.

The canonical five-runtime AWFY median on 2026-08-08 improved balanced native
from 1.28x to 1.17x C++ and throughput from 1.32x to 1.18x. Towers fell from
275/303 microseconds to 108/110 microseconds for balanced/throughput, while
Storage reached 0.34x C++. The changes are generic ownership, allocator, and
cycle-analysis transformations; no benchmark-specific recognition exists.

Phase 7F adds the measured control-flow increment while retaining both
ownership verifiers:

1. Independently owned pointer phis may supply exact-layout reuse. A borrowed
   alternative excludes the merged pointer through the artifact-wide borrowed
   result analysis.
2. Fully initialized immediate aggregates selected across a branch join are
   scalar-replaced into one flat field phi per field. Linear unconditional
   lowering trampolines are accepted, while loops, reconvergence, managed
   fields, unknown uses, and escaping values are rejected.
3. `P81` and `P82` raise the complete phase suite to 50 programs and 266 native
   assertions. The unit suite passes 777 tests, and normal plus ASan/UBSan
   runtime gates remain 17/17.
4. The generic control-flow ownership benchmark improved from 273 ms to 50 ms
   in the complete gate (`5.46x`). The current same-run five-runtime AWFY
   geometric means are 1.04x C++ for balanced and 1.14x for throughput.

Remaining generic optimization and later integration work:

1. Extend the narrow immediate-join proof to justified arbitrary-CFG, managed
   aggregate, recursive-call, and proved lifetime-region cases. Generate more
   complete layout-specialized zero-count drop/open glue while keeping
   descriptor interpretation as the cold fallback.
2. Let profiles influence target placement, region selection, and target-local
   memory-space policy after the Phase 9 target graph exists. Current native
   profiles already select arena sizing and reclamation scheduling but do not
   change program semantics or target placement.
3. Exercise and specialize foreign ownership, pinning, finalization, lazy
   cells, STM logs, and concurrent shared heaps when their owning phases become
   executable.
4. Add sustained latency distributions, ownership fuzzing, allocator
   complexity stress, and shared atomic-traffic reports as those execution
   modes become available.
5. Continue reducing residual recursive mutable-structure overhead. Towers is
   still about 5.6x C++ in the current balanced run, so managed-field ownership
   propagation and remaining runtime-call boundaries deserve measurement before
   any additional policy tuning.
