# Laziness and Threading Runtime Design

## 1. Scope

This document defines backend/runtime mechanics for the explicit lazy semantics
in [../LanguageDesign.md](../LanguageDesign.md) and the concurrency semantics in
[../ConcurrencyDesign.md](../ConcurrencyDesign.md). It does not define competing
surface syntax.

Closed decisions:

- evaluation is strict by default;
- `Lazy(a)` is distinct from `a`;
- `~expr` and `~field:T` are the only lazy sugar;
- `force` is explicit, including in patterns;
- `Lazy` memoizes pure computation;
- effectful suspension uses a separate effect-indexed type;
- shared lazy values are thread-safe;
- structured tasks/scopes are the concurrency foundation;
- runtime strategy can evolve without source changes.

## 2. Lazy Runtime Object

### 2.1 Semantic states

```text
Unevaluated(thunk/environment)
Evaluating(ownerTask)
Evaluated(value)
Failed(error)
```

State transitions are monotonic except that transient waiter metadata may be
added/removed while `Evaluating`.

### 2.2 Force

Forcing performs:

1. acquire/read state;
2. return cached value or failure when terminal;
3. claim `Unevaluated -> Evaluating(owner)` atomically;
4. evaluate thunk under its captured pure context;
5. publish `Evaluated(value)` or `Failed(error)` with release ordering;
6. wake waiters;
7. clear/release thunk environment after terminal publication.

Only one evaluator runs. Other tasks suspend cooperatively where a scheduler is
available; a simple runtime may block an OS thread initially.

### 2.3 Black holes

When the owner task recursively forces the same evaluating thunk, the runtime
reports a lazy-cycle/black-hole error with allocation and force stack locations.
Productive corecursion avoids this by exposing a constructor before forcing the
recursive tail.

### 2.4 Failure caching

A pure lazy computation caches failure with the same stability as success.
Repeated force observes the same semantic failure. Target-specific exception
objects are normalized through the declared error/effect boundary before
caching.

### 2.5 Cancellation

Cancellation of the evaluating task must not leave `Evaluating` permanently.
The chosen pure `Lazy` contract treats cancellation as a cached terminal failure
only if cancellation is represented as a stable exception in that context;
otherwise evaluation ownership returns safely to `Unevaluated` and another
force may retry. The runtime records which policy applies in the thunk metadata.

Effectful/retryable behavior belongs in `Suspend(e,a)`, not ordinary `Lazy(a)`.

## 3. Object Layout

Conceptual native layout:

```text
LazyObject
  header/reference-count/GC metadata
  atomic state + flags
  union {
    thunk code pointer + environment
    evaluating owner + waiter queue
    retained value
    retained error
  }
```

The bytecode VM can use a tagged `Value` pointing to a heap `LazyObject`. Managed
targets can map to an equivalent once-cell/future object while preserving
black-hole and failure semantics.

Target layout may combine state bits with the object header, but terminal value
publication and waiter synchronization require acquire/release behavior.

## 4. Closure and Capture Rules

`~expr` closure-converts like `fn() = expr`. Capture analysis records:

- retained immutable values;
- erased type/shape terms needed only for specialization;
- non-sendable target/object references;
- affine resources;
- source spans.

Pure `Lazy` rejects effectful body rows and captures whose observation requires
an effect. An affine capture makes the lazy value affine unless a safe shared
ownership transformation exists.

## 5. Lazy IR and Lowering

Typed IR requires explicit operations:

```text
Delay(resultType, closure, purityEvidence)
Force(resultType, lazyValue)
```

After analysis:

- a force-proven-once nonescaping thunk can inline to direct code;
- a never-forced thunk and dead captures can be eliminated;
- a strictness-proven safe thunk can evaluate early and store the value;
- a static terminal lazy can become a constant;
- shared/escaping thunks retain the runtime state machine.

Backends cannot lower unsupported delay/force to empty values.

## 6. Demand Analysis

Demand analysis is an optimization over explicit semantics, not an implicit
source evaluation strategy. It tracks:

- absent, once, many use;
- strict versus conditional demand;
- product-field demand;
- escape and sharing;
- effect and failure boundaries;
- target cost.

Early evaluation is legal only when it cannot change termination, failure,
resource, effect, target-transfer, or memory retention observations allowed by
the source contract.

The compiler may produce diagnostics/profiling hints for accidental retention,
repeated force contention, never-forced thunks, and avoidable thunk allocation.

## 7. Infinite and Corecursive Data

Recursive lazy values require a two-stage binding strategy:

1. allocate a lazy cell/environment placeholder;
2. initialize recursive captures;
3. publish the unevaluated thunk;
4. evaluate constructors on demand.

The type checker validates that a recursive reference occurs under explicit
`Lazy` where required for productivity. This is not a full productivity proof in
the first implementation, but obvious immediate-force cycles are rejected or
diagnosed.

Stream fusion and deforestation may remove intermediate lazy constructors while
preserving force order and termination.

## 8. Task Runtime

### 8.1 Initial strategy

The first concurrent native runtime uses:

- OS threads for workers;
- a fixed or configurable worker pool;
- task objects with parent scope, state, cancellation flag, and waiters;
- work queues with optional stealing;
- blocking fallback for foreign calls;
- condition variables/futex-like waits for joins, channels, lazy cells, and STM.

This is sufficient to validate semantics before stackful/stackless scheduling is
optimized.

### 8.2 Mature strategy

The mature runtime uses M:N scheduling:

- work-stealing deques;
- suspendable task continuations or segmented stacks;
- cooperative safe points;
- timer/I/O integration;
- target executor adapters;
- deterministic scheduler mode.

The continuation representation should be shared with affine effect handlers
where practical. Multi-shot effect continuations require copyable/persistent
segments and are not the default task representation.

## 9. Structured Scope Runtime

A scope owns an atomic child registry and cancellation source. Spawn registers a
child before publication. Completion deregisters it and wakes scope waiters.

Scope exit:

```text
mark closing
reject or redirect late spawn
cancel children when body failed/cancelled
join all children
run resource cleanup
aggregate failures
return/fail parent
```

Parent and child lifetime references must not form permanent cycles. Scope owns
children strongly; children reference parent cancellation through a compact
token released at completion.

## 10. Channels

### 10.1 Unbuffered

An unbuffered channel pairs sender and receiver waiters. Matching atomically
claims both operations, transfers the value, and schedules both continuations.
Cancellation removes an unmatched waiter or loses a well-defined race after a
successful claim.

### 10.2 Buffered

A bounded ring buffer tracks capacity, head/tail, closed sender count, and wait
queues. The initial implementation may use a mutex; later lock-free algorithms
must preserve fairness, closure, and cancellation behavior.

### 10.3 Select

Select registers one shared claim token across cases. Exactly one ready case
wins. Losers deregister before return. Randomized/fair queue order is controlled
by scheduler policy and deterministic test traces.

## 11. STM Runtime

The initial STM uses optimistic versioned cells:

```text
TVar
  atomic version/lock word
  retained value
  retry waiter set

Transaction
  read log: cell, observed version/value
  write log: cell, new value
  allocation/finalizer log
```

Commit validates reads, locks write cells in stable order, revalidates, publishes
values/versions, releases locks, and wakes retry waiters. Conflict restarts with
bounded backoff and cancellation checks.

Reference ownership in a write log is retained until commit/abort. Commit moves
or increments ownership correctly; abort releases speculative values. Finalizers
do not run inside retryable attempts unless transaction-aware.

## 12. Reference Counting and Shared Data

The single-thread native backend may begin with non-atomic Perceus-style counts.
Concurrency requires a sharing transition:

1. thread-local uniquely owned objects use cheap non-atomic operations;
2. publishing to another worker marks/promotes the reachable boundary as shared;
3. shared objects use atomic or biased-reference-count operations;
4. immutable graphs can batch ownership transfer where analysis proves it;
5. cycles require separate handling (cycle collector, regions, weak references,
   or tracing for selected heaps).

The exact header encoding is target-specific, but the object model exposes
unique/shared state to code generation and the runtime.

Biased reference counting is the preferred mature direction: one owner performs
cheap local updates, cross-thread deltas reconcile through atomic/queued state.
Correctness must be established before enabling the optimization.

## 13. Publication and Memory Ordering

Required happens-before edges:

- spawn publication -> child start;
- child completion -> successful await;
- channel send match -> receive return;
- STM commit -> subsequent validated read;
- lazy terminal publication -> waiter return;
- target transfer completion -> destination launch;
- cancellation request -> observed cancellation safe point;
- scope cleanup -> scope return.

Immutable objects are fully initialized before publication. Mutable reference
operations use their declared atomic/effect contract. The native runtime uses
acquire/release by default and stronger ordering where the language contract
requires it.

## 14. Foreign Calls

Foreign metadata classifies a call as:

- nonblocking;
- potentially blocking;
- scheduler-integrated async;
- thread-affine;
- callback/reentrant;
- unsafe/unclassified.

Blocking calls release/replace worker capacity. Thread-affine calls are routed
to the required executor target. Callbacks register task/runtime state before
entering tulam. Cancellation cannot forcibly unwind unknown foreign frames; the
effect/API reports best-effort or timeout semantics.

## 15. Target Executors

Each target profile can provide an executor adapter implementing launch,
cancellation, completion, and failure. A local thread pool is one provider. A
browser worker, managed task scheduler, accelerator queue, process, or container
is another.

Target regions are larger than individual tasks where profitable. Placement
planning can keep data resident and launch a region asynchronously while the
calling task awaits a typed completion effect.

## 16. Bytecode VM

The VM first supports deterministic single-thread tasks by maintaining runnable,
blocked, timer, channel, STM, and lazy waiter queues. This validates source
semantics and enables reproducible tests.

A later VM can run multiple interpreter workers only after `Value`, module,
handler, object, lazy, and GC/RC state are thread-safe. Host-thread execution is
not required for the first semantic concurrency milestone.

## 17. Native/LLVM Backend

Native lowering needs runtime calls/IR for:

- task/scope create, spawn, await, cancel, close;
- continuation suspend/resume;
- channel operations and select;
- STM transaction operations;
- lazy allocate/force/wait/publish;
- shared-object publication and RC transitions;
- timers and blocking FFI;
- target executor launch/completion.

Ownership analysis crosses suspend points conservatively: values live across a
suspension are retained in task/continuation frames. Last-use release executes
on all normal, failure, and cancellation paths.

## 18. Diagnostics and Profiling

Runtime diagnostics retain source metadata for task creation, scope ownership,
handler installation, lazy allocation/force, channel wait, STM retry, and target
launch.

Profiler events include:

- runnable/blocked task time and work stealing;
- scope fan-out and cancellation latency;
- channel occupancy/contention;
- STM attempts/conflicts/retry sets;
- lazy thunk allocation, force, wait, black hole, retention;
- atomic/shared RC traffic;
- foreign blocking;
- target launch/transfer/residence.

## 19. Conformance Tests

### Lazy

1. evaluate once, cache value, and release thunk environment;
2. cache failure according to contract;
3. detect direct/indirect black holes;
4. concurrent force publishes one result;
5. cancellation cannot strand `Evaluating`;
6. demand optimization preserves termination/failure;
7. pure lazy rejects effects and unsafe affine captures.

### Threading

1. scope registration/exit races;
2. failure and cancellation cleanup;
3. channel/select close and cancellation races;
4. STM opacity/serializability/retry/orElse;
5. task-safe memory publication;
6. shared reference counting under stress;
7. blocking/reentrant foreign calls;
8. deterministic scheduler replay;
9. target executor completion/fallback safety;
10. LLVM native behavioral conformance.

Implementation milestones and required benchmark gates are in
[../ImplementationPlan.md](../ImplementationPlan.md).
