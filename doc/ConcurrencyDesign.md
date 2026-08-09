# Structured Concurrency, Channels, and STM Design

## 1. Scope

This document defines the semantic/library model for concurrency. It uses proper
Pi/Sigma types, effect rows, qualified resumptions, scope-indexed resources, and
abstract targets. It introduces no concurrency keywords in the current surface
language.

Runtime implementation details are refined in
[backends/LazinessAndThreadingDesign.md](backends/LazinessAndThreadingDesign.md).
Phase ordering is owned by [ImplementationPlan.md](ImplementationPlan.md).

## 2. Principles

1. Every task belongs to a lexical structured scope.
2. Scope types prevent tasks/resources from escaping their lifetime.
3. Cancellation, failure, and joining are part of task semantics.
4. Concurrency is expressed through typed effects and ordinary functions.
5. Shared state is explicit; STM provides composable transactions.
6. Channels carry direction, closure, and ownership in their types.
7. Parallel collection execution is selected through abstract target policy.
8. Remote/container execution uses target handles and transfer, not thread APIs.
9. Laziness is thread-safe when shared but remains explicitly typed.
10. The initial runtime can be simple without constraining the final model.

## 3. Scope-Indexed Tasks

Conceptual standard-library types:

```tulam
primitive Scope(s:Type);
primitive Task(s:Type,a:Type);

effect Async(s:Type) = {
    function spawn(body:Unit -> Eff { | e } a) : Task(s,a);
    function await(task:Task(s,a)) : Eff { | e } a;
    function cancel(task:Task(s,a)) : Unit;
    function yield() : Unit
};
```

The effect signature shown is schematic: implementation may separate spawn,
join, cancellation, and scheduler labels where that improves polymorphism.

### 3.1 Scope introduction

```tulam
function withScope(
    body:forall (s:Type). Scope(s) -> Eff { async:Async(s) | e } a
) : Eff { | e } a;
```

The fresh scope index `s` cannot appear in `a` or escape through a retained
closure, mutable cell, object field, effect row, or existential unless the scope
itself is intentionally retained by an enclosing runtime owner. The normal API
therefore guarantees all child tasks finish or are cancelled before return.

### 3.2 Task states

A task progresses through:

```text
Created -> Running -> Succeeded(a)
                   -> Failed(error)
                   -> Cancelled
```

Completion is stable. Awaiting a completed task returns/rethrows according to
the task failure contract. Cancellation is idempotent and cooperative unless a
target runtime provides stronger safe interruption.

### 3.3 Spawn semantics

Spawning registers the child before it can run, so scope exit cannot miss a
concurrent child. The child inherits cancellation and selected dynamic handlers
according to explicit handler propagation rules. Thread-local foreign state is
not inherited unless its target handler declares how.

### 3.4 Scope exit

On normal body completion, the scope waits for all children. On failure or
cancellation, the scope cancels remaining linked children, waits for cleanup,
and reports errors according to its supervision policy.

Detached work is not part of `withScope`. A long-lived service creates an
explicit owner/supervisor resource whose lifetime is visible in its type.

## 4. Failure, Cancellation, and Supervision

### 4.1 Failure propagation

Linked child failure cancels siblings and fails the scope by default. A
supervisor policy can collect failures, restart children, or isolate subgroups.
Policies are ordinary values/algebras, not syntax.

### 4.2 Cancellation

Cancellation is an affine control effect delivered at safe points:

- effect operation boundaries;
- allocation/yield checks chosen by runtime policy;
- blocking channel/STM operations;
- explicit `yield`/cancellation checks;
- target launch/transfer boundaries.

Cleanup handlers execute in a masked region sufficient to release resources,
then cancellation resumes. Masking cannot be unbounded without a diagnostic or
explicit unsafe capability.

### 4.3 Aggregation

Multiple failures are represented by a typed aggregate retaining primary and
suppressed errors. Error ordering is deterministic where task order is known;
otherwise the contract states whether completion order is observable.

### 4.4 Supervision

```tulam
algebra Supervisor(policy:Type) = {
    function decide(event:ChildEvent) : SupervisionDecision
};
```

Restart policies include limits, backoff, state reset rules, and which effects
may be repeated. Restart never silently duplicates an externally observed
effect without idempotency/transaction evidence.

## 5. Channels

### 5.1 Directional endpoints

```tulam
primitive Channel(c:Type, direction:Type, a:Type);

type Send;
type Receive;
```

Creating a channel returns separate endpoints, naturally expressed as a product
or Sigma when capabilities differ:

```tulam
function channel(capacity:Nat)
    : { sender:Channel(c,Send,a), receiver:Channel(c,Receive,a) };
```

The channel scope index prevents endpoints from outliving their runtime unless
an explicit owned/global channel type is used.

### 5.2 Operations

```tulam
effect Channels(c:Type) = {
    function send(endpoint:Channel(c,Send,a), value:a) : Unit;
    function receive(endpoint:Channel(c,Receive,a)) : Maybe(a);
    function close(endpoint:Channel(c,Send,a)) : Unit
};
```

Unbuffered channels rendezvous. Buffered channels apply backpressure at capacity.
After all senders close, receivers drain buffered values and then receive
`Nothing`. Sending after close is a typed/channel failure.

### 5.3 Select

Selection is an effectful library operation over typed cases. It defines
fairness, cancellation, and default-case behavior explicitly. Losing cases
withdraw registrations before returning.

### 5.4 Ownership

Affine endpoint types can enforce single-owner protocols. Unrestricted endpoints
require a thread-safe shared channel implementation. Session-typed protocols may
build on multiplicity and indexed state later without changing base task scope.

## 6. Software Transactional Memory

### 6.1 Transaction scope

```tulam
primitive Tx(h:Type);
primitive TVar(h:Type,a:Type);

effect STM(h:Type) = {
    function read(tx:Tx(h), cell:TVar(h,a)) : a;
    function write(tx:Tx(h), cell:TVar(h,a), value:a) : Unit;
    function retry(tx:Tx(h)) : b
};
```

`h` identifies one STM heap/runtime. Cells from unrelated heaps cannot be mixed
without a distributed protocol outside local STM.

### 6.2 Atomically

```tulam
function atomically(
    body:forall (h:Type). Tx(h) -> Eff { stm:STM(h) } a
) : Eff { async:Async(s) | e } a;
```

The exact ambient row is implementation/library-polymorphic. The body permits
only STM operations and explicitly transaction-safe pure computation. Console,
file, network, target launch, arbitrary allocation with observable finalizers,
and non-transactional mutation are rejected because retry could repeat them.

### 6.3 Retry

`retry` aborts the current attempt, records the set of read variables, and waits
until one changes or cancellation occurs. It is an abortive STM operation, not
an exposed multi-shot continuation.

### 6.4 Alternatives

`orElse(first,second)` runs `second` when `first` retries and waits on the union
of read sets if both retry. It is a library operation/handler behavior with
deterministic left bias unless another policy is selected.

### 6.5 Commit

The initial implementation uses optimistic validation and a write log:

1. read a consistent version/value into the transaction log;
2. buffer writes;
3. validate read versions;
4. acquire commit rights in deterministic order;
5. publish writes and wake relevant retry waiters;
6. release and return;
7. restart on conflict unless cancelled/budget exhausted.

Contention policy, exponential backoff, and hardware transactions are target
runtime strategies that preserve these semantics.

## 7. Parallel Combinators

Ordinary library functions provide:

```tulam
par(left, right)
race(computations)
pmap(function, values)
pmapBounded(limit, function, values)
parFold(operation, identity, values)
```

Task-based versions use `withScope`. Bulk numerical versions can carry an
abstract placement policy such as `parallelCompute` and execute on any target
with compatible capabilities.

### 7.1 Law requirements

Parallel fold requires associative evidence accepted for optimization. Unordered
deterministic results may require commutativity. Effects inside parallel maps
must be independent or have a declared commutation/order contract.

### 7.2 Bounded concurrency

Unbounded spawn from arbitrary input is not the default implementation. Parallel
collection functions use target/runtime worker limits, explicit bounds, or
backpressure.

### 7.3 Race

`race` returns the first successful result under its declared policy, cancels
losers, and waits for their cleanup before leaving scope. If every branch fails,
it returns an aggregate. Effects produced before cancellation remain observable.

## 8. Actors

Actors are a library model built from a supervised task, owned state, and a
mailbox channel:

```tulam
type ActorRef(message:Type);

function spawnActor(initial:state, receive:state -> message -> state)
    : ActorRef(message);
```

Message order, mailbox capacity, supervision, restart state, and remote transfer
are explicit actor/runtime policies. Actor references may cross targets through
a proxy `Transfer` instance; local object identity is not copied implicitly.

## 9. Target Interaction

Threads are not targets and targets are not threads. A target may execute a
concurrent runtime, but the abstractions remain separate:

- task scope describes lifetime and cancellation;
- target policy describes placement;
- target handle describes an execution environment;
- transfer describes boundary movement;
- effects describe operations;
- scheduler/provider chooses worker mechanics.

A placed parallel function can use a local thread pool, vector engine,
accelerator, container, or remote service if each candidate satisfies its
semantic/effect/transfer requirements.

Target fallback after concurrent work starts follows the same no-duplicate-
effects rule as other placement. A whole pure region may restart; partially
observed task trees cannot be replayed silently.

## 10. Remote and Distributed Work

Remote execution is an expert library over `TargetHandle`, `Portable`,
`Transfer`, deployment effects, and structured scopes. It is not a special
`spawnRemote` language primitive.

A remote child remains linked to a local scope through a proxy task. Cancellation
and failure are transported with acknowledgements/timeouts. Network partition
can make outcome unknown; the API must represent uncertainty rather than report
a false clean cancellation.

Distributed transactions, sagas, and CRDTs are separate libraries built after
local STM and transfer are stable. Local `atomically` never implies distributed
atomicity.

## 11. Laziness Interaction

Shared `Lazy(a)` uses a thread-safe state machine:

```text
Unevaluated(thunk)
Evaluating(owner)
Evaluated(value)
Failed(error)
```

One task evaluates; others wait cooperatively. Re-entrant force by the owner is
a black-hole/cycle error unless a productive corecursive representation avoids
forcing the cycle. Failure caching follows the `Lazy` contract.

Pure `Lazy` cannot perform concurrency effects. `Suspend(e,a)` expresses delayed
effectful work and defines whether it is once-only, replayable, or shareable.

Forcing a pure lazy value inside STM is allowed only when its runtime allocation
and waiting behavior cannot expose nontransactional effects or deadlock the STM
scheduler. The implementation may conservatively reject contested force in a
transaction initially.

## 12. Memory Model

The language memory model must define:

- immutable data publication;
- mutable reference synchronization;
- atomic operation ordering;
- channel happens-before edges;
- task spawn/join edges;
- STM commit visibility;
- lazy initialization publication;
- foreign call memory barriers;
- target transfer completion.

Data-race-free programs receive sequentially consistent behavior at the
language level. Unsafe atomics can expose weaker orderings through an explicit
low-level capability/effect API.

## 13. Runtime Architecture

The semantic design supports phased runtime strategies:

1. deterministic single-thread reference scheduler for testing;
2. OS-thread tasks and blocking synchronization;
3. work-stealing task pool for CPU-like targets;
4. suspension-aware scheduler/segmented continuations;
5. biased or thread-aware reference counting/shared heap;
6. target-specific executors and remote proxy tasks.

Scheduler mechanics do not change task/STM/channel source types.

The scheduler consumes the provider-owned memory contract rather than defining
another object model. Phase 7C establishes local/shared/persistent ownership,
publication transitions, bounded release queues, cycle candidates, and foreign
lifetimes; later concurrency work adds synchronization to those states. See
[backends/MemoryManagementDesign.md](backends/MemoryManagementDesign.md).

## 14. Effects and Handler Propagation

Dynamic handlers are captured by task creation according to each handler's
propagation mode:

- immutable/read-only handler evidence can be shared;
- task-local state can be cloned with explicit evidence;
- affine resources cannot be duplicated;
- non-sendable foreign contexts prevent spawn to incompatible executors;
- target handlers are rebound in the destination region.

Propagation metadata is part of handler evidence, not inferred from operation
names.

## 15. Determinism and Testing

The deterministic scheduler controls task interleavings, channel readiness,
timer advancement, cancellation, and STM conflicts from a seed/trace. It enables
replay and systematic schedule exploration.

Property tests check scope cleanup, no leaked tasks, cancellation delivery,
channel close behavior, STM serializability, and lazy single evaluation.
Target-provider tests compare results under deterministic semantics where
possible.

## 16. Diagnostics

- task/scope/resource escapes its binder;
- affine endpoint or continuation duplicated;
- await/cancel uses a task from another scope;
- non-sendable capture crosses a worker/target boundary;
- effect forbidden in STM;
- TVars from incompatible STM heaps mixed;
- unbounded concurrency without policy/bound;
- target fallback could duplicate observable concurrent effects;
- actor proxy lacks transfer/failure protocol;
- lazy force cycle or unsupported contested force in STM.

## 17. Conformance Tests

1. Scope non-escape and child registration race.
2. Normal/failing/cancelled scope cleanup.
3. Await, race, aggregation, supervision, and restart safety.
4. Buffered/unbuffered channel backpressure, close, select, and cancellation.
5. Endpoint multiplicity/ownership errors.
6. STM isolation, atomicity, retry/orElse, contention, and cancellation.
7. Rejection of nontransactional effects in STM.
8. Bounded parallel combinators and law gating.
9. Actor ordering/supervision and target proxy behavior.
10. Thread-safe lazy success/failure/black-hole behavior.
11. Deterministic schedule replay.
12. Cross-provider/runtime target parity.
