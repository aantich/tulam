# Row-Polymorphic Effect and Handler Design

## 1. Scope

This document refines the normative effect semantics in
[LanguageDesign.md](LanguageDesign.md) and the syntax in
[LanguageReference.md](LanguageReference.md). It replaces earlier shallow or
handler-stack-only models.

tulam uses row-polymorphic algebraic effects with deep handlers, explicit typed
continuations in elaborated core, and resumption qualifiers. The compiler may
specialize those semantics into direct calls, evidence passing, selective CPS,
or runtime continuations.

## 2. Goals

1. Pure code has no universal effect runtime overhead.
2. Effects compose structurally through rows.
3. Handlers can be local, parameterized, target-specific, and testable.
4. One-shot handlers compile efficiently in direct style.
5. Abortive, affine, linear, and multi-shot control are distinguished.
6. Resource, concurrency, exception, and foreign effects fit one model.
7. Target capability checking reuses effects without conflating the concepts.
8. Effectful suspension and pure laziness remain distinct.

## 3. Effect Declarations

```tulam
effect Console = {
    function readLine() : String;
    function putLine(text:String) : Unit
};

effect State(s:Type) = {
    function get() : s;
    function put(value:s) : Unit
};
```

An effect declaration introduces an effect label type and a set of operation Pi
types. Operations may be polymorphic and dependent, subject to ordinary universe
and positivity rules.

Effect declarations are contracts. They do not choose handlers, platforms, or
runtime calling convention.

## 4. Effect Rows

### 4.1 Syntax

```tulam
Eff {} a
Eff { console:Console } Unit
Eff { state:State(s), error:Raise(err) | e } a
```

Labels are names local to the row. Label types identify the effect contract.
Rows are unordered and duplicate labels are rejected unless the language has an
explicitly distinct labeled instance.

### 4.2 Row forms

Conceptually:

```text
Row ::= Empty
      | Extend(label, EffectType, Row)
      | Variable(rowVariable)
```

Rows normalize by label ordering. Unification extracts matching labels and
unifies their effect types and tails. Open row variables support effect
polymorphism.

### 4.3 Pure values

`Eff {} a` is observationally equivalent to `a` at the surface. The elaborated
IR still distinguishes value production from an effect computation where that
distinction is needed for handler and sequencing rules.

### 4.4 Subsumption

A computation requiring fewer effects can be used in a context allowing more:

```text
{console} <= {console, file}
```

This is directed row inclusion, not symmetric equality. Open tails are solved
without discarding labels.

## 5. Effect Inference

Calling an operation introduces its effect label. Function application unions
the callee and argument effects in evaluation order. Branches use the common row
required by all possible paths. A lambda's latent row belongs to its function
result, not to closure creation unless captures themselves are effectful.

Exported declarations should normally state their effect rows. Inference is
allowed, but the inferred normalized row becomes part of the public interface
and semantic identity.

Higher-order effect polymorphism uses open rows:

```tulam
function mapEffect(f:a -> Eff { | e } b, xs:List(a))
    : Eff { | e } List(b) = ...;
```

## 6. Operations and Requests

After elaboration an operation call identifies:

- the effect contract and label;
- the operation declaration;
- instantiated type/value arguments;
- checked ordinary arguments;
- expected result type;
- source continuation type and multiplicity;
- source span.

Name-based handler dispatch is not semantic. Operation identity is stable and
qualified, preventing unrelated effects with the same method name from
colliding.

At the surface, an unqualified operation name is accepted only when resolution
finds one operation identity in context. A row-label-qualified call reuses the
ordinary dot form:

```tulam
left.read()
right.read()
```

If `left` resolves to a lexical value, ordinary field/method lookup takes
precedence. Otherwise it may resolve to an in-scope effect-row label. The
qualified request records the row label, effect identity, and operation
identity before Stage-R. Ambiguity is a static error; no backend dispatches an
operation by source spelling alone.

## 7. Resumption Qualifiers

### 7.1 Qualifiers

| Qualifier | Allowed continuation use |
|-----------|--------------------------|
| `Abort` | zero resumes |
| `Linear` | exactly one resume on every path |
| `Affine` | zero or one resume |
| `Many` | any number of resumes |

`Abort` and `Linear` are both valid specializations of `Affine`; `Many` is the
unrestricted upper bound. The compiler retains the inferred narrow qualifier
for optimization even when a declaration permits a wider one.

### 7.2 Declaration

The default upper bound is `Affine`. Effects that permit multi-shot handlers use
ordinary evidence and the existing `requires` clause:

```tulam
effect Choice requires Resumption(Many) = {
    function choose[a:Type](options:List(a)) : a
};
```

No dedicated `linear`, `affine`, or `multi` keyword is added.

### 7.3 Why affine is the default

One-shot continuations cover state, I/O, exceptions, resource scopes, async
await, cancellation, and most foreign effects. They permit stack-like or direct
implementations and prevent accidental duplication of resources. Exact linear
use is inferred where possible; abortive paths remain legal.

Multi-shot behavior changes asymptotic cost and ownership requirements, so it
must be visible in the effect contract.

## 8. Handlers

### 8.1 Declaration

```tulam
handler SilentConsole : Console = {
    function readLine() = "";
    function putLine(text) = Unit
};
```

A handler implements every required operation unless the effect supplies a
default operation body. Operation parameter and result types are inherited from
the effect and checked after handler parameter substitution.

### 8.2 Parameterized handlers

```tulam
handler RefState(initial:s) : State(s) = {
    let cell = newRef(initial);
    function get() = resume(readRef(cell));
    function put(value) = {
        writeRef(cell, value);
        resume(Unit)
    }
};
```

Handler-local bindings are initialized once per handler installation and remain
within its resource scope.

An installation can be intentionally long-lived. A database handler, for
example, may create one pool in a local binding and handle every query in an
application or supervised-service scope before closing that pool in
`finally`. Per-request transactions are separate inner installations; a
borrowed adapter can instead receive a pool owned by an enclosing resource
scope. `handle` never implies per-operation initialization and never creates a
hidden process-global cache.

### 8.3 Normal return transformation

```tulam
handler RaiseToEither : Raise(Error) = {
    return(item) = Right(item);
    function raise(error) = Left(error)
};
```

`return` is contextual inside a handler body, not a global keyword. The clause
receives a normally produced `a` and computes the handler result `b`. It is
optional and defaults to identity. At most one return clause is allowed. A
literal effect operation named `return` is implemented with `function return`.

### 8.4 Scoped `resume`

`resume` is an ordinary binding introduced by handler elaboration. Its type is
the operation result to the handled computation result, including residual
effects. It is available only in resumable operation clauses.

The elaborator counts and checks continuation use across control flow. A handler
that never resumes is abortive. A handler that resumes exactly once is linear.
At-most-once use is affine. Multiple use requires `Many` permission and
duplicable captured resources.

### 8.5 Deep handling

Handlers are deep: invoking `resume` reinstalls the same handler around the
remaining computation. This makes state and interpretation compositional.
Shallow behavior can be expressed by a separate library combinator/handler type;
it is not the default interpretation of `handle`.

### 8.6 Deep finalization

```tulam
handler ManagedFile(path:String) : FileOps = {
    let file = open(path);
    finally() = close(file);
    function read() = resume(readFile(file))
};
```

`finally` is contextual inside a handler body, not a global keyword. The
optional clause returns `Unit`, can use handler parameters and initialized
locals, cannot resume, and contributes its effects to the residual row. At most
one finalizer is permitted. An effect operation literally named `finally` is
implemented with `function finally`.

Finalization is deep: it runs exactly once per dynamic handler installation on
normal completion or any language-observable unwind, including abortive
operations, exception effects, cancellation, and recoverable target failure.
The normal-return arm runs before a normally completing installation exits; the
finalizer still runs if that arm or an operation arm exits nonlocally.

The guarantee excludes failures that no Tulam runtime can observe, including
forced process or container destruction, hardware loss, and `SIGKILL`. A target
provider that reports a recoverable failure through Tulam's effect model must
perform the corresponding unwind and finalization before propagation.

Finalized scopes that own non-duplicable resources are affine. A multi-shot
continuation cannot capture them unless the resource contract supplies explicit
duplication evidence; copying a continuation never licenses duplicate cleanup.

### 8.7 Installation

```tulam
handle computation with SilentConsole
handle computation with RefState(0)
```

Installation creates the handler scope, evaluates parameters and local state,
runs the computation, applies the normal-return arm when appropriate, and
performs deep finalization on observable scope exit.

The unlabelled form must select exactly one compatible effect-row label.
Repeated contracts and explicit selection use one named installation
telescope:

```tulam
handle serve() with {
    console = StdConsole,
    database = PooledDatabase(config),
    transaction = TransactionFromPool
}
```

This is a canonical flat telescope. Entries install left-to-right from
outermost to innermost. Later entries may use earlier installations, and scope
exit unwinds return transformations and finalizers right-to-left. Each field
must name a distinct row label and provide a handler for that exact entry.
Selection is represented by a checked effect-slot identity in Stage-R and is
never repeated by target-specific name matching.

## 9. Handler Typing Rule

For a computation:

```text
m : Eff { label:E | e } a
```

and a handler `H` for `E` that produces `b` and itself uses effects `h`:

```text
handle m with { label = H } : Eff { e union h } b
```

The handled label is removed exactly once. Other labels are preserved. A
handler cannot claim to eliminate an effect whose operation identity it does
not implement.

For an installation telescope `H1, ..., Hn`, typing proceeds as the ordered
nested scopes `H1(H2(...Hn(m)))`. The result type is transformed from the
innermost handler outward, while each handler's implementation effects remain
available to its enclosing prefix.

Handler return transformation and finalization are represented explicitly,
allowing handlers such as exception-to-`Either`, state runners, collectors,
interpreters, and resource scopes. Effects from operation arms, the return arm,
and the finalizer all contribute to `h`.

## 10. Default Handlers

```tulam
handler StdConsole : Console = default { ... };
```

Default handlers are coherent deployment evidence used when no lexical handler
is installed. They do not erase effects from source signatures. There can be at
most one unnamed default for an effect in an effective target/deployment scope;
named alternatives remain selectable explicitly.

Target blocks can provide a target-specific default implementation while
preserving the canonical operation and resumption contracts.

## 11. Actions and Sequencing

```tulam
action copy(path:String, destination:String)
    : Eff { file:FileIO, console:Console } Unit = {
    contents <- readFile(path);
    writeFile(destination, contents);
    putLine("copied")
};
```

Action desugaring is typed and left-to-right:

```text
x <- m; rest     => bind(m, fn(x) = rest)
x = value; rest  => let x = value in rest
m; rest          => bind(m, fn(_) = rest)
last             => last
```

`bind` here is elaborator/core sequencing for effects. It may dispatch to an
explicit `Monad` only when the source type is a monadic value rather than an
`Eff` computation. The two abstractions are related but not conflated.

## 12. Effects Versus Other Abstractions

### 12.1 Effects versus algebras

An algebra supplies operations on values through evidence. An effect operation
may alter control flow or communicate with an environment. A pure `Hash(a)`
instance is an algebra; console output is an effect. Target handlers may use
algebra instances internally.

### 12.2 Effects versus monads

Monads are ordinary type constructors and algebra evidence. Effects are rows on
direct-style computations. A handler may interpret an effect into a monad, and
an action may sequence either after elaboration determines its type, but every
effectful API does not require a monad transformer stack.

### 12.3 Effects versus target capabilities

`Eff { file:FileIO } a` states what a computation can do.
`Handles(t,FileIO)` states where a conforming implementation exists. Placement
requires the evidence but leaves the source effect row intact until a handler is
installed/specialized.

### 12.4 Compile-time derivation effects

`Derivation` is a phase-scoped compile-time effect used by algebra-owned derive
recipes. `requireEvidence` creates a typed evidence obligation and
`rejectDerivation` stops generation with a structured static error. The
compiler is the handler, and the handled result is an ordinary generated
instance.

This does not weaken the runtime effect model. A derive recipe may not perform
runtime I/O, target discovery, mutation, foreign calls, or runtime reflection.
Every `Derivation` request must be handled before Stage-R and is an error if it
reaches RuntimeCore. Inferred evidence requirements remain explicit dictionary
binders when they cannot be discharged at specialization time.

## 13. Standard Effect Shapes

### 13.1 Exceptions

The primitive exception effect contains an abortive raise operation:

```tulam
effect Raise(err:Type) = {
    function raise(error:err) : a
};
```

`catch` is a handler combinator, not an operation that recursively reifies its
own computation. A handler can translate `Raise(err)` to `Either(err,a)`, a
foreign exception, logging plus abort, or another effect.

### 13.2 State

`State(s)` operations resume linearly. A pure state handler can thread state
through continuations; a target handler can use mutable storage. Both implement
the same effect contract but may have different internal effects before
specialization.

### 13.3 Resources

Acquire/use/release is modeled with scoped handlers and affine resources.
Release runs on normal completion, abort, and cancellation according to the
resource contract. Multi-shot continuations cannot capture a non-duplicable
resource unless the resource supplies explicit duplication evidence.

### 13.4 Async and cancellation

Async operations use affine resumptions and structured task scopes. Cancellation
is an effect delivered at defined safe points and propagated by scope. A handler
must not resume a cancelled continuation unless the cancellation policy permits
recovery.

### 13.5 STM

STM operations are handled by a transaction runtime. `retry` aborts the current
attempt and registers dependencies; it does not expose an unrestricted source
continuation. Effects not declared transaction-safe are rejected within an STM
region.

## 14. Laziness Interaction

`Lazy(a)` suspends a pure computation. It does not capture an arbitrary effect
row. Effectful delayed work uses a type such as:

```tulam
Suspend(e,a)
```

whose forcing operation returns `Eff e a` and whose replay/once semantics are
part of its API. This prevents accidental caching or duplication of effects.

Forcing a pure `Lazy` inside STM is safe only if thunk initialization cannot
perform effects and the runtime defines contention/black-hole behavior.

## 15. Target-Specific Compilation

Target handlers use existing target blocks:

```tulam
target native {
    handler NativeConsole : Console = default {
        function readLine() = intrinsic;
        function putLine(text) = intrinsic
    };
};
```

The target planner selects a compatible handler before backend lowering. When a
handler and operation are statically known, specialization replaces the effect
request with the checked handler body and inlines where profitable.

Target implementation cannot broaden the public effect row, weaken operation
types, duplicate an affine continuation, change return transformation, skip or
duplicate observable finalization, or change abort behavior without a different
canonical handler contract.

## 16. Compilation Strategy

### 16.1 Typed effect IR

Stage-R (or its successor) must represent:

```text
EffectCall(effectId, rowLabel, operationId, typeArgs, args, resultType, qualifier)
Handle(effectId, handlerEvidence, body, returnClause, finalizer)
Resume(continuationId, value)
```

Reachable effect constructs cannot remain opaque `ESurface` nodes.

### 16.2 Analysis

Before lowering, the compiler performs:

1. row normalization and inclusion checking;
2. handler resolution;
3. continuation-use/multiplicity analysis;
4. escape analysis for continuations and resources;
5. target capability checking;
6. handler specialization and dead-label elimination;
7. region selection for direct style or CPS.

### 16.3 Lowering choices

- Fully known, non-resumable operations become direct calls/branches.
- Known linear handlers can become ordinary functions with stack-resident state.
- Affine escaping handlers use one-shot continuation objects or segmented stack
  capture.
- Multi-shot handlers use copyable/persistent continuations and enforce resource
  duplication constraints.
- Unknown handlers use explicit evidence tables and a target runtime ABI.

Known lexical handlers spanning a closed recursive or mutually recursive call
graph use one target-neutral local worker in RuntimeCore. Its inputs are a
function selector, one flat n-tuple argument payload, a success continuation,
and an abort continuation. Normal exits select success; abortive operation arms
select abort and thereby skip all pending success continuations. The root
success path applies `return`, the root abort path does not, and one outer
cleanup boundary runs `finally` exactly once for both paths. This worker is
shared lowering, not a native-only ABI, so every target observes the same deep
handler semantics even when its later closure representation differs.

Compiler-generated local bindings that establish a worker or continuation
scope are semantic RuntimeCore bindings. Reification, optimization, and target
lowering must preserve their sequential scope and may eliminate them only after
a capture-safe proof.

Every target provider must agree on observable deep-handler and resumption
semantics even when provider mechanics differ.

## 17. Optimization Rules

An optimization may move or eliminate effectful code only when effect identity,
ordering, handler scope, resumption count, cancellation, and failure behavior are
preserved.

In particular:

- common-subexpression elimination does not merge effect operations;
- dead-code elimination may remove an effect only when the result and effect are
  proven unobservable;
- inlining preserves lexical handler scope;
- target partitioning cannot split a handler from operations it must intercept;
- fallback cannot retry an observed effect without explicit authorization;
- lazy motion cannot cache or duplicate an effectful computation.

## 18. Diagnostics

Diagnostics identify effect and operation declarations, not just method names.
Important errors include:

- unhandled closed-row effect;
- missing/ambiguous default handler;
- handler missing an operation;
- operation type mismatch;
- continuation resumed too many/few times for its qualifier;
- continuation or affine resource escaping scope;
- target lacking handler/capability evidence;
- target handler broadening effects;
- effect forbidden in a transaction or pure lazy thunk.

## 19. Required Conformance Tests

The effect suite must cover:

1. closed and open row inference/unification;
2. row subsumption and duplicate labels;
3. deep nested handlers;
4. parameterized handler state;
5. abortive, linear, affine, and multi-shot resumptions;
6. continuation escape/resource errors;
7. handler return-type transformation;
8. default and lexical handler precedence;
9. action desugaring and evaluation order;
10. target-specific handler equivalence;
11. LLVM native behavioral conformance, plus equivalence for any future
    promoted reference target;
12. interaction with exceptions, laziness, classes, target fallback, async, and
    STM.

Implementation phases and exit criteria are defined in
[ImplementationPlan.md](ImplementationPlan.md).
