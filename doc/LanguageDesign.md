# tulam Unified Language Design

## 1. Purpose and Scope

This document defines the semantic architecture of tulam. The corresponding
surface syntax is defined by [LanguageReference.md](LanguageReference.md), and
heterogeneous compilation and execution are defined by
[TargetDesign.md](TargetDesign.md).

tulam is a strict-by-default, dependently typed, functional and object-oriented
language intended to cover mathematical programming, systems work, managed and
web platforms, user interfaces, services, and heterogeneous high-performance
computation without splitting those domains into separate sublanguages.

The ambition is broad, but the core must remain small and compositional:

1. Values are built from flat tuples, tagged alternatives, primitive values,
   functions, objects, and explicit runtime resources.
2. Pi types describe functions and universal dependencies.
3. Sigma types describe dependent data and existential packages.
4. Structures describe reusable evidence; algebras and morphisms are disciplined
   specializations of structures.
5. Effects describe observable operations without fixing their implementation.
6. Classes describe nominal objects and subtype relationships.
7. Representations and targets describe how semantic programs become efficient
   artifacts and where those artifacts may execute.

The tuple-lambda invariant is semantic, not merely a layout optimization.
Lambdas bind an n-ary parameter telescope and applications provide an n-ary
argument tuple. Data products are n-ary telescopes. No semantic IR may replace
an n-tuple with compiler-generated nested binary pairs.

Performance metadata, target availability, and object layout must not alter the
meaning of a pure source function. They may select equivalent implementations.

## 2. Design Principles

### 2.1 One semantic language

There is no separate GPU language, remote language, theorem language, or object
language. Restrictions of a concrete target are expressed through capabilities,
representations, effects, and target implementation contracts.

### 2.2 Ordinary calls stay ordinary

Library authors may attach placement policy to declarations. Application code
calls those declarations normally. Placement is not repeated at every call site.

### 2.3 Abstractions remain orthogonal

- A class hierarchy is not an algebra hierarchy.
- An effect is not a target capability.
- A representation is not an implicit semantic conversion.
- A transfer is not a representation cast.
- A law is not automatically a proof.
- A placement policy is not part of a mathematical function result.

Orthogonal concepts may be related by evidence and elaboration, but are not
collapsed into one overloaded feature.

### 2.4 Soundness is normative

The batch compiler accepts only programs that pass all required static checks.
An interactive environment may offer recovery or warning modes, but artifacts
produced from such a session are not valid language artifacts until strict
checking succeeds.

### 2.5 Explicit cost boundaries

Potentially expensive or semantically significant boundaries are visible in
types or declarations:

- `Lazy(a)` distinguishes suspended from evaluated data.
- effect rows distinguish pure from effectful computations.
- target policies are declaration metadata.
- `Transfer` distinguishes movement between target handles.
- `repr` casts are explicit in user expressions.
- downcasts are checked operations returning an option or effect.

The compiler may eliminate these boundaries but does not invent observable
ones silently.

## 3. Core Calculus

### 3.1 Universes

The universe hierarchy is cumulative:

```text
Type  = U(0)
Type1 = U(1)
Type2 = U(2)
...
```

If `A : U(i)` and `i <= j`, then `A : U(j)`. Universe levels are expressions
built from constants, variables, successor, and maximum. Level polymorphism is
part of the core even where the surface syntax can infer it.

Universe constraints are solved explicitly. Cumulativity is a directed
subtyping relation between universes, not symmetric unification.

### 3.2 Binders

Every core binder records:

- a name or anonymous marker;
- a domain type;
- explicit or implicit visibility;
- runtime relevance (`erased` or `retained`);
- multiplicity (`0`, `1`, `?`, or unrestricted);
- source information.

The first implementation may infer relevance and multiplicity and expose only
existing explicit/implicit syntax. The information belongs in the core now so
effects, resources, concurrency, and erasure do not require a later redesign.

Suggested meanings are:

| Quantity | Meaning |
|----------|---------|
| `0` | compile-time only; erased |
| `1` | consumed exactly once |
| `?` | consumed at most once |
| unrestricted | may be used any number of times |

No quantity syntax becomes normative until it is added to the language
reference. Libraries must not depend on undocumented binder notation.

### 3.3 Proper Pi types

`(x:A) -> B(x)` is a dependent function type. Application obeys the ordinary
dependent rule:

```text
f : (x:A) -> B(x)    a : A
---------------------------
        f(a) : B(a)
```

The argument term `a`, not merely its inferred type, is substituted into the
codomain. Capture-avoiding substitution, alpha equivalence, normalization, and
conversion checking are required.

`A -> B` is `(_:A) -> B` where the codomain does not depend on the binder.
`forall` is surface syntax for an implicit, normally erased Pi binder; it is not
a separate core quantifier.

Subtyping does not change Pi substitution. If a subtype value is accepted for
a supertype domain, elaboration inserts an explicit coercion term and substitutes
that term. This preserves both dependency and target-native static typing.

### 3.4 Proper Sigma types and telescopes

`(x:A) * B(x)` is the two-field dependent-product view of a telescope. Values
consist of a witness `a:A` and a component of type `B(a)`. `exists` hides one or
more telescope witnesses, with elimination enforcing witness abstraction and
escape checks.

Multi-field products are represented as flat telescopes:

```text
(x1:A1, x2:A2(x1), ..., xn:An(x1,...,xn-1))
```

This sequence is the canonical semantic representation. The parser, checker,
Stage-R, specialization, runtime core, and backend layout contract preserve its
arity and field identity. Projection of field `i` has the declared field type
after substituting all preceding projected values. Nested pairs arise only from
explicitly nested source tuples.

Sigma support is complete only when the compiler implements:

1. introduction checking;
2. dependent projection;
3. pattern and `unpack` elimination;
4. skolemization and escape checking for existentials;
5. alpha-equivalent unification;
6. normalization after substitution;
7. relevance-based witness erasure;
8. LLVM native representation/layout conformance; any future promoted reference
   target must satisfy the same observable contract.

### 3.5 Equality and conversion

Definitional equality is normalization plus alpha equivalence. It includes
beta reduction, projections of known tuples, reducible type-level functions,
and approved representation-independent computation. It does not execute
arbitrary effects.

Propositional equality is an ordinary indexed type whose constructors may only
be produced when their typing rules succeed. The compiler must never create
`Refl` merely because a declaration was written with `law` syntax.
Eliminating `PropEq(a,x,y)` by matching `Refl` introduces the branch-local
refinement `x = y`; it may rewrite arbitrary dependent indices in that branch,
but cannot make definitionally distinct concrete endpoints equal.

### 3.6 Induction, positivity, and termination

Strict positivity is required for inductive types used in types or proofs.
Termination is required for computation performed during type checking.
General runtime recursion remains available, but a non-total function cannot be
silently evaluated as definitional equality.

The core therefore distinguishes total/type-level definitions from unrestricted
runtime definitions. This distinction may initially be inferred and checked by
the compiler; future surface modifiers must preserve the same semantics.

## 4. Structures, Algebras, and Morphisms

### 4.1 General structures

A `structure` is a parameterized contract whose instances provide evidence.
It is tulam's general multi-parameter typeclass mechanism and may depend on
types or values.

Evidence is represented explicitly in typed core. Instance search is an
elaboration mechanism that supplies evidence arguments; it is not an untyped
name-rewriting pass.

### 4.2 Algebras

An `algebra` (or `trait`) is a structure centered on one carrier, which may be a
higher-kinded carrier. The distinction communicates laws and intended
composition but does not add a separate runtime object model.

Examples include numeric structures, collections, `Target(t)`, and
`Portable(a)`.

### 4.3 Morphisms and bridges

A `morphism` (or `bridge`) is a structure describing a directional relationship
between two or more indexed domains. Examples include `Convertible`, `Embed`,
`Iso`, and cross-target `Transfer`.

Morphism instances are not globally composed merely because their endpoints
match. Composition can be ambiguous, lossy, expensive, effectful, or cyclic.
Routes are selected through explicit categorical composition or a named policy
with a coherence rule.

### 4.4 Coherence

For every implicit obligation, resolution must select one coherent witness in
the current lexical and target context. Named instances can disambiguate
intentional alternatives. Target overlays may replace an implementation only
when they preserve the canonical contract.

Instance resolution order is deterministic and included in interface checking.
No backend may silently choose a semantically different algebra instance.

### 4.5 Higher-order evidence

Structures and their dictionaries are first-class after elaboration. They may be
packed in Sigma values, passed explicitly, returned, or stored. Ordinary
`requires` syntax requests implicit evidence and remains the concise common case.

This supports values such as:

```tulam
type SomeMonoid = (a:Type) * Monoid(a);
```

without inventing a separate module or object feature.

### 4.6 Procedural derivation

Derivation is an algebra-owned compile-time program that consumes checked
semantic type structure and produces ordinary evidence. The compiler does not
attach universal structural behavior to declarations merely because an
operation is named `==`, `compare`, `show`, or `hash`.

A derivation recipe traverses one canonical n-ary parameter/constructor/field
telescope, may request field evidence through the compiler-handled
`Derivation` effect, and may reject generation with a structured error. Closed
requests resolve during derivation. Requests depending only on parameters of
the instance head become inferred requirements; any escaping local type is an
error. An explicit `requires` list is checked against these inferred
obligations.

The generated members are rechecked and enter the normal evidence/coherence
pipeline. Compile-time reflection handles, derivation operations, and
structural plan primitives cannot survive into executable core. See
[ReflectionDesign.md](ReflectionDesign.md).

## 5. Laws

### 5.1 Meaning of `law`

A law is a named, typed proposition associated with a structure. It records an
intended invariant and can support documentation, instance validation,
generated property tests, specialization checks, and eventually proofs.

Writing a law does not prove it.

### 5.2 Validation levels

The compiler records one of these statuses for each law/instance pair:

| Status | Meaning |
|--------|---------|
| unchecked | declaration is well typed only |
| tested | generated and/or supplied tests have passed |
| trusted | a package boundary explicitly assumes the law |
| proved | a proof term checks against the proposition |

The default source `law` declaration is well-typed and testable. Trust belongs
in package/build metadata or a future explicit construct, not in an accidental
desugaring.

### 5.3 Optimization safety

An optimizer may use only:

- definitional equalities;
- compiler-owned primitive facts;
- proved laws; or
- explicitly trusted laws allowed by the build policy.

Tested laws are useful evidence but are not a sound rewrite license. Floating
point instances must not inherit exact ring laws unless their semantics really
satisfy them or a relaxed algebra is used.

## 6. Representations and Conversion

### 6.1 Semantic types versus storage

A semantic type has one language meaning and may have several target-suitable
representations. Representation selection is an implementation concern except
at explicit `as` casts and foreign boundaries.

`repr A as R` is compiler-recognized sugar for representation evidence:

- a total round-trip mapping provides `Representation(A,R)` extending `Iso(A,R)`;
- a restricted mapping provides an embedding with an explicit validity domain;
- a one-way lossy conversion is `Convertible`, not a representation identity.

### 6.2 Repr coherence

A default representation is selected per target profile and specialization
context. Multiple candidates require an explicit default or named selection.
Representation chains are considered only through coherent, costed route
selection; the compiler does not compose arbitrary morphisms globally.

### 6.3 Casts

`expr as T` requests a known representation boundary. It never performs an OOP
downcast and never means an arbitrary type coercion. Upcasts are inserted by
subtyping elaboration; downcasts are ordinary checked library/intrinsic
operations returning `Maybe(T)` or an explicit effect.

### 6.4 Transfer

Representation conversion changes storage interpretation. Transfer moves or
recreates a value between target handles and may involve allocation, transport,
serialization, or failure. It is modeled by a `bridge`, may carry effects, and
is selected by target planning rather than hidden inside `as`.

### 6.5 Semantic reflection versus layout

`TypeRep(a)` witnesses a checked semantic type. Scope- and universe-indexed
`TypeCode`, `TypeView`, `DataShape`, and `DataCode` support compile-time
inspection and safe data-declaration transformation. They contain semantic
identities, Pi types, effects, and flat telescopes, never target size,
alignment, offsets, object headers, or instructions.

Computed `DataCode` declarations materialize before ordinary static checking
and therefore cannot establish a privileged route to a backend. Private and
opaque declarations restrict exported semantic shape. Explicit runtime
`RuntimeTypeRep(a)` exposes only closed semantic metadata and is not an escape
hatch to compile-time codes.

Each target separately freezes an internal `LayoutRep` from semantic identity
and selected `repr` evidence. Portable reflection and derivation cannot inspect
that provider artifact.

## 7. Evaluation and Laziness

### 7.1 Default evaluation

tulam is strict by default. Function arguments and data fields are evaluated
unless their types explicitly contain `Lazy` or another suspension type.

### 7.2 Full explicit laziness

`Lazy(a)` is a memoized call-by-need computation producing `a`. `~expr` creates
a `Lazy(a)`, and `force` is an ordinary typed operation. There is no implicit
coercion from `Lazy(a)` to `a`, including during pattern matching.

Lazy values support recursion, infinite data, exception caching semantics,
black-hole detection, and eventual thread-safe forcing. Pure suspension and
effectful suspension are distinct:

- `Lazy(a)` memoizes a pure computation;
- an effectful suspended computation uses an effect-indexed type such as
  `Suspend(e,a)` and makes replay/once semantics explicit.

Demand analysis may remove thunks or evaluate them early only when observational
equivalence is preserved.

## 8. Effects

### 8.1 Effect rows

An effectful computation has type `Eff { labels | row } a`. Rows are unordered,
support open tails, and participate in unification and subsumption. A pure value
is equivalent to an empty effect row, but the typed core retains enough
information for checking and optimization.

Effect operations introduce labels. Function composition unions rows. A handler
eliminates exactly the label it handles and contributes the effects of its own
implementation.

### 8.2 Handlers and resumptions

Handlers are deep by default: resumed computation remains under the handler.
The continuation is represented explicitly in typed core and is available in a
handler clause as an ordinary scoped `resume` binding.

A handler has an identity-by-default normal-return arm and may transform the
handled result type explicitly. It may also own a deep finalizer. The finalizer
is part of the dynamic handler scope, contributes its effects to the residual
row, and runs once on every language-observable unwind. Catastrophic target
loss that the runtime cannot observe is outside this guarantee. Resource-bearing
finalized scopes remain affine unless their resource contract supplies explicit
duplication evidence.

Every handled effect is identified by a checked row slot, not merely by its
effect contract. The concise unlabelled installation form is valid only when
the contract selects one slot. A named installation telescope can select
several slots, including repeated instances of the same contract. Its fields
are flat and ordered outermost-to-innermost: initialization and dependency flow
left-to-right, while return transformation and finalization unwind
right-to-left. Closed typed elaboration retains slot identities so shared
effect lowering and target providers never rediscover installations by source
name or effect-type coincidence.

Resumption usage is qualified:

| Qualifier | Continuation use |
|-----------|------------------|
| `Abort` | never resumes |
| `Linear` | resumes exactly once |
| `Affine` | resumes at most once |
| `Many` | may resume multiple times |

The safe default upper bound is `Affine`. The compiler infers narrower behavior
where possible. `Many` must be declared because it affects resource safety,
continuation representation, and optimization.

### 8.3 Direct-style implementation

Effect syntax does not prescribe one runtime representation. Compilation uses:

- static evidence passing and direct calls where handlers are known;
- selective CPS for resumable regions;
- segmented stacks or equivalent runtime continuations where required;
- direct platform calls after target handler specialization.

Pure and statically handled one-shot code must not pay a universal continuation
or heap-allocation tax.

### 8.4 Effects and targets

An effect row states what a computation may do. `Handles(t,e)` evidence states
that target `t` can implement effect `e`. Placement checks the relationship but
does not rewrite effects into capabilities or capabilities into effects.

Target-specific handlers must satisfy the same operation types and resumption
contract as the canonical effect declaration. They must also preserve normal
return transformation, deep finalization, residual effects, and observable
unwind behavior. A provider may map these semantics to native exceptions,
tasks/promises, direct calls, CPS, or runtime frames, but that representation is
not part of the surface language or semantic effect identity.

## 9. Classes and Nominal Subtyping

### 9.1 First-class language concept

Classes are a first-class source and core concept, not syntax sugar for records
or algebras. A class defines:

- nominal identity;
- fields and construction;
- dynamic, static, final, and overriding methods;
- a single implementation-inheritance parent in the initial model;
- nominal subtype relationships;
- optional algebra implementations.

Target backends map portable classes to their native object mechanisms whenever
the target provides one: .NET classes, JavaScript/TypeScript classes, C++
classes, or an equivalent object ABI.

### 9.2 `Self` and method typing

`Self` denotes the dynamic class being defined and supports sound inherited
method signatures. Method lookup is nominal and dynamic unless the method is
static/final or devirtualization proves a unique receiver.

An ordinary parameter type remains its declared static type inside a function.
This is implemented with explicit subtype coercions, not by violating dependent
Pi substitution.

### 9.3 Classes and algebras

Algebras provide structural behavioral contracts and static evidence dispatch.
Classes provide nominal identity and dynamic dispatch. `implements` constructs
algebra evidence from compatible explicit class methods and applicable
structure defaults, subject to ordinary coherence checking. It never silently
selects structural derivation. An explicit `instance Algebra(Class) = derive`
requests structural behavior and is permitted only for a sealed leaf class.
Neither hierarchy replaces the other.

### 9.4 Target mapping

The portable class declaration is canonical. Target blocks may provide foreign
bindings, method implementations, representations, and ABI metadata, but may
not change the public fields, method Pi types, effects, override relationships,
or laws.

`repr` is used only when automatic native mapping is insufficient. Portable
classes do not require programmers to write target mappings for every backend.

## 10. Concurrency and Mutable State

Concurrency is built from effects and scope-indexed library types rather than a
disconnected language mode. The semantic foundation includes:

- structured task scopes;
- cancellation and failure propagation;
- channels with direction and ownership;
- mutable references and arrays;
- STM with transaction-local effects;
- actors and supervision as libraries;
- parallel collection combinators selected through target policy.

Scope tokens use Pi/Sigma abstraction so tasks and resources cannot escape their
lifetime. Multiplicity records ownership where required. `Task(s,a)`, `TVar(h,a)`,
and channel endpoints therefore fit the core without later syntax changes.

The first runtime may use OS threads and work stealing. Scheduler choice is a
target implementation detail, not part of task semantics.

## 11. Target Integration

Functions may carry placement metadata, but their semantic Pi type and effect
row remain canonical. Target variants must refine one canonical declaration and
pass equivalence checks described in [TargetDesign.md](TargetDesign.md).

The typed core records:

- semantic declaration identity;
- inferred capability requirements;
- representation obligations;
- effect requirements;
- optional placement policy;
- target implementation alternatives.

Target planning happens after semantic elaboration and before target-specific
lowering. It cannot repair an ill-typed source program.

## 12. Compilation Invariants

Every backend consumes the same elaborated semantics. Before backend lowering:

1. all names are resolved;
2. every expression has a checked type;
3. dependent applications contain term substitutions;
4. implicit structure obligations have explicit evidence or a reported error;
5. subtype uses contain explicit coercions;
6. effects and handler elimination are explicit;
7. relevance and multiplicity are recorded;
8. representation and transfer boundaries are explicit;
9. target variants are checked against canonical declarations;
10. no fabricated proof terms remain;
11. every nominal declaration has one target-neutral semantic descriptor;
12. computed data and derivation finish before Stage-R, leaving no compile-time
    reflection or derivation operation in executable core; and
13. target `LayoutRep` cannot alter semantic identity or derived behavior.

Stage-R or its successor is the authoritative elaborated IR. A generic
`ESurface` escape hatch is permitted only for nodes proven irrelevant to a
backend. Reachable opaque nodes are compiler errors, not warnings.

## 13. Semantic Identity and Reproducibility

The semantic identity of a declaration includes its normalized source contract,
body, effects, evidence requirements, laws, and referenced semantic identities.
Placement preference does not change mathematical identity.

Compiled artifact identity additionally includes:

- target profile and ABI;
- selected implementations and representations;
- specialization and shape information;
- trusted-law policy;
- compiler/runtime version;
- deployment policy where it changes emitted dispatch.

This split permits one semantic function to have many reproducible target
artifacts without pretending those artifacts are different source functions.

## 14. Explicit Non-Goals

- Theorem proving is not a near-term product goal. The type system remains
  logically coherent and permits proofs, but laws first support contracts and
  testing.
- Target selection is not encoded with GPU/CPU keywords.
- There is no expression-level conditional compilation construct.
- Arbitrary implicit numeric or representation conversions are not inserted.
- Multiple inheritance of class implementation is not required initially;
  multiple algebra/interface conformance is supported.
- Transparent laziness is not supported; laziness is explicit in types.
- Distributed transactions and CRDTs are libraries built after local effects,
  concurrency, transfer, and failure semantics are stable.

## 15. Decision Summary

The following decisions are closed and normative:

1. Proper Pi application substitutes terms.
2. Sigma types are proper dependent products with flat runtime telescopes.
3. Strict checking defines valid programs.
4. Laws are not proofs by declaration.
5. Morphisms are not globally auto-composed.
6. Effects use rows, deep handlers, and qualified resumptions.
7. Laziness is fully supported but explicitly typed.
8. Classes and algebra evidence are orthogonal first-class concepts.
9. Subtyping elaborates explicit coercions.
10. Compilation and execution targets use one abstract target model.
11. Placement belongs on declarations/policies, not ordinary call sites.
12. Runtime discovery uses Sigma packages rather than a new existential feature.
13. Concurrency and STM are designed on effects, scopes, and multiplicity.
