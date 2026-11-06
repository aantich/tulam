# Unified Typed Elaboration Design

## 1. Purpose

This document defines the implementation architecture connecting tulam's rich
surface language to backend-neutral core IR. It does not define surface syntax;
that belongs to [LanguageReference.md](LanguageReference.md). It refines the
semantic requirements in [LanguageDesign.md](LanguageDesign.md) into compiler
data and pass invariants. The canonical stage graph and ownership rules are
defined by [CompilerArchitecture.md](CompilerArchitecture.md); this document
cannot introduce an alternate path.

The central rule is:

> Bidirectional elaboration establishes each semantic fact once and emits one
> typed module plus its source-indexed facts. Typed analyses and the opaque
> `CheckedModule` gate certify that result; Stage-R projection copies it
> mechanically. No later pass rediscovers semantics from source-shaped IR.

## 2. Why a Unified Elaboration Boundary

The current compiler historically spread semantic decisions across type
checking, type annotation, monomorphization, CLM conversion, and individual
backends. That works for simple polymorphism but becomes fragile when the same
call may involve:

- dependent Pi substitution;
- Sigma witnesses and existential scope;
- implicit structure evidence;
- nominal subtype coercion;
- dynamic method dispatch;
- effect operations and resumptions;
- representation conversion;
- laziness;
- a target implementation variant.

These are not backend guesses. They must be resolved, represented, or preserved
at one typed boundary.

## 3. Compiler Layers

```text
DocumentSnapshot
  -> lossless syntax
  -> source-shaped HIR
  -> module/declaration index
  -> resolved HIR with stable identities
  -> bidirectional elaboration and source-indexed facts
  -> typed semantic analyses
  -> ElaborationDb
  -> opaque CheckedModule seal
  -> mechanical closed Stage-R projection and verification
  -> canonical executable pipeline
```

Every compiled target crosses this boundary. Providers cannot consume Surface
or mutable compiler environment state directly.

Source-shaped HIR retains ergonomic constructs. Stage-R may not retain an
`ESurface` or equivalent escape hatch in a compilable declaration. Planning,
RuntimeCore lowering, and providers may not invoke elaboration to reconstruct
missing Stage-R.

## 4. Stable Identity

Names are presentation. Semantic operations use stable IDs:

```haskell
newtype BinderId      = BinderId Word64
newtype DeclId        = DeclId Hash
newtype InstanceId    = InstanceId Hash
newtype EffectId      = EffectId Hash
newtype OperationId   = OperationId Hash
newtype ClassId       = ClassId Hash
newtype MethodId      = MethodId Hash
newtype TargetImplId  = TargetImplId Hash
newtype ReprId        = ReprId Hash
```

Local binder IDs are unique within a module elaboration. Exported IDs are based
on canonical module identity and declaration identity, not source-map offsets.
Artifact hashes additionally include implementation, target profile, ABI, and
compiler-version inputs.

## 5. Binder Model

Every binder records:

```haskell
data Binder = Binder
  { binderId           :: BinderId
  , binderName         :: Maybe Name
  , binderType         :: ElabType
  , binderExplicitness :: Explicitness   -- Explicit | Implicit
  , binderRelevance    :: Relevance      -- Runtime | Erased
  , binderMultiplicity :: Multiplicity   -- One | Affine | Many
  , binderSpan         :: SourceSpan
  }
```

Explicitness controls source application, relevance controls runtime retention,
and multiplicity controls use. These axes must not be encoded in binder names or
collapsed into a Boolean.

## 6. Unified Type Representation

The checker needs at least:

```haskell
data ElabType
  = TUniverse Level
  | TVar BinderId
  | TMeta MetaVar
  | TCon DeclId [ElabTerm]
  | TPi Telescope ElabType
  | TTuple Telescope
  | TRecord Row
  | TEffect Row ElabType
  | TLazy ElabType
  | TClass ClassId [ElabTerm]
  | TEq ElabTerm ElabTerm ElabType
```

Types contain terms because dependent types require them. A separate
`type -> type` substitution is insufficient. Rows, levels, and term
metavariables may use specialized solvers, but all substitutions feed one
zonking/finalization operation.

## 7. Terms and Calls

Representative Stage-R terms:

```haskell
data ElabTerm
  = EVar BinderId ElabType
  | EGlobal DeclId ElabType
  | ELam Telescope ElabTerm ElabType
  | EApp ElabCall [ElabArg] ElabType
  | ELet Binder ElabTerm ElabTerm ElabType
  | ECon DeclId [ElabArg] ElabType
  | ECase ElabTerm [ElabAlternative] ElabType
  | ETuple [ElabTerm] TelescopeLayout ElabType
  | EUnpack [Binder] Binder ElabTerm ElabTerm ElabType
  | EProject ElabTerm Label ElabType
  | ECoerce Coercion ElabTerm ElabType
  | EEffect OperationId [ElabArg] ElabType
  | EHandle HandlerRef ElabTerm ElabType
  | EResume ElabTerm ElabType
  | EDelay ElabTerm ElabType
  | EForce ElabTerm ElabType
  | ERepr ReprId Direction ElabTerm ElabType
```

Every node carries its checked type. Important coercions and operations are
explicit nodes so optimization cannot mistake them for definitional equality.

Calls carry semantic intent:

```haskell
data ElabCall
  = DirectCall DeclId
  | EvidenceCall DeclId [EvidenceRef]
  | MethodCall MethodId DispatchMode
  | HandlerCall OperationId
  | IntrinsicCall IntrinsicId
```

Target selection is deliberately absent. Stage-R describes the canonical
program. Target planning later chooses an implementation for canonical IDs.

## 8. Proper Pi Elaboration

For `f : (x:A) -> B(x)` and argument `u`:

1. infer or check `u : A'`;
2. solve definitional equality between `A'` and `A`, or construct an explicit
   subtype coercion `c : A' -> A`;
3. use the accepted argument term `u'` (`u` or `c(u)`);
4. compute the result type as capture-avoiding `B[x := u']`;
5. normalize as required by checking, not by unbounded eager reduction.

Substituting `typeOf(u)` is invalid. Substituting the static supertype in place
of the term is also invalid. OOP ergonomics come from the explicit coercion term.

Implicit Pi binders are solved using metavariables/evidence search. Erased Pi
arguments remain present in Stage-R until all dependent uses have been resolved;
runtime lowering may then erase them.

## 9. Proper Sigma Elaboration

For a telescope, introduction checks fields left to right and substitutes every
accepted field term into all later field types. `(x:A) * B(x)` is the two-field
case. Elimination introduces the selected witness binders and dependent payload
into the body scope.

The escape check rejects a result whose type mentions an existential witness
outside its scope. Retained witnesses are laid out in flat telescopes; erased
witnesses have no runtime field but remain available during elaboration and
specialization.

Existential target discovery and first-class evidence use this same mechanism.
There is no nested-pair package representation after elaboration. Existential
abstraction is metadata and scope over an ordinary typed telescope.

## 10. Equality, Unification, and Subtyping

These relations remain distinct:

### Definitional equality

Normalization, alpha-equivalence, beta reduction, projection, and explicitly
approved transparent unfolding. It can discharge conversion without runtime
code.

### Unification

Solves metavariables subject to scope, occurs, level, row, and relevance checks.
It is an implementation technique used by inference, not the definition of
subtyping.

### Nominal subtyping

Uses the class inheritance graph and variance rules. Success emits a
`Coercion`; it does not rewrite the argument's identity or make unrelated types
definitionally equal.

### Representation conversion

Uses selected `repr` evidence and emits `ERepr`. It may allocate or compute and
is never part of unification.

## 11. Universes and Normalization

Universe inference generates inequalities such as `l1 < l2` and
`max(l1,l2) <= l3`. Cumulativity permits a term in `U l` where `U (l+1)` or a
higher universe is expected, represented as a checked lift rather than arbitrary
unification of universe constants.

Normalization should use a typed normalization-by-evaluation or equivalent
engine with:

- stable binder environments;
- transparency controls for opaque declarations;
- memoization;
- fuel/diagnostics for non-normalizing erroneous input;
- no execution of general runtime effects;
- target-independent semantics.

Termination checking governs which definitions may unfold during type checking.
A partial runtime function is not automatically available to definitional
equality.

## 12. Evidence Elaboration

Each structure instance elaborates to a typed evidence value with an
`InstanceId`. A declaration with `requires C(a)` receives an implicit Pi binder
for that evidence. Resolution produces explicit evidence references before
Stage-R closes.

Coherence rules:

1. one most-specific visible instance per obligation and target context;
2. lexical instances shadow only under explicit language rules;
3. target variants refine canonical instance IDs rather than introducing a
   competing semantic instance;
4. overlapping or ambiguous candidates are errors;
5. specialization preserves which evidence was selected.

Evidence can be passed, stored, returned, or packed with a hidden type in Sigma.
Monomorphization may erase or inline evidence only after its identity is fixed.

## 13. Laws

A law elaborates to:

```haskell
data LawRecord = LawRecord
  { lawDecl       :: DeclId
  , lawProposition :: ElabType
  , lawEvidence   :: Maybe ElabTerm
  , lawStatus     :: LawStatus
  }
```

`LawStatus` distinguishes declaration, tested evidence, proof, trusted axiom, and
compiler-validated intrinsic evidence. Property-test generators and test budgets
are artifact metadata, not terms in definitional equality.

The optimizer queries a policy such as `mayAssume lawStatus optimizationClass`.
It never treats every parsed `law` as `Refl`.

## 14. Effects and Resumptions

Effectful types carry normalized rows. Operations elaborate to `EEffect`; handler
scope elaborates to `EHandle`; a handler clause receives a scoped resumption
binder whose multiplicity follows the effect qualifier.

After typing, an effect analysis chooses among:

- direct calls for fully known target handlers;
- local jumps/state machines for non-escaping affine handlers;
- selective CPS for general resumptions;
- runtime handler frames where dynamic handling remains necessary.

All choices preserve deep-handler semantics. The backend may not silently switch
to shallow handling.

## 15. Classes and Methods

Class values use nominal `ClassId` identity in Stage-R. Field projection and
method dispatch refer to stable field/method IDs, not source strings. Override
checking resolves one canonical virtual slot. `Self` is elaborated relative to
the class binder and method receiver.

The same typed method contract can lower to:

- a native/managed virtual method;
- a JavaScript/TypeScript class method;
- a C++ class method;
- a portable object layout and dispatch table;
- a closed-world tag switch in a provider runtime.

The selected representation is a target concern. Public nominal identity,
subtyping, method types, visibility, and effects are not.

## 16. Laziness

`~expr` has already desugared to `delay`; Stage-R records `EDelay` and `EForce`.
Demand analysis may remove redundant thunks or forces only when it preserves
observable effects, exception memoization, sharing, and termination behavior.

The runtime core needs a thunk operation with states equivalent to unevaluated,
evaluating, evaluated, and failed. Multithreaded targets add atomic ownership and
waiter coordination without changing the Stage-R type.

## 17. Target Planning Boundary

Placement clauses and module defaults elaborate to metadata attached to
canonical declarations, not term-level target switches. After Stage-R closes,
the target planner:

1. infers capability/effect/representation requirements;
2. enumerates permitted target profiles and live-discovery paths;
3. selects target implementation refinements for canonical IDs;
4. partitions the call graph into target regions;
5. inserts explicit transfer and residence operations;
6. builds fallback paths only at legal replay boundaries;
7. emits a typed `CompilationPlan` for backend lowering.

Target variants are type-checked against the canonical elaborated contract.
Their implementation IDs affect artifact identity but not the declaration's
semantic ID.

## 18. Finalization Invariants

A declaration is ready to leave typed elaboration and enter explicit typed
semantic analyses only if:

1. all term, type, row, universe, and effect metavariables are solved or validly
   generalized;
2. all binders have stable IDs and complete metadata;
3. every node has a checked type and source origin;
4. Pi applications contain the accepted n-ary argument terms;
5. every product and lambda parameter list is a canonical telescope, with no
   compiler-generated nested pair chain;
6. existential scopes are explicit so the separate escape analysis can certify
   them;
7. all evidence obligations are resolved or explicit parameters;
8. all subtype uses contain explicit coercions;
9. all effect operations, handlers, repr conversions, delay, and force points are
   explicit;
10. no surface AST escape node remains;
11. completeness is explicit; no declaration reaches an artifact until all
    required analyses pass and the `CheckedModule` gate seals it.

Assertions for these invariants should run in debug/test builds at every pass
boundary.

## 19. Migration Strategy

Migration should be incremental but one-way:

- approve one complete stage contract in dependency order;
- introduce its representation, verifier, and architecture tests;
- adapt exactly one predecessor and one successor;
- keep semantic and backend differential tests during the switch;
- delete the superseded representation path before starting the next stage;
- reject new compiler features that bypass the stage graph or strict seal.

Scheduling, phase ownership, and acceptance gates are defined only in
[ImplementationPlan.md](ImplementationPlan.md).
