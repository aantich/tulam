# Core Type Theory Design

## 1. Scope

This document refines the core calculus specified in
[LanguageDesign.md](LanguageDesign.md). Surface spelling is owned by
[LanguageReference.md](LanguageReference.md). Implementation status and phase
ordering are owned by [ImplementationPlan.md](ImplementationPlan.md).

The core is a cumulative Calculus of Constructions extended with:

- flat dependent products/telescopes;
- inductive families and GADTs;
- explicit algebra/structure evidence;
- nominal class types and explicit subtype coercions;
- row-polymorphic effects and qualified continuations;
- relevance and multiplicity annotations;
- target-neutral representation and placement metadata.

The theorem-proving experience is not a near-term priority, but type checking
must remain logically coherent enough that equality, laws, and dependent
programs cannot be justified by fabricated terms.

## 2. Universes

```text
Level ::= constant(n) | variable(name) | succ(Level) | max(Level,Level)
Type  = U(0)
Type1 = U(1)
...
```

Formation rules use maximum levels:

```text
A : U(i)    B : U(j)
--------------------
(x:A) -> B : U(max(i,j))

A : U(i)    B : U(j)
--------------------
(x:A) * B : U(max(i,j))
```

Universes are cumulative: `U(i) <= U(j)` when `i <= j`. Cumulativity is solved
as a directed constraint. The unifier must not treat every pair of universe
levels as symmetric equality.

Level variables are generalized and instantiated like other implicit binders,
with a dedicated level constraint solver for `<=`, equality, successor, and
maximum.

## 3. Core Binders

Each binder carries:

```text
Binder
  name          optional source name
  type          domain expression
  visibility    explicit | implicit
  relevance     erased | retained
  multiplicity  zero | one | affine | unrestricted
  source        source information
```

Binder names are irrelevant modulo alpha equivalence. Relevance controls
runtime erasure; multiplicity controls legal variable use and continuation or
resource duplication. Neither property is inferred from capitalization or
ad-hoc `Type` checks after elaboration.

## 4. Pi Types

### 4.1 Formation and application

```text
Gamma, x:A |- B : U(j)
Gamma |- A : U(i)
-----------------------------
Gamma |- Pi(x:A).B : U(max(i,j))

Gamma |- f : Pi(x:A).B
Gamma |- a : A
------------------------
Gamma |- f a : B[x := a]
```

Substitution is capture avoiding and substitutes the elaborated argument term.
Substituting `typeOf(a)` is incorrect whenever `B` depends on the value of `x`.

### 4.2 Conversion checking

Application checks the argument against the normalized domain. If checking uses
nominal subsumption, elaboration creates `Coerce(a, proof)` with the declared
domain type; the codomain receives that coercion term. This gives an OOP body
the expected static interface without violating dependency.

### 4.3 Implicit and erased Pi

`forall` and structure requirements elaborate to implicit Pi binders. Type,
level, proof, and compile-time evidence binders are erased only when relevance
analysis proves no runtime component remains. A structure dictionary containing
runtime methods is retained even if supplied implicitly.

## 5. Sigma Types and Telescopes

### 5.1 Formation and introduction

```text
Gamma |- A : U(i)
Gamma, x:A |- B : U(j)
--------------------------------
Gamma |- Sigma(x:A).B : U(max(i,j))

Gamma |- a : A
Gamma |- b : B[x := a]
--------------------------------
Gamma |- {a,b} : Sigma(x:A).B
```

### 5.2 Elimination

For `p : Sigma(x:A).B`:

```text
fst(p) : A
snd(p) : B[x := fst(p)]
```

A flat telescope generalizes this rule: projection `i` substitutes all earlier
projections into field `i`'s declared type.

### 5.3 Existentials

Existential introduction checks a witness and payload against a Sigma type, then
hides the witness in the resulting interface. Elimination creates a fresh rigid
skolem and rejects any result type or retained value in which that skolem
escapes.

Runtime representation is flat. Erased witnesses occupy no field. Retained
witnesses, runtime evidence, and values remain ordinary fields with stable
indices after erasure/layout planning.

## 6. Inductive Types and GADTs

An inductive declaration registers:

- a type constructor and universe;
- constructor Pi types;
- constructor result types;
- positivity information;
- runtime tags and retained field telescope.

A GADT constructor has a result more specific than the family head. Pattern
checking unifies the constructor result with the scrutinee type under fresh
family parameters and introduces the resulting equalities into that branch.
Refinements are branch-local and cannot leak through unresolved metavariables.

Strict positivity is mandatory for types used in compile-time normalization or
logical evidence. Negative occurrences are compile errors.

## 7. Equality

### 7.1 Definitional equality

The conversion checker compares weak-head-normalized forms and recursively
normalizes only as needed. Supported reductions include:

- beta reduction;
- known telescope projection;
- constructor/match iota reduction;
- total type-level function unfolding;
- evidence projection;
- approved primitive type-level computation.

Effects, unrestricted recursion, foreign calls, target discovery, and runtime
availability are never evaluated during conversion.

### 7.2 Propositional equality

Identity/equality is an indexed inductive family with a reflexivity constructor.
`Refl` checks only when both endpoints are definitionally equal after expected
type propagation. Laws do not receive reflexivity automatically.

### 7.3 Normalization boundary

The compiler marks definitions eligible for type-level reduction after
termination and effect checks. Runtime functions remain callable from terms but
opaque to conversion unless separately proved total.

## 8. Evidence and Coherence

Structure constraints elaborate to typed evidence variables. Instance search
solves an obligation by building an evidence term. Search considers lexical
scope, named selections, target overlay, and requirements deterministically.

Resolution failure and ambiguity are errors. Evidence is normalized only where
total. Target-specific evidence must check against the same structure type as
the canonical instance.

Morphism endpoints do not trigger unrestricted search for composed paths.
Composition is an ordinary evidence-producing function or target route planner
with explicit coherence/cost policy.

## 9. Effects in Core

The result of effectful computation carries a normalized row. Operations become
typed effect requests. Handlers bind operation arguments and an explicit
continuation whose multiplicity reflects `Abort`, `Linear`, `Affine`, or `Many`.

Handler typing removes one effect label and unions the handler's own effects.
Deep handling is represented semantically even if a backend specializes the
handler into direct calls.

## 10. Classes and Coercions

Class types are nominal constants with declared parent edges. A subtype proof
is an explicit typed coercion in elaborated core. Method calls carry static
method identity and dynamic receiver information; optimization may devirtualize
only when class analysis proves the target.

`Self` is elaborated relative to the class/method binder. It is not replaced by
the class name before override checking, because inherited methods need dynamic
self typing.

## 11. Evaluation and Erasure

Core evaluation is strict except for explicit suspension nodes/types. Erasure
removes:

- universe and level arguments;
- erased type indices;
- proof fields and arguments proven irrelevant;
- compile-time-only evidence;
- placement policy values already consumed by planning.

Erasure must preserve field indexing by producing an explicit layout map from
typed telescope positions to runtime positions. Backends do not repeat erasure
heuristics independently.

## 12. Elaboration Contract

The elaborator produces a typed IR with no unresolved surface shortcuts for
reachable code. Every node carries or can recover:

- its checked type and effect row;
- source span;
- resolved declaration identity;
- explicit implicit/evidence arguments;
- explicit coercions;
- relevance and multiplicity;
- normalized target-neutral call kind;
- representation/transfer boundaries where semantically requested.

Fallback `ESurface` nodes are permitted only for declarations proven unreachable
or syntax erased before all backends. A reachable fallback is a compiler error.

## 13. Termination and Runtime Recursion

Termination is required for definitions unfolded by conversion, proofs used for
sound optimization, and compile-time derivation. Structural recursion is the
first accepted method; well-founded recursion and sized types may extend it.

Runtime code may use general recursion. Its type records effects/divergence as
required by the effect design, and the normalizer treats it as opaque.

## 14. Backend Contract

Backends consume erased, typed, target-planned IR. They must agree on:

- constructor tags and retained field layout;
- closure environment layout;
- class identity and dispatch behavior;
- effect operation and continuation ABI;
- lazy state-machine behavior;
- primitive and representation semantics;
- exception/failure boundaries;
- integer width and overflow contract;
- target artifact semantic identity.

Backend inability to lower a reachable well-typed construct is an explicit
unsupported-target diagnostic, never silent `Unit`, empty code, or an arbitrary
placeholder value.
