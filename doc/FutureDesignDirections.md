# Future Design Directions

## 1. Status and Purpose

This document is the repository for cross-cutting language and library ideas
that are worth developing but are not approved tulam behavior. It is
deliberately non-normative:

- it does not add syntax, static semantics, standard-library declarations, or
  compiler requirements;
- names and signatures shown as proposals are illustrative until separately
  approved;
- it does not establish implementation status or phase ordering;
- it cannot override the language reference or any normative design document.

The authority chain remains [DesignIndex.md](DesignIndex.md). A proposal that
becomes concrete must pass the surface-language approval gate before changing
[LanguageReference.md](LanguageReference.md), the appropriate semantic design,
the implementation plan, compiler behavior, or conformance tests.

This document should capture questions of the form “could tulam eventually
support this?” when they cross several established subsystems or are not ready
for a normative decision. Focused implementation alternatives stay in their
focused design documents; accepted decisions are promoted out of this document
into the authoritative documents.

## 2. Existing Expressive Baseline

Several motivating constructions need no new language feature in the approved
design. Tulam already has dependent Pi types, dependent telescope fields,
indexed data, `PropEq`, and first-class functions. Propositions are represented
by types and proofs by terms inhabiting those types. There is no universal
`Proof` wrapper in the current language. Implementation completeness for a
particular composition remains a separate conformance question.

For example, an invariant may be stored with the data it describes:

```tulam
type Fraction =
    numerator:Int
  * denominator:Int
  * denominatorNonzero:
        (PropEq(Int, denominator, 0) -> Void);
```

The final field is a refutation of `denominator = 0`. Constructing such a value
still requires a real proof; declaring the field does not make the proposition
true. A normal API should hide that work behind a smart constructor returning
an explicit success or failure value. The current compiler accepts dependent
`PropEq` fields, but its parser does not yet accept the literal `0` in this
dependent type-argument position. The exact example therefore documents the
already intended term-indexed surface design and a current composition gap, not
a new proposed feature or a claim that this spelling compiles today.

An indexed inductive predicate can make the same pattern constructive without
a primitive integer theorem:

```tulam
type NonZeroNat(n:Nat) =
    NonZeroSucc
      * predecessor:Nat
      : NonZeroNat(Succ(predecessor));

type PositiveFraction =
    numerator:Int
  * denominator:Nat
  * denominatorNonzero:NonZeroNat(denominator);
```

Likewise, a proof-carrying equivalence is expressible as an ordinary dependent
telescope:

```tulam
type Equiv(a:Type, b:Type) =
    forward:(a -> b)
  * backward:(b -> a)
  * leftInverse:
        ((x:a) -> PropEq(a, backward(forward(x)), x))
  * rightInverse:
        ((y:b) -> PropEq(b, forward(backward(y)), y));

function natIdentityEquiv() : Equiv(Nat, Nat) =
    Equiv(
        fn(x) = x,
        fn(x) = x,
        fn(x) = Refl,
        fn(x) = Refl
    );
```

This requires no `equiv` keyword, new declaration form, or new typing rule. It
is distinct from the current `Iso(a,b)` morphism: `Iso` records round trips as
laws, while this telescope carries terms of the equality propositions.

The current implementation accepts the declaration and an identity value with
expected-type-directed inline functions. Passing separately declared helper
functions into the same dependent constructor currently exposes a
higher-order/dependent elaboration mismatch. That is an implementation gap in
composition of existing features, not a reason to add new surface syntax.

## 3. Proof-Carrying Invariants and Decisions

### 3.1 Proposed library vocabulary

Tulam would benefit from a small constructive-logic library built from existing
language mechanisms. Candidate concepts include:

- refutation of `p`, represented by `p -> Void`;
- `Decidable(p)`, carrying either a proof of `p` or a refutation;
- proof-carrying validated values and smart constructors;
- `IsProp(a)`, expressing that all inhabitants of `a` are equal;
- `IsSet(a)`, expressing that identity types of `a` are propositions;
- proof combinators for symmetry, transitivity, transport, and congruence.

A possible `Decidable` definition, requiring no new syntax, is:

```tulam
type Decidable(p:Type) =
    Yes * proof:p
  + No * refute:(p -> Void);
```

Primitive domains such as `Int` would need compiler-owned or library-proved
decision procedures. For example, a zero test should return dependent evidence
rather than only a `Bool` when it is used to construct `Fraction`.

### 3.2 Ergonomics

Proof fields should normally be an implementation detail of an abstract API:

1. accept ordinary input;
2. run a decidable check;
3. return `Either(error, ValidatedValue)` or a comparable sum;
4. retain the proof in the type so downstream code cannot observe an invalid
   state;
5. erase the proof only when relevance and totality justify erasure.

This keeps the programmer-facing burden close to ordinary validation while
allowing APIs that require a valid value to omit repeated checks.

### 3.3 Relevance and a possible HoTT direction

Tulam must not assume that every value informally called a proof is irrelevant.
In homotopy type theory, identity types may contain meaningful higher
structure. Safe erasure therefore needs one of:

- a proof that the proposition is an `IsProp`;
- a dedicated proof-irrelevant universe with restricted elimination;
- an explicit relevance judgment established by the compiler;
- a truncation that intentionally discards higher information.

Effects and unrestricted recursion add a second requirement: erasing an
effectful or diverging computation changes program behavior. Proofs used for
sound optimization must remain pure and total under the existing core rules.

## 4. Equivalence of Types and Representations

### 4.1 Three different levels

The following concepts should remain distinct:

1. `Iso(a,b)` is categorical evidence of mutually inverse morphisms. The
   current standard-library form records its inverse equations as laws.
2. A proof-carrying `Equiv(a,b)` contains evidence that the maps are inverse.
3. A representation association selects physical storage for one semantic
   type. It may use an equivalence internally, but does not make the two
   semantic types definitionally equal.

For an initial proof-carrying library, the two-inverse telescope above is a
useful interface. If tulam deliberately pursues HoTT, the preferred foundation
should be evaluated separately: `IsEquiv(f)` via contractible fibres or a
coherent half-adjoint equivalence avoids treating a bare quasi-inverse package
as the final homotopical definition.

### 4.2 Families and natural equivalence

When two representations vary uniformly over an index, one pointwise
equivalence is not the complete categorical statement. For example, row- and
column-oriented tables may supply:

```text
component(schema) : Equiv(RowTable(schema), ColumnTable(schema))
```

If both table constructions map schema morphisms, the components should also
satisfy a naturality proof. The resulting concept is a natural isomorphism or
natural equivalence between two functors. A `Functor` instance by itself says
only that identity and composition are preserved; it does not say that the
functor is invertible or that two type constructors preserve the same
information.

### 4.3 Conversion spectrum

APIs should choose the weakest honest relationship:

- `Convertible(a,b)` for one-way or lossy conversion;
- `Embed(a,b)` for an injection with a partial projection;
- codec/retraction evidence when decode-after-encode is guaranteed but the
  reverse round trip is not;
- `Iso(a,b)` or proof-carrying `Equiv(a,b)` for lossless equivalence;
- a natural equivalence for uniform families;
- a representation association only for target storage;
- a quotient/coequalizer when distinctions are intentionally identified.

## 5. Quotients as Coequalizers

### 5.1 Categorical presentation

Equivalence-class language is not required to specify a quotient. Given a
relation `R(x,y)` on `a`, form its total witness type:

```text
relationWitness = (x:a) * (y:a) * R(x,y)
```

It has two projections:

```text
source, target : relationWitness -> a
```

A quotient object is a coequalizer `project : a -> q` satisfying:

```text
project(source(witness)) = project(target(witness))
```

and the universal property that every `f : a -> b` that identifies the same
pairs factors uniquely through `project`:

```text
f = lift(f, respects) composed with project
```

The factorization operation is the computational content previously called
`quotientLift`; the respectfulness argument is the proof that `f` coequalizes
the relation. Uniqueness is part of the universal property and should be
available as propositional evidence even if it erases at runtime.

Coequalizers exist for arbitrary parallel arrows, not only pre-proved
equivalence relations. When `R` is not already an equivalence relation, the
coequalizer identifies the equivalence closure generated by its witnesses.

### 5.2 Type-theoretic and HoTT presentation

A set quotient can be viewed as a higher inductive type with conceptual
constructors:

```text
point    : a -> q
identify : R(x,y) -> PropEq(q, point(x), point(y))
truncate : IsSet(q)
```

`point` supplies elements, `identify` supplies paths, and `truncate` discards
higher path structure so the result is a set. Omitting truncation describes a
different homotopical object and must not happen accidentally.

Tulam currently has no higher-inductive declaration form, truncation primitive,
or univalence rule. A first quotient should therefore be a narrow
compiler-supported type former or capability with ordinary library-facing
operations, not a claim that general HIT support already exists.

### 5.3 Illustrative, unapproved core interface

The following is a design sketch, not approved surface behavior:

```tulam
primitive Quotient(a:Type, relation:a -> a -> Type);

function quotientPoint(x:a) : Quotient(a, relation) = intrinsic;

function quotientIdentify(
    related:relation(x,y)
) : PropEq(
        Quotient(a,relation),
        quotientPoint(x),
        quotientPoint(y)
    ) = intrinsic;

function quotientLift(
    mapping:a -> b,
    respects:(x:a) -> (y:a) -> relation(x,y) ->
        PropEq(b, mapping(x), mapping(y)),
    value:Quotient(a,relation)
) : b = intrinsic;
```

Before approval, this proposal must settle:

- final names and module ownership;
- whether equivalence evidence is required at formation or provided by a
  higher-level setoid construction;
- whether the first eliminator is non-dependent only;
- how the uniqueness property is exposed;
- whether and how set truncation is represented;
- proof relevance, totality, and effects;
- universe polymorphism;
- interaction with reflection, serialization, `repr`, and foreign boundaries.

### 5.4 Runtime representation

The recommended operational model is abstraction without a wrapper allocation:

```text
runtimeRepresentation(Quotient(a,R)) = runtimeRepresentation(a)
runtimeLifetime(Quotient(a,R))       = runtimeLifetime(a)
```

The semantic type remains `Quotient(a,R)`: clients cannot inspect the
representative except through the eliminator. `quotientPoint` lowers to an
identity representation operation, and `quotientLift` lowers to application of
the checked mapping. `quotientIdentify` is compiler-owned equality evidence and
must never enter definitional equality or arbitrary user-defined intrinsic
trust.

This requires a representation-alias rule at the Stage-R/provider boundary,
not new quotient nodes in LLVM or a new runtime allocator.

### 5.5 Dependent elimination

The first design should prefer a non-dependent codomain `b`. A dependent
eliminator whose result is `family(value)` requires coherent transport along
the generated paths. In a set quotient this also interacts with truncation and
the homotopy level of the codomain. That extension should follow, rather than be
silently implied by, the non-dependent universal property.

## 6. The Functorial Role of Quotienting

Functoriality appears one level above an individual quotient. Consider a
category whose objects are pairs `(a,R)` and whose morphisms are functions that
respect the relations. Quotienting can map:

- each `(a,R)` to its quotient object;
- each relation-respecting function to the induced function between quotient
  objects.

Under appropriate foundations this is a quotient functor, and its universal
property may be expressed as an adjunction with an inclusion of ordinary types
equipped with equality. This is a useful categorical organization of the
library, but it does not replace the coequalizer needed to construct each
quotient.

Similarly, types and equivalences form a groupoid-like setting in which a type
constructor may act functorially on equivalences. That does not make every
functor an equivalence: invertibility requires additional evidence.

## 7. Compiler and Library Boundaries

The likely ownership split is:

- ordinary dependent records such as `Equiv`, `Decidable`, `IsProp`, and
  `IsSet`: standard library, using existing core mechanisms;
- smart constructors and decision procedures: libraries, with narrowly
  registered intrinsics for primitive domains where necessary;
- natural equivalences and categorical composition: standard library;
- quotient formation and path introduction: trusted core capability;
- quotient eliminators and categorical wrappers: ordinary library surface over
  that capability;
- representation aliasing, relevance, and residual-operation rejection:
  compiler pipeline;
- higher inductive types, truncation, and univalence: separate future research
  topics with their own soundness and computational-semantics proposals.

No new declaration keyword is justified for the first three groups. General
HIT syntax or univalence would be a substantial surface and core change and
must not be inferred from approval of a narrow quotient capability.

## 8. Suggested Research Sequence

This is not an implementation schedule. If the direction is approved later, a
dependency-conscious investigation would be:

1. Add conformance coverage for proof-carrying dependent function fields and
   fix named-helper construction using existing surface rules.
2. Prototype `Decidable`, proof combinators, and proof-carrying `Equiv` as
   ordinary library code; measure inference and programmer ergonomics.
3. Specify proof relevance, purity, totality, and erasure without assuming all
   identity proofs are irrelevant.
4. Prototype natural equivalence for representation families such as row and
   column tables.
5. Specify a non-dependent quotient/coequalizer eliminator and its uniqueness
   property.
6. Prototype representative-erased lowering through Stage-R, RuntimeCore
   signatures, reflection, and the native provider.
7. Decide whether set truncation is part of the narrow quotient or belongs to a
   more general HIT foundation.
8. Only then evaluate dependent elimination, higher inductive declarations,
   and univalence.

Every promoted item needs its own programmer-visible proposal, compatibility
analysis, approval, normative-document update, implementation-plan phase, and
source conformance matrix.

## 9. Open Questions

- Should the standard vocabulary use `Iso`, `Equiv`, or both, and which one is
  allowed to justify transport or optimization?
- Should proof-carrying equivalence use quasi-inverses, half-adjoint
  equivalences, or contractible fibres?
- Does tulam want a proof-irrelevant `Prop` universe, an `IsProp` discipline in
  `Type`, or both?
- What computational content should `PropEq` and quotient paths retain?
- Can primitive decision procedures produce proof terms without expanding the
  trusted compiler base excessively?
- Is a quotient always set-truncated, or should quotient and homotopy
  coequalizer be separate constructions?
- Which quotient eliminations are compatible with effects and general runtime
  recursion?
- How should semantic reflection expose quotient and equivalence while hiding
  representatives and target layout?
- How should serialization select canonical representatives, when a canonical
  representative exists at all?
- Which representation-family equivalences should be natural in schema, target,
  element type, or all three?
