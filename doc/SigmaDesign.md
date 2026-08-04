# Sigma Types, Existentials, and Telescopes

## 1. Scope

This document refines proper Sigma semantics from
[CoreDesign.md](CoreDesign.md). Surface syntax is fixed by
[LanguageReference.md](LanguageReference.md). Detailed compiler work is listed
in [SigmaCoreChanges.md](SigmaCoreChanges.md) and scheduled in
[ImplementationPlan.md](ImplementationPlan.md).

Telescopes are tulam's primitive n-ary product mechanism. Binary Sigma is their
two-field dependent-product view, and existential abstraction hides selected
telescope witnesses. Neither construct is a policy, module, class, or typeclass
system; those systems reuse telescopes when dependent data or hidden witnesses
are genuinely needed.

## 2. Dependent Products

```tulam
(x:A) * B(x)
```

contains a first component `x:A` and a second component whose type is `B(x)`.
It is the two-field case of the primitive n-ary telescope. The non-dependent
`A * B` is the special case where `B` does not mention `x`.

Formation, introduction, and projection follow:

```text
A : U(i)                  a : A
x:A |- B(x) : U(j)        b : B(a)
--------------------      ---------------------
(x:A) * B(x) : U(max)     {a,b} : (x:A) * B(x)

p : (x:A) * B(x)
-------------------------
p.0 : A
p.1 : B(p.0)
```

The witness term is substituted into dependent component types. Substituting
its inferred type is not sufficient.

## 3. Flat Telescopes

A telescope is a primitive n-ary sequence, not syntax for nested pairs:

```text
(x1:A1, x2:A2(x1), ..., xn:An(x1,...,xn-1))
```

Surface type declarations naturally form telescopes:

```tulam
type MatrixBuffer(a:Type) =
    rows:Nat
  * cols:Nat
  * values:Vec(a,multiply(rows,cols));
```

Projection `i` substitutes projections `0..i-1` into field `i`'s type. The
sequence remains n-ary through parsing, checking, Stage-R, specialization, and
runtime layout. Dependent typing never forces nested pair types or pair
allocation. An explicitly nested tuple remains nested and is not flattened
across its source boundary.

## 4. Existential Types

```tulam
exists (a:Type). Body(a)
```

is a Sigma whose witness is hidden from consumers. Multiple binders form a
telescope of hidden witnesses.

```tulam
type Showable = exists (a:Type).
    { value:a, display:a -> String };
```

### 4.1 Introduction

No `pack` keyword is used. Expected type drives witness inference:

```tulam
value item : Showable =
    { value = 42, display = showInt };
```

The checker must infer a unique witness and check every payload field after
substitution. If inference is ambiguous, a local type annotation supplies the
witness context.

### 4.2 Elimination

```tulam
unpack item as (a,x) in x.display(x.value)
```

Elaboration creates a fresh rigid skolem for `a`. The body can use the payload
at that skolem but cannot return a type or retained value mentioning it.

This escape check is mandatory. Erasing the type binder before checking is
unsound.

### 4.3 Implicit opening

Projection from an existential may be accepted without explicit `unpack` only
when the complete expression can be elaborated under a fresh skolem and passes
the same escape check. `unpack` remains the explicit, diagnostic-friendly form.

## 5. Construction and Layout

### 5.1 Runtime fields

Each telescope binder is classified by relevance:

- erased type/level/proof witnesses have no runtime field;
- retained evidence dictionaries remain fields;
- ordinary value witnesses remain fields when later runtime computation needs
  them;
- layout records a mapping from typed to retained positions.

### 5.2 Anonymous products

Positional tuple values use `{a,b,...}`. Named structural values use
`{field = value,...}`. A nominal type constructor remains preferable when the
package needs stable constructor identity or multiple alternatives.

### 5.3 Pattern matching

Pattern checking proceeds left to right, introducing earlier binder values and
refinements before checking later patterns. GADT constructor refinements and
Sigma projection refinements use one substitution mechanism.

## 6. Relationship to Other Features

### 6.1 Structures

`requires Monoid(a)` asks elaboration for evidence while `a` is statically known.

```tulam
type SomeMonoid = (a:Type) * Monoid(a);
```

packages an unknown carrier and evidence for runtime use. These are
complementary, not competing encodings.

### 6.2 Target discovery

Runtime-discovered targets use:

```tulam
type SomeTarget = (t:Type) * TargetCandidate(t);
```

Placement policies remain ordinary data; Sigma is used only for the candidates
whose concrete profile types are discovered at runtime.

### 6.3 Classes

Classes provide nominal subtyping and dynamic dispatch. Existentials provide
structural type hiding. A class reference can be stored inside an existential,
and a method can return one, but existential opening does not create a class
subtype relationship.

### 6.4 Modules and opaque types

Modules organize compile-time names. Opaque types hide constructors across a
module boundary. Existentials hide a type witness in a runtime value. Each has a
different scope and compilation role.

### 6.5 Effects

Sigma values can package effect handlers or capabilities, but opening them does
not erase effects. A hidden handler/effect index remains subject to row typing
and skolem escape checks.

### 6.6 Representations

`repr` selects storage for a known semantic type. Sigma hides which semantic
type is present. Representation selection for an existential therefore occurs
after opening or through a uniform boxed/foreign interface proved valid for all
witnesses.

## 7. Heterogeneous Collections

Existentials support collections whose elements hide different carriers behind
one interface:

```tulam
type Showable = exists (a:Type).
    { value:a, show:a -> String };

value values : List(Showable) = ...;
```

Consumers can display every element but cannot compare or combine two hidden
values unless the package contains evidence relating their witnesses.

Runtime type equality is not assumed. A safe dynamic comparison requires a
typed equality witness/reflection API.

## 8. Abstract Data and Plugins

An existential package can expose an implementation and operations:

```tulam
type Store = exists (state:Type). {
    initial:state,
    get:state -> Key -> Maybe(Value),
    put:state -> Key -> Value -> state
};
```

First-class plugins can package target/effect/evidence in the same way. Their
version, effects, and transferability remain explicit fields/contracts.

## 9. Equality, Unification, and Normalization

### 9.1 Alpha equivalence

Named Sigma binders compare modulo alpha renaming. Unification introduces one
fresh rigid representative and compares both bodies after capture-avoiding
renaming.

### 9.2 Metavariables

Metavariables cannot be solved with terms containing skolems outside their
scope. Occurs, level, and scope checks run before assignment.

### 9.3 Normalization

Known pair projections reduce. Dependent projections normalize after
substitution. Existential witnesses are not unfolded outside their elimination
scope.

### 9.4 Eta

Sigma eta (`p` equivalent to `{p.0,p.1}`) may be used as definitional equality
only if it is compatible with proof irrelevance, effects, object identity, and
representation. The initial design does not require Sigma eta reduction.

## 10. Erasure Safety

A witness may be erased only when:

1. it is marked erased/relevance analysis proves no runtime use;
2. no retained field layout depends on its runtime representation;
3. no dynamic operation/reflection observes it;
4. all required evidence has already been specialized or retained separately;
5. transfer and target ABI agree on the erased layout.

Proof erasure is based on relevance, not on a type name convention.

## 11. Diagnostics

Important errors include:

- dependent component checked before witness substitution;
- ambiguous existential witness;
- skolem escapes in result type, closure, object field, or effect row;
- projection from non-Sigma type;
- malformed telescope dependency on a later field;
- runtime use of an erased witness;
- target representation cannot preserve an existential package;
- backend lacks retained-field layout support.

## 12. Conformance Tests

1. Dependent pair introduction with value-indexed codomain.
2. Projection type substitution using the actual witness term.
3. Multi-field telescope construction and projection.
4. Alpha-equivalent Sigma unification.
5. Existential witness inference and ambiguity diagnostics.
6. Explicit/implicit opening and skolem escape rejection.
7. Nested existential, GADT, class, and effect interactions.
8. First-class evidence and `SomeTarget` packages.
9. Erased versus retained witness layout.
10. Bytecode/native differential tests and serialization/transfer boundaries.
