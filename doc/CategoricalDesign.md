# Categorical Structures and Evidence Design

## 1. Scope

This document defines how tulam uses structures, algebras, morphisms, higher-
kinded evidence, and laws. Surface syntax is normative in
[LanguageReference.md](LanguageReference.md); law trust and core evidence
semantics are normative in [LanguageDesign.md](LanguageDesign.md).

Category theory supplies reusable library vocabulary. It does not require a
large family of declaration keywords. The language uses five spellings with
three meanings:

| Surface | Meaning |
|---------|---------|
| `structure` | general parameterized evidence contract |
| `algebra`, `trait` | structure centered on one carrier |
| `morphism`, `bridge` | directional relationship among indexed domains |

`trait` is an alias for `algebra`; `bridge` is an alias for `morphism`.
Functor, natural transformation, category, arrow, applicative, and monad are
ordinary library structures and functions, not keywords.

## 2. General Structures

```tulam
structure Supports(container:Type1, operation:Type) = {};

structure Parses(parser:Type, input:Type, output:Type) = {
    function parse(p:parser, value:input) : Either(ParseError,output)
};
```

A structure may depend on types or values. Its members form an evidence record.
An instance constructs that evidence. `requires` requests other evidence needed
to construct or use it.

```tulam
structure Sorted(c:Type1,a:Type) requires Ord(a) = {
    function sort(xs:c(a)) : c(a)
};
```

Typed elaboration makes all evidence arguments explicit. Runtime dictionaries
are retained only when members survive erasure and specialization.

## 3. `extends` and `requires`

### 3.1 Extends

`extends` is contract refinement and evidence projection:

```tulam
algebra Monoid(a:Type) extends Semigroup(a) = {
    value empty : a
};
```

An instance of `Monoid(a)` contains or can project `Semigroup(a)` evidence.
Inherited members and laws remain part of the child contract. Multiple parents
are allowed when shared members have identical elaborated types and a coherent
implementation path.

### 3.2 Requires

`requires` introduces external obligations without claiming refinement:

```tulam
algebra Sortable(c:Type1) requires Foldable(c) = {
    function sort(xs:c(a)) : c(a) requires Ord(a)
};
```

Required evidence can have different arity and parameters. It is supplied
implicitly at use sites and appears explicitly in typed core.

## 4. Algebras

An algebra equips one carrier with operations, values, and laws. The carrier may
be a value type, type constructor, arrow constructor, target profile, or another
higher-kinded object.

```tulam
algebra Semigroup(a:Type) = {
    function combine(x:a, y:a) : a;
    law associativity(x:a, y:a, z:a) =
        combine(combine(x,y),z) === combine(x,combine(y,z))
};
```

The compiler validates that the declaration has a distinguished carrier and
that operations are well-kinded around it. This classification improves
derivation, diagnostics, and optimization analysis; it does not create a
separate runtime object model.

### 4.1 Product derivation

An algebra is derivable pointwise for a product only when the algebra supplies a
checked derive implementation and its operations/laws support that construction.
The compiler does not assume every algebra distributes over products.

### 4.2 Free constructions

Free objects such as a free monoid are library definitions with proofs/laws, not
compiler-generated solely from the `algebra` keyword.

## 5. Morphisms and Bridges

```tulam
morphism Convertible(a:Type,b:Type) = {
    function convert(x:a) : b
};

bridge Iso(a:Type,b:Type) extends Convertible(a,b) = {
    function unconvert(x:b) : a;
    law roundTripA(x:a) = unconvert(convert(x)) === x;
    law roundTripB(x:b) = convert(unconvert(x)) === x
};
```

A morphism communicates direction and endpoints. It can include values,
effects, indices, preconditions, or more than two parameters.

### 5.1 Composition is explicit

Morphism declarations are not automatically globally composed. Given
`M(A,B)` and `M(B,C)`, deriving `M(A,C)` may be wrong because:

- multiple `B` routes are coherent but semantically different;
- one leg is lossy or partial;
- costs differ;
- effects/failures differ;
- invariants do not compose automatically;
- composing can create instance-search cycles.

Composition is provided by one of:

1. an ordinary named function using two evidence values;
2. an instance explicitly declared by the library;
3. a `Category`/`Arrow` instance with its own laws;
4. a route planner governed by a named policy, as for target `Transfer`.

Identity evidence is likewise explicit or derived by a structure's standard
library definition, not synthesized for every morphism name.

## 6. Functors

Functor is an algebra on a type constructor:

```tulam
algebra Functor(f:Type1) = {
    function fmap(g:a -> b, value:f(a)) : f(b);
    law identity(value:f(a)) = fmap(id,value) === value;
    law composition(g:b -> c, h:a -> b, value:f(a)) =
        fmap(compose(g,h),value) === fmap(g,fmap(h,value))
};
```

A data declaration and a Functor instance remain separate:

```tulam
type Maybe(a:Type) = Nothing + Just * value:a;
instance Functor(Maybe) = { ... };
```

There is no `functor` declaration keyword. This preserves orthogonality: not
every type constructor has a lawful functor instance, and some require external
constraints.

Functor composition is an ordinary type constructor plus a checked instance.
The compiler may derive it only through a declared derive block.

## 7. Natural Transformations

A natural transformation is represented by a rank-2 polymorphic function or a
structure where explicit evidence is useful:

```tulam
function safeHead[a:Type](xs:List(a)) : Maybe(a) =
    match xs | Nil -> Nothing | Cons * x * rest -> Just(x);
```

The type expresses uniformity. A library can package natural transformations:

```tulam
type Natural(f:Type1,g:Type1) =
    transform:forall (a:Type). f(a) -> g(a);
```

There is no `natural` keyword or `~>` operator in the core language. Naturality
is a law/property of the packaged function. Parametricity can justify only the
free theorems supported by tulam's effects, strictness, bottom/divergence, and
runtime reflection model.

## 8. Categories

```tulam
algebra Category(arr:Type -> Type -> Type) = {
    function identity(a:Type) : arr(a,a);
    function compose(f:arr(b,c), g:arr(a,b)) : arr(a,c);

    law leftIdentity(f:arr(a,b)) =
        compose(identity(b),f) === f;
    law rightIdentity(f:arr(a,b)) =
        compose(f,identity(a)) === f;
    law associativity(f:arr(c,d), g:arr(b,c), h:arr(a,b)) =
        compose(f,compose(g,h)) === compose(compose(f,g),h)
};
```

Plain functions, Kleisli arrows, parsers, optics, target transfer routes, or
other arrow types can provide instances. Category laws are validated according
to ordinary law status; declaring the instance does not fabricate proofs.

## 9. Arrows

```tulam
algebra Arrow(arr:Type -> Type -> Type) extends Category(arr) = {
    function lift(f:a -> b) : arr(a,b);
    function first(f:arr(a,b)) : arr({a,c},{b,c})
};
```

Derived operations (`second`, `split`, `fanout`) are ordinary default methods or
library functions. Arrow notation is not part of the current surface language.

Target planning may internally use graph/arrow concepts, but programmers do not
need to wrap every placed function in `RealmArrow` or another arrow type.

## 10. Applicative and Monad

```tulam
algebra Applicative(f:Type1) extends Functor(f) = {
    function pure(x:a) : f(a);
    function apply(functions:f(a -> b), values:f(a)) : f(b)
};

algebra Monad(m:Type1) extends Applicative(m) = {
    function bind(value:m(a), next:a -> m(b)) : m(b)
};
```

Monad is standard library structure, not a keyword and not the representation of
all effects. `Eff` computations use row effects; a handler may interpret effects
into a monad and monadic values can be sequenced in actions after type-directed
elaboration.

## 11. Laws

### 11.1 Declaration

Laws use `===` and `==>` as defined in the language reference. Both sides of an
equality are checked at one type; implication premises are checked as
propositions/booleans under the standard proposition bridge.

### 11.2 Status

A law is initially a typed, testable proposition. Per-instance status is
`unchecked`, `tested`, `trusted`, or `proved`. Only definitional equality,
compiler facts, proved laws, and build-authorized trusted laws may justify
optimization.

The compiler never desugars an arbitrary law to `Refl`. Generated property tests
do not convert statistical confidence into proof.

### 11.3 Inheritance

A child structure inherits parent laws. A child instance therefore accepts the
same validation obligations. A target-qualified replacement instance also
inherits the canonical laws and cannot opt out silently.

### 11.4 Approximate structures

Approximate numeric, probabilistic, or distributed structures state error and
equivalence relations explicitly. They do not claim exact algebraic laws and
then rely on target choice to reinterpret them.

## 12. Evidence Resolution

### 12.1 Obligations

Calling a constrained declaration emits a typed obligation containing structure
identity, instantiated type/value arguments, optional named instance, source
span, and expected result context.

### 12.2 Search

Resolution considers:

1. explicit/named evidence supplied by the caller;
2. lexical evidence binders;
3. local/imported canonical instances;
4. selected target overlay instances;
5. checked derive instances.

The result must be unique under coherence rules. Search produces an evidence
term, not only a rewritten function name.

### 12.3 Higher-order calls

Evidence requirements remain attached to functions passed as values. Typed
elaboration enriches closures with required dictionaries or abstracts them as
implicit parameters. Monomorphization cannot guess dispatch solely from surface
argument names.

### 12.4 Return-directed evidence

Where a morphism or constructor is selected partly from the expected return
type, the obligation includes that expected type. Ambiguous calls require an
annotation or named evidence; they are not resolved by arbitrary instance order.

## 13. First-Class Evidence and Sigma

Evidence can be packed with a hidden carrier:

```tulam
type SomeMonoid = (a:Type) * {
    instance:Monoid(a),
    value:a
};
```

This is the correct model for runtime-discovered structured values, including
target handles. It reuses Sigma types; it does not require a dynamic typeclass,
realm, or module value feature.

Implicit `requires` remains the concise choice when the carrier is statically
known. Sigma packaging is used when it is intentionally hidden or discovered at
runtime.

## 14. Classes and Algebras

Classes provide nominal identity, subtype relationships, fields, and dynamic
methods. Algebras provide structural evidence and static dispatch. A class can
`implements` multiple algebras; the compiler builds checked evidence from
matching explicit methods and structure defaults. `implements` never silently
chooses structural derivation. A separate explicit
`instance Algebra(Class) = derive` request is permitted only for a sealed leaf
class.

An algebra is not automatically a class interface, and subtype conversion does
not satisfy an algebra constraint without evidence. This separation permits
native OOP mapping and robust mathematical abstraction simultaneously.

## 15. Effects and Categorical Structures

Effects are not encoded as one global Monad instance. Row effects allow direct
style and local handlers. Categorical abstractions remain useful:

- a handler can interpret operations into a monad;
- effectful functions can form a category under compatible rows;
- applicative structure can expose parallel composition;
- arrows can model explicit pipelines;
- resumption qualifiers constrain lawful composition with resources.

Any such instance states effects and laws explicitly.

## 16. Targets

The abstract target model reuses this vocabulary:

```tulam
algebra Target(t:Type) = { ... };
structure Supports(t:Type, capability:Type) = {};
structure Handles(t:Type, effect:Type) = {};
bridge Transfer(a:Type, from:Type, to:Type) = { ... };
```

`TargetPolicy` remains ordinary data. Runtime discovery packages target type,
handle, and evidence in a Sigma value. Transfer route composition is governed
by target policy and cost/effect evidence, not automatic morphism search.

## 17. Derivation

Derivation is opt-in and structure-owned:

```tulam
algebra Eq(a:Type) = {
    function (==)(x:a,y:a) : Bool;
    derive {
        function (==)(x:a,y:a) : Bool =
            structuralEq(reflect(x), x, y)
    }
};
```

A derive implementation receives typed semantic reflection for the target data
declaration and builds ordinary evidence. It traverses constructor and field
telescopes without pair encoding. Field operations request evidence through the
compile-time `Derivation` capability. Closed obligations resolve immediately;
obligations over instance-head parameters become inferred `requires` evidence.
The output is type checked and carries the same law obligations as handwritten
evidence.

An explicit `requires` list on the derived instance must entail all inferred
requirements. Missing closed evidence, ambiguity, opaque shape, escaping local
types, or a residual reflection/derivation operation rejects generation.

Derivation cannot inspect target-only layout. A target-qualified evidence
provider can select a representation or implementation after the canonical
derived contract exists, but cannot make `LayoutRep` observable to the recipe.
The complete contract is in [ReflectionDesign.md](ReflectionDesign.md).

## 18. Compiler Representation

The environment records:

- structure identity, kind, parameters, members, parents, requirements, laws,
  and derive implementation;
- canonical and target-qualified instance evidence;
- law status by instance;
- coherence scopes and named tags;
- typed obligations emitted by elaboration;
- explicit evidence terms in Stage-R;
- target-neutral semantic type descriptors and scope-safe reflection codes;
- inferred derivation requirements and generated-member origins;
- specialization keys derived from semantic types and values.

Surface-level implicit dispatch must disappear before backend lowering. A
reachable unresolved obligation is an error.

## 19. Diagnostics

Diagnostics distinguish:

- missing evidence;
- ambiguous evidence and candidate origins;
- inherited member conflict;
- invalid algebra carrier shape;
- morphism direction mismatch;
- illegal implicit composition request;
- law type mismatch or unavailable generator/proof;
- target replacement violating a canonical contract;
- evidence escaping through erased/incorrect relevance;
- higher-order evidence lost during monomorphization.

## 20. Conformance Tests

1. Structure/algebra/morphism parsing and kind validation.
2. Multiple inheritance, projection, and conflict diagnostics.
3. Requires propagation through declarations, instances, and higher-order calls.
4. Named and ambiguous instance behavior.
5. Return-directed morphism resolution.
6. First-class evidence and Sigma packaging.
7. No automatic arbitrary morphism composition.
8. Law typing, inheritance, property generation, trust/proof gating.
9. Class `implements` evidence generation.
10. Canonical versus target-qualified instance equivalence.
11. Stage-R evidence completeness and backend parity.

Implementation ordering is defined in [ImplementationPlan.md](ImplementationPlan.md).
