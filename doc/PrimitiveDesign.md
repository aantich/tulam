# Primitive, Representation, and High-Performance Computation Design

## 1. Scope

This document defines primitive semantic types, compiler intrinsics,
representations, bulk collections, vectors, and the relationship between
mathematical laws and target-specific high-performance implementations.

It follows [LanguageDesign.md](LanguageDesign.md) and
[TargetDesign.md](TargetDesign.md). There are no CPU/GPU-specific language
constructs and no annotation syntax for device selection.

## 2. Primitive Types

### 2.1 Declaration

```tulam
primitive Int;
primitive Float64;
primitive Char;
primitive Array(a:Type);
```

A primitive declaration introduces a semantic type whose storage and basic
construction are provided by the compiler/runtime. It does not introduce
arithmetic, comparison, conversion, printing, mutation, effects, or target
placement by itself.

Operations are ordinary functions and algebra methods. This keeps machine types
inside the same abstraction system as user types.

### 2.2 Required semantic contract

Every primitive specifies target-independent observable semantics:

- value domain;
- equality and ordering, if instances are provided;
- overflow, trapping, wrapping, or saturation behavior;
- floating-point model and NaN behavior;
- character/string encoding contract;
- mutability and aliasing;
- literal/defaulting behavior;
- serialization/transfer expectations where standardized.

A target representation may differ physically but must preserve this contract.
For example, mapping a 64-bit integer to a JavaScript number is not valid for
the full domain without guards, a big-integer representation, or a restricted
embedding.

### 2.3 Parameterized primitives

```tulam
primitive Array(a:Type);
primitive Vector(a:Type, lanes:Nat);
```

Kind checking follows ordinary Pi/universe rules. A target can reject a concrete
instantiation during planning if no representation satisfies its element or
shape requirements.

### 2.4 Text primitives and portable representation

`Char` is a Unicode scalar value and `String` is an immutable scalar sequence;
their complete observable contract is in
[LanguageReference.md](LanguageReference.md#1110-unicode-text-and-utf-8).
Neither primitive exposes a provider encoding. In particular, `Char` excludes
surrogates and does not implement `Enum`, and every `Textual` index is a scalar
index rather than a byte or UTF-16 code-unit index.

`Utf8` is a separate opaque portable type implemented from validated canonical
UTF-8 bytes. The standard library declares `repr String as Utf8` and implements
both types through `Textual`. A provider may instead choose a host representation
for semantic `String`, such as `System.String`, while continuing to compile
portable `Utf8` in the same artifact. The representation association controls
storage and conversion; algebra evidence controls operations and laws.

For native, `String` and `Utf8` share the provider's length-aware UTF-8 layout,
so the representation conversions are erased. This optimization is a checked
provider fact, not a language-level claim that every `String` is physically
UTF-8.

## 3. Intrinsics

### 3.1 Meaning

`intrinsic` means that the compiler or selected target provider supplies the
body of an existing checked declaration:

```tulam
function clockNanos() : Eff { clock:Clock } Int = intrinsic;
value machineEpsilon : Float64 = intrinsic;
instance Additive(Int) = intrinsic;
instance Floating(Float64) = { value pi = intrinsic };
```

The declaration's Pi type, effects, laws, and structure membership remain
canonical. `intrinsic` does not authorize untyped backend substitution.

Intrinsic values are pure, nullary provider obligations. A top-level intrinsic
value carries an explicit type. An intrinsic value inside an instance may
inherit its type from the corresponding structure member; an explicit type, if
present, must agree with that member. A value of `Eff` type is rejected because
retrieving an effectful or target-state-dependent result is computation and
must use an intrinsic function or action instead.

### 3.2 Intrinsic identity

Each intrinsic has a stable semantic operation identity independent of source
spelling. Providers register an implementation keyed by operation identity,
instantiated semantic types, target profile, and ABI.

String pairs such as `(functionName,typeName)` may remain a temporary
implementation index but are not the long-term semantic contract.

### 3.3 Provider obligations

A provider implementation states:

- accepted semantic and representation types;
- result representation;
- effects and failure behavior;
- capability requirements;
- calling convention;
- constant-folding evaluator, if total and target independent;
- cost/shape model, if useful for planning;
- numerical relaxation, if any.

Missing implementations make a target incompatible with the operation. They do
not cause silent fallback to a differently typed primitive.

### 3.4 Intrinsic levels

The same semantic operation may have:

1. a total compile-time evaluator;
2. a target-neutral RuntimeCore operation;
3. a provider-owned low-level IR operation;
4. a target instruction sequence;
5. a foreign library implementation;
6. a portable tulam provider.

The target planner selects among conforming implementations. This hierarchy is
not visible as overloads in user code.

## 4. Numeric Algebra

Machine numbers implement the same mathematical vocabulary as user numbers:

```text
Semigroup / Monoid / Group
Additive / Multiplicative
Semiring / Ring / Field-like structures
Eq / Ord / Bounded / Enum / Bits
Absolute / Floating
```

The exact standard hierarchy is documented in
[StandardLibrary.md](StandardLibrary.md). Primitive status does not grant an
instance automatically.

### 4.1 Mathematical honesty

An instance declares only laws its observable semantics satisfy. Fixed-width
wrapping integers can form rings modulo `2^n`, but checked integers do not obey
the same total operations. IEEE floating point does not satisfy exact field,
associativity, distributivity, or ordinary equality laws.

Use distinct algebras or explicitly relaxed contracts rather than attaching
false laws for optimization convenience.

### 4.2 Literals

Integer and floating literals elaborate through expected type and literal
conversion evidence. When context is absent, standard defaults apply. Literal
conversion is compile-time checked for range and exactness where the target
semantic type requires it.

Implicit literal elaboration is not permission for arbitrary implicit numeric
conversion between runtime values.

### 4.3 Multiply-add contraction

The artifact build policy `--fp-contract=off|fast` controls only implicit
contraction of an adjacent floating multiplication and addition. Source remains
`a * b + c` in both modes.

`off` is the portable default and preserves the multiply/add operation and
rounding boundary. `fast` allows a provider to use a fused multiply-add with a
single rounding, but does not require contraction. The permission is attached
to the artifact build, not encoded as target-specific source syntax.

The policy is intentionally narrower than fast-math. Neither mode licenses
general reassociation, reciprocal estimates, assumptions about finiteness,
discarding signed-zero or NaN behavior, or treating floating instances as exact
fields. Providers must record how they enforce `off`; a provider may satisfy
`fast` by retaining separate operations when fusion is unavailable or
unprofitable.

### 4.4 Primitive floating division

The algebraic `Field(a)` default remains `/ = x * recip(y)` so user-defined
exact fields can derive division from multiplication and inverse. Primitive
`Float32` and `Float64` evidence overrides this default with one IEEE division.
`recip(y)` remains one direct `1 / y` operation.

This hybrid is required because the two expressions are not observationally
equivalent for finite-precision values. Reciprocal followed by multiplication
rounds twice and may overflow or underflow at the intermediate value even when
`x / y` is finite. Every provider must preserve the primitive contract; a
strict provider may internally use reciprocal instructions only when it also
provides whatever refinement is necessary to reproduce direct-division
semantics.

Floating contraction policy is orthogonal. Neither `--fp-contract=off` nor
`--fp-contract=fast` permits replacing division with reciprocal multiplication
or using an approximate reciprocal.

## 5. Representation System

### 5.1 Purpose

A representation relates a semantic value to storage suitable for a target,
foreign API, packed layout, or optimized algorithm. It is not a second semantic
type hierarchy.

```tulam
repr Nat as Int default where {
    function toRepr(n:Nat) : Int = ...;
    function fromRepr(i:Int) : Nat = ...
};
```

### 5.2 Relationship to morphisms

The standard library defines a compiler-recognized relation conceptually like:

```tulam
bridge Representation(a:Type,r:Type) extends Iso(a,r) = {};
```

`repr` is ergonomic syntax that registers this evidence plus layout metadata.
It reuses `Iso` when both directions are total and mutually inverse.

A mapping valid only for a subset uses embedding semantics:

```tulam
repr Natural as Int32 where {
    function toRepr(n:Natural) : Int32 = ...;
    function fromRepr(i:Int32) : Natural = ...;
    invariant(i:Int32) = i >= 0
};
```

The invariant is a checked domain restriction. It is not documentary text and
does not make partial conversion total. Boundaries either prove the invariant,
check it with an explicit failure effect/result, or reject the mapping.

One-way or lossy mappings use `Convertible`; they are not `repr` declarations.

### 5.3 Parameterized representations

```tulam
repr Vec(a,n) as PackedVector(a,n) where { ... };
repr Matrix(a,m,n) as DenseBuffer(a,m,n) where { ... };
```

Representation evidence may require element representation, alignment, shape,
or target capability evidence. Dependent indices are preserved through both
directions.

### 5.4 Defaults and coherence

`default` selects the preferred representation in a target/specialization
context. At most one unnamed default can apply. Named or explicit `as` selection
resolves intentional alternatives.

The compiler does not automatically compose every available representation or
morphism. It searches coherent declared routes under target cost and validity
constraints. Cycles and ambiguous equal-cost unnamed routes are diagnostics.

### 5.5 Explicit cast

```tulam
value packed = vector as PackedVector(Float32,4);
```

`as` selects representation evidence in either registered direction. It does
not perform a class downcast, transfer between target handles, or arbitrary
numeric conversion.

### 5.6 Pattern matching

Pattern matching is defined on semantic constructors. A value in a nontrivial
representation must be converted or matched through representation-aware
compiler support that is proved equivalent. Backends do not expose physical
tags as semantic constructors.

### 5.7 Layout planning

After erasure, target planning selects retained field order, alignment, boxing,
unboxing, and representation. One shared layout map drives construction,
projection, pattern matching, tracing/reference counting, transfer, and foreign
ABI generation.

### 5.8 Reflection boundary

Semantic reflection and representation planning share stable semantic type
identity but expose different information. `TypeRep`, `TypeCode`, `TypeView`,
`DataShape`, and `DataCode` contain only checked target-neutral semantics.
Compile-time derivation may traverse those semantic telescopes but cannot query
primitive width, object offsets, packing, or instructions.

After representation selection, each target freezes an internal `LayoutRep`
for the semantic identity and specialization. It records parameter/result
storage and aggregate ABI facts needed by the provider. `repr` evidence may
influence that choice; it does not mutate semantic reflection or become an
implicit cast. `RuntimeTypeRep` likewise exposes semantic identity rather than
layout.

## 6. Conversion and Transfer

The conversion hierarchy is:

| Abstraction | Meaning |
|-------------|---------|
| `Convertible(a,b)` | one-way semantic conversion |
| `Embed(a,b)` | injective mapping with checked/partial projection |
| `Iso(a,b)` | total lossless bidirectional conversion |
| `Representation(a,r)` | compiler/layout role backed by `Iso` or `Embed` |
| `Transfer(a,from,to)` | movement between target handles |

Only literal introduction, subtype upcasts, and explicitly specified language
coercions are inserted implicitly. General `Convertible` calls remain explicit
or structure-directed by a named API.

## 7. Arrays and Bulk Data

### 7.1 Semantic arrays

`Array(a)` is a finite indexed container with a target-independent element and
bounds contract. Immutability is the default semantic interface. Mutable arrays
use an effectful, scope/ownership-indexed API and do not alias immutable arrays
without explicit freezing rules.

### 7.2 Open bulk algebra

Parallel/vector capability is not tied to `Array`. An open collection algebra
describes lawful bulk traversal and construction:

```tulam
algebra Bulk(c:Type1) extends Functor(c), Foldable(c) = {
    function length(xs:c(a)) : Int;
    function fromArray(xs:Array(a)) : c(a);
    function toArray(xs:c(a)) : Array(a)
};
```

User-defined tensors, images, tables, and packed collections can participate by
providing coherent `Bulk` evidence and suitable target representations.

### 7.3 Parallel legality

Bulk evidence alone does not license reordering. A parallel operation also
requires the relevant algebraic law status, effect freedom or safe effect
commutation, target capability, and representation.

For example, tree reduction requires an associative operation. Deterministic
unordered reduction may additionally require commutativity. Floating-point
reassociation requires a relaxed numerical contract.

### 7.4 Shape-aware collections

Dependent shapes remain semantic indices:

```tulam
Matrix(a, rows, cols)
Tensor(a, shape)
```

Target planning uses known shapes for specialization, tiling, vector width,
library selection, and dispatch caching. Dynamic shapes are ordinary runtime
terms checked against target implementation preconditions.

## 8. Vector and SIMD Semantics

### 8.1 Portable vector type

```tulam
Vector(a, lanes)
```

denotes a fixed number of lanes with lane-wise semantic operations. It does not
promise one physical machine register. A target may use a native vector, several
registers, scalar code, a packed object, or a library call while preserving the
same semantics.

### 8.2 Lane algebra

```tulam
algebra Lane(v:Type, a:Type, n:Nat) = {
    function splat(x:a) : v;
    function extract(x:v, i:Fin(n)) : a;
    function replace(x:v, i:Fin(n), value:a) : v
};
```

Arithmetic comes from ordinary algebra instances for the vector type. Loads and
stores are representation/conversion operations with alignment and bounds
contracts.

### 8.3 Target support

Providers advertise vector widths and element capabilities through `Supports`.
Code selecting abstract `ParallelCompute` or `VectorCompute` policy can use any
provider, including scalar fallback.

## 9. Placement of High-Performance Operations

### 9.1 Declaration, not call-site command

```tulam
value bulkCompute : TargetPolicy =
    prefer(capability(ParallelBulk), current);

function sumOfSquares(xs:c(a)) : a
    requires Bulk(c), Field(a)
    on bulkCompute =
    fold((+), zero, fmap(fn(x) = x * x, xs));
```

Callers write `sumOfSquares(xs)`. The canonical body is a portable fallback.

### 9.2 Target implementation

```tulam
target FastAccelerator {
    function sumOfSquares(xs) = intrinsic;
    repr Array(Float32) as DeviceBuffer(Float32) where { ... };
};
```

The variant is checked against the canonical Pi/effect contract. It can call a
specialized library or generated kernel. The language has no `@device`,
`@parallel`, `toDevice`, or `toHost` syntax. Explicit transfer is an ordinary
expert API using target handles and `Transfer` evidence.

### 9.3 Planning

The target planner considers:

- canonical and target-specific variants;
- target capabilities and effect handlers;
- element/collection representations;
- shape and specialization;
- transfer and launch cost;
- data residence across adjacent operations;
- numerical law/build policy;
- fallback safety.

Intermediate values may remain resident on a selected target. Semantic code
does not observe that residence unless it uses explicit remote/target-handle
types.

## 10. Law-Guided Optimization

Potential transformations include fusion, map composition, vectorization,
parallel reduction, strength reduction, and algebra-specific identities.

An optimizer may use only definitional equality, compiler-owned facts, proved
laws, or laws explicitly trusted by build policy. Merely declaring or testing a
law does not license rewriting. Target variants are not allowed to relax
semantics implicitly.

For approximate mathematics, define explicit contracts such as an approximate
field/algebra with error metrics and reproducibility policy. A placement policy
can prefer a fast target only among implementations satisfying that contract.

## 11. Foreign Numeric and Collection APIs

Foreign libraries are exposed through canonical tulam contracts and target
overlays. A BLAS-like provider can implement matrix operations without making
foreign handles the public default representation.

The binding must specify:

- supported scalar and index domains;
- layout/order/transposition semantics;
- aliasing and mutation;
- error and exception mapping;
- synchronization and completion effects;
- ownership/lifetime of buffers;
- numerical guarantees;
- transfer/residence behavior.

## 12. Compiler Architecture

### 12.1 Front end

The front end records semantic primitive identities, representation evidence,
algebra obligations, shape terms, effects, and placement metadata. It does not
select target instructions during type checking.

### 12.2 Elaboration and specialization

Typed IR calls use stable operation/evidence identities. Monomorphization and
specialization resolve type/value parameters while retaining dependent shape
information. Reachable unresolved calls or opaque nodes are errors before
target lowering.

### 12.3 Target-neutral low-level IR

LIR should represent arithmetic, memory, vector, control, class, effect, and
runtime operations with explicit semantic widths and behavior. A backend maps
them to instructions, calls, or generated source.

### 12.4 Validation

Constant folding and compile-time intrinsic evaluation use the same semantic
contract as runtime. Tests compare compile-time evaluation with LLVM native over
edge cases, not only typical values. Add provider differential rows only when a
provider is explicitly promoted to reference status.

## 13. Diagnostics

Important diagnostics include:

- primitive operation without a provider or fallback;
- representation ambiguity/cycle;
- invalid or unproved representation invariant at a boundary;
- lossy conversion used where an isomorphism is required;
- target lacking element/layout capability;
- target variant changing effects or numerical contract;
- unsafe parallel rewrite due to missing law status;
- shape/alignment precondition failure;
- transfer required but no coherent route exists.

## 14. Conformance Tests

1. Literal defaulting and range checking for every numeric width.
2. Overflow, division, shifts, NaN, infinities, signed zero, and conversion edge
   behavior across all backends.
3. Total and restricted `repr` round trips plus invariant failure.
4. Parameterized representation and dependent shape preservation.
5. Coherence with multiple named/default representations.
6. No accidental global morphism composition.
7. Array bounds, layout, immutability, freeze/thaw, and aliasing.
8. Portable vector behavior with native and scalar lowering.
9. Canonical/target-variant differential numerical tests.
10. Placement fallback and data-residence/transfer tests.
11. Law-gated optimizer positive and negative cases.
12. Cross-target artifact ABI and representation compatibility.

Implementation order belongs in [ImplementationPlan.md](ImplementationPlan.md).
