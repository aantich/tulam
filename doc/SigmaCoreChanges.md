# Sigma and Telescope Compiler Changes

## 1. Contract

This document is an implementation checklist for the semantics in
[SigmaDesign.md](SigmaDesign.md). It does not define alternative syntax or phase
ordering. Phase ownership is in [ImplementationPlan.md](ImplementationPlan.md).

The central rules are that dependent types substitute elaborated terms and that
all products remain canonical n-ary telescopes. Existing code paths that
substitute only inferred types or fold tuple fields into binary `Sigma` chains
must be replaced before dependent products are considered sound.

## 2. Surface AST

The implemented Surface representation contains these relevant nodes:

```haskell
Telescope [(Maybe Name, Expr)]
Sigma (Maybe Name) Expr Expr
Exists [Var] Expr
Unpack Expr Name Name Expr
ExistentialPack [Expr] Expr Expr
```

`Telescope` is the canonical n-ary product. `Sigma` is retained as the explicit
two-field mathematical/source form and never used to recursively encode a
larger compiler-generated product. `Exists` and `Unpack` survive parsing until
witness inference, skolemization, and escape checking. `ExistentialPack` is
checker-generated after all hidden witnesses have been solved; it has no direct
surface syntax.

Tuple and record construction need no special existential syntax. Expected type
drives introduction.

## 3. Unified Binders

Surface syntax keeps optional names because it precedes identity assignment.
Stage-R uses `ElabBinder` for lambda parameters, call arguments, product fields,
constructor fields, and existential payload fields. It carries a stable semantic
ID, name, domain, visibility/relevance/multiplicity metadata, and origin.
`ElabField` and `ElabArg` both refer to that common binder representation.

## 4. Capture-Avoiding Term Substitution

The checker currently centralizes capture-avoiding dependent substitution in:

```haskell
substTyVar :: Name -> Expr -> Expr -> Expr
```

Despite the historical name, the replacement is an arbitrary accepted term,
not merely a type. Pi codomains and telescope tails call the same scoped-binder
implementation; it alpha-renames conflicting binders before substitution.
Stage-R assigns stable semantic IDs after checking so later passes do not redo
name-based binding decisions.

The continuing requirements are:

1. stable binder IDs after name resolution;
2. alpha-renaming under conflicting binders;
3. Pi/Sigma/let/pattern/handler/class scope support;
4. substitution in types, effects, rows, evidence, and shape terms;
5. no substitution through a shadowing binder;
6. source spans preserved or marked generated;
7. free-variable and skolem-scope utilities agree with Stage-R binder identity.

Type-variable substitution is the restricted case where the accepted
replacement happens to be a type term. It must not be a separate implementation
from value-dependent Pi/telescope substitution.

## 5. Type Representation

The authoritative type representation must retain dependent terms. If `Ty` is
kept separate from surface/elaborated expressions, it needs a typed term form
capable of representing indices such as `Succ(n)` and arbitrary total functions
without collapsing them to type names.

The long-term recommendation remains a unified elaborated expression/type IR.
Migration cannot leave two substitution/equality implementations with different
dependency semantics.

## 6. Formation

To infer a telescope, process every binder from left to right:

1. infer the field type at a universe under all preceding binders;
2. extend the context with a rigid binder for named fields;
3. retain the declared field identity and dependency term;
4. return the maximum field universe;
5. record each binder's visibility, relevance, multiplicity, and source.

The binary Sigma rule is the two-field instance of this algorithm.

Anonymous `A * B` still checks `B` under no accessible binder.

## 7. Introduction

Checking a tuple/record against a telescope proceeds left to right:

```text
expected fields: x1:A1, x2:A2(x1), ..., xn:An(...)
actual values:   v1,       v2,          ..., vn
```

For each `i`:

1. normalize the expected field type after all preceding substitutions;
2. check `vi` against it;
3. substitute elaborated `vi` for binder `xi` in remaining field types;
4. retain `vi` in the substitution environment even if it will later erase;
5. report field-specific diagnostics with original declaration spans.

Named fields are reordered by declaration identity before this algorithm.
Missing, duplicate, and unknown fields are errors.

Inference without an expected telescope synthesizes a non-dependent tuple/record
type unless explicit annotations establish dependencies.

## 8. Projection

For projection `p.i` from a telescope:

1. infer and normalize `p`'s type;
2. collect telescope binders through field `i`;
3. construct typed projections `p.0 ... p.(i-1)`;
4. substitute each projection term into field `i`'s type;
5. normalize and return the result;
6. elaborate projection using stable typed-field identity and eventual runtime
   layout index.

The runtime field index is assigned only after erasure. Typed projection index
and runtime index must not be conflated.

## 9. Existential Introduction

When checking a value against `exists binders. Body`:

1. create metavariables for hidden witnesses at the existential's universes;
2. check the payload against `Body` with those metavariables;
3. solve witnesses from fields/annotations/evidence;
4. reject unsolved or ambiguous witnesses;
5. verify scope, positivity, and representation requirements;
6. construct a typed Sigma package;
7. mark hidden witness binders for abstraction and erasure analysis.

Do not expose inferred witnesses in the result interface.

## 10. Existential Elimination

For `unpack package as (a,x) in body`:

1. infer and normalize the package existential type;
2. introduce a fresh skolem `a` for the hidden witness;
3. bind payload `x` at the body with witness replaced by `a`;
4. infer/check `body`;
5. zonk all metavariables before escape analysis;
6. reject `a` in result type, effect row, retained evidence, escaping closure,
   object field, mutable cell, target artifact metadata, or unsolved meta;
7. elaborate to a Sigma elimination node with explicit scope.

An implicit open used by projection runs the same algorithm around the smallest
complete expression that contains the projection.

## 11. Unification

Pi and Sigma unification share binder-aware logic:

```text
unify domain1 domain2
fresh rigid r
unify body1[x1 := r] body2[x2 := r]
```

The rigid variable cannot be solved. Binder visibility, relevance, and
multiplicity also unify according to their variance/compatibility rules.

Occurs check and metavariable assignment include free skolems and universe
levels. A metavariable may be assigned only a term whose free skolems are in its
creation scope.

## 12. Normalization

Add reductions for:

- projection from a known tuple/telescope;
- match on a known constructor package;
- beta reduction after Sigma elimination;
- total type-level functions over witness terms;
- evidence projection from known dictionaries.

Normalization must be effect free and termination guarded. Do not route through
a runtime evaluator that can execute arbitrary CLM functions or silently replace
unsupported nodes with empty values.

## 13. Pattern Checking

Constructor and tuple patterns elaborate left to right. Each binder creates a
typed local and refines subsequent field types. GADT result unification happens
before constructor fields are checked so family indices are available.

Pattern compilation consumes the checked decision tree and retained layout map.
It does not redo type-dependent constructor lookup from names.

## 14. Erasure and Layout

Stage-R implements one semantic erasure map:

```haskell
data TelescopeSlot = TelescopeSlot
  { telescopeFieldId      :: SemanticId
  , telescopeTypedIndex   :: Int
  , telescopeRuntimeIndex :: Maybe Int
  }

newtype TelescopeLayout = TelescopeLayout
  { telescopeSlots :: [TelescopeSlot] }
```

`Nothing` at `telescopeRuntimeIndex` means that the typed field is erased.
`mkTelescopeLayout` assigns dense runtime indices exactly once from binder
relevance. Calls, tuples, constructors, overrides, existential packs, and
existential unpacks carry this map. Target-specific alignment, boxing, transfer,
repr, and debug metadata must consume or refine this semantic map rather than
repeating relevance heuristics.

## 15. CLM and Stage-R

Stage-R represents n-ary construction and elimination explicitly:

```haskell
ETuple [ElabField] TelescopeLayout Expr
EConstructor ConsTag [ElabField] TelescopeLayout Expr
ECall ... [ElabArg] TelescopeLayout Expr
EExistentialPack [Expr] [ElabBinder] ElabExpr TelescopeLayout Expr
EExistentialUnpack [ElabBinder] ElabBinder ElabExpr ElabExpr TelescopeLayout Expr
```

Runtime CLM receives a flat retained payload after this typed layout decision;
an untyped synthetic constructor tag alone is insufficient layout metadata.

Required call/elaboration information includes:

- typed constructor identity and instantiated return;
- typed field IDs and terms;
- Sigma pack/unpack scope;
- relevance and layout map;
- explicit structure evidence retained in packages;
- target/transfer boundaries for existential packages.

Reachable Sigma operations cannot remain an opaque Surface fallback. Stage-R is
structurally closed and validates every executable body. The current direct-call
path uses a checked Stage-R-to-Surface-shaped compatibility adapter because CLM
still consumes the established input shape; it preserves the full typed argument
telescope so Surface-to-CLM performs physical erasure exactly once. Direct
Stage-R-to-CLM lowering is architectural cleanup owned by the implementation
plan, not missing Sigma semantics.

## 16. Backend Lowering

### 16.1 Bytecode

- flat retained-field allocation;
- projection by runtime index;
- witness/evidence field access where retained;
- debug metadata mapping source fields to runtime indices;
- verifier checks constructor/telescope arity.

### 16.2 LLVM/native

- target layout from one semantic telescope map;
- unboxed/packed fields only after representation selection;
- no runtime object for fully erased packages;
- stable ABI metadata for exported existential interfaces;
- reference counting/tracing covers retained evidence and values.

### 16.3 Future managed/source backends

Existentials can lower to generic interfaces, erased boxed payloads, or generated
wrapper classes. The backend must preserve hiding and cannot expose a target
reflection cast as proof of witness equality.

## 17. Interactions

### Structures

First-class dictionaries are ordinary retained Sigma fields unless specialized.

### Classes

Packing a subclass behind an existential preserves its nominal identity.
Subtyping does not reveal the witness.

### Effects

Skolems are tracked in effect rows and handler evidence; they cannot escape via
an installed handler or continuation.

### Laziness

A lazy payload may close over a skolem only while the lazy value remains inside
the existential elimination scope. Escaping closure analysis enforces this.

### Targets

`SomeTarget` keeps target evidence and handle retained. Target transfer of an
arbitrary existential requires a uniform boxed protocol or opening plus
witness-specific `Transfer` evidence.

## 18. Test Matrix

### Unit tests

- capture-avoiding term substitution and shadowing;
- free skolem computation and scope-aware metavariables;
- Sigma formation/unification/normalization;
- left-to-right introduction substitution;
- dependent projection;
- witness inference and ambiguity;
- unpack escape through every retained channel;
- relevance and runtime index mapping.

### Pipeline tests

- dependent records and GADTs;
- nested Pi/Sigma application;
- first-class algebra evidence;
- heterogeneous collections;
- class references inside existentials;
- effects and lazy closures with hidden types;
- `SomeTarget` discovery package.

The Phase 3 executable baseline is `P43` through `P47`, plus promoted
conformance programs for existentials, open rows, tuple patterns, and
projections. `N04`, `N14`, and `N15` pin escape, ambiguity, and index-mismatch
rejection. Evidence-, effect-, lazy-, and target-bearing packages remain tests
for their owning later phases; the telescope foundation does not claim those
features early.

### Backend tests

- LLVM native layout checks for retained and erased witnesses;
- exported ABI layout;
- repr/transfer of dependent packages;
- debug field names after erasure;
- invalid backend lowering fails explicitly.

Completion requires all tests in strict mode and no reachable typed-IR fallback.
