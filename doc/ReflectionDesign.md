# Typed Reflection, Data Codes, and Derivation Design

## 1. Scope and Authority

This document refines the approved reflection and derivation contracts in
[LanguageReference.md](LanguageReference.md) and
[LanguageDesign.md](LanguageDesign.md). Surface spelling and programmer-visible
typing rules remain owned by the language reference. Target layout is owned by
[TargetDesign.md](TargetDesign.md), and implementation status is owned only by
[ImplementationPlan.md](ImplementationPlan.md). Generated declarations obey the
stage contracts and deterministic scheduler in
[CompilerArchitecture.md](CompilerArchitecture.md).

The design has four deliberately separate layers:

1. checked semantic identity through `TypeRep(a)`;
2. scope-safe compile-time descriptions through `TypeCode`, `TypeView`,
   `DataShape`, and `DataCode`;
3. algebra-owned procedural derivation that produces ordinary evidence; and
4. explicit runtime semantic metadata through `RuntimeTypeRep(a)`.

None of these layers exposes a target's size, alignment, field offsets, calling
convention, object header, or instruction selection. Those facts belong to the
selected target provider's `LayoutRep`.

## 2. Design Principles

### 2.1 Typed, unforgeable identity

`TypeRep(a)` is indexed by the type it represents. A value of `TypeRep(a)` can
only be introduced by checked reflection; strings, constructor tags, and target
metadata cannot be cast into it. Transformations preserve their scope and
universe indices.

### 2.2 Semantic shape is not storage layout

Semantic reflection describes nominal identities, parameters, flat constructor
telescopes, result indices, class modifiers, and method signatures. A target
provider independently chooses storage. Consequently:

- derivation behaves identically for native, managed, JavaScript, and future
  targets;
- changing an object header cannot change derived equality;
- representation selection does not leak into portable metaprograms; and
- runtime metadata never grants access to raw object memory.

### 2.3 Telescopes remain primitive

Type parameters, constructor fields, method parameters, and generated data are
represented by n-ary telescopes. `TypeCode` uses one telescope node with an
ordered field sequence. Neither reflection nor derivation may synthesize a
binary-pair chain for an n-field declaration.

### 2.4 Generation rejoins the ordinary language

A computed declaration's generator is resolved and checked before compile-time
execution. Its result becomes an ordinary generated declaration work item with
a typed generator identity and complete origin chain. That work item traverses
the same declaration indexing, resolution, elaboration, typed analyses,
`CheckedModule` seal, and Stage-R projection as source declarations. Generated
declarations do not receive a privileged environment, Stage-R, or backend
route.

### 2.5 Derived evidence is ordinary evidence

Derivation is owned by the algebra, explicitly requested by a declaration, and
subject to the same requirements, coherence, laws, specialization, and target
provider rules as handwritten instances. It is not compiler-wide magic keyed
only by names such as `Eq` or `Show`.

## 3. Compile-Time Reflection Types

The standard library declares:

```tulam
primitive TypeRep(a:Type);
primitive TypeCode(context:Type, level:Nat);
primitive DataCode(context:Type, level:Nat);
primitive TypeView(context:Type, level:Nat);
primitive DataShape(context:Type, level:Nat);
```

`context` identifies the binder scope in which a code is valid. `level`
identifies its universe level. The initial public constructors return
`Unit`/`Z`; the indices are present now so higher-universe and open-code support
does not require an untyped redesign.

Internally, bound variables use scope indices rather than source names. Source
names remain diagnostic metadata. Validation rejects a negative or escaping
binder before code can be reified as a declaration.

### 3.1 `TypeRep(a)`

```tulam
function reflect(item:a) : TypeRep(a) = intrinsic;
```

In an ordinary expression, `item` is a checked representative value. In a
computed data declaration, `reflect(T)` may reflect a checked type term without
constructing a runtime value. `TypeRep` is compile-time-only and cannot reach
`RuntimeCore`.

### 3.2 `TypeCode(context, level)`

`TypeCode` is the scope-safe code for a checked type expression. Its semantic
forms include universes, bound variables, nominal applications, Pi types,
n-ary telescopes, effect types, and rows. Nominal references retain semantic
identity when available; consumers must not recover identity by parsing a
pretty-printed type name.

```tulam
function typeCode(rep:TypeRep(a)) : TypeCode(Unit, Z) = intrinsic;
```

### 3.3 `TypeView` and `DataShape`

```tulam
function typeView(rep:TypeRep(a)) : TypeView(Unit, Z) = intrinsic;
function dataShape(rep:TypeRep(a)) : DataShape(Unit, Z) = intrinsic;
```

`TypeView` classifies a checked nominal declaration as data, primitive, opaque,
or class and carries only the semantic metadata permitted by visibility.
`DataShape` is the transparent parameter and constructor telescope of a data
declaration. Opaque types do not yield a transparent shape outside their
authority boundary.

These values are inspected through the typed standard-library operations
approved for the reflection kernel. Their implementation representation is not
part of the language and cannot be pattern-matched as a target object.

### 3.4 `DataCode(context, level)`

```tulam
function dataCode(rep:TypeRep(a)) : DataCode(Unit, Z) = intrinsic;
```

`DataCode` is a pure, transformable description of a transparent data
declaration. It contains the declaration name, parameter telescope,
constructor identities and tags, retained/erased field telescope, constructor
result codes, and universe level. It contains no visibility authority, methods,
or target layout.

The approved kernel operations are:

```tulam
renameDataType(code, newName)
renameConstructor(code, oldName, newName)
dropConstructor(code, name)
addNullaryConstructor(code, name)
replaceFieldType(code, constructorName, fieldName, replacementTypeCode)
```

Each operation preserves `context` and `level`. Unknown constructors or fields,
invalid constructor names, duplicate names, escaping codes, and inconsistent
results reject the computed declaration.

## 4. Computed Data Declarations

A data declaration body may be a compile-time expression returning `DataCode`:

```tulam
type Source(a:Type) = None + Some * item:a;

function schema(code:DataCode(Unit, Z)) : DataCode(Unit, Z) =
    renameConstructor(
        renameConstructor(renameDataType(code, "Generated"),
            "None", "Absent"),
        "Some", "Present");

type Generated(a:Type) = schema(dataCode(reflect(Source(a))));
```

The computation is pure, target-neutral, terminating, and evaluated with a
bounded compile-time kernel. It may call ordinary total Tulam helper functions
whose evaluated bodies stay inside that kernel. It may not perform effects,
target discovery, foreign calls, runtime reflection, unrestricted recursion,
or target layout inspection.

The resulting `DataCode` must have exactly the declared type name and parameter
arity. A deliberate rename is therefore part of the computation, not an
implicit compiler correction. After validation, the compiler materializes
ordinary constructors and discards all compile-time reflection values.

## 5. Visibility and Abstraction

Each checked nominal declaration has one target-neutral semantic descriptor.
Its public interface follows module visibility:

- a public transparent data type exports its semantic constructor shape;
- a public opaque type exports nominal identity but not constructors, methods,
  or its local representation code;
- a private type descriptor is absent from the exported interface; and
- class metadata exposes only the public semantic class contract.

Attempting to obtain `DataCode` for an unavailable or opaque shape is a static
error. This is an abstraction guarantee, not a backend limitation.

## 6. Procedural Derivation

An algebra owns its derivation recipe:

```tulam
algebra Eq(a:Type) = {
    function (==)(x:a, y:a) : Bool;

    derive {
        function (==)(x:a, y:a) : Bool =
            structuralEq(reflect(x), x, y)
    }
};
```

An instance opts in:

```tulam
instance Eq(Box(a)) = derive;
```

The compiler executes the checked recipe over the target type's semantic
descriptor. Structural plan operations traverse constructors and their flat
field telescopes, generate ordinary pattern matches and method calls, and then
disappear. The resulting functions re-enter normal checking and Stage-R.

The standard structural plan primitives are compile-time-only:

```tulam
structuralEq(rep, x, y)
structuralCompare(rep, x, y)
structuralShow(rep, x)
structuralHash(rep, x)
```

They are library-selected recipe operations, not globally implicit behavior.
An algebra may choose different checked derivation logic.

### 6.1 Derivation capability and failure

The compile-time protocol is represented by the `Derivation` effect:

```tulam
effect Derivation = {
    function requireEvidence(goal:Type) : goal;
    function rejectDerivation(error:DeriveError) : Unit
};
```

`requireEvidence` records a generated evidence obligation.
`rejectDerivation` terminates generation with a structured static error. The
compiler handles both operations while executing the recipe; neither operation
may remain in executable code.

For example, a recipe can require a closed supporting instance before emitting
its structural plan:

```tulam
function checkedShow(x:a) : String =
    let available = requireEvidence(Show(String)) in
    structuralShow(reflect(x), x)
```

The returned handle is phase-scoped evidence for recipe execution. The
generated runtime method receives only the ordinary evidence requirements
inferred from its emitted calls; no `Derivation` value or operation is retained.

Structural plans issue `requireEvidence` conceptually for every retained field
operation. The compiler resolves closed obligations immediately and abstracts
requirements that depend only on parameters of the derived instance head. A
missing closed instance, ambiguous evidence, or an obligation containing an
escaping local type rejects derivation.

### 6.2 Inferred and declared requirements

For:

```tulam
type Box(a:Type) = Box * item:a;
instance Eq(Box(a)) = derive;
```

the generated provider has the inferred requirement `Eq(a)`. Multiple field
requirements are deduplicated by semantic evidence identity. If an instance
declaration writes an explicit `requires` list, that list is a checked contract:
it must entail every requirement generated by the recipe. It is not a way to
hide an obligation.

### 6.3 Eligible declarations

Transparent data declarations are structurally derivable. A class may request
structural derivation only when it is a sealed leaf, so its current field shape
is a closed semantic contract. Open, abstract, or non-leaf class hierarchies
must provide explicit class-owned behavior.

Opaque and primitive declarations do not expose structural shape. They use an
explicit instance, an intrinsic provider, or a representation-aware instance
whose public contract does not violate opacity.

## 7. Classes and Algebra Evidence

Class identity and structural shape are not interchangeable:

```tulam
class Key(item:Int) implements Eq(Key) = {
    function (==)(self:Key, other:Key) : Bool =
        self.item == other.item
};
```

`implements` means that matching explicit class methods define the class-owned
algebra behavior. It may use structure defaults after the explicit minimal
definition is satisfied, but it never silently invokes a derive recipe.

Structural behavior is requested separately:

```tulam
sealed class Point(x:Int, y:Int) = {};
instance Eq(Point) = derive;
```

Both routes produce ordinary coherent evidence. The distinction prevents a
later field, subclass, or backend mapping from silently changing explicitly
designed object semantics.

## 8. Runtime Reflection

Runtime reflection is explicit and semantically narrower than compile-time
reflection:

```tulam
primitive RuntimeTypeRep(a:Type);
function runtimeTypeRep(item:a) : RuntimeTypeRep(a) = intrinsic;
function runtimeTypeName(rep:RuntimeTypeRep(a)) : String = intrinsic;
```

`RuntimeTypeRep(a)` is an ordinary typed runtime value. Generic functions using
it are specialized when required so a closed artifact records a canonical
semantic type identity such as `Int` or `Choice(String)`. The reflected value is
still evaluated according to ordinary strict semantics.

Runtime reflection does not expose fields, constructors, class-private data,
object addresses, target storage, or `LayoutRep`. Richer runtime metadata must
remain capability- and visibility-controlled and must be rooted during
artifact planning.

## 9. Target Layout Boundary

Every target provider freezes a map from semantic type identity to an internal
`LayoutRep`. A layout representation records provider storage facts needed for
parameters, results, retained fields, aggregates, and ABI validation. It is
constructed after semantic checking and cannot be queried by portable
derivation or computed data declarations.

`repr` may influence which layout the target selects, but a `repr` conversion is
still an explicit semantic boundary. It does not mutate `TypeCode` or make
layout reflection part of `TypeRep`.

## 10. Compiler Pipeline Contract

The canonical order is:

```text
parse computed declaration
-> evaluate typed reflection kernel
-> validate scope/universe/name/arity/visibility
-> materialize ordinary data declaration
-> build semantic descriptors and interfaces
-> execute requested algebra derive recipes
-> infer/check evidence requirements
-> ordinary strict checking and closed Stage-R
-> artifact specialization and evidence discharge
-> RuntimeCore (no compile-time reflection values)
-> target provider and LayoutRep
```

RuntimeCore verification rejects any escaped compile-time reflection,
derivation operation, structural plan primitive, or unresolved evidence.
Specialization may discharge a concrete inferred requirement to its exact
evidence identity; a genuinely generic requirement remains a first-class
dictionary binder.

## 11. Diagnostics and Testing

Diagnostics distinguish at least:

- unknown or opaque reflected type;
- invalid or escaping type code;
- computed declaration name/parameter mismatch;
- invalid constructor or field transformation;
- derivation unsupported for the declaration category;
- missing, ambiguous, escaping, or underdeclared evidence;
- residual compile-time operation at RuntimeCore; and
- runtime reflection over an open unspecialized type.

Stable public codes separate the families: `TLC-REFLECT-0001` covers semantic
shape availability, `TLC-REFLECT-0002` covers code evaluation/transformation,
`TLC-DERIVE-0001` covers recipe or target eligibility, `TLC-DERIVE-0002`
covers evidence obligations, and `TLC-DERIVE-0003` covers malformed or residual
compile-time operations.

Each reflection or derivation feature requires multiple Tulam programs. The
acceptance matrix includes computed declarations, transform composition,
parameterized scope preservation, direct derivation capability handling,
inferred evidence, explicit recipe rejection, runtime composition,
class-owned behavior, sealed-leaf structural class derivation, opacity,
name mismatch, removed unsafe reflection, and rejected open-class derivation.
