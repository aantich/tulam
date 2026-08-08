# First-Class Class and Object Design

## 1. Scope

This document defines tulam classes, nominal subtyping, dynamic dispatch,
algebra conformance, and target-native object mapping. Surface syntax is fixed by
[LanguageReference.md](LanguageReference.md). Core dependency and coercion rules
are fixed by [CoreDesign.md](CoreDesign.md).

Classes are a first-class language and typed-core concept. They are not merely
records plus naming and are not encoded as algebras. At the same time, a portable
class should map naturally to target-native C++, .NET, JavaScript/TypeScript, or
other object models without forcing platform details into ordinary source.

## 2. Goals

1. Nominal identity and subtype relationships are statically tracked.
2. Dynamic methods dispatch through the runtime object's class.
3. Portable class declarations map to native target classes by default.
4. Algebras remain the orthogonal static abstraction mechanism.
5. Proper Pi dependency is preserved in the presence of subtyping.
6. Foreign classes use the same source model, not a separate ad-hoc FFI type.
7. Memory, effects, nullability, and exceptions remain explicit contracts.
8. Optimizers can devirtualize without changing class semantics.

## 3. Surface Declaration

```tulam
class Animal(name:String, age:Int) = {
    function describe(self:Self) : String = self.name
};
```

The class name introduces a nominal type and constructor. Constructor parameters
introduce fields in declaration order. Methods are declarations inside the class
body and take an explicit receiver unless `static`.

`Self` denotes the dynamic class under definition. It is preferred for virtual
methods because inherited signatures remain correctly specialized.

## 4. Construction and Fields

```tulam
value animal = Animal.new("Milo", 4);
value name = animal.name;
```

Construction checks inherited and own fields in parent-first order. Fields are
immutable by default. Mutable fields use reference/region/effect types rather
than a hidden mutation rule.

The semantic field identity is independent of target offset. Typed field IDs are
mapped to target layout after erasure and representation planning.

Named construction may be added for classes using the same field rules as data
constructors; positional `.new` remains canonical in the current revision.

## 5. Methods

### 5.1 Instance methods

```tulam
function describe(self:Self) : String = ...
```

Calling `object.describe()` elaborates to a method call carrying static method
identity, checked arguments, and the dynamic receiver.

### 5.2 Static methods

```tulam
static function createDefault() : Animal = Animal.new("unknown",0)
```

Static methods have no receiver and use ordinary direct dispatch.

### 5.3 Final methods

```tulam
final function species(self:Self) : String = "Animal"
```

`final` prevents override and permits direct dispatch after ordinary type
checking.

### 5.4 Abstract methods

A method without a body is abstract. It is legal only in an abstract class or
when fulfilled by the declaration's target/foreign contract. Concrete
subclasses must provide an implementation.

## 6. Inheritance

```tulam
class Dog(breed:String) extends Animal("unknown",0) = {
    override function describe(self:Self) : String = self.breed
};
```

The initial language has single implementation inheritance. A class inherits:

- parent nominal subtype relation;
- fields and their order;
- virtual/final/static method contracts as appropriate;
- algebra conformance only when its evidence remains valid for the child.

Parent constructor arguments are expressions checked in the child constructor
context. Backends may lower them to base-constructor calls.

### 6.1 Override checking

`override` is required when replacing an inherited virtual method. The checker
verifies:

- a matching parent method exists;
- parent method is not `final` or static;
- receiver is compatible through `Self` rules;
- parameter variance is safe (invariant in the initial design);
- return type is identical or covariant where target-independent rules permit;
- effect row is no broader;
- resumption/resource behavior is compatible;
- visibility and generic binders are compatible.

An accidental same-named method without `override` is an error.

### 6.2 Super calls

```tulam
super.describe()
```

resolves statically to the immediate parent implementation while retaining the
same receiver object. It is legal only in an overriding instance method.

## 7. Abstract and Sealed Classes

```tulam
abstract class Shape = {
    function area(self:Self) : Float64
};

sealed class SyntaxNode = { ... };
```

Abstract classes cannot be directly constructed. Sealed classes can only gain
direct or indirect subclasses in their defining module. The module compiler
records the complete sealed family for exhaustiveness and target metadata.

Foreign classes are open unless imported metadata and module policy prove a
closed hierarchy.

## 8. Nominal Subtyping

If `Dog extends Animal`, then `Dog <: Animal`. The relation is reflexive and
transitive over declared parent edges.

### 8.1 Subsumption

When an `Animal` is expected and a `Dog` is provided, elaboration inserts an
explicit upcast/coercion term:

```text
Coerce(DogToAnimal, dog)
```

The coercion is often representation-free at runtime but remains in typed core
for sound dependent substitution and backend ABI selection.

### 8.2 Proper Pi interaction

For:

```tulam
function family(x:Animal) : FamilyOf(x) = ...;
```

and `dog:Dog`, application has result:

```text
FamilyOf(Coerce(DogToAnimal,dog))
```

The checker does not substitute the type `Animal` or `Dog` for the term binder.
Inside the function, `x` exposes the declared static `Animal` interface because
the elaborated argument is an `Animal` coercion term. This matches target OOP
typing without weakening Pi semantics.

### 8.3 Downcasts

Downcasts are ordinary checked operations:

```tulam
downcast(Dog, animal) : Maybe(Dog)
```

or an explicitly effectful/throwing variant. `as` remains reserved for
representation conversion and is never a class cast.

### 8.4 Nullability

Portable class references are non-null. Foreign nullable references map to
`Maybe(C)` or an explicit nullable foreign wrapper. Backends do not introduce
silent null values into class types.

## 9. Dynamic Dispatch

The canonical method table is keyed by stable method identity, not only text
name. Runtime object identity determines the most-derived override.

Target-neutral typed IR represents:

```text
MethodCall(staticClass, methodId, receiver, typeArgs, args)
SuperCall(parentClass, methodId, receiver, args)
New(classId, constructorId, args)
FieldGet(fieldId, receiver)
```

Mutation uses explicit effect operations rather than an implicit `FieldSet` on
ordinary immutable fields.

### 9.1 Devirtualization

The optimizer may replace dynamic dispatch with a direct call when whole-program
or sealed-family analysis proves the receiver implementation. It may inline a
target method variant after refinement checking. Debug/reflection policy can
restrict such transformations where observable.

## 10. Classes and Algebras

```tulam
class User(name:String) implements Show(User), Eq(User) = {
    function show(self:Self) : String = self.name;
    function (==)(self:Self, other:User) : Bool = self.name == other.name
};
```

`implements` asks the compiler to construct ordinary evidence for each listed
structure. It matches methods by stable structure member identity/signature,
using explicit mapping where names are insufficient. Structure defaults may
complete an otherwise valid minimal definition, but a missing class-owned
minimal method is an error. `implements` never silently selects structural
derivation.

Structural behavior uses an explicit instance and is limited to a sealed leaf:

```tulam
sealed class Point(x:Int, y:Int) = {};
instance Eq(Point) = derive;
```

The restriction makes the reflected field shape a closed semantic contract.
Open, abstract, and non-leaf classes require explicit behavior because a future
subclass or override must not silently change an existing algebra instance.

Class subtyping does not imply algebra evidence. Algebra inheritance does not
create a nominal class subtype. A class can implement many algebras even though
it has one implementation parent.

Generated evidence is subject to coherence and inherited law validation. A
target class implementation cannot replace it with behavior violating the
canonical algebra contract.

## 11. Pattern Matching and Exhaustiveness

Class patterns can test a runtime class and bind visible fields. This is a
checked downcast within the branch. Sealed families support exhaustive matching.
Open class families require a wildcard/superclass case.

Pattern matching is not the ordinary method-dispatch mechanism. Libraries
should prefer virtual methods where behavior is open to external subclasses.

## 12. Generic and Dependent Classes

Class parameters obey ordinary universe/Pi rules:

```tulam
class Buffer(a:Type, size:Nat)(storage:Vec(a,size)) = { ... };
```

The exact split between class type parameters and constructor fields must remain
unambiguous in parser grammar. Until dedicated two-list syntax is standardized,
the existing parameter list and uppercase/type-variable conventions are used as
defined in the language reference.

Dependent field types are checked as a telescope. Target-native generic mapping
may erase value indices while retaining validation/metadata or generate
specialized classes.

## 13. Target-Native Mapping

The canonical class declaration is portable. A target profile provides an object
model with:

- object header/identity representation;
- field layout and inheritance rules;
- dynamic dispatch ABI;
- constructor/base-constructor convention;
- generic/reified type metadata;
- exception and null convention;
- ownership, GC, or reference-counting convention;
- foreign subclassing/interposition support.

### 13.1 Default mapping

- .NET: emitted CLR class with fields, methods, inheritance, and metadata.
- JavaScript/TypeScript: emitted class/prototype with generated type declarations.
- C++/native: emitted or ABI-compatible class/object layout and virtual dispatch.
- Portable provider: tagged object plus generated method dispatch table.

These are provider strategies, not separate source semantics.

### 13.2 Target overlays

Target blocks supply method variants and foreign metadata:

```tulam
target dotnet {
    function Widget.render(self, context) = extern;
    repr Widget as SystemWidget where { ... };
};
```

Exact foreign-binding syntax must use declarations accepted by the normative
target-block grammar. A target overlay cannot change parent, fields, public
method Pi types, effects, `Self` behavior, or algebra conformance.

### 13.3 Automatic versus explicit repr

Normal portable classes map automatically. `repr` is needed only for wrappers,
pre-existing foreign object identity, unusual ABI layout, proxy semantics, or a
different optimized storage representation.

### 13.4 Foreign subclassing

Subclassing a foreign class requires metadata for overridable methods,
constructor rules, accessibility, object lifetime, callback/trampoline ABI, and
exception/effect conversion. Unsupported foreign inheritance fails target
planning with a precise diagnostic.

## 14. Effects and Methods

Methods use ordinary effect rows:

```tulam
function save(self:Self) : Eff { file:FileIO } Unit = ...
```

A method is pure only when its observable behavior is pure. Foreign metadata and
overrides must preserve or narrow the declared effect row. Mutation, UI access,
exceptions, async suspension, locks, and callbacks are reflected as effects or
checked resource types.

Multi-shot continuations cannot duplicate a non-duplicable object/resource
receiver without evidence.

## 15. Memory and Identity

Class values have identity unless a class is explicitly lowered as a value type
under a compatible semantic contract. Equality is not supplied automatically:

- reference identity belongs to an explicit identity operation/algebra;
- structural equality is a user/derived `Eq` instance;
- target-native equality must map to the selected contract, not platform default.

Native reference counting, tracing GC, arenas, and managed GC are target
strategies. Cross-target transfer may copy value state or create a proxy; the
chosen `Transfer` instance must state which identity semantics apply.

## 16. Visibility and Encapsulation

Module visibility applies to classes and methods. Fine-grained `private` and
`protected` member syntax is not part of the current reference. Until added,
public class members are exported according to module export rules and internal
implementation should use opaque/module-private helper types.

Target backends must not expose hidden constructors or fields merely because a
platform reflection mechanism can access them.

## 17. Reflection

Class reflection is typed and policy-controlled. Stable metadata may expose
class identity, parent, method/field descriptors, and attributes. Reflection
does not bypass effects, visibility, downcast checks, or target availability.

Compile-time `TypeView` carries class identity, modifier, public field
telescope, and method signatures. Structural `DataCode` is not generally
available for an open hierarchy; explicit structural derivation accepts only a
sealed leaf. `RuntimeTypeRep(a)` exposes closed semantic type identity only and
does not grant access to fields or methods.

Target object offsets, headers, vtables, alignment, and calling conventions are
provider `LayoutRep` facts, not class reflection. A platform reflection API may
be exposed through an explicit target-qualified effectful library, but it does
not redefine the portable contract.

Ahead-of-time targets can require explicit reflection roots. Content/artifact
identity includes exported reflection shape.

## 18. Compiler Data Model

Canonical class metadata records:

```text
ClassDecl
  classId, parameters, parent, constructorArgs,
  ownFields, methods, modifiers, implementedStructures,
  sealedFamily, visibility, source

MethodDecl
  methodId, classId, name, binders, Self type,
  result, effects, modifier, body

SubtypeCoercion
  sourceClass, targetClass, parentPath, elaboratedTerm
```

Target metadata is separate:

```text
TargetClassBinding
  canonicalClassId, targetProfile, foreignIdentity,
  objectABI, layout, methodBindings, constructorBindings,
  ownership, exception/null mapping
```

Keeping these records separate prevents platform details from changing semantic
class identity.

## 19. Diagnostics

- unknown/inaccessible parent;
- inheritance cycle;
- attempt to subclass sealed/final class outside permitted scope;
- abstract class construction;
- missing/accidental/invalid override;
- field collision or invalid parent constructor arguments;
- unsafe parameter/result/effect variance;
- `Self` escaping an invalid static context;
- ambiguous algebra method mapping;
- unchecked class downcast or misuse of `as`;
- target object ABI cannot represent the hierarchy;
- foreign null/exception/mutation not reflected in type/effect;
- target variant changes canonical class contract.

## 20. Conformance Tests

1. Construction, field layout, methods, static/final/abstract behavior.
2. Multi-level inheritance and super calls.
3. `Self` typing and override variance/effects.
4. Explicit coercion insertion with dependent Pi results.
5. Safe downcasts and null mapping.
6. Sealed-family pattern coverage.
7. `implements` evidence and law/coherence checks.
8. Portable-provider dynamic dispatch and devirtualization equivalence.
9. Native class/object mapping and memory management.
10. Foreign subclass/method/exception/callback boundaries.
11. Target overlay refinement and cross-backend behavioral parity.
12. Class values in Sigma, lazy, effect, concurrency, and transfer contexts.

Implementation phases are defined in [ImplementationPlan.md](ImplementationPlan.md).
