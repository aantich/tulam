# Cross-Platform Interop Design

## 1. Scope

This document defines interop with managed runtimes, JavaScript/TypeScript,
C/C++, system frameworks, and future target providers. It preserves the
contract-first rules in [InteropPattern.md](InteropPattern.md), native class
semantics in [ClassDesign.md](ClassDesign.md), and abstract target semantics in
[TargetDesign.md](TargetDesign.md).

Interop should feel direct, but it is never untyped magic. Target metadata,
representations, ownership, null, exceptions, mutation, callbacks, async
behavior, and platform availability are checked and recorded.

## 2. Principles

1. One tulam source language is used for portable and foreign code.
2. Target imports expose metadata through ordinary names and types.
3. Portable contracts are defined before platform implementations.
4. Imported classes participate in the first-class class/subtyping system.
5. Foreign effects are explicit in effect rows.
6. Physical type mapping uses target representation evidence.
7. Cross-target movement uses `Transfer`, not representation casts.
8. Platform heuristics are conservative and overridable in provider metadata.
9. ABI and metadata versions are part of artifact identity.
10. Unsupported/ambiguous boundaries fail with diagnostics rather than silently
    changing semantics.

## 3. Target Imports

```tulam
import System.Collections.Generic target dotnet;
import Web.DOM target browser;
import stdio target native;
```

A target import asks the selected provider's metadata resolver to make foreign
declarations available in that target overlay. It does not make the importing
module executable only on that target unless exported declarations actually
depend on target-only types/capabilities.

Selective imports use normal module filtering:

```tulam
import System.Collections.Generic (Dictionary, HashSet) target dotnet;
```

Aliases and other import conveniences should use one module grammar rather than
an interop-specific import language.

## 4. Metadata Resolver

### 4.1 Provider interface

Each target provider supplies a resolver capable of loading normalized metadata:

- namespaces/modules and exported names;
- classes, parent relationships, interfaces/protocols, and sealed/final flags;
- constructors, methods, properties, events, and fields;
- generic parameters, variance, constraints, and reification;
- function symbols and calling conventions;
- struct/union/enum layouts;
- nullability, exceptions, async/task behavior, and ownership;
- purity/effect classifications with confidence/source;
- ABI/version and link requirements.

### 4.2 Pipeline position

The parser records target imports without requiring full foreign resolution.
Module/interface elaboration then asks the resolver for only names needed by the
module. This supports lazy metadata loading and deterministic caches.

Normalized metadata enters a target-qualified environment. Semantic type
checking refers to stable foreign declaration identities, not resolver-specific
strings.

### 4.3 Generated bindings

When metadata is missing or unsuitable, a package generates a normal tulam
binding module and provider manifest. The current surface language does not add
handwritten `extern class`, `extern struct`, `method`, `property`, `maps`, purity
annotation, or varargs grammar.

Inside a target block, canonical `extern function` declarations cover simple
symbols:

```tulam
target native {
    extern function write(fd:Int, bytes:ByteArray, count:Int) : Int;
};
```

Richer classes/structs are imported/generated through provider metadata so they
use the ordinary class/type model.

## 5. Foreign Types

### 5.1 Semantic identity

An imported foreign type has a stable target-qualified semantic identity. It can
be referenced by portable code only when:

- the target constraint remains visible in the interface; or
- a portable class/algebra/effect/opaque wrapper hides it; or
- a target-independent semantic type is connected through `repr`.

### 5.2 Primitive and value types

Foreign integers, floats, characters, strings, enums, structs, tuples, and
option-like values map through checked target representations. The compiler does
not use one universal hardcoded table for all targets.

Provider defaults can establish common mappings, but domain mismatches require
an embedding or explicit conversion. Examples include JavaScript number versus
full 64-bit integer, UTF-16 code units versus Unicode scalar indices, and C enum
width/invalid values.

### 5.3 Classes

Foreign classes enter the same nominal hierarchy as tulam classes. Metadata
supplies parent/interface relationships, virtual/final/static methods,
constructors, accessibility, nullability, and ownership.

Ordinary class syntax can subclass a foreign class when the target provider can
emit the required runtime metadata and trampolines:

```tulam
class CounterButton(count:Ref(Int)) extends Button("Count") = {
    override function onClick(self:Self, event:ClickEvent)
        : Eff { ui:UI, refs:MutableRef } Unit = ...
};
```

The class is target-dependent through its imported parent. No alternate extern
subclass syntax is used.

### 5.4 Structural records

JavaScript object shapes and C record views can map to structural row types when
identity/inheritance is irrelevant. Mutable or optional properties carry
effects/option types. A structural record is not silently treated as a nominal
class.

## 6. Member and Call Resolution

Dot syntax is uniform:

```tulam
object.field
object.method(args)
TypeName.staticMethod(args)
TypeName.new(args)
```

Resolution uses the receiver's checked type and follows:

1. nominal/structural field;
2. class/foreign property or method including inherited members;
3. imported extension functions explicitly in scope;
4. error with overload candidates.

Property reads and writes elaborate to stable accessor identities. A setter is
effectful according to metadata/contract; source name rebinding remains illegal.

### 6.1 Overloads

Overload resolution considers:

- arity and named arguments;
- exact type match;
- implicit subtype upcasts;
- literal elaboration;
- declared representation boundary conversions;
- generic constraint solving;
- expected result type;
- effect compatibility.

It does not insert arbitrary `Convertible` chains. If more than one candidate is
equally valid, the programmer adds a type annotation, qualification, or a
generated explicitly named wrapper.

Provider-specific overload ranking may refine tie-breaking only when it is
deterministic and documented in the imported interface hash.

## 7. Subtyping

Imported class parent edges participate in nominal subtyping. Upcasts elaborate
to explicit core coercions and usually lower to no-op/reference/interface casts.
Downcasts use checked ordinary APIs returning `Maybe` or an effectful failure;
`as` is reserved for representation conversion.

Generic variance comes from normalized metadata. Mutable generic containers are
invariant unless the target contract proves a safer variance. Tulam declaration-
site variance syntax is not part of the current language reference; provider
interfaces retain variance internally until a future general surface design.

Structural row compatibility remains separate and is used for record/duck-typed
interfaces, not to bypass nominal class invariants.

## 8. Null, Exceptions, and Failure

### 8.1 Null

Portable class/reference types are non-null. Imported nullable references map to
`Maybe(T)` or an explicit foreign nullable representation. Provider metadata is
trusted only to the configured safety level; unannotated foreign reference
returns default conservatively to nullable unless a package contract proves
otherwise.

There is no unsafe global mode that silently places null in `T`. An unsafe
boundary must use an explicit unsafe provider/package capability and remains
auditable.

### 8.2 Exceptions

Foreign exceptions map to an effect such as `Raise(ForeignError)` or to an
explicit `Either` wrapper chosen by the canonical binding. There is no implicit
language `try`, postfix `!`, or “exceptions do not exist” rewrite rule.

```tulam
function parseInt(text:String)
    : Eff { error:Raise(ParseError) } Int = intrinsic;
```

A target handler can lower the effect to native exceptions. Conversely, a
foreign call that may throw cannot be imported as pure total code.

### 8.3 Process/target failure

Remote/container/process failures use the target execution/transfer effect
model. They are not collapsed into ordinary foreign method exceptions when
outcome can be unknown.

## 9. Mutation and Reference Semantics

### 9.1 Two forms, both effect tracked

tulam supports:

| Form | Example types | Management |
|------|---------------|------------|
| tulam-native mutable resources | `Ref(a)`, `MutArray(a)` | tulam runtime/target handler |
| foreign mutable objects | managed collection, DOM node, C++ object | target ownership/runtime |

Neither is available to pure code. Variables are immutable; mutation occurs
through cells, mutable arrays, object setters/methods, or explicit foreign
pointers and contributes an effect label.

### 9.2 Native mutable values

```tulam
primitive Ref(a:Type);

effect MutableRef = {
    function newRef(value:a) : Ref(a);
    function readRef(ref:Ref(a)) : a;
    function writeRef(ref:Ref(a), value:a) : Unit
};
```

`Ref` may contain semantic values whose target ownership evidence permits
retention. Imported object references therefore need a correct retain/release,
GC handle, region, or affine ownership contract; they are not admitted merely
because their name has kind `Type`.

### 9.3 Foreign mutation

```tulam
action update(button:Button, count:Ref(Int))
    : Eff { ui:UI, refs:MutableRef } Unit = {
    next = readRef(count) + 1;
    writeRef(count,next);
    button.text = show(next)
};
```

The inferred row is the union of native and foreign effects. Pure helper calls
remain pure.

### 9.4 Contained mutation

Pure APIs may use local mutation through a scoped region/handler whose rank-2
type proves mutable references and aliases do not escape, analogous to `runST`.
There is no `@contained` honor-system annotation.

Target-specific optimization can recognize and lower such checked regions to
stack/native mutation while preserving a pure external type.

## 10. Purity and Effect Classification

### 10.1 Conservative default

Foreign metadata signals are evidence, not proof of referential transparency.
For example, a getter or `const` method may observe mutable state. Resolver
classification distinguishes:

```text
PureTotal
PureMayFail(error)
Read(effect)
Write(effect)
Async(effect)
UnsafeUnknown
```

Unclassified calls default to an explicit foreign effect.

### 10.2 Signals

Providers can consider C/C++ `const`/attributes, .NET purity/readonly/nullable
metadata, TypeScript readonly declarations, known immutable types, and curated
package manifests. Heuristics never override an explicit package contract.

### 10.3 Algebra use

Pure algebra evidence can call only `PureTotal` foreign operations or operations
whose local effects are discharged by a checked scoped handler. Effects belong
in effect handlers/actions. A target instance that violates this is rejected.

### 10.4 Overrides

Purity/effect overrides live in the generated provider manifest or checked
wrapper declaration, with source/version/audit metadata. The surface language
does not add `@pure`, `@effectful`, `@contained`, or `maps` syntax.

## 11. Algebras and Foreign Interfaces

A foreign interface/protocol can generate a tulam structure when its contract
matches. This is not automatic equivalence with an existing algebra.

Mapping an existing algebra such as `Ord` to a foreign comparison interface is
an explicit provider instance/wrapper checked for:

- member types and variance;
- null/error/effect semantics;
- all inherited law obligations;
- equality/order domain and locale;
- target object identity/ownership.

The provider emits ordinary target-qualified instances. No `algebra ... maps ...`
surface form is needed.

Conversely, a tulam algebra may emit as a target interface/dictionary when an
export ABI requests it. Classes implementing the algebra can implement that
interface through generated adapters.

## 12. Representations at Boundaries

All physical mapping uses target-qualified `repr` evidence where automatic
class/primitive ABI mapping is insufficient:

```tulam
target dotnet {
    repr String as SystemString where {
        function toRepr(value:String) : SystemString = intrinsic;
        function fromRepr(value:SystemString) : String = intrinsic
    };
    instance Textual(String) = intrinsic;
};
```

This mapping does not remove the portable `Utf8` type. A .NET artifact may use
canonical `String` values represented by `System.String` and portable `Utf8`
values represented by validated bytes in the same program. Both implement the
same scalar-indexed `Textual` algebra. Provider associations map the former to
checked host methods; ordinary Tulam compilation supplies the latter. Native
instead represents canonical `String` as validated UTF-8, making the portable
`repr String as Utf8` edge physically identity-compatible.

`repr` and algebra evidence have deliberately separate jobs: `repr` establishes
semantic/storage identity and conversions, while an algebra establishes the
operations and laws available to generic code. Neither introduces a second FFI
surface language.

Mutable foreign containers are not valid pure representations of immutable
tulam values unless the mapping establishes snapshot/fresh-copy semantics and
the inverse/domain contract. A read-only interface name alone does not prove
immutability of the underlying object.

Representation conversion can be optimized away when layout/identity is already
compatible. Transfer to another target remains separate and effectful.

## 13. Generics and Higher Kinds

Target strategy varies:

- managed runtimes may retain/reify generic parameters;
- JavaScript may erase them but emit TypeScript declarations;
- native providers may monomorphize or use dictionaries;
- foreign ABIs may expose only selected instantiations.

The semantic tulam Pi/universe type remains the same. Target lowering chooses a
strategy represented in the target profile and artifact key.

Higher-kinded algebras generally lower to dictionaries, adapters, or
specialization because most target object systems cannot express HKT directly.
Interop failure to export an HKT does not weaken its internal type.

## 14. Callbacks and Closures

A tulam function crosses a foreign boundary only when the provider can represent
its Pi type, effects, calling convention, capture environment, lifetime, thread
affinity, and exception behavior.

Noncapturing callbacks can lower to function pointers. Capturing callbacks use
closures/delegates/blocks with retained environments and release hooks. A C ABI
without context pointer requires a generated trampoline and may reject escaping
or concurrent use.

Callbacks re-entering tulam register scheduler, handler, ownership, and target
context before invoking code. Foreign threads do not call into the runtime as
anonymous unmanaged execution.

## 15. Async Interop

Foreign promises/tasks/futures map to structured task/effect adapters. Awaiting
uses ordinary library functions/effects, not a new language keyword. Adapter
contracts define cancellation, multiple awaits, exception mapping, scheduler
affinity, and whether foreign completion can outlive a tulam scope.

Exported tulam async functions map to target-native async types only through a
target export adapter preserving those semantics.

## 16. Ownership and Lifetimes

Provider metadata classifies values as managed, retained/released, unique,
borrowed, weak, arena/region-bound, static, or unknown. Typed wrappers and
multiplicity enforce use:

- borrowed values cannot escape the borrow/foreign call scope;
- unique values cannot be duplicated;
- managed references use runtime handles across native frames;
- weak references return `Maybe` on upgrade;
- destructors/finalizers run through resource effects/scopes;
- callbacks retain captures for exactly their registered lifetime.

Unsafe pointers and unchecked casts require an explicit low-level capability and
are outside ordinary interop convenience.

## 17. Exporting tulam APIs

Export adapters map canonical declarations to target naming, calling convention,
classes/interfaces, generics, effects/exceptions, async types, representations,
and ownership.

The compiler emits target metadata (`.d.ts`, managed metadata, C headers, etc.)
from checked interfaces. Exported wrappers validate foreign inputs before they
enter semantic tulam code.

## 18. Backend Strategies

### .NET-like managed targets

- native classes/delegates/generics where compatible;
- effect handlers map to exceptions/tasks/platform services;
- sum types use generated class/value layouts;
- runtime/GC ownership is integrated through target profile.

### JavaScript/TypeScript

- classes/prototypes and tagged objects;
- erased generics plus emitted `.d.ts`;
- Promise adapters for async effects;
- structural rows for object shapes where nominal identity is unnecessary.

### C/C++/native

- exact ABI metadata from headers/debug descriptions;
- native classes/vtables where interoperable;
- monomorphization/dictionaries for generics;
- explicit closure context and ownership;
- C error/errno/result mapping to effects;
- reference counting/regions/foreign destructors through runtime adapters.

### Apple/ObjC

Detailed target-provider behavior is in
[AppleInteropDesign.md](AppleInteropDesign.md) and must follow these same class,
effect, ownership, and target rules.

## 19. Diagnostics

- unresolved/ambiguous metadata name or overload;
- foreign type escapes an incompatible portable interface;
- nullability or exception contract missing;
- impure/unknown call in pure code or algebra evidence;
- imported parent/method incompatible with class override;
- ownership/borrow/callback lifetime escape;
- target lacks calling convention/closure/async support;
- representation is lossy/partial where total mapping is required;
- ABI/version mismatch at link/deploy;
- callback enters runtime from unsupported thread/context;
- target fallback could repeat an observed foreign effect.

## 20. Conformance Tests

1. Lazy metadata loading, cache invalidation, and ABI identity.
2. Names, overloads, generics, variance, and expected-result resolution.
3. Class import/subtyping/override/foreign subclassing.
4. Null and exception/effect boundaries.
5. Native and foreign mutation in one effect row.
6. Scoped contained mutation non-escape.
7. Pure/unknown metadata classification and target instance enforcement.
8. Total/restricted/copy representations.
9. Callback capture, lifetime, re-entry, failure, and thread affinity.
10. Async task/cancellation adapters.
11. Managed, RC, borrowed, unique, weak, and destructor ownership.
12. Exported API metadata and foreign-input validation.
13. Differential behavior across portable and target implementations.

Implementation phase ordering is defined only in
[ImplementationPlan.md](ImplementationPlan.md).
