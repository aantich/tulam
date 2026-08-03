# Apple and Objective-C Target Interop Design

## 1. Scope

This document specializes [InteropDesign.md](InteropDesign.md) for Apple native
targets. It introduces no Apple-specific language syntax. Objective-C/Swift/C
frameworks are target metadata and ABI providers behind ordinary imports,
classes, effects, representations, and target blocks.

## 2. Runtime Strategy

Pure tulam code compiles through the native backend. Objective-C interaction
uses the system runtime and ABI:

- `objc_msgSend` family for method calls;
- `objc_getClass` and selector registration for lookup;
- Objective-C class registration for tulam subclasses;
- Blocks ABI for callbacks;
- ARC/CoreFoundation ownership adapters;
- C ABI for struct/enums/functions;
- framework link/load metadata.

Swift-only APIs require either Objective-C exposure, a generated C/Objective-C
shim, or a future Swift target provider. They are not made callable by an
unchecked name lookup.

## 3. Imports and Metadata

```tulam
import AppKit target appleNative;
import Foundation target appleNative;
import CoreGraphics target appleNative;
```

The Apple target resolver reads Clang modules/headers, Objective-C runtime
metadata where needed, nullability/ownership annotations, and provider manifests.
It normalizes:

- `@interface` as foreign nominal classes;
- `@protocol` as generated structures and/or class interface metadata;
- methods/selectors, properties, constructors, categories, and optional methods;
- C structs/unions/enums/options and functions;
- Objective-C lightweight generics;
- nullability, `instancetype`, ownership, availability, thread affinity;
- Blocks and callback conventions;
- framework/link requirements and deployment versions.

SDK availability is part of target capability evidence. Importing an API newer
than the deployment target requires availability handling or fails planning.

## 4. Objective-C Classes

Imported Objective-C classes participate in nominal class subtyping. Ordinary
dot/method syntax resolves to typed selector identities:

```tulam
value title : String = window.title();
action show(window:NSWindow) : Eff { ui:UI } Unit = {
    window.makeKeyAndOrderFront(Nothing)
};
```

Readonly Objective-C properties are not automatically pure merely because no
setter exists. Provider contracts classify whether a getter is `PureTotal`, a
read effect, may fail, or is unsafe/unknown.

`nil` and `_Nullable` map to `Maybe`. `_Nonnull` can map to a non-null class type
when metadata/provider policy is trusted. Unspecified nullability is conservative.

## 5. Subclassing

Use ordinary class syntax:

```tulam
class GradientView(model:GradientModel) extends NSView = {
    override function drawRect(self:Self, dirty:NSRect)
        : Eff { ui:UI } Unit = ...
};
```

The Apple target binding emits/records:

1. Objective-C class allocation/registration;
2. superclass and protocol conformance;
3. instance-variable layout or associated tulam payload;
4. selector-to-trampoline method registration;
5. Objective-C type encodings;
6. exception/effect/callback boundary adapters;
7. retain/release and destructor behavior.

Override checking uses imported method Pi types, nullability, ownership,
availability, and effects. Optional protocol methods are generated only when the
class supplies them; required methods must be implemented.

Pure tulam classes still use the native target's normal object model. They need
not be registered with Objective-C unless exported, subclassing Objective-C, or
passed where Objective-C runtime identity is required.

## 6. Methods and Selectors

Selector spelling is metadata, not encoded by underscores in semantic method
names. Generated bindings map idiomatic tulam names/parameters to exact selector
components and ABI signatures.

Dispatch lowerings distinguish:

- normal, super, class/static, and initializer calls;
- stret/fpret or architecture-specific ABI variants where applicable;
- `instancetype` covariant results;
- variadic methods (wrapped through generated safe APIs);
- direct C functions versus Objective-C message sends.

Unknown or ambiguous selector resolution is a compile error.

## 7. Value Types and Representations

C structs such as `CGPoint`, `CGSize`, and `CGRect` map to target value types with
checked field layout and calling convention. Semantic wrappers can use `repr`:

```tulam
target appleNative {
    repr Rect as CGRect where { ... };
};
```

`NS_ENUM` maps to a semantic sum or primitive-backed nominal type with an
embedding that handles unknown future values. `NS_OPTIONS` maps to a bitset type
with `Bits` evidence; it is not assumed to be a closed sum.

`NSString`/`String`, arrays, dictionaries, dates, URLs, and errors use provider
representations/wrappers that state encoding, mutability, copying, identity, and
null semantics.

Mutable Foundation classes cannot be pure representations of immutable values
without snapshot/copy isolation.

## 8. Ownership

Provider metadata distinguishes:

- retained/strong Objective-C references;
- autoreleased returns;
- borrowed/unretained parameters;
- weak references;
- CoreFoundation create/get ownership rules;
- C buffers and custom deallocators;
- Blocks capture/copy/dispose callbacks.

Storing an Objective-C reference in a tulam object, collection, closure, task, or
lazy value emits the appropriate retain/handle operation. Last-use/Perceus
analysis coordinates with ARC rather than applying tulam object reference counts
directly to foreign objects.

Weak references use a typed weak wrapper whose upgrade returns `Maybe`. No
`@weak property` syntax is added in this language revision.

## 9. Effects and Thread Affinity

UI operations carry a UI/main-executor effect/capability. They execute only on a
target executor compatible with the main thread. Placement and task scheduling
route calls; ordinary pure code remains unrestricted.

Mutation, file/network access, notifications, KVO, locks, and callbacks use
appropriate effect contracts. Objective-C exceptions are not the normal error
mechanism but any throwable boundary maps to a foreign exception effect.

Autorelease pools are scoped resource handlers installed by the Apple runtime
and around worker callbacks where required.

## 10. Blocks and Callbacks

A tulam closure maps to an Objective-C Block only when its captures, effects,
lifetime, sendability, and calling convention are valid. Generated copy/dispose
helpers retain/release captures correctly.

Escaping blocks retain their environment until Objective-C releases them.
Non-escaping block parameters can borrow captures. A callback re-entering tulam
registers scheduler, effect-handler, autorelease-pool, and error context.

Delegate cycles are handled with typed weak references or explicit ownership
policy, not a surface attribute.

## 11. Protocols and Algebras

An imported Objective-C protocol generates nominal conformance metadata for
classes. Its pure behavioral subset may also generate a structure. Mapping to an
existing algebra such as `Eq` is an explicit target provider instance checked
against law, effect, null, and identity semantics.

There is no `maps` declaration syntax. Provider packages define ordinary target
instances/adapters.

## 12. Events, Delegates, and Target-Action

Apple callback patterns are exposed through typed generated wrappers:

- delegate/protocol callbacks;
- target-action selectors;
- notifications;
- KVO/observation tokens;
- completion-handler Blocks.

Registration returns an owned cancellation/observation resource where the
platform requires deregistration. The callback's allowed target/thread and
effects are part of its type.

## 13. Swift Interop

Priority order:

1. call Objective-C-visible Swift APIs through generated metadata;
2. use a small generated Swift/Objective-C/C shim for Swift-only features;
3. add a future Swift artifact compiler/executor provider under the same target
   model.

A Swift target remains a provider profile, not a new source-language mode.
Swift async/actors map through task/effect adapters with explicit executor and
cancellation semantics.

## 14. Framework Resources and Packaging

The Apple target provider emits:

- framework/library link commands;
- minimum OS and availability metadata;
- app bundle structure and resources;
- generated Objective-C/Swift shims;
- Info.plist/entitlement/capability declarations;
- signing/notarization inputs;
- reflection/subclass registration roots.

These are target artifacts/deployment policy, not source expression syntax.

## 15. Example Shape

```tulam
module HelloApp;

import AppKit target appleNative;

effect UI = {
    function setText(label:NSTextField, text:String) : Unit
};

class AppDelegate(message:Ref(String))
    extends NSObject
    implements NSApplicationDelegate = {

    function applicationDidFinishLaunching(self:Self, note:NSNotification)
        : Eff { ui:UI, refs:MutableRef } Unit = action {
        window = NSWindow.new(...);
        label = NSTextField.new(...);
        setText(label, readRef(self.message));
        window.makeKeyAndOrderFront(Nothing)
    }
};
```

Exact constructor/member names come from generated SDK bindings. The example
uses only ordinary class, effect, action, and target import syntax.

## 16. Diagnostics

- unavailable SDK API/deployment version;
- ambiguous selector or ABI signature;
- missing required protocol method;
- invalid Objective-C override/effect/null/ownership contract;
- UI operation on incompatible executor target;
- borrowed/weak/Block capture escapes lifetime;
- Objective-C exception or nullable result imported as pure total/non-null;
- mutable Foundation value used as immutable representation without copy proof;
- C struct/enum layout mismatch;
- callback re-entry without supported runtime context;
- framework/signing/capability deployment mismatch.

## 17. Conformance Tests

1. Header/module metadata and SDK availability.
2. Objective-C normal/super/class/initializer dispatch on supported architectures.
3. Subclass registration, ivars, overrides, protocols, and callbacks.
4. Nullability and exception/effect boundaries.
5. ARC/CoreFoundation/weak/autorelease/Block ownership.
6. C struct/enum/options layout and `repr` round trips.
7. Main-thread executor enforcement and structured cancellation.
8. Foundation immutable/mutable collection wrappers.
9. Generated Swift shim and async adapter behavior.
10. Bundle/link/sign metadata reproducibility.

Implementation ordering is defined in [ImplementationPlan.md](ImplementationPlan.md).
