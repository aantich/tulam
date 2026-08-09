# Contract-First Interop Pattern

## 1. Purpose

This document defines the recommended package pattern for portable and native
platform integration. Detailed metadata and ABI rules are in
[InteropDesign.md](InteropDesign.md). Surface syntax follows
[LanguageReference.md](LanguageReference.md), and target selection follows
[TargetDesign.md](TargetDesign.md).

Interop composes existing abstractions rather than adding one FFI sublanguage:

1. **Algebra, class, or effect** defines the semantic contract.
2. **Portable implementation** supplies a reference/fallback where practical.
3. **Target block** supplies native functions, instances, handlers, class
   bindings, and representations.
4. **`repr`** maps semantic values to a target representation.
5. **`Transfer`** moves values between target handles when needed.
6. **Target policy** selects among conforming implementations.

## 2. Contract First

Use an algebra for pure behavior over values. The standard `Textual` algebra is
the canonical example: code depends on scalar-indexed text behavior rather than
on one storage encoding or host class.

```tulam
function surround[text:Type](left:text, item:text, right:text) : text
    requires Textual(text) = concat(left, concat(item, right));
```

The complete `Textual` member set and its scalar-indexing rules are normative
in [LanguageReference.md](LanguageReference.md#1110-unicode-text-and-utf-8).

Use a class for nominal object identity, inheritance, and dynamic methods. Use
an effect for operations whose observation involves mutation, I/O, control,
failure, async suspension, or external state.

Do not place public contracts inside target blocks. Portable callers import one
contract independent of deployment.

## 3. Portable Implementation

Where practical, provide a portable implementation. `Utf8` is the standard
example: it is an opaque, validated canonical UTF-8 value implemented in Tulam
and usable on every target independently of that target's preferred host string
type.

```tulam
function portableRoundTrip(item:String) : String =
    decodeUtf8(encodeUtf8(item));

function portableLength(item:Utf8) : Int = length(item);
```

A portable implementation is strongly preferred for language-level structures,
math, collections, codecs, and deterministic algorithms. It is not mandatory
for inherently platform capabilities such as DOM access or a proprietary
service. Such APIs use hard target capability requirements and precise effects.

Portable fallback must implement the same contract, including encoding,
overflow, ordering, error, and law semantics. It is not merely a slower body
with approximately similar behavior.

## 4. Target Implementation

Target blocks scope implementations, not contracts:

```tulam
target dotnet {
    instance Textual(String) = intrinsic;
};
```

A target instance refines the canonical algebra evidence. The compiler verifies
member Pi types, effects, resumption behavior, representation boundaries, and
law obligations.

Target blocks may also provide:

- direct function/action variants;
- effect handlers;
- target-qualified `repr` declarations;
- extern functions;
- class/foreign object bindings;
- private provider helpers.

They cannot create public target-only declarations in a portable module.

## 5. Representations

Use `repr` when the foreign/native storage differs from the semantic value. A
provider can map canonical `String` to its host string while portable `Utf8`
continues to compile as an ordinary Tulam type:

```tulam
target dotnet {
    repr String as SystemString where {
        function toRepr(value:String) : SystemString = intrinsic;
        function fromRepr(value:SystemString) : String = intrinsic
    };
};
```

The provider then maps `Textual(String)` operations to checked `System.String`
operations. `Textual(Utf8)` remains the portable implementation of the same API.
Consequently generic text code works with either type without an FFI-flavored
call surface. The native provider chooses validated UTF-8 for canonical
`String`, so its `repr String as Utf8` conversions erase to identity.

These roles must not be collapsed:

- `String` is the target-independent semantic text type;
- `Utf8` is the portable validated byte representation and fallback text type;
- `SystemString` is a provider-owned foreign/host representation;
- `repr` relates storage identities, while `Textual` relates behavior.

`repr` is based on `Iso` for a total round trip or `Embed` for a restricted
domain. A lossy conversion is `Convertible`, not a representation identity.

Conversion insertion is permitted only at a checked representation boundary.
The optimizer may remove round trips or retain values in one representation
when equivalence, lifetime, and effects are preserved.

`repr` does not move a value between processes/devices/containers. Cross-handle
movement uses `Transfer` evidence and may fail or perform I/O.

## 6. Effectful Native APIs

Platform operations with observable effects belong in effect handlers:

```tulam
effect Console = {
    function readLine() : String;
    function putLine(text:String) : Unit
};

target dotnet {
    handler DotNetConsole : Console = default {
        function readLine() = intrinsic;
        function putLine(text) = intrinsic
    };
};
```

A target handler can specialize to direct platform calls. The source function
still carries `Console` in its effect row until handled.

Foreign metadata may suggest purity, but imported declarations are conservative
by default. Readonly syntax alone does not prove referential transparency: a
getter may observe mutable global/object state, time, locale, or another thread.
Provider manifests or checked wrappers state the contract explicitly.

There is no `@contained` or `@unsafe_pure` surface annotation in this language
revision. Locally contained mutation is expressed through scoped effects/region
types and discharged by a checked runner. Unsafe foreign assumptions belong to
explicit unsafe package capability and audit metadata.

## 7. Classes and Foreign Objects

A canonical tulam class maps automatically to a target-native class where the
profile supports it. Existing foreign classes are imported as nominal class
metadata and connected through a target class binding or `repr` only when
automatic identity/layout mapping is insufficient.

```tulam
class View(model:Model) = {
    function render(self:Self) : Eff { ui:UI } Unit
};

target browser {
    function View.render(self) = intrinsic;
};
```

Foreign null maps to `Maybe`, platform exceptions map to declared effects,
mutation remains effectful, and ownership/lifetime is represented by target
object/region evidence.

Subclassing a foreign class uses the same `class ... extends ...` source syntax
and target metadata. It does not introduce `extern class` as a second class
language.

## 8. Direct Functions

Not every useful operation belongs to an algebra. A canonical named function can
have a direct target variant:

```tulam
function matrixMultiply(a:Matrix(f,m,k), b:Matrix(f,k,n))
    : Matrix(f,m,n) on compute = portableMultiply(a,b);

target FastAccelerator {
    function matrixMultiply(a,b) = intrinsic;
};
```

This avoids inventing a one-method algebra solely to attach an optimized kernel.
The variant still has to refine the canonical contract.

## 9. Selection Strategy

For each placed declaration or evidence call, planning considers:

1. target-specific direct variant;
2. target-specific structure instance/handler;
3. generated lowering of canonical typed IR;
4. portable implementation on a compatible target;
5. policy fallback.

Selection considers capabilities, effects, representation/transfer, shape,
availability, cost, and law status. It is not a fixed “target instance always
wins” rule.

The chosen implementation becomes explicit in the target compilation plan and
artifact identity.

## 10. Laws Across Boundaries

Target replacement evidence inherits canonical laws. A native operation that
violates a law must use a different algebra/contract or a wrapper that restores
the semantics.

Examples:

- locale-sensitive comparison does not implement locale-invariant ordering;
- IEEE floating operations do not implement exact field laws;
- target string indexing by UTF-16 code unit does not implement a contract stated
  in Unicode scalar indices;
- platform collection iteration with unstable order cannot implement a stable
  traversal law.

For text, a provider must adapt UTF-16 indices or choose another implementation
for `Textual.charAt`, `slice`, and `indexOf`; binding those members directly to
code-unit operations would violate the canonical contract.

Only proved or build-trusted laws license optimizer rewrites. Conformance tests
compare native and portable observations.

## 11. Target-Only APIs

Some contracts are intrinsically capability-specific:

```tulam
effect DOM = { ... };
value browserOnly : TargetPolicy = require(capability(DOMCapability));
```

Such modules may import foreign metadata qualified by target and expose portable
tulam types/effects guarded by capability. They do not expose unresolved foreign
names to unrelated targets.

Separate package modules can provide platform-specific high-level APIs while
shared modules remain portable.

## 12. Metadata and Binding Workflow

1. Resolve target import through the provider metadata resolver.
2. Normalize foreign type/method/property/event/ownership metadata.
3. Map it to canonical tulam types, classes, effects, and representations.
4. Require explicit wrapper decisions for ambiguity, null, overload, ownership,
   variance, exceptions, async behavior, and mutation.
5. Emit target binding evidence keyed by canonical declaration identity.
6. Validate at link/deploy that metadata ABI/version matches the artifact.

Generated bindings are cacheable artifacts, not handwritten shadow syntax.

## 13. Worked Shape: Native Collection

```tulam
algebra MapLike(m:Type1) = {
    function empty() : m(k,v);
    function insert(map:m(k,v), key:k, value:v) : m(k,v);
    function lookup(map:m(k,v), key:k) : Maybe(v)
};

instance MapLike(TreeMap) requires Ord(k) = { ... };

target dotnet {
    repr TreeMap(k,v) as ImmutableDictionary(k,v) where { ... };
    instance MapLike(TreeMap) = { ... };
};
```

Portable callers remain written against `MapLike`. The .NET overlay is valid
only if immutable dictionary semantics, key equality/order, null handling, and
representation round trips match the canonical contract.

## 14. Anti-Patterns

Do not:

- branch on target inside a function body;
- place contracts inside target blocks;
- call effectful native methods from pure algebra evidence;
- model transfer as an `as` cast;
- claim false laws to enable a faster provider;
- expose a target representation as the only semantic type unnecessarily;
- duplicate platform behavior in every call site;
- depend on heuristic metadata purity without a checked provider contract;
- use target names in portable math APIs when a capability query suffices.

## 15. Package Checklist

1. Is the canonical semantic contract independent of a provider?
2. Is the abstraction correctly an algebra, class, effect, direct function,
   representation, or transfer?
3. Are null, exception, mutation, async, and ownership visible?
4. Is a portable fallback possible and semantically equivalent?
5. Does each target variant refine the canonical type/effect/laws?
6. Are representation mappings total, restricted, or lossy as declared?
7. Are transfer and residence costs/effects explicit?
8. Can target-only names escape a portable interface?
9. Are metadata/ABI versions included in artifacts?
10. Do differential and edge-case tests cover every provider?
