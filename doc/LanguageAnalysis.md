# tulam Language Design Audit

## 1. Purpose

This document records the conclusions of the language-design audit. It is not a
second language reference and does not define syntax. The normative surface
language is [LanguageReference.md](LanguageReference.md); the semantic model is
[LanguageDesign.md](LanguageDesign.md).

The implementation may temporarily lag those documents. A construct appearing
in the reference is part of the intended language even when its parser,
elaborator, runtime, or backend support is incomplete. Conversely, parser
acceptance alone does not make legacy syntax normative.

## 2. Resolved Direction

### 2.1 Core type theory

- Pi application substitutes the argument **term**, never merely its inferred
  type.
- Sigma values are proper dependent pairs/telescopes. Existentials are an
  abstraction over Sigma introduction and elimination.
- Universes are cumulative but are not unified indiscriminately.
- Definitional equality is normalization plus alpha-equivalence. It is distinct
  from nominal subtyping, representation conversion, and propositional laws.
- Nominal subtype use elaborates to explicit core coercions. This preserves
  dependent substitution while supporting ordinary OOP ergonomics.
- Artifact compilation is strict. A future interactive shell may recover after
  diagnostics, but it must use the canonical artifact pipeline and invalid
  declarations never enter executable artifacts.

### 2.2 Abstraction vocabulary

- `structure` is the general evidence abstraction.
- `algebra`/`trait` are the single-carrier specialization.
- `morphism`/`bridge` are the multi-carrier specialization.
- `class` is nominal OOP with identity, inheritance, fields, and dynamic
  dispatch. It is deliberately not another spelling for a structure.
- `implements` connects class methods to structural evidence without merging the
  two systems.
- Evidence is first-class after elaboration and can be carried in Sigma values.
  `requires` remains the concise implicit form.

No additional `functor`, `natural`, `category`, target-capability, or policy
keyword family is required. Those concepts are ordinary structures, data types,
and values.

### 2.3 Laws

`law` records a named proposition associated with a structure. Laws have an
explicit trust/validation status: declared, tested, proven, trusted, or
compiler-validated for a narrow intrinsic case. A declaration is not silently a
proof. Optimizations may rely only on law evidence whose configured status is
sufficient for that optimization.

This supports robust algebraic APIs without making interactive theorem proving
a prerequisite for ordinary programming.

### 2.4 Effects

The language uses row-polymorphic effects and deep handlers. Resumptions are
affine by default and are exposed only as a scoped `resume` binding in handler
clauses. Effects that require zero-shot, exactly-once, or multi-shot behavior
state that requirement explicitly. Selective CPS and direct target lowering are
implementation strategies, not alternate surface semantics.

### 2.5 Laziness

Evaluation is strict by default. `Lazy(a)` and `~expr` provide full, memoized
call-by-need; forcing is explicit. Lazy fields and parameters are sugar for the
same type, not a separate evaluation mode. Every backend must preserve sharing,
black-hole detection, exception memoization, and thread-safe forcing once
multithreading is enabled.

### 2.6 Targets

Compilation environments, execution devices, processes, containers, managed
runtimes, and remote workers share one abstract **target** model. Compiler and
executor are components/evidence associated with a target profile; they are not
separate language hierarchies.

Placement belongs to declarations and module policy. Calls remain ordinary:
library authors provide optional target variants and users call the canonical
function. Policies are ordinary typed values. Target discovery uses Sigma
packages, capability relations use structures, transfer uses bridges, and data
layout uses `repr`.

There is no expression-level target switch, `execute` block, `runOn`, call-site
`on`, `@device`, or `realm` construct in the language.

### 2.7 Representation and casts

`repr A as B` declares a checked representation relationship backed by `Iso` or
an explicitly directional `Embed`. `expr as Type` means only a declared repr
conversion. It is never an OOP downcast, arbitrary coercion, transfer, or numeric
cast. Upcasts are inserted as explicit core coercions; downcasts are checked
operations such as `downcast(Dog, value) : Maybe(Dog)`.

## 3. Surface Decisions

The following surface choices are intentional and no longer open design
ambiguities:

1. Semicolons separate declarations/statements; commas separate data.
2. `type` plus `+` and `*` defines sums and products. Lowercase-leading fields
   imply a constructor named after the type.
3. Positional and named tuple values share the n-tuple representation.
4. `fn(...) = ...` is the canonical anonymous-function syntax.
5. `match value | pattern -> expression` is the expression form. Matching
   multiple values uses an n-tuple scrutinee.
6. `action` is intentionally used both for a named action declaration and an
   action block expression; context is unambiguous.
7. `as` is context-sensitive across imports, repr declarations, and repr casts,
   but all three meanings involve naming a view or representation. It has no
   class-cast meaning.
8. `extends` means refinement/inheritance of an existing contract. Structure
   inheritance is evidence composition; class inheritance is nominal layout and
   dispatch. The common word does not imply identical semantics.
9. `value` denotes a value. A zero-argument function is a computation and remains
   observably distinct when effects or laziness are involved.
10. `#` remains accepted only for legacy/compiler bindings. New public APIs use
    ordinary names and `intrinsic` implementations.

## 4. Important Implementation Gaps

These are conformance gaps, not invitations to preserve the current behavior:

| Area | Current baseline | Required direction |
|------|------------------|--------------------|
| Type validity | permissive paths remain | strict artifact boundary |
| Pi application | some paths substitute types | term substitution with stable binders |
| Sigma | partial parser/type support | full intro, elimination, scope, layout |
| Elaborated IR | Stage-R can retain surface escape nodes | closed typed IR before specialization |
| Evidence | dispatch partly recovered by monomorphization | explicit typed evidence and coherence |
| Laws | declarations can resemble unchecked proofs | status-bearing propositions and test/proof records |
| Effects | current handlers are incomplete/shallow | deep row-polymorphic semantics and qualifiers |
| Laziness | design/runtime hooks only | first-class `Lazy`, force, memoizing thunks |
| Targets | target maps/overlays are partial | typed policies, planning graph, fallback, transfer |
| Repr | mapping exists but is weakly justified | coherent Iso/Embed evidence per target profile |
| Classes | source/VM support is ahead of all backends | explicit coercions and native target mappings |
| Concurrency | mostly design | structured tasks, cancellation, channels, STM |

The authoritative order for closing these gaps is
[ImplementationPlan.md](ImplementationPlan.md).

## 5. Design Guardrails

Future proposals should be rejected or revised when they:

- add syntax for a concept already expressible as a type, structure, bridge,
  effect, law, Sigma package, repr, or target policy;
- expose placement ceremony at every call site;
- let a backend restriction change source-level semantics;
- treat a law declaration as proof without evidence;
- hide allocation, transfer, downcasting, forcing, or replayable continuation
  costs behind an unrelated cast or ordinary field access;
- permit unresolved types, obligations, surface nodes, or target choices past the
  relevant compilation boundary;
- encode OOP subtyping by corrupting dependent substitution;
- duplicate canonical declarations inside target blocks.

## 6. Open Research Questions

The broad direction is fixed, but these choices should be settled by prototypes
and measurements:

- the exact universe-level constraint solver and level-polymorphism syntax;
- how much definitional equality is permitted while preserving predictable
  compilation;
- erased versus retained Sigma/evidence layout under separate compilation;
- the smallest resumption qualifier system that supports resource safety and
  useful nondeterminism;
- automatic target-region fusion and transfer planning heuristics;
- shape and memory-space abstractions for accelerator kernels;
- the ownership/RC strategy at foreign and concurrent boundaries;
- which law validation levels are enabled in normal, release, and trusted builds.

These questions affect implementation strategy and optimization. They do not
reopen the normative surface decisions above. Detailed cross-cutting proposals
that are not yet approved belong in
[FutureDesignDirections.md](FutureDesignDirections.md); accepted decisions must
be promoted into the normative authority chain rather than remaining there.
