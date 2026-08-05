# Surface Language Conformance Checklist

## 1. Scope

This document tracks implementation conformance to
[LanguageReference.md](LanguageReference.md). It deliberately contains no
alternate grammar. If an example or checklist item here conflicts with the
reference, the reference wins and this file must be corrected.

Support has five independently testable layers:

1. parsing and source locations;
2. desugaring into canonical surface forms;
3. strict static semantics and typed elaboration;
4. backend-neutral core lowering;
5. equivalent behavior on every declared supporting target.

Parser acceptance alone is not feature completion.

## 2. Conformance Matrix

Status terms:

- **baseline**: useful implementation exists, but semantics may need tightening;
- **partial**: only part of the normative construct is implemented;
- **specified**: normative design exists; implementation is not complete;
- **conforming**: all five layers and negative tests pass.

| Surface area | Status | Remaining conformance work |
|--------------|--------|----------------------------|
| Modules/imports | baseline | reconcile visibility, separate compilation, target imports |
| Primitive declarations/intrinsics | baseline | semantic intrinsic IDs and target contracts |
| ADTs and n-tuples | baseline | strict dependent-field/GADT checks and uniform layout metadata |
| Structural records/rows | baseline | close inference and diagnostic gaps |
| Pi and `forall` | partial | term substitution, stable binders, universe constraints |
| Sigma and `exists` | partial | introduction, scoped unpacking, retained/erased layouts |
| Functions, `fn`, local bindings | baseline | eliminate legacy parser/desugar divergences |
| Pattern matching | baseline | dependent refinement, strict coverage, guarded exhaustiveness |
| Structures/algebras/morphisms | baseline | explicit evidence, coherence, higher-order evidence |
| Laws | partial | proposition typing, status metadata, validation tooling |
| `repr` and `as` | baseline | Iso/Embed evidence and target-profile coherence |
| Classes | baseline | explicit subtype coercions and full backend parity |
| Effect rows/handlers | partial | deep resumptions, qualifiers, selective CPS |
| Actions | baseline | align with effect rows and scoped handlers |
| Explicit laziness | specified | parser, elaboration, thunk runtime, backend parity |
| Targets/placement | partial | `on`, policy values, target refinements, plan graph, fallback |
| Concurrency/STM | specified | structured runtime and typed APIs |
| Foreign interop | partial | metadata providers, ownership, callbacks, exceptions |

No row should be called conforming until strict rejection tests and backend
differential tests exist.

## 3. Parser and Lexer Checklist

- [ ] Keep the keyword list exactly aligned with Language Reference Section 3.
- [ ] Treat `on` as contextual only after a declaration contract.
- [ ] Bind `resume` only inside handler clauses; do not reserve it globally.
- [ ] Parse Pi and Sigma right-associatively with the documented precedence.
- [ ] Parse `forall` as implicit Pi and `exists` as existential Sigma syntax.
- [ ] Parse `~expr`, `~field:T`, and lazy binders as one `Lazy` abstraction.
- [ ] Parse function clause order as return type, `requires`, then `on`.
- [ ] Parse module `default target policy;` and target implementation blocks.
- [ ] Reject call-site target clauses and expression-level target switches.
- [ ] Keep semicolons for declarations/statements and commas for data.
- [ ] Attach source spans to every declaration, binder, pattern, and expression.
- [ ] Add focused negative parser tests for every removed legacy form.

## 4. Desugaring Checklist

Desugaring must be small, deterministic, and semantics preserving:

- [ ] arrow types become anonymous Pi types;
- [ ] `forall` becomes implicit/erased Pi binders;
- [ ] `exists` becomes Sigma packaging with hidden witnesses;
- [ ] implicit-constructor products become ordinary constructor declarations;
- [ ] `fn` and local function declarations become canonical lambdas;
- [ ] `if` becomes a Bool match without losing source locations;
- [ ] multi-value matches become matches on an n-tuple;
- [ ] `~expr` becomes `delay(fn() = expr)`;
- [ ] lazy fields/binders become `Lazy(T)` fields/binders;
- [ ] `implements` produces explicit structure implementation obligations;
- [ ] target variants remain linked to canonical declarations rather than
  becoming unrelated duplicate functions.

Desugaring must not erase Pi/Sigma dependency, infer target selection, choose an
instance, or lower effect handlers. Those require typed information.

## 5. Static-Semantics Checklist

### 5.1 Binders and dependent types

- [ ] Assign stable binder identities before type checking.
- [ ] Preserve explicitness, relevance, and multiplicity metadata.
- [ ] Implement capture-avoiding term substitution for Pi application.
- [ ] Implement Sigma introduction and elimination with escape checks.
- [ ] Normalize only through the documented definitional equality relation.
- [ ] Solve universe inequalities and report unsatisfied constraints.
- [ ] Keep nominal subtyping separate from unification.
- [ ] Insert explicit upcast coercions where subsumption succeeds.

### 5.2 Evidence and laws

- [ ] Elaborate every `requires` constraint to a typed evidence parameter.
- [ ] Resolve instances coherently in lexical and target context.
- [ ] Preserve evidence when packed in Sigma values or passed higher-order.
- [ ] Represent a `law` as a typed proposition plus validation status.
- [ ] Prevent optimizer use of insufficiently trusted law evidence.

### 5.3 Effects and evaluation

- [ ] Infer and check effect rows.
- [ ] Elaborate deep handlers with scoped resumptions.
- [ ] Enforce resumption qualifiers.
- [ ] Type `delay` and `force` without implicit `Lazy(a) -> a` conversion.
- [ ] Reject effectful or target-incompatible movement during target planning.

### 5.4 Targets and classes

- [ ] Check target variants as refinements of canonical declarations.
- [ ] Infer target capability, effect, representation, and transfer requirements.
- [ ] Check class overrides, final methods, sealed exhaustiveness, and `Self`.
- [ ] Preserve public class contracts across native/managed/object runtimes.

## 6. Core-Lowering Checklist

Typed elaboration is complete only when:

- [ ] no untyped surface escape node remains;
- [ ] every variable references a resolved binder;
- [ ] every call records direct, evidence, method, handler, or intrinsic intent;
- [ ] every subtype use has an explicit coercion;
- [ ] every implicit argument is present or deliberately erased;
- [ ] every effect operation and handler boundary is explicit;
- [ ] every lazy computation has explicit delay/force nodes;
- [ ] every target variant has the same canonical semantic identity;
- [ ] source maps survive specialization and lowering.

Only then may monomorphization, target planning, representation selection, and
backend lowering run.

## 7. Testing Standard

Each normative construct needs:

1. parser success cases;
2. parser rejection cases for removed syntax;
3. positive typing cases;
4. negative typing and scope cases;
5. core-shape assertions for elaboration invariants;
6. LLVM native execution behavior for every positive program;
7. target-variant equivalence tests where target overlays exist;
8. diagnostic snapshots for ambiguous or invalid programs.

The executable inventory is `tests/conformance/catalog.json`, run by
`tests/run_conformance.sh`. It maps every Language Reference feature to real
Tulam programs, validates that no feature is orphaned, executes all selected
cases without fail-fast behavior, and emits program-, feature-, family-, phase-,
diagnostic-, and backend-level results. Phase ownership and scheduling remain
exclusively in [ImplementationPlan.md](ImplementationPlan.md).
