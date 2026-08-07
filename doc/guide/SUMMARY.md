# tulam User Guide — Table of Contents

This is the proposed chapter order and editorial map for the tulam User Guide.
The guide teaches the language progressively; it does not replace or override
the normative [Language Reference](../LanguageReference.md). The current
implementation status is owned by the
[Implementation Plan](../ImplementationPlan.md), with executable detail in the
conformance catalog.

## Why tulam exists

tulam aims to combine three qualities that are usually split across different
languages: a high-level programming model, a dependent type system approaching
the expressive territory of the Calculus of Constructions, and compilation to
very different execution platforms without giving up their native ecosystems.
The long-term goal is one language that can produce native code, integrate
seamlessly with .NET and JavaScript, grow toward further targets, and still
support aggressive optimization for numerical work.

That is intentionally ambitious—informally, “one language to rule them all.”
The fact that the whole combination has not been achieved before is a reason to
approach it carefully, not a reason to avoid trying. LLVM native is today's
reference implementation; the other target providers remain future work over
the same checked, backend-neutral program.

The filenames below are the Markdown sources and their order is the intended
HTML navigation order. Undrafted filenames remain as an editorial plan rather
than links.

## How chapters will be written

Each chapter should normally contain:

1. the idea and why it is useful;
2. a smallest useful example;
3. a gentle explanation of the underlying concepts;
4. several worked examples, including composition with earlier material;
5. common mistakes and relevant diagnostics;
6. an implementation-status note where support is partial or planned;
7. a short recap and suggestions for further exploration; and
8. links to the corresponding normative reference sections.

Examples must use the canonical surface language. Features that are normative
but not complete on the LLVM reference target must be clearly identified; the
guide must never silently substitute an implementation quirk for the language
contract.

## Part I — Your first tulam programs

### 1. [Welcome to tulam](01-welcome.md)

What tulam is, the problems it explores, and its two central building blocks:
n-ary tuples/telescopes and lambdas. Introduces the distinction between the
language specification and what the current LLVM reference implementation can
execute.

### 2. [Installing tulam and editor support](02-installing.md)

Building with Stack, finding the compiler, installing syntax highlighting,
and verifying the installation without assuming prior Haskell experience.

### 3. [Your first program](03-first-program.md)

A complete source file, a `main` entry point, checking it, compiling it for the
native target, and running the resulting program. Explains declarations and
separators only as far as the example needs them.

### 4. [Check, run, build, and test](04-commands.md)

The everyday command-line workflow, the role of `tulam.project.tl`, products
and profiles, and the current boundary between the front-end shell and compiled
execution.

### 5. [A guided tour of the language](05-language-tour.md)

One small program that introduces values, functions, algebraic data types,
pattern matching, structures, and effects. This is orientation rather than a
compressed reference manual.

## Part II — Everyday expressions and data

### 6. Source files, names, and modules — `06-source-and-modules.md`

Module headers, imports and exports, qualified names, comments, identifiers,
reserved versus contextual words, and declaration separators.

### 7. Values, literals, and basic types — `07-values-and-literals.md`

Integers, floating-point values, strings, characters, booleans, unit, numeric
negation, and how values acquire types.

### 8. Functions and lambdas — `08-functions.md`

Named functions, anonymous `fn` expressions, parameter and result annotations,
application, higher-order functions, implicit parameters, and functions as
ordinary values.

### 9. Local definitions and decisions — `09-local-definitions.md`

Single and block `let`, sequential scope, local functions, `if`, and the basic
shape of `match` expressions.

### 10. Algebraic data types and pattern matching — `10-data-and-patterns.md`

Empty and sum types, constructor fields, recursive types, construction,
destructuring, nested patterns, exhaustiveness, and branch result types.

### 11. Tuples, records, and telescopes — `11-tuples-records-telescopes.md`

Positional tuples, named records, structural and nominal records, field access,
updates, spreads, open rows, and dependent fields. Explains why n-ary
telescopes are fundamental rather than an encoding detail.

### 12. Operators, fixity, and annotations — `12-operators-and-annotations.md`

Operator declarations and precedence, prefix and infix use, expression type
annotations, and how parentheses remove ambiguity.

## Part III — Understanding tulam's type system

### 13. How to read a tulam type — `13-reading-types.md`

Type application, function arrows, product and sum operators, associativity,
and a practical method for reading larger type expressions.

### 14. Polymorphism and universes — `14-polymorphism-and-universes.md`

Type parameters, `forall`, explicit universe levels, cumulativity, and the
difference between a value type and a type constructor.

### 15. Dependent functions: Pi types — `15-dependent-functions.md`

Functions whose result types depend on arguments, named Pi binders,
substitution, relevance and erasure, and examples that go beyond ordinary
parametric polymorphism.

### 16. Dependent products: Sigma types — `16-dependent-products.md`

Tuples whose later field types depend on earlier values, projections, dependent
record-like data, and the relationship between Sigma types and general
telescopes.

### 17. Existentials and GADTs — `17-existentials-and-gadts.md`

Packing information behind an interface, `exists`, `unpack`, constructor-local
information, refinement through pattern matching, and where annotations are
needed.

### 18. Equality, subtyping, and static guarantees — `18-static-guarantees.md`

Definitional equality, controlled conversion, nominal subtyping, universe
lifting, type annotations, positivity, termination, coverage, row constraints,
and the meaning of compile-time rejection.

## Part IV — Reusable abstractions

### 19. Structures, algebras, and morphisms — `19-structures.md`

Defining reusable operations and constraints, the relationship between the
three declaration forms, inheritance between structures, and single- versus
multi-type abstractions.

### 20. Instances, constraints, and evidence — `20-instances-and-evidence.md`

Declaring instances, `requires` clauses, implicit evidence at call sites,
generic functions, selection, and the programmer-visible coherence rules.

### 21. Laws and deriving — `21-laws-and-deriving.md`

Writing laws, attaching laws to structures, deriving instances, generated
operations, proof obligations, and the difference between a declared law and
a runtime test.

### 22. The standard library's abstraction vocabulary — `22-standard-library.md`

The core data types, numeric and comparison algebras, conversions, categorical
structures, collection abstractions, and how to navigate the library without
memorizing it.

## Part V — Effects, resources, and evaluation

### 23. Effectful functions and operations — `23-effects.md`

Effect declarations, operations, effect rows, pure versus effectful function
types, row variables, and combining multiple capabilities.

### 24. Actions and sequencing — `24-actions.md`

Action blocks, bindings, expression statements, sequencing, the value returned
by a block, and desugaring into the relevant abstraction.

### 25. Handlers and resumptions — `25-handlers.md`

Handler declarations, `handle ... with ...`, return and finalization clauses,
operation clauses, resumptions, effect propagation, deep handling, and lexical
scope.

### 26. State, mutation, and managed resources — `26-state-and-mutation.md`

State effects, references, mutable arrays, file and console capabilities,
resource safety, and the boundary between pure values and controlled mutation.

### 27. Explicit laziness — `27-laziness.md`

`Lazy(a)`, delayed expressions, forcing, memoization, recursive values, and how
explicit laziness differs from tulam's ordinary evaluation strategy. The
chapter must track the implementation plan closely while native support is
incomplete.

### 28. Concurrency — `28-concurrency.md`

The effect-based concurrency model, tasks, structured scopes, cancellation,
channels, actors, STM, and parallel combinators. Examples must distinguish the
specified language and library model from currently executable support.

## Part VI — Objects, representation, and execution targets

### 29. Classes and objects — `29-classes-and-objects.md`

Class declarations, fields, construction, instance and static methods,
dynamic dispatch, abstract and sealed classes, and when classes are more
appropriate than algebraic data types.

### 30. Inheritance and safe casts — `30-inheritance-and-casts.md`

Single inheritance, overrides, `final`, `super`, nominal upcasts, checked
`downcast`, and pattern matching on classes.

### 31. Primitives, intrinsics, and representations — `31-representation.md`

Machine-level primitive types, compiler-provided intrinsic operations,
`repr` mappings, invariants, default representations, and explicit `as` casts.

### 32. Targets, placement, and transfer — `32-targets-and-placement.md`

The abstract target model, the LLVM native reference target, declaration
placement, module defaults, target implementations, `on` clauses, transfer,
fallback, and how target availability affects compilation.

### 33. Foreign interoperability — `33-interop.md`

Foreign types and calls, extern declarations, target-specific provider
boundaries, data mapping, null and exception boundaries, and portability.
Examples must be labeled according to their actual implementation status.

## Part VII — Building and maintaining software

### 34. Projects, products, and dependencies — `34-projects.md`

Project discovery, the typed manifest, products, source roots, profiles,
dependencies, lockfiles, reproducible and offline builds, and project graphs.

### 35. Designing modules and libraries — `35-library-design.md`

Public APIs, export discipline, module organization, abstraction boundaries,
instance ownership and coherence, versioning considerations, and documentation
conventions.

### 36. Diagnostics and testing — `36-diagnostics-and-testing.md`

Reading source-aware diagnostics, stages and stable codes, terminal and
structured output, positive and negative tests, native assertions, and the
surface-language conformance suite.

### 37. Native compilation and performance — `37-native-compilation.md`

What happens between checked source and a native artifact, entry points,
specialization, runtime representation limits, profiling and benchmarking,
and writing predictable code without relying on backend accidents.

## Appendices

### A. Syntax at a glance — `a-syntax-at-a-glance.md`

Canonical declaration and expression forms, separators, reserved words,
contextual words, and compact examples.

### B. Operators and precedence — `b-operators-and-precedence.md`

The built-in precedence table, user-declared fixity, and parenthesization
examples.

### C. Command-line reference — `c-command-line-reference.md`

Compiler, project, product, profile, locking, offline, and diagnostic-output
options.

### D. Standard library map — `d-standard-library-map.md`

Modules, major types, structures, instances, effects, and intended import
paths.

### E. Grammar map — `e-grammar-map.md`

A navigational grammar summary with direct links to the complete normative
grammar, avoiding a second independently maintained grammar specification.

### F. Implementation status and known gaps — `f-implementation-status.md`

How to read support callouts and conformance results, with links to the
authoritative implementation plan and catalog rather than copied status counts
that can become stale.

### G. Glossary — `g-glossary.md`

Plain-language definitions of telescope, binder, universe, evidence, row,
effect, handler, resumption, representation, target, and other recurring terms.

### H. Further reading — `h-further-reading.md`

Pointers from user-facing topics to the language, core, target, project, and
focused design documents for readers who want implementation or design depth.

## Language Reference coverage map

This matrix is an editorial completeness check. A chapter may explain more than
one reference section, but every normative surface topic must have an obvious
home in the guide.

| Language Reference section | Primary guide home |
|---|---|
| 1. Status and authority | Welcome; Appendix F |
| 2. Modules | Chapters 6 and 35 |
| 3. Lexical structure | Chapters 6 and 7; Appendix A |
| 4. Types | Chapters 11 and 13–18; Chapter 23 |
| 5. Data type declarations | Chapters 10, 11, and 17 |
| 6. Existential types | Chapter 17 |
| 7. Function declarations and expressions | Chapters 8, 12, 20, and 32 |
| 8. Let, conditional, match, and annotation forms | Chapters 9, 10, and 12 |
| 9. Structures, algebras, morphisms, and instances | Chapters 19 and 20 |
| 10. Laws | Chapter 21 |
| 11. Primitives, intrinsics, and representations | Chapter 31 |
| 12. Classes | Chapters 29 and 30 |
| 13. Effects and handlers | Chapters 23 and 25 |
| 14. Action blocks | Chapter 24 |
| 15. Explicit laziness | Chapter 27 |
| 16. Targets, placement, implementations, and transfer | Chapters 32 and 33 |
| 17. Concurrency and mutation | Chapters 26 and 28 |
| 18. Foreign interoperability | Chapter 33 |
| 19. Static semantics | Chapters 18, 20, 23, 25, and 30 |
| 20. Desugaring summary | Relevant chapters; Appendix E |
| 21. Complete grammar | Appendix E and the Language Reference |
| 22. Quick reference | Appendices A and B |
