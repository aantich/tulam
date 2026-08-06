# tulam

tulam is an experimental high-level language and compiler written in Haskell. It
combines dependent functional programming, algebraic abstractions, first-class
OOP, effects, explicit laziness, and an abstract multi-target execution model.
The existing compiler includes an interpreter/REPL, a register bytecode VM, and
an LLVM native backend.

The language is built from tuple/telescope data and lambdas at its core, while
the surface language provides sums, products, Pi and Sigma types, structures,
classes, effects, representation mappings, and target implementation overlays.

## Documentation

Start with [doc/DesignIndex.md](doc/DesignIndex.md), which defines document
authority and terminology.

- [Language Reference](doc/LanguageReference.md): normative surface syntax
- [Unified Language Design](doc/LanguageDesign.md): normative semantics
- [Target Design](doc/TargetDesign.md): compilation, placement, and execution
- [Project Design](doc/ProjectDesign.md): manifests, products, dependencies, and lockfiles
- [Implementation Plan](doc/ImplementationPlan.md): current status and roadmap
- [Compiler Architecture](doc/UnifiedTypeDesign.md): typed elaboration boundary

## Build and Run

```bash
stack build
stack exec tulam
stack test
```

The REPL loads `lib/Base.tl` and its module tree automatically. In a directory
containing `tulam.project.tl`, the project driver discovers the nearest manifest:

```bash
stack exec tulam -- check
stack exec tulam -- run
stack exec tulam -- build
stack exec tulam -- test
stack exec tulam -- project show
stack exec tulam -- project graph
```

The manifest is a restricted pure Tulam value checked against
`Tulam.Build.V1`. It declares products, source roots, local or exactly pinned
Git dependencies, abstract target profiles, and defaults. `--locked` requires
an unchanged `tulam.lock`; `--offline` prevents dependency acquisition.

Useful commands include:

```text
:load path/to/file.tl
:bc show functionName
:bc run functionName
:compile native functionName
:quit
```

## Test Suites

```bash
stack test
./tests/run_conformance.sh
./tests/run_phase_programs.sh
./tests/run_projects.sh
./tests/run_diagnostics.sh
./tests/run_native.sh
./tests/run_classes.sh
./tests/run_awfy.sh
./tests/bench_native.sh
```

LLVM native is the project reference implementation. Routine acceptance and
performance suites do not run the legacy bytecode VM.

The project is under active semantic and backend development. See the verified
baseline and current failures in
[doc/ImplementationPlan.md](doc/ImplementationPlan.md#2-verified-baseline) rather
than treating parser acceptance as feature completeness.
