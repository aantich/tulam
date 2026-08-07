# tulam

tulam is an experimental high-level language and compiler written in Haskell. It
combines dependent functional programming, algebraic abstractions, first-class
OOP, effects, explicit laziness, and an abstract multi-target execution model.
LLVM native is the current reference backend. All future backends consume the
same closed, verified, optimized RuntimeCore artifact.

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
- [Compiler Pipeline](doc/CodegenDesign.md): canonical shared pipeline and provider boundary
- [Compiled REPL](doc/ReplDesign.md): isolated ORC execution and shipped toolchain
- [Typed Elaboration](doc/UnifiedTypeDesign.md): typed elaboration boundary

## Build and Run

```bash
stack build
stack exec tulam
stack test
```

The no-argument shell loads `lib/Base.tl` and executes expressions by compiling
them through the canonical RuntimeCore/native pipeline into an isolated LLVM
ORC worker. In a directory containing `tulam.project.tl`, it also loads the
selected project context. The batch project driver discovers the same nearest
manifest:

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

The shell supports persistent declarations, expressions, project reload, and
native artifact inspection:

```text
:load path/to/file.tl
:type expression
:worker
:compile native functionName
:quit
```

For bounded, structured compilation telemetry (including real pass timings,
per-function RuntimeCore lowering progress, and canonical-provider selection),
use trace verbosity. JSON Lines is convenient for retaining and filtering a
build log:

```bash
stack exec tulam -- build path/to/Main.tl --backend native --entry main \
  --verbosity trace --diagnostic-detail detailed --message-format jsonl
```

Trace mode does not dump whole IR bodies. Full implementation-level IR output
remains an explicit shell debug/inspection action.

## Test Suites

```bash
stack test
./tests/run_conformance.sh
./tests/run_phase_programs.sh
./tests/run_projects.sh
./tests/run_diagnostics.sh
./tests/run_repl.sh
./tests/run_native.sh
./tests/run_classes.sh
./tests/run_awfy.sh
./tests/bench_native.sh
```

LLVM native is the project reference implementation and the only current
execution backend.

The project is under active semantic and backend development. See the verified
baseline and current failures in
[doc/ImplementationPlan.md](doc/ImplementationPlan.md#2-verified-baseline) rather
than treating parser acceptance as feature completeness.
