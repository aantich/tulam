# Tulam Project and Build Design

## 1. Status and Authority

This document owns Tulam's project discovery, manifest schema, product model,
dependency boundary, lockfile, and project-driver behavior. It refines the
ordinary module rules in [LanguageReference.md](LanguageReference.md), the
target model in [TargetDesign.md](TargetDesign.md), and the content-identity
direction in [DependencyDesign.md](DependencyDesign.md). It does not introduce
new Tulam syntax.

Phase ordering and implementation status remain owned by
[ImplementationPlan.md](ImplementationPlan.md). The versioned compiler schema
is the executable contract:

```text
lib/Tulam/Build/V1.tl
```

The implemented manifest filename is `tulam.project.tl`; the generated lockfile
is `tulam.lock`.

## 2. Design Goals

The project layer must:

1. make a directory of Tulam modules directly buildable;
2. remain much smaller and more deterministic than Cabal or Stack;
3. use normal typed Tulam data instead of a second configuration language;
4. preserve a non-circular bootstrap before dependencies are available;
5. keep source imports explicit and reject phantom transitive dependencies;
6. use exact dependency identity instead of a version-range solver;
7. select abstract target profiles rather than CPU/GPU-specific switches;
8. preserve single-file compiler commands;
9. provide the same structured diagnostics and pass events as compilation; and
10. leave arbitrary build scripting, registries, and publication outside this
    foundation.

The project file is declarative data. It is not a shell-script host, task graph,
or general package-manager language.

## 3. Discovery and Command Selection

Project commands search the current directory and then each parent directory
for the nearest `tulam.project.tl`. `--project PATH` selects a manifest or a
directory explicitly. All resolved project and compiler-resource paths are
canonical before dependency or source discovery.

```bash
tulam check
tulam run
tulam build
tulam test
tulam lock
tulam project show
tulam project graph
```

`--product NAME` and `--profile NAME` override project defaults. A positional
non-`.tl` argument after `check`, `run`, `build`, or `test` selects a product.
`--locked` requires the existing lockfile to match exactly; `--offline` forbids
network acquisition. `--output PATH` overrides the executable artifact path.

Compatibility rules are intentional:

- `tulam` with no command starts the canonical compiled shell and loads the
  selected project context when a manifest is discovered;
- `tulam check file.tl`, `run file.tl`, and `build file.tl` preserve the
  single-file workflow;
- project products and single-file execution use LLVM native as the current
  reference provider.

## 4. Manifest Bootstrap Boundary

Every manifest has exactly this outer shape:

```tulam
module Project;

import Tulam.Build.V1;

value project : Project = Project { ... };
```

Pure helper `value` and `function` declarations are allowed. The manifest may
not import any other module, including its own project or dependencies. This
lets the compiler parse, normalize, and type-check project identity before it
knows where dependency source trees are located.

Manifest evaluation is:

- pure and deterministic;
- total within a 100,000-step normalization budget;
- bounded to 256 helper calls;
- isolated from filesystem, environment, clock, network, process, and target
  introspection;
- unable to invoke effects, actions, handlers, intrinsics, externs, target
  blocks, or target switches.

The accepted expression subset consists of literals, arrays, constructor and
record construction, named tuples, field projection/update, conditionals,
sequential `let`, pure helper application, and references to manifest-local
values. The normal Tulam checker validates the normalized value against the
compiler-shipped schema after the restricted evaluator accepts it.

An effectful, target-dependent, non-normalizing, malformed, or dependency-
importing manifest fails before project source is loaded.

## 5. Version 1 Schema

### 5.1 Target and profile data

```tulam
type TargetProfileId = TargetProfileId * id:String;
type Optimization = O0 + O1 + O2 + O3;
type DebugInfo = None + LineTables + Full;
type FPContract = Off + Fast;

type Profile = Profile
    * name:String
    * optimization:Optimization
    * debugInfo:DebugInfo
    * fpContract:FPContract
    * targets:Array(TargetProfileId);
```

`TargetProfileId` is deliberately abstract. `llvm.native` is the current
provider; later managed, browser, container, accelerator, and remote profiles
fit the same field. A profile chooses an ordered permitted target set. It does
not create a second placement-policy language.

`O0` through `O3`, debug metadata, and floating contraction are artifact-wide
build settings. Command-line `--fp-contract` is an explicit operational
override; source code remains unchanged.

### 5.2 Products and entries

```tulam
type Entry = Entry * moduleName:String * definition:String;

type Product =
    Library
      * name:String
      * sourceRoots:Array(String)
      * rootModules:Array(String)
      * dependencies:Array(String)
  + Executable
      * name:String
      * sourceRoots:Array(String)
      * entry:Entry
      * dependencies:Array(String)
  + TestSuite
      * name:String
      * sourceRoots:Array(String)
      * entry:Entry
      * dependencies:Array(String)
  + Benchmark
      * name:String
      * sourceRoots:Array(String)
      * entry:Entry
      * dependencies:Array(String);
```

A product declares the source roots it owns and the package dependencies it may
import. Runnable products have one module/definition entry. A library has one
or more root modules and no executable entry. Source roots are relative,
contained by the project root, and must exist.

Library products are currently checked and consumed from source. Serialized
library/interface artifacts belong to Phase 14; requesting a native standalone
artifact for a library reports that implementation boundary explicitly.

### 5.3 Dependencies

```tulam
type Dependency =
    Local * name:String * path:String
  + GitPinned
      * name:String
      * url:String
      * revision:String
      * subdirectory:Maybe(String);
```

`Local` paths are relative to the declaring project and may name a sibling
project. `GitPinned` requires a complete 40- or 64-hex-digit commit identifier;
branches, tags, abbreviated commits, and version ranges are rejected. A Git
dependency may select a contained project subdirectory.

Dependencies are package roots, not implicit imports. Each dependency must
contain its own `tulam.project.tl`, its declared project name must match the
consumer's dependency name, and it must expose an unambiguous `Library`
product. If more than one library exists, the dependency project must select a
library as `defaultProduct`.

### 5.4 Project record

```tulam
type Project = Project
    * name:String
    * products:Array(Product)
    * dependencies:Array(Dependency)
    * profiles:Array(Profile)
    * defaultProduct:String
    * defaultProfile:String;
```

Project, product, dependency, and profile names are unique. Defaults must name
declared values. Product dependency names must resolve in the same project
record.

## 6. Complete Example

```tulam
module Project;

import Tulam.Build.V1;

function targetId(targetName:String) : TargetProfileId =
    TargetProfileId { id = targetName };

value development : Profile = Profile {
    name = "development",
    optimization = O1,
    debugInfo = LineTables,
    fpContract = Off,
    targets = [targetId("llvm.native")]
};

value project : Project = Project {
    name = "matrix-app",
    products = [
        Library {
            name = "matrix",
            sourceRoots = ["src"],
            rootModules = ["Matrix"],
            dependencies = ["linear-core"]
        },
        Executable {
            name = "matrix-cli",
            sourceRoots = ["src", "app"],
            entry = Entry { moduleName = "App.Main", definition = "main" },
            dependencies = ["linear-core"]
        }
    ],
    dependencies = [
        Local { name = "linear-core", path = "../linear-core" }
    ],
    profiles = [development],
    defaultProduct = "matrix-cli",
    defaultProfile = "development"
};
```

The helper and named intermediate value are normal Tulam declarations. There
is no manifest-specific macro, interpolation, conditional target syntax, or
hidden environment lookup.

## 7. Source and Module Graph

Every `.tl` file below a selected source root must declare exactly the module
implied by its source-root-relative path:

```text
src/Matrix/Dense.tl  ->  module Matrix.Dense;
```

The input stage first enumerates every candidate, assigns a logical
package/source-root-relative `DocumentId`, acquires exact immutable bytes, and
publishes one verified source world. It does not parse module headers. The
post-publication module-index compatibility bridge currently enforces the
following rules; the canonical lossless module/declaration index will take
over this same contract without changing it.

Input acquisition rejects a missing, unreadable, unstable, escaping, or
ambiguously owned source. Module indexing rejects:

- a missing source root;
- a source file without the canonical module header;
- a path/header mismatch;
- duplicate canonical module names across roots or dependencies;
- a project or dependency module shadowing a compiler-shipped standard-library
  module;
- missing imports;
- source-module cycles;
- dependency cycles;
- imports from undeclared transitive dependencies; and
- missing product roots or entry definitions.

A module may import:

1. another module owned by its package;
2. a module owned by one of that product's direct dependencies; or
3. a compiler-shipped standard-library module.

Transitive packages are not automatically visible. This prevents phantom
dependencies and keeps each product's contract explicit. The validated graph is
reduced to modules reachable from the selected library roots or runnable entry,
then ordered dependencies first. Compilation still uses Tulam's two-phase
module invariant: all planned modules build environments before any planned
module is type-checked and lowered. Until Phase 14 introduces project/package
identity in cache keys, planned project modules compile from source and bypass
the legacy module-name-only cache.

## 8. Dependency Acquisition and Locking

Pinned Git checkouts live under:

```text
.tulam/dependencies/DEPENDENCY_NAME
```

Online resolution clones or fetches the exact commit and checks out a detached
HEAD. Offline resolution requires the checkout to exist and match. Local and
Git dependency trees receive deterministic SHA-256 hashes over sorted relative
paths and file contents, excluding `.git`, `.tulam`, `.tulam-cache`, and
`tulam.lock`.

The generated `tulam.lock` is canonical JSON data, not executable Tulam:

```json
{
  "version": 1,
  "project": "matrix-app",
  "manifestHash": "...",
  "dependencies": [
    {
      "name": "linear-core",
      "source": "local:../linear-core",
      "revision": null,
      "contentHash": "..."
    }
  ]
}
```

Dependencies are sorted by name. Normal project compilation creates or updates
the lockfile. `--locked` never rewrites it and fails on absence, malformed JSON,
manifest drift, dependency-source drift, revision drift, or content drift.

This phase records package/source identity. Definition-level semantic hashes,
typed interface hashes, target artifact hashes, parallel incremental builds,
registries, publication, and content-store garbage collection remain Phase 14.

## 9. Build Outputs

The default executable path is:

```text
.tulam/build/PROFILE/PRODUCT/PRODUCT
```

LLVM native receives the selected optimization level, debug-information mode,
floating contraction mode, entry definition, and installation-relative runtime
path. Project source code does not acquire target-specific annotations from
these build settings.

`project show` prints the normalized selection. `project graph` prints the
dependency-first reachable module graph with package ownership and imports.
Detailed/trace diagnostic modes expose every registered project pass and its
structured fields.

## 10. Diagnostics and Passes

Project selection and graph validation own stable `TLC-PROJECT-0001` through
`TLC-PROJECT-0021`. Immutable acquisition/publication owns
`TLC-SOURCE-0001` through `TLC-SOURCE-0012`. The pass registry includes:

```text
project.discover
project.manifest
input.normalize
input.acquire
input.publish
input.verify
project.graph
project.lock
project.plan
```

Every project failure is reported before a later stage consumes invalid state.
Human, short, JSON Lines, SARIF, ANSI-color, detail, verbosity, and maximum-error
policies use the compiler-wide contracts in
[DiagnosticDesign.md](DiagnosticDesign.md).

## 11. Deliberate Non-Goals

The foundation has no:

- dependency version ranges or SAT solver;
- implicit transitive imports;
- arbitrary shell/build hooks;
- custom task graph;
- manifest environment or filesystem introspection;
- package registry or publication protocol;
- source-level CPU/GPU switch;
- duplicate package versions under one canonical module name; or
- separate target-selection DSL.

Future extensions must add fields or schema modules through normal versioned
Tulam data. They must not silently reinterpret `Tulam.Build.V1`.

## 12. Acceptance Gate

`tests/run_projects.sh` is the project-system acceptance gate. It covers:

- manifest discovery from explicit and nested paths;
- pure schema normalization and top-level helper values;
- source path/module identity and dependency-first ordering;
- project check, native run/build, TestSuite execution, and Benchmark execution;
- checked/consumed Library products and the explicit serialized-artifact gap;
- local and exact-commit Git dependencies plus direct-dependency visibility;
- SHA-256 lock entries, explicit lock refresh, and locked/offline verification;
- effectful manifests, path mismatch, missing import, duplicate module, module
  cycle, standard-library shadowing, unpinned Git, unknown product, stale lock,
  and missing project diagnostics.

Top-level `value` semantics used by manifests additionally execute as ordinary
Tulam programs in the primary conformance gate and focused Phase 6 gate.
