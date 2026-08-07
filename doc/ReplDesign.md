# Canonical Compiled REPL and Shipped Toolchain

## 1. Status and Authority

This document defines the architecture of Tulam's interactive compiler, native
execution worker, and compiler-shipped LLVM toolchain. It refines the canonical
pipeline in [CodegenDesign.md](CodegenDesign.md), project discovery in
[ProjectDesign.md](ProjectDesign.md), and diagnostics in
[DiagnosticDesign.md](DiagnosticDesign.md). Current phase status remains owned
by [ImplementationPlan.md](ImplementationPlan.md).

The REPL is compiler tooling. It does not add Tulam syntax, typing rules,
implicit conversions, effects, or evaluation semantics. Interactive source is
accepted under exactly the rules in [LanguageReference.md](LanguageReference.md).

## 2. Non-Negotiable Invariants

1. The REPL is a client of the sole compiled-artifact pipeline, not an
   interpreter or backend.
2. Every executed expression reaches strict checked Stage-R, artifact-local
   RuntimeCore, shared effect lowering, verify/optimize/verify, a frozen target
   provider, native LIR, and LLVM.
3. Interactive execution never calls the compile-time `evalCLMPure` evaluator
   and never lowers Surface directly to executable core.
4. Rejected input cannot mutate the last valid session.
5. User code runs outside the compiler process. A crash, timeout, or interrupt
   invalidates the worker, not the checked compiler session.
6. The released compiler does not search `PATH` for Clang, LLD, LLVM, or a JIT
   runtime. Exact tools and runtime artifacts belong to the compiler bundle.

Architecture tests must fail if an evaluator path or legacy executable-core
path returns.

## 3. Interactive Compilation

A session contains the checked standard library, optional selected project,
loaded files, accepted interactive declarations, compiler flags, source
provenance, and worker metadata. Each submission is transactional:

1. snapshot the last valid state;
2. parse and run the normal registered module passes;
3. commit accepted declarations, or restore the snapshot with diagnostics;
4. for an expression, create a fresh hidden nullary declaration;
5. compile only the reachable artifact rooted at that declaration;
6. restore the source session after artifact creation; and
7. execute the immutable LLVM module in the worker.

Hidden declarations receive generation-specific names. LIR functions, globals,
function references, calls, and string symbols receive the same generation
namespace before LLVM emission. A worker can therefore retain several modules
without accidental symbol capture or redefinition.

The current implementation snapshots the compiler state and reruns the normal
incremental module passes for each delta. A future serialized-interface cache
may reduce this work, but it may not weaken the transaction or pipeline
invariants.

## 4. Declarations, Files, and Projects

Top-level declarations persist after successful checking. Redefinition creates
a new checked session definition; an invalid redefinition leaves the preceding
one usable. Multiline input uses the shell's `:{` and `:}` delimiters.

`:load` resolves and loads the normal module graph transactionally. `:reload`
rebuilds a fresh session from the standard library, selected project modules,
and user-loaded files. `:reset` preserves compiler feedback settings, the
selected project, and the compiler-shipped toolchain while discarding ad hoc
interactive declarations and restarting execution state.

With no explicit `--project`, the shell discovers the nearest
`tulam.project.tl`. It selects the same product and profile rules as batch
commands, installs the resolved source roots, loads the selected module graph,
and applies profile optimization and floating-point settings. `--project`,
`--product`, and `--profile` override discovery in the ordinary way.

## 5. Result Presentation

Presentation is not a language conversion rule. The generated LLVM entry
trampoline evaluates the checked expression and uses its checked runtime result
shape:

- supported primitive scalars and strings are printed by the native runtime;
- `Unit` is displayed as `()` by the shell; and
- other pointer/aggregate values are evaluated and reported as
  `<value : ExactType>` without inspecting a provider representation.

Future evidence-directed pretty printing may use already checked language
evidence. It must not invent a target-specific implicit `Show` instance.
Program stdout and stderr are captured separately and replayed by the shell.

## 6. Out-of-Process ORC Worker

The compiler launches one persistent LLVM ORC worker lazily on the first
expression. The worker is an artifact loader only. It receives LLVM IR paths
and entry symbols; it does not parse Tulam, type-check, plan artifacts, resolve
evidence, choose providers, or optimize RuntimeCore.

The JSON Lines protocol is versioned independently of the toolchain manifest.
Protocol version 1 supports:

- readiness with protocol and process identity;
- `load-run` with request ID, module path, and entry symbol;
- `ping` with retained module count; and
- orderly shutdown.

Responses report completion or failure, captured stdout/stderr, retained module
count, and execution time. Request IDs prevent stale or out-of-order replies
from being accepted.

The worker links the Tulam native runtime and LLVM ORC implementation at release
build time. Loaded generation modules are held by ORC resource trackers for the
worker lifetime. `:worker` reports state; `:worker restart`, `:reset`, and shell
shutdown stop the process.

## 7. Failure, Timeout, and Interruption

There are two distinct fallback boundaries:

1. If the worker cannot start or complete its version handshake, the compiler
   may use an isolated AOT executable as a correctness fallback.
2. After user code has begun execution, failure is reported and is never
   automatically replayed through AOT. Replaying could duplicate effects.

A worker protocol error, crash, or 30-second request timeout discards the
worker. The next expression starts a fresh worker and keeps the checked session.
Ctrl-C is handled around the active Haskeline request: the blocked worker is
terminated, `Interrupted.` is reported, and the shell accepts the next input.

The worker is the memory-safety boundary for compiler development. It does not
turn unsafe generated code into safe code; it prevents a native fault from
corrupting the compiler process and its semantic state.

## 8. Registered Feedback

Interactive compilation uses the ordinary diagnostic renderer and registered
passes. A trace includes at least:

```text
parse -> normal front-end passes -> target.plan -> clm.lower
-> effects.elaborate -> clm.verify -> clm.optimize -> clm.verify
-> provider.freeze -> lir.lower -> llvm.emit -> jit.module
-> jit.worker.start -> jit.execute
```

`jit.worker.start` appears only when a process is needed. Batch and interactive
commands share color, detail, verbosity, remarks, JSON Lines, and SARIF policy.

## 9. Compiler-Shipped Toolchain

LLVM 22.1.8 and JIT protocol 1 are pinned compiler compatibility inputs. The
release layout is:

```text
bin/tulam
lib/Base.tl and the remaining standard library
lib/tulam/toolchain/
  manifest.json
  bin/tulam-jit-worker
  bin/clang++
  bin/ld64.lld or bin/ld.lld
  lib/tlm_runtime.bc
  lib/clang/VERSION/...compiler runtime archive...
  lib/platform/...platform link interface...
  lib/...private shared-library closure...
```

Manifest schema 3 records LLVM/JIT versions, platform, architecture, exact
relative executable and runtime paths, compile arguments, link search paths,
link libraries, and whether the bundle is development-only. Release manifests
must use relative paths. The loader validates every required file and directory
before compilation.

Discovery order is an explicit `TULAM_TOOLCHAIN` development override, the
installed compiler prefix, a sibling toolchain, then a source checkout's
`.tulam-toolchain`. Released operation does not fall back to a host executable.

On macOS, the bundle ships a minimal Tulam-owned text interface for the stable
`libSystem` symbols used by the runtime. Generated executables load the normal
operating-system `/usr/lib/libSystem.B.dylib`; they do not require an Apple SDK,
Xcode, or Command Line Tools at compile time. The native runtime is precompiled
to LLVM bitcode, so end-user compilation does not require C++ headers.

`tools/stage-toolchain.sh` computes and relocates the complete non-system shared
library closure. `tools/audit-toolchain.sh` rejects non-portable dependencies
and runs clean-environment ORC and AOT smoke programs. `tools/stage-release.sh`
assembles compiler, standard library, runtime sources, and toolchain.

## 10. Acceptance Gates

`tests/run_repl.sh` covers persistent declarations, redefinition and rollback,
multiline input, file loading, project reset, n-ary records/tuples, ADTs,
structures and laws, repr, classes, effects, optimization equivalence, complete
pass traces, AOT startup fallback, worker crash recovery, and SIGINT recovery.

`tests/run_release_bundle.sh` stages and relocates a release, audits its dynamic
dependency closure, and runs ORC and AOT with an empty environment and no host
LLVM tools on `PATH`.

## 11. Deliberate Limits

- The reference REPL currently executes the native target only.
- A generation is recompiled from checked session state; native object caching
  and serialized project interfaces remain future latency work.
- ORC modules remain resident until worker restart.
- In-process JIT execution is deliberately excluded because it would surrender
  crash isolation and couple compiler ownership to generated-code lifetimes.
- Full value rendering waits for portable checked display evidence.
