# Repository Guidance

Use [`AGENTS.md`](AGENTS.md) as the single operational instruction source for
this repository. Document authority is defined by
[`doc/DesignIndex.md`](doc/DesignIndex.md), and current implementation,
reference-target, acceptance-gate, and phase status is owned exclusively by
[`doc/ImplementationPlan.md`](doc/ImplementationPlan.md).

LLVM native is the sole reference implementation and current executable target.
Every future target must consume the same verified, optimized runtime-core
artifact described in [`doc/CodegenDesign.md`](doc/CodegenDesign.md); alternate
compiler pipelines are forbidden.
