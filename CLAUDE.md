# Repository Guidance

Use [`AGENTS.md`](AGENTS.md) as the single operational instruction source for
this repository. Document authority is defined by
[`doc/DesignIndex.md`](doc/DesignIndex.md), and current implementation,
reference-target, acceptance-gate, and phase status is owned exclusively by
[`doc/ImplementationPlan.md`](doc/ImplementationPlan.md).

LLVM native is the sole reference implementation. The bytecode VM is retained
only as legacy/debugging code and is excluded from routine conformance,
correctness, AWFY, and performance work unless the user explicitly requests it.
