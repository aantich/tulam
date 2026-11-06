# Compiler review correction plan

This plan implements existing approved semantics. It does not change the surface language or redesign a later stage ahead of the detailed-design order in CompilerArchitecture sections 12–15.

## Audited maintenance slice

The immediate owners are the existing CLM optimization passes and native symbol emission. Their input and output representations stay unchanged. CLM already specifies lexical lambda, sequential-program, handler-local, return, and continuation scopes; the optimizer must retain that context, including a top-level lambda's parameters. Native names identify distinct entries of the closed artifact and must have an injective encoding into emitted names.

Producers/consumers inspected: ElabToCLM local/global lowering; CLM free-variable analysis and simultaneous substitution; optimizeCLMPass; inlining and call-graph discovery; constant folding and known-constructor reduction; NativeProvider function/ABI maps; CLMToLIR root parameters, captures, function references, lifted closures, globals, and temporary naming; NativeCompile assembly and LIRNamespace JIT rewriting.

Classification: the inliner drops an existing lexical context, and the native encoder conflates distinct input names. Both are local implementation failures of already specified contracts. Correcting them requires no new semantic identity representation. The separate review findings about reconstructing Stage-R, RuntimeCore signatures, and NativeCore ownership are contract/ownership defects and remain subject to the staged architecture gate.

Implementation:

1. Pass root binder scope into optimizer transforms; share scope-aware executable-child traversal across the inliner, literal folding, and call-graph analysis. Keep checked type metadata unchanged. Do not inline locally bound callees or capture a callee's free names in caller scope. Use a single SCC computation for recursive-call exclusion.
2. Preserve strict scrutinee evaluation: known-constructor reduction may erase evaluation only when every discarded field is already a value.
3. Encode native names injectively, retaining ordinary ASCII names for readability and escaping every reserved escape delimiter. Give emitted parameters and generated helpers disjoint domains. Keep source names as lookup keys and emitted names only as operand/symbol identities.
4. Replace silent conflicting-definition removal with validation; identical shared generated definitions may coalesce. Use the existing registered native-lowering diagnostic for violations.
5. Run architecture/unit tests, independent Tulam programs, full conformance, compiled REPL, and native ownership acceptance appropriate to the changes. Keep existing failures visible and report any new failure separately.

Deletion: remove the unscoped inliner/call discovery, the lossy name sanitizer, parameter lookup by sanitized spelling, and name-only definition deduplication. Do not add a fallback conversion or another executable representation.

Critical review: conservative refusal to inline a free-name capture can forgo optimization but preserves approved behavior. Shared traversal must cover root lambdas, nested lambdas/cases, sequential lets, handler lets/return/finally and request continuations. Identifier escaping must cover apostrophes, Unicode, NUL specialization separators, operators, escape-like user names, and generated-helper lookalikes. No backend may infer semantics from the encoded spelling.

## Subsequent architecture work

The source-input boundary is implemented. The next unresolved detailed contract is lossless syntax, followed by HIR/indexing/resolution/elaboration. Full semantic-identity, RuntimeCore, and NativeCore redesigns cannot be implemented out of this order. Prepare the next concrete contract and deletion/parity plan for approval before starting that migration. The rest of the review is outstanding until its corresponding gates pass; completing this maintenance slice does not close the review.

## Architecture stop during validation: closure capture identity

Optimization-on/off comparison of C46_LexicalCaptureIdentity.tl exposed an additional failure: with shared optimization disabled, the `closure keeps lexical callee` assertion fails; with optimization enabled it passes. P90, P91, and C47 pass in both modes.

The native closure producer in CLMToLIR.liftLambda classifies a free name as a global whenever it occurs in the global function/extern maps (or begins with `__`). It excludes that name from captures even if the enclosing lexical environment binds it. This classification code was unchanged by the maintenance slice. It is another instance of identity reconstruction by spelling after resolution, now across optimizer and provider consumers.

CompilerArchitecture section 12 therefore stops further local identity patches. The C46 source is retained as the reproducer; run it in the compiled shell with `:s optimize off`, load the file, then execute `run_all()`. Do not alter its expected result, weaken the test, or classify the program as invalid.

Required general correction: resolved declaration and binder identities must remain explicit through semantic elaboration, Stage-R projection, specialization, executable lowering, optimization, and closure conversion. Global-call discovery, lexical capture, substitution, provider symbol encoding, and reference validation must consume that identity distinction rather than independently infer it from spelling or prefixes. Remove the global-name capture filter, string-prefix identity exemptions, and fallback fabricated operands when their approved replacement contract reaches the native consumer. HIR/indexing/resolution must establish the identities first; no late runtime repair pass or second semantic authority is acceptable.

The next detailed contract for approval is [LosslessSyntaxContractProposal.md](LosslessSyntaxContractProposal.md), followed by the remaining stages in the mandatory dependency order. This maintenance slice can be reviewed independently, but it does not close the general identity finding or the full compiler review.

The lossless syntax contract was subsequently approved. Its foundation results,
remaining compatibility gates, and proposed HIR successor are recorded in
ImplementationPlan section 2.5; the historical approval request above is closed.

## Authorized input/syntax/registry corrections (2026-11-06)

The user authorized the eight findings from the uncommitted-code review.
Their owners are immutable-input publication, source acquisition, lossless
syntax construction/verification, the operation registry, and the migration
harness. Their existing contracts remain unchanged; HIR and the production
parser switch are outside this correction slice.

1. Public snapshot and input readers are ordinary functions over private fields;
   remove exported record-update paths around smart construction/publication.
2. Verify every syntax kind against an exhaustive child/cardinality/kind schema
   and lexical envelope; remove permissive default acceptance.
3. Perform numbering, diagnostic attachment, and verification eagerly under
   bounded cancellation polling, including the final seal. Remove lazy unpolled
   verification and timing that ends before the outcome is evaluated.
4. Recover malformed separators at their owning list, preserving the prefix and
   later siblings; remove whole-document recovery for those local failures.
5. Allocate monotonic revisions in the input owner's source session and retain
   that supply across interactive reset/reload. No mutable semantic state enters
   immutable stage products. Remove constant-zero disk revisions in driver paths.
6. Declare contract owners and operation dependencies explicitly, including
   distinct repeated verification gates. Remove adjacency-derived contracts and
   dependencies, and do not mark embedded migration boundaries implemented.
7. Read a checked-in legacy baseline during normal checks. Remove implicit
   recapture; expose refresh only as a separate explicit maintenance command.
8. Parse the already specified list/vector literal patterns in canonical syntax.
   Retain two independent Tulam programs and their planned native assertions;
   syntax acceptance does not satisfy the later production/native gate.

The producer/consumer audit covers snapshot smart constructors and readers,
publication and fingerprints, standalone/module/project/library acquisitions,
interactive reset, syntax list producers and all node kinds, strict/recovering
verification, registered pipeline calls, parity timers, and baseline handling.
Regression evidence and remaining gates are owned by ImplementationPlan section
2.6. These corrections neither close the general identity finding above nor
authorize semantic reconstruction or a fallback compiler route.
