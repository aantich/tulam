# Source-shaped HIR contract proposal

**Status: proposed, awaiting approval.** This is the stage after the approved
lossless syntax contract. Implementation status and acceptance gates remain in
ImplementationPlan. This proposal changes no surface syntax or static rule.

## Boundary and ownership

The stage accepts an opaque `StrictSyntax` capability and explicit resource and
cancellation controls. It produces an immutable source-shaped HIR module and an
origin map. A separate structural gate grants an opaque `VerifiedSourceHIR`
capability. Only the pipeline orchestrator composes syntax, HIR construction,
and HIR verification, through registered operations with explicit predecessors.

Proposed modules are `Compiler.HIR`, `Compiler.HIR.Origin`,
`Compiler.HIR.FromSyntax`, and `Compiler.HIR.Verify`. Constructors are private;
public views are ordinary functions, not exported record selectors that permit
record updates. No module in this stage imports Surface, State, Parser,
TypeCheck, Pipeline, Stage-R, planning, RuntimeCore, or a target provider.

The input capability retains the exact immutable snapshot. HIR reads syntax
nodes, token categories and validated source slices. It never acquires files,
parses source again, reads an Environment, or chooses a semantic interpretation
using rendered syntax. Recovered, cancelled, invalid, and budget-exhausted
syntax have no route to this stage.

## Representation

HIR has typed sum types for module headers, declarations, binders, expressions,
patterns, fields, and declaration members. Expression syntax is shared by term
and type positions; an explicit context records where it was written. There is
no second type-expression grammar and no inferred type field pretending to be
a checked fact.

Preserve these source distinctions explicitly:

- named functions, anonymous functions, local functions, and immutable values;
- explicit and implicit parameter telescopes, binder annotations, and `~`;
- positional tuples, named tuples, record types, and products, each with one
  ordered finite field vector; only written nesting creates nested fields;
- dependent binders, Pi arrows, forall/exists syntax, and written universes;
- constructor declarations, implicit-constructor fields, field spreads, GADT
  result annotations, computed-data bodies, and deriving requests;
- raw application, projection, record construction/update, casts and annotations;
- raw infix chains and declared fixities, with source parentheses preserved in
  origins; no association through a mutable parser fixity table;
- match scrutinees, ordered arms and pattern vectors, without converting a
  match into a generated lambda or zipping patterns against inferred parameters;
- sequential bindings, actions, effect rows, handler clauses, ordered handler
  installations, unpack, and explicit laziness;
- structures, instances, laws, derivation bodies, classes and method modifiers;
- target headers, placement clauses and extern declarations as source data.

Module headers and declarations remain in source order. HIR neither expands a
spread/derive declaration nor creates semantic constructor, dictionary, handler,
class-dispatch, or provider definitions. Those operations belong to the later
index/elaboration contracts. HIR has no `UNDEFINED` semantic placeholder and no
fallback copy of Surface.

Identifiers retain their exact spelling and occurrence origin. Literal HIR
records literal syntax without choosing a default type: arbitrary-precision
integer magnitude/base, exact decimal significand/exponent, Unicode scalar or
string contents, and the original token origin. Literal algebra selection,
range conversion, and machine representation belong to elaboration/providers.
Decoding a validated literal is a mechanical representation conversion, not a
second lexical implementation; its decoder must share the validated escape and
scalar rules with the syntax owner.

## Identities and origins

`HIRNodeId` is opaque, revision-bound, and deterministic for one verified syntax
input. Its domain includes the logical document, revision, content identity,
and entry mode. It is not a DefId, BinderId, scope identity, or promise of
continuity across edits. Names and pretty-printed terms never serve as HIR
identity keys.

Every HIR node and written binder/occurrence has an exact origin pointing to
its owning SyntaxId and byte interval. Grouping elision may combine origins
but must retain the actual punctuation and component relationships. Any derived
node requires a typed derivation reason and ordered source-origin edges; a
missing origin is an internal violation, not permission to fabricate a point
location or synthetic source name.

The following stage, module/declaration indexing, owns semantic declaration
identity. Resolution owns binder identity and occurrence-to-definition links.
HIR provides the complete written binder/occurrence structure those stages
need; it does not preempt them by inventing string-based semantic IDs.

## Construction and verification

Construction is a total, exhaustive dispatch over admitted SyntaxKinds and
child roles. Unsupported kinds, inconsistent roles, or impossible token shapes
produce a registered internal diagnostic and no capability. Do not silently
skip a node, reinterpret it as a generic expression, or invoke the old parser.

Structural verification checks:

1. input revision, entry mode, HIR identity domain, unique IDs and deterministic
   ordering;
2. complete source-node coverage, allowing only declared grouping/trivia elision
   with retained origin edges;
3. valid declaration/member/expression/pattern roles and required children;
4. exact ordered binder/field/argument vectors and written nesting;
5. origin bounds, ownership, edge validity, and acyclic derived-origin graphs;
6. absence of recovery, unresolved construction placeholders, semantic facts,
   target layout and copies of earlier semantic representations.

These checks establish a source representation, not program validity. For
example, a syntactically complete non-associative operator chain still requires
resolved fixity validation. The approved top-level intrinsic annotation rule
must also retain an explicit owner at the appropriate front-end boundary;
`StrictSyntax` alone never promises that a program satisfies static rules.

Raw operator chains remain raw in the initial HIR. Association is a later
registered HIR operation consuming the resolved module fixity table, exactly as
SemanticFrontendImplementationPlan section 8.2 requires. Its detailed contract
is reviewed with indexing/resolution, not implemented opportunistically here.

## Migration, compatibility and deletion

Implement HIR construction and its structural gate in the temporary parity
harness first. This proposal does not authorize a production parser switch or
a Surface adapter. Any adapter needed for the checker migration must have an
approved input/output contract, be purely mechanical, preserve identities and
origins, and have a deletion milestone. An adapter may not replay the old
parser's desugaring or fill missing elaboration facts.

The syntax corpus currently exposes legacy forms outside, or insufficiently
specified by, the language reference. These remain explicit blockers for the
canonical production switch. This HIR approval does not approve extending the
canonical grammar to accept them, removing them from production, rewriting
public exports, or choosing missing evidence/extern syntax. Resolve those
surface contracts separately with exact examples and compatibility review.

At the eventual switch, all compiler/project/REPL entry modes must consume the
same canonical syntax and HIR path. Delete the old parser's grammar, mutable
fixity access, inline-match desugaring, declaration reversal and annotation
construction. No production parser-selection flag, try-both mode, or fallback
is permitted. The old/new harness can be removed only after its equivalent
checks run against the canonical pipeline.

## Acceptance and cost

Required tests include every admitted declaration/member/expression/pattern
family, explicit versus nested n-ary telescopes, dependent and effect-row
composition, origins across Unicode/CRLF/grouping, and malformed HIR/origin
mutations. Public API compile-failure checks must show that neither nodes nor
verification capabilities can be forged through record updates.

Compare HIR source shape, names, literal values, binder order, grouping and
origins over the full syntax corpus. Retain the original legacy parser baseline
and every discrepancy. Semantic parity with the existing compiler requires the
subsequent resolved-HIR/elaboration contracts; syntax acceptance or HIR shape
alone cannot replace native conformance, diagnostics, project and REPL gates.

Measure construction and verification separately, including allocated bytes,
peak live data and cancellation latency. Retain the approved whole-compiler
migration budgets of at most 10% additional clean compilation time, at most 15%
additional peak RSS and cancellation observed within 50 ms on the defined
corpus. Do not claim those budgets passed from a parser microbenchmark.

## Critical review

This boundary supplies explicit source structure for the identity migration
without assigning semantic identity too early. Keeping raw operators prevents
fixity state from leaking back into parsing. Delaying semantic desugaring avoids
reproducing today's competing Surface/annotation authorities. The tradeoff is
that production integration waits for the required index/resolution/elaboration
contracts; hiding that dependency behind an adapter would recreate the defects
that motivated this migration.

Approval requested: adopt this HIR ownership, representation, identity, origin,
verification and migration contract. Surface compatibility choices and later
semantic-stage contracts remain outside this approval.
