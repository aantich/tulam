# Lossless syntax contract proposal

**Status: approved by the user on 2026-09-07.** This is the next stage contract in CompilerArchitecture section 15. It is not a new surface-language specification. LanguageReference continues to own every accepted/rejected program rule, lexical category, precedence rule, and diagnostic expectation. Implementation and acceptance status remain owned by ImplementationPlan.

## Owner and boundary

The syntax stage consumes an immutable DocumentSnapshot from PublishedCompilationInputs and an explicit strict/recovering policy. It produces a revision-bound token stream and lossless CST. It does not read files, InterpreterState, Environment, imported semantic interfaces, target settings, or mutable fixity tables. The orchestrator alone selects snapshots and composes stages.

Proposed modules:

- Compiler.Syntax.Token: token/trivia kinds and snapshot-relative byte intervals;
- Compiler.Syntax.Tree: opaque immutable tree, IDs, and read-only navigation;
- Compiler.Syntax.Lex: the single canonical lexical implementation;
- Compiler.Syntax.Parse: the single canonical grammar implementation;
- Compiler.Syntax.Verify: structural validation and strict-syntax capability;
- Compiler.Syntax.Control: explicit cancellation and bounded-work input, without semantic state.

No module in this layer may import Surface, State, TypeCheck, Pipeline, planning, RuntimeCore, or a provider. Tree construction is private to syntax production and verification.

## Data and identity

A token contains a TokenId, token kind, half-open byte interval, and physical/missing status. Token spelling is a slice of the retained snapshot; it is not independently normalized or copied into a competing text authority. Trivia, invalid lexemes, and EOF are explicit. Physical tokens/trivia partition the entire snapshot exactly once. Missing tokens have an empty range and an associated recovery diagnostic; they never pretend to be physical input.

A syntax node contains a SyntaxId, SyntaxKind, ordered child slots, and a token interval. Children are nodes or tokens, with grammatical roles rather than semantic types or bindings. Persistent immutable nodes support parent/offset views; source position comes from the snapshot line index. Operator chains, parentheses, argument/parameter lists, tuple fields, patterns, action statements, and declaration forms retain their source structure. No generated pair encoding or semantic desugaring occurs here.

TokenId and SyntaxId are opaque and revision-bound. Deterministic traversal ordinals identify tokens/nodes for identical bytes and policy. They are not DefIds, BinderIds, content-addressed semantic identities, or a promise of identity continuity across edits. Reparse of a new revision creates a new identity domain. Valid strict/recovering parses share one canonical identity domain; when the policies produce different error trees, their node domains include the recovery policy so one ID cannot denote two different nodes. An edit-correspondence service may later relate domains without changing this contract.

## Outcomes and verification

The public parse API receives Snapshot, SyntaxPolicy, and SyntaxControl, and returns one of: complete syntax, recovered syntax with diagnostics, cancelled work, or an explicit resource-limit diagnostic. SyntaxControl carries work/node/recovery limits and cancellation polling; it carries no language or target policy.

Verification checks snapshot/revision agreement, byte bounds, complete token coverage, ordered children, valid child roles, tree acyclicity, deterministic IDs, diagnostic references, and bounded missing/error nodes. Only complete error-free syntax can obtain an opaque StrictSyntax capability. Recovering syntax has no conversion to StrictSyntax unless the same strict gate verifies it without error/missing nodes. Neither outcome grants CheckedModule or permits executable projection.

Use existing registered source/parse diagnostic families for equivalent failures, preserving their intended reason and stage. Diagnostics carry exact spans and structured expected/actual categories. Any required new diagnostic code is registered before use. Register lexing, parsing, and syntax verification with explicit contracts and actual predecessors; do not derive their dependencies from list adjacency.

## One grammar, two policies

Lexical rules remain exactly those approved in LanguageReference, including non-nesting block comments, Unicode identifiers/operators, contextual handler words, delimiters, and escapes. Strict and recovering modes share all grammar functions. Recovery is an error policy, not an additional accepted language.

The CST records operator chains as written. Fixity association belongs to the later HIR operation over a resolved fixity table, as already required by SemanticFrontendImplementationPlan section 8.2. The parser must not read or update Environment as current Parser.getFixity/pFixityDecl do. This proposal changes no precedence or associativity.

Recovery synchronizes at grammar-owned declaration, statement, field, match-arm, and delimiter boundaries. Each step consumes physical input or inserts one bounded missing token at a position not already repaired in the same context. Recovery records its action and preserves unaffected later declarations. Cancelled or exhausted work is never reported as a successful complete parse.

## Production migration and deletion

First freeze the existing parser outputs and diagnostics over the full source corpus, recording existing implementation gaps separately from approved rules. Build a differential harness that compares source shape, operator tokens, literal values, and errors; historical output is evidence, not a language authority.

Implement the canonical token/CST grammar once. Any overlap with the old parser is confined to the explicitly temporary parity harness; there is no production fallback and no mode that chooses whichever parser accepts. The old parser is removed when the canonical path switches.

The syntax output must feed the next approved source-shaped HIR contract. Approve that successor contract after this syntax contract, in dependency order, before implementing its adapter. A temporary compatibility adapter, if required for the legacy pipeline, must be a mechanical HIR-to-existing-input projection with an explicit deletion milestone. It may not become a second grammar, recover semantic facts, resolve names inside syntax, or let current Surface values define the CST.

Batch, module indexing, project sources, stdlib loading, parser tests, REPL declarations/expressions, and manifest parsing must all consume the same syntax implementation. Entry mode is explicit data selecting a grammar start symbol. Remove the current parser monad's access to IntState and the tokenizer's implicit whitespace loss; remove immediate fixity mutation from parsing. Do not begin later semantic or native representation redesign under this syntax milestone.

## Acceptance and cost

Required gates:

1. Byte-exact round trips for every repository Tulam file and malformed/edit-generated inputs, including Unicode, CRLF, comments, trailing trivia, escapes, and missing delimiters.
2. Every accepted source retains equivalent meaning; normative negatives retain their intended rejection reason/stage. Current unrelated failures remain visible rather than being relabeled valid or XFAIL.
3. Strict/recovering parity on valid input; deterministic recovery and bounded progress on invalid input.
4. Revision-mixing and malformed-tree mutation tests reject fabricated structures. No recovering/cancelled result can obtain StrictSyntax.
5. Architecture tests forbid downstream imports, Environment access, and a second production parser.
6. End-to-end conformance, diagnostics, projects, REPL, phase, and native parity after the canonical switch; no weaker replacement tests.
7. Measure lex/parse time, allocated bytes, peak RSS, and node/token counts on small files, large generated declarations, long operator chains, and malformed edits. Use the existing migration budgets of at most 10% additional clean compilation time, at most 15% additional peak RSS, and cancellation response within 50 ms on the defined corpus. Investigate budget failures before switching the path.

## Review of tradeoffs

Revision-local syntax IDs keep parsing independent of semantic identity and future package hashing. Whole-document reparsing is allowed initially, as the existing plan specifies; persistent storage must not be mistaken for an implemented incremental parser. Keeping raw operator chains prevents mutable semantic state in syntax, but requires the successor HIR contract before the canonical switch. That dependency is deliberate and must not be hidden by a Surface-based fallback.

Approved scope: this syntax ownership, API/outcome, identity, verification, recovery, and migration contract is the next detailed stage design. This does not approve new source behavior or later-stage representation contracts.
