# Syntax migration compatibility audit

The approved syntax contract requires both conformance to LanguageReference and
parity before a production switch. The frozen corpus exposes differences that
must remain visible until their owning contracts are resolved. ImplementationPlan
owns the current counts and stage status. The machine-readable file inventory is
`tests/syntax/migration-observations.json`; complete reports retain exact source
hashes, diagnostics, byte ranges, and old parser results.

This inventory records the **first observed blocker per file**, not an exhaustive
feature inventory. Resolving one blocker may reveal another in the same file.
It does not make legacy behavior normative and does not relabel failures XFAIL.

| Observed form | Current reference/ownership issue | Required treatment before switching |
|---|---|---|
| `Just(x) -> x` in a pattern | Canonical constructor patterns are `Just * x`; ordinary constructor calls still use parentheses | Preserve the old production path until a reviewed source migration or explicit compatibility rule has semantic parity tests |
| `export Core;` and `export Core (Bool);` | The reference specifies `export (name, ...);` | Resolve re-export semantics and public module interfaces; do not mechanically rename exports or infer an API from old module maps |
| `describe[hexadecimal](x)` and `putStrLn[SilentConsole](text)` | Advanced implicit application is mentioned, but its complete evidence/handler syntax and interaction with canonical `handle` are not specified by the reference | Obtain the precise surface contract before implementing a canonical interpretation |
| `instance Monoid(Int) as Additive` | The reference's instance-tag grammar uses lowercase names | Review compatibility and all named evidence producers/consumers before changing public names or accepting an uppercase form |
| `extern function ... = inline "identity"` | Native provider source uses an implementation specification absent from the canonical extern production | Resolve the declarative provider vocabulary within the language authority chain; do not create a private provider parser |
| `(left === right)` inside a law | The collected grammar defines proposition operators but does not include grouped law propositions; legacy parsing accepts them | Clarify grouping in the normative law grammar before extending the canonical parser |
| `type Example(a:Type,b)` | Collected type-declaration binders require annotations | Preserve as an observed legacy difference; do not choose a new inference default |
| `function TypeOf(...)` | Ordinary function names use the lowercase-name grammar | Preserve as an observed legacy difference; do not silently change case or name resolution |
| Final target-block member without `;` | The collected target grammar requires a terminator after every member; a future conformance fixture currently omits it | Review the fixture against the reference and preserve its phase-owned expected result when making a source migration |
| `record Example = { ... }` | `record` is explicitly removed as a declaration keyword and remains an ordinary identifier | Keep the normative negative; no compatibility switch may turn it into a valid language feature |

The new syntax gate also produces complete syntax for some files rejected by
the old parser. Five exercise already specified laziness, placement or canonical
module syntax. Two are normative invalid programs whose rejection depends on a
later fact: non-associative operator chaining needs the resolved fixity table,
and top-level intrinsic values must satisfy the explicit annotation rule.
`StrictSyntax` is a structural capability, not a `CheckedModule` seal. Neither
negative may become executable when the canonical path is connected; retain its
intended rule and review the owning diagnostic stage during that migration.

The approved HIR boundary must retain raw chains, declaration annotations,
member context and exact origins so those later checks require no reconstruction.
The next contract proposal is `SourceHIRContractProposal.md`. Its approval does
not implicitly approve any compatibility choice in this table.
