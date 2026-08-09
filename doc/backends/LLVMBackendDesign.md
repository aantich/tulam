# tulam LLVM Backend Design

This document defines LLVM backend mechanics only. Surface syntax and language
semantics are owned by `../LanguageReference.md` and `../LanguageDesign.md`;
cross-project phase ordering is owned by `../ImplementationPlan.md`.

This document combines the implemented native contract with explicitly marked
end-state optimizations. `CodegenDesign.md` owns stage order,
`MemoryManagementDesign.md` owns lifetime/reclamation, and
`ImplementationPlan.md` alone owns status. A section labelled planned,
candidate, target, or historical is not an implemented claim.

## Table of Contents

1. [Executive Summary](#1-executive-summary)
2. [Design Philosophy](#2-design-philosophy)
3. [Comparison with Existing Approaches](#3-comparison-with-existing-approaches)
4. [Evaluation Strategy: Strict with Clairvoyant Laziness](#4-evaluation-strategy-strict-with-clairvoyant-laziness)
5. [Compilation Pipeline: RuntimeCore to LLVM](#5-compilation-pipeline-runtimecore-to-llvm)
6. [Memory Representation](#6-memory-representation)
7. [Closure Representation & Planned Defunctionalization](#7-closure-representation--planned-defunctionalization)
8. [Memory Management](#8-memory-management)
9. [Monomorphization](#9-monomorphization)
10. [Unboxing & Worker/Wrapper](#10-unboxing--workerwrapper)
11. [Pattern Matching Compilation](#11-pattern-matching-compilation)
12. [Algebra/Structure Dispatch Compilation](#12-algebrastructure-dispatch-compilation)
13. [Class System Compilation](#13-class-system-compilation)
14. [Effect Handler Compilation](#14-effect-handler-compilation)
15. [SIMD & Numeric Fast Paths](#15-simd--numeric-fast-paths)
16. [CLM IR Reference for Codegen](#16-clm-ir-reference-for-codegen)
17. [LLVM IR Mapping](#17-llvm-ir-mapping)
18. [Historical Backend Milestones](#18-historical-backend-milestones)
19. [Research References](#19-research-references)

---

## 1. Executive Summary

This document describes tulam's LLVM native provider and its path toward
high-performance numeric and algebraic computation. The implemented baseline
has direct primitive operations, typed specialization, flat closures, verified
ownership, exact reuse, and descriptor-managed memory. Full compound unboxing,
selective defunctionalization, SIMD, and explicit laziness remain later work.

### Key Design Decisions

| Decision | Choice | Rationale |
|----------|--------|-----------|
| **Default evaluation** | Strict (CBV) | Zero thunk overhead for math; predictable performance |
| **Memory management** | Verified RC, exact reuse, selective cycles | Bounded reclamation slices; no whole-heap stop-the-world collection |
| **Polymorphism compilation** | Monomorphization + explicit witness tables | Direct calls for known types; typed evidence for retained generics |
| **Closure strategy** | Flat closures now; selective defunctionalization planned | Direct calls when known; explicit fallback ABI otherwise |
| **Value representation** | Provider-selected scalars + descriptor heap; tagged immediates planned | Zero allocation for primitive registers; checked managed values |
| **Laziness** | Approved explicit `Lazy(a)` / `~expr` design for Phase 8 | No hidden thunk overhead in current strict code |
| **Calling convention** | Standard C (cdecl/aapcs) | Avoids GHC's LLVM pain points; interop-friendly |

### Performance Targets

| Workload | Target vs C | Target vs GHC |
|----------|-------------|---------------|
| Pure numeric (Int/Float64 arithmetic) | 1.0-1.2x | 2-5x faster |
| Data structure traversal (List/Tree map) | 2-3x | 1-2x faster |
| Higher-order functions (map/filter/fold) | 2-4x | 1-3x faster |
| Pattern-matching-heavy code | 1-2x | Comparable |
| Mixed numeric + ADT code | 1.5-3x | 1.5-3x faster |

---

## 2. Design Philosophy

### tulam's Unique Advantages for Native Compilation

tulam has three properties that make it fundamentally different from GHC/Haskell for codegen purposes:

**1. Strict by Default**
Tulam's checked runtime semantics are strict by default. Closed RuntimeCore
therefore has no implicit thunks, lazy indirections, or blackholing. This means:
- Every function call is a simple call (no `eval`/`enter` dance like GHC's STG)
- Stack allocation is straightforward (no thunk-to-value updates)
- LLVM's optimization passes work at full effectiveness (no hidden side effects)

**2. Explicit Constructor Tags**
Every constructor carries an integer discriminant: `ConsTag Name !Int`. Pattern matching is a simple integer comparison. This gives us:
- Direct mapping to LLVM `switch` instructions
- No info-table indirection (unlike GHC)
- Known-size discriminants for branch prediction

**3. Type Dispatch Resolved at Compile Time**
Stage-R relevance erases compile-time-only binders while constructing
RuntimeCore. Semantic dispatch is resolved to direct calls or explicit typed
evidence before the first RuntimeCore verification; residual `CLMIAP` is an
artifact error. This means:
- No runtime type-class dictionary lookup for monomorphized code
- Witness tables only at genuinely polymorphic boundaries
- Full inlining of algebra methods into hot loops

### Design Principles

1. **Zero-cost abstractions for math**: `algebra Additive(a) = { function (+)(x:a, y:a) : a }` with `instance Additive(Int) = intrinsic` must compile to a single `add` instruction.

2. **Pay only for what you use**: Lazy evaluation, closures, and polymorphism have cost only when explicitly needed. Strict numeric code compiles to the same IR as C.

3. **Bottom-up optimization**: Start with the tightest possible representation (unboxed registers), widen only when forced (polymorphism, escaping values, unknown types).

4. **Closed artifacts with LTO**: The current project graph builds one closed
artifact with LLVM LTO. Typed separate-compilation artifacts remain planned.

---

## 3. Comparison with Existing Approaches

### 3.1 Evaluation Strategy Comparison

| Language | Default Eval | Strictness Info | Thunk Cost | Sharing |
|----------|-------------|-----------------|------------|---------|
| **GHC/Haskell** | Lazy (CBN + memoization) | Demand analysis (inferred) | Every value potentially a thunk | Automatic via thunk update |
| **OCaml** | Strict (CBV) | N/A (always strict) | Zero | Manual (`lazy`/`Lazy.force`) |
| **Lean 4** | Strict (CBV) | N/A (always strict) | Zero | Via RC (natural sharing) |
| **Idris 2** | Strict (CBV) + erasure | QTT quantities (0/1/omega) | Zero for erased | Explicit |
| **MLton (SML)** | Strict (CBV) | N/A (always strict) | Zero | Manual (refs) |
| **Koka** | Strict (CBV) | N/A | Zero | Perceus RC reuse |
| **tulam (proposed)** | **Strict (CBV) + explicit call-by-need** | **Demand analysis + `Lazy(a)`/`~expr`** | **Zero by default; thunk only when requested** | **Perceus RC + memoized thunks** |

### 3.2 Memory Management Comparison

| Language | GC Strategy | Pause Times | Unboxing | Allocation Rate |
|----------|------------|-------------|----------|-----------------|
| **GHC** | Generational copying | Unpredictable (ms-100ms) | Worker/wrapper | Very high (nursery) |
| **OCaml** | Generational semi-space | ~1ms minor, longer major | Uniform boxing | Moderate |
| **Lean 4** | Reference counting + reuse | Zero (deterministic) | Tagged pointers | Low (reuse) |
| **Koka** | Perceus RC + reuse | Zero (deterministic) | Some | Very low (reuse) |
| **MLton** | Copying GC | Stop-the-world | Full (after mono) | Low (after mono) |
| **Rust** | Ownership (no GC) | Zero | Full | Minimal |
| **tulam (Phase 7C baseline)** | **Verified RC + exact reuse + selective cycles** | **Bounded release/cycle slices; no whole-heap STW** | **Partial; provider-selected scalar storage** | **Reduced by borrowing/reuse; further unboxing planned** |

### 3.3 Polymorphism Compilation Comparison

| Language | Strategy | Overhead per Call | Code Size | Separate Compilation |
|----------|----------|-------------------|-----------|---------------------|
| **GHC** | Dictionary passing | 1 indirect call + dict alloc | O(1) per poly fn | Yes |
| **OCaml** | Uniform representation | 0 (boxing cost instead) | O(1) | Yes |
| **Lean 4** | Tagged pointers + boxing | Tag check per use | O(1) | Yes |
| **MLton** | Full monomorphization | 0 (direct call) | O(types x fns) | No (whole-program) |
| **Rust** | Monomorphization | 0 (direct call) | O(types x fns) | Per-crate mono |
| **Swift** | Witness tables + specialization | 0 (specialized) or 1 indirect (generic) | Moderate | Yes |
| **tulam (current + planned)** | **Typed specialization + explicit witness fallback** | **0 (known direct calls) or explicit closure/evidence dispatch** | **Artifact-dependent** | **Project graph now; typed artifacts planned** |

### 3.4 Closure Representation Comparison

| Language | Strategy | Memory per Closure | Indirect Calls | Cache Behavior |
|----------|----------|-------------------|----------------|----------------|
| **GHC** | Heap-allocated with info table | Header + free vars | Always (through info table) | Poor (pointer chasing) |
| **OCaml** | Heap-allocated flat | Header + free vars | Always (through code ptr) | Moderate |
| **MLton** | Defunctionalized + flat | Tag + free vars | Direct (switch dispatch) | Good (data locality) |
| **Lean 4** | Flat with RC header | RC header + free vars | Through function ptr | Moderate |
| **Rust** | Stack or heap (compiler decides) | Free vars only (no header) | Direct (monomorphized) | Excellent |
| **tulam (current + planned)** | **Flat closures + selective defunctionalization** | **Descriptor header + code/free vars when escaping** | **Direct when known; pointer fallback** | **Good, with further specialization planned** |

### 3.5 Pattern Matching Compilation Comparison

| Language | Strategy | Branch Cost | Dead Branch Elimination |
|----------|----------|-------------|------------------------|
| **GHC** | Decision trees via STG `case` | Tag inspect + jump | Via demand analysis |
| **OCaml** | Optimized decision trees (Maranget) | Tag inspect + jump table | Static analysis |
| **Rust** | Exhaustive match → MIR switch | Direct switch | Compile-time (exhaustive) |
| **tulam (current + planned)** | **CLMCASE → tag/layout branches; fuller decision trees planned** | **Direct comparisons/switches where selected** | **Known-constructor optimization now; points-to planned** |

### 3.6 Overall Compiler Pipeline Comparison

| Stage | GHC | OCaml | MLton | Lean 4 | tulam (current + planned) |
|-------|-----|-------|-------|--------|-----------------|
| **Source → Core** | Desugar + typecheck → Core | Parse + typecheck → Lambda | Parse + typecheck → AST | Elaboration → IR | Parse → Surface → Stage-R → runtime core |
| **Core → Core** | Simplifier (20+ passes) | Flambda/Closure | SSA opts | LCNF opts | Shared RuntimeCore verify/optimize/verify |
| **Core → Low-level** | STG → Cmm → NCG/LLVM | Closure convert → C-- | Defunc → SSA → RSSA | Compiler IR → C | Provider freeze → NativeCore ownership → LIR |
| **Low-level → Native** | NCG or LLVM backend | Emit x86/ARM | Emit x86 | cc (gcc/clang) | LLVM optimizer + codegen |
| **Key optimization** | Demand analysis | Flambda inlining | Whole-program mono | RC reuse | Typed specialization + verified reuse; unboxing planned |

---

## 4. Evaluation Strategy: Strict with Explicit Laziness

### 4.1 Theoretical Foundation

Based on Hackett & Hutton (ICFP 2019): *"Call-by-need is clairvoyant call-by-value"* — lazy evaluation produces the same results as strict evaluation with a perfect oracle that skips unused computations. This means **the better our strictness/demand analysis, the closer strict code gets to lazy code's best case**.

tulam inverts the usual default:
- **GHC**: Everything lazy by default, then analysis finds strict positions.
- **tulam**: Everything strict by default; programmers request call-by-need with
  `Lazy(a)` or `~expr`, and analysis optimizes the resulting explicit forces and
  thunks.

Demand analysis never introduces observable laziness by itself. Doing so could
change termination, effects, exception timing, and target interactions.

### 4.2 Three-Tier Evaluation

| Tier | Detection | Runtime Cost | When Used |
|------|-----------|-------------|-----------|
| **Strict (default)** | Everything not typed `Lazy` | Zero overhead | All arguments, all bindings |
| **Absent** | Demand analysis proves unused | Negative (saves work) | Unused fields, dead code |
| **Lazy (memoized)** | Explicit `Lazy(a)` / `~expr` | Thunk alloc + force check | Coinductive types, conditional expensive computation |

### 4.3 Demand Analysis (Pass 6)

Adapted from GHC's demand analysis but simplified for strict semantics. For each function parameter and let-binding, compute:

```
Demand = Absent           -- never evaluated on any path
       | Used(Usage)      -- evaluated at least once

Usage  = Once             -- evaluated exactly once (enables linear optimizations)
       | Many             -- evaluated potentially multiple times

ProductDemand = Demand per field (for tuples/constructors)
```

**Example:**

```
function f(p: {x:Int, y:Int, z:Int}) : Int =
    if p.x > 0 then p.x + p.y
    else 0;
```

Demand signature: `f :: <S(S1, S, A)>` — strict in `p`, strict-once in `x`, strict in `y`, absent in `z`.

**Optimization actions:**
- `z` field: Erase (never allocate/pass)
- `x` field: Unbox + evaluate immediately
- `y` field: Unbox, evaluate only in `then` branch (code motion)

### 4.4 Explicit Lazy Bindings

For cases where laziness genuinely helps (e.g., infinite streams, expensive-but-rarely-needed computations):

```tulam
value expensiveTable : Lazy(Array(Int)) = ~generateLargeTable(1000000);

// Compiles to:
// Thunk layout:
//   [header: tag=THUNK | evaluated:bool | rc:u16]
//   [payload: union { closure_ptr (unevaluated), value (evaluated) }]
//
// Force: if (thunk.evaluated) return thunk.value;
//        else { thunk.value = eval(thunk.closure); thunk.evaluated = true; return thunk.value; }
```

If a lazy binding is forced unconditionally and exactly once, the compiler may
suggest a strict binding or remove the thunk when that transformation preserves
effects, exception behavior, sharing, and termination.

### 4.5 Call-by-Need with Value Reuse

For `lazy` bindings, **memoization is automatic** — the thunk is updated in place after first evaluation (Lean 4 style, since RC means we can mutate when refcount is 1):

```
// First access:  evaluate closure → store result → return result
// Second access: return cached result (zero cost)
//
// If the thunk has refcount 1 (unshared):
//   In-place update (no allocation)
// If refcount > 1 (shared):
//   Allocate new evaluated node, decrement old
```

For strict code, **LLVM's own CSE (Common Subexpression Elimination)** handles value reuse within a function — no language-level mechanism needed.

---

## 5. Compilation Pipeline: RuntimeCore to LLVM

### 5.1 Full Pipeline

```
Source (.tl)
  → Lexer/Parser + Surface AST
  → Desugar + environment construction
  → Materialize computed DataCode + build semantic type descriptors
  → Execute requested derive recipes + infer evidence requirements
  → Case optimization + positivity/termination/coverage
  → Strict bidirectional type/effect checking
  → Closed typed Stage-R
  → Native artifact plan
  │   ├── Select entry/class/runtime roots
  │   ├── Reachability + typed evidence/specialization
  │   ├── Select exact native overlays/providers
  │   └── Reject unresolved Stage-R/evidence/dispatch
  → Stage-R → artifact-local runtime core
  → Shared effect lowering
  → Runtime-core verification
  → Shared runtime-core optimization
  │   └── eta, safe small-inline, constant fold, known-constructor, DCE
  → Runtime-core verification
  → Freeze provider layouts, lifetimes, operations, and memory profile
  → Native provider: runtime core → typed NativeCore
  → Escape/borrow/ownership/reuse planning and verification
  → NativeCore → LIR
  → Ownership materialization and independent LIR verification
  → LLVM IR emission
  → clang++ -O3 -flto -march=native + runtime link
  → Native executable
```

Every implemented pass above is registered in `Compiler.Stage` and production
execution goes through `runRegisteredPass`. The optimizer is a pure transform
over the closed artifact function map. Native lowering cannot read Surface or
mutable compiler environment state, fabricate missing signatures, or fall back
to hard-coded intrinsic semantics.

The following lower-level optimizations remain the intended extension sequence;
they are not part of the current acceptance claim:

```
  │
  │  ═══════════════════ PLANNED NATIVE PASSES ═══════════════════
  │
  → Pass 6: Demand Analysis
  │   ├── Compute per-parameter demands (Strict/Absent/Lazy)
  │   ├── Compute product demands (per-field for constructors)
  │   └── Annotate CLM expressions with demand info
  │
  → Pass 7: Additional Whole-Program Specialization
  │   ├── Consume typed specialization keys preserved from Stage-R
  │   ├── Generate shape/representation-specialized variants
  │   ├── Deduplicate identical specializations
  │   └── Keep generic workers only where the native ABI requires them
  │
  → Pass 8: Defunctionalization
  │   ├── Assign unique tags to each lambda/closure
  │   ├── Convert captured free vars to constructor fields
  │   ├── Generate dispatch functions (apply_tag → body)
  │   └── Keep true closures only for unresolvable HOFs
  │
  → Pass 9: Worker/Wrapper + Unboxing
  │   ├── Use demand info to split wrapper (boxed) / worker (unboxed)
  │   ├── Flatten single-constructor types (newtype elimination)
  │   ├── Unbox primitive fields in multi-field constructors
  │   └── Inline wrappers at known call sites
  │
  → Pass 10: Decision Tree Compilation
  │   ├── Convert CLMCASE chains to decision trees
  │   ├── Points-to analysis for dead branch elimination
  │   ├── Compute jump tables for dense tag ranges
  │   └── Flatten nested cases to multi-level switches
  │
  → Pass 11: LLVM IR Emission
      ├── Function definitions → LLVM function decls
      ├── Constructor allocation → LLVM struct init
      ├── Pattern match → LLVM switch/br
      ├── Intrinsics → LLVM native instructions
      ├── RC operations → LLVM call to RC runtime
      └── Module assembly → .ll / .bc output
```

### 5.2 Reflection and layout boundary

Compile-time `TypeRep`, `TypeCode`, `TypeView`, `DataShape`, `DataCode`,
derivation effects, and structural plan primitives are consumed before Stage-R
and are forbidden in RuntimeCore. Runtime `RuntimeTypeRep` arrives only as
closed canonical semantic metadata and does not expose native layout.

The native provider receives a frozen `LayoutRep LType` per reachable semantic
type/specialization. `lib/Backend/LLVM/Native.tl` selects the storage descriptor;
`ProviderPlan` validates and translates that descriptor into LIR storage. The
provider does not recover Tulam semantics from pretty-printed type names or
from the shape of an LLVM object.

### 5.3 LIR (Low-level IR)

LIR is the implemented native low-level boundary between typed NativeCore and
LLVM IR. It carries explicit value types, control flow, calls, allocation,
field access, checked/direct ownership operations, replacement barriers,
publication, and exact reuse-or-allocation. NativeCore has already selected the
semantic ownership plan; `LIROwnership` materializes physical operations and
independently verifies CFG token balance before LLVM emission.

```haskell
data LInstr
    = LAlloc Int Int
    | LReuseOrAlloc LOperand Int Int
    | LLoad LOperand Int LType
    | LLoadOwned LOperand Int
    | LReplaceField LOperand LOperand Int
    | LRetain LOperand | LRelease LOperand
    | LRetainChecked LOperand | LReleaseChecked LOperand
    | LPromoteShared LOperand
    | LCall Name [LOperand] LType
    | ...

data LBlock = LBlock
    { lblockName :: Name
    , lblockInstrs :: [(Name, LInstr)]
    , lblockTerm :: LTerminator
    }

data LFunction = LFunction
    { lfuncName :: Name
    , lfuncParams :: [(Name, LType)]
    , lfuncRetType :: LType
    , lfuncBlocks :: [LBlock]
    , lfuncExtern :: Bool
    , lfuncAttrs :: [String]
    }
```

### 5.4 Module Structure

```text
src/Backends/LLVM/
  ProviderPlan.hs      frozen declarative layout/lifetime/operation plan
  NativeArtifact.hs    checked-environment to immutable artifact adapter
  NativeCore.hs        typed ownership, placement, borrow, and reuse plan
  CLMToLIR.hs          RuntimeCore/NativeCore-guided physical lowering
  LIROwnership.hs      ownership materialization and CFG token verification
  LIR.hs               A-normal native low-level IR
  LIRToLLVM.hs         LLVM IR emission
  NativeCompile.hs     toolchain invocation, runtime/link assembly
  NativeProvider.hs    environment-free provider orchestration
```

---

## 6. Memory Representation

### 6.1 Three-Tier Value Representation

Provider freezing chooses storage from checked representation evidence. The
current native provider uses unboxed primitive/register values and descriptor-
managed heap objects; broader compound unboxing and tagged generic immediates
remain optimizations rather than accepted ABI facts.

#### Tier 1: Unboxed (Registers / Stack)

For primitive types and small known-shape values. **Zero heap allocation.**

| Type | LLVM Type | Size | Notes |
|------|-----------|------|-------|
| `Int` | `i64` | 8B | Machine integer |
| `Float64` | `double` | 8B | IEEE 754 double |
| `Float32` | `float` | 4B | IEEE 754 single |
| `Int8` | `i8` | 1B | Signed byte |
| `Int16` | `i16` | 2B | |
| `Int32` | `i32` | 4B | |
| `Int64` | `i64` | 8B | Same as Int |
| `UInt8` / `Byte` | `i8` | 1B | Unsigned byte |
| `UInt16` | `i16` | 2B | |
| `UInt32` | `i32` | 4B | |
| `UInt64` | `i64` | 8B | |
| `Char` | `i32` | 4B | Unicode code point |
| `Bool` | `i1` | 1b | Single bit |
| `Unit` | `void` | 0B | Erased entirely |

**Planned compound unboxing** (after specialization + worker/wrapper):

```
-- tulam: {x:Int, y:Float64}
-- Unboxed: two separate values (i64, double) in registers
-- No allocation, no indirection

-- tulam: Maybe(Int) after mono
-- Unboxed: {tag: i1, val: i64} — 9 bytes on stack, no heap
-- 'Nothing' = {0, undef}, 'Just(n)' = {1, n}
```

#### Tier 2: Tagged Pointer (planned)

This is a candidate uniform representation for remaining polymorphic
boundaries. The current native closure ABI transports explicit machine words
and restores values from frozen signatures; it does not claim this tagging ABI.

```
63                              2  1  0
┌──────────────────────────────┬──┬──┐
│         payload (61 bits)    │tt│ 1│  ← immediate (tag bit = 1)
└──────────────────────────────┴──┴──┘

63                              2  1  0
┌──────────────────────────────┬──┬──┐
│     heap pointer (aligned)   │  │ 0│  ← heap object (tag bit = 0)
└──────────────────────────────┴──┴──┘

Tag bits (tt) for immediates:
  00 = small integer (61-bit signed, range ±2^60)
  01 = character (Unicode code point, 21 bits used)
  10 = boolean/small enum (0=False, 1=True, or small enum tag)
  11 = reserved (future: Float32, small constructors)
```

If adopted, this would mean:
- `Int` values in range [-2^60, 2^60) → **zero heap allocation** even in polymorphic code
- `Char` → always immediate (21-bit code point fits easily)
- `Bool` → always immediate
- Small enum types (up to ~2^59 constructors) → immediate

#### Tier 3: Heap Object

For large constructors, arrays, strings, and closures:

```
┌──────────────────────────────────────────────────────┐
│ Header (8 bytes)                                     │
│  ┌─────────────────┬────────┬────────┬──────────────┐│
│  │ layout_id : u32           │ rc_state : u32        ││
│  └─────────────────┴────────┴────────┴──────────────┘│
├──────────────────────────────────────────────────────┤
│ Field 0 : 8-byte provider-selected scalar/pointer    │
│ Field 1 : 8 bytes                                    │
│ ...                                                  │
│ Field (arity-1) : 8 bytes                            │
└──────────────────────────────────────────────────────┘
```

`layout_id` selects the registered descriptor containing constructor identity,
size/alignment, flat field ownership, cycle policy, reuse class, and hooks.
`rc_state` contains the count plus local/shared/persistent and cycle-tracking
state. Lazy state belongs to a lazy-cell payload/descriptor in Phase 8 rather
than consuming generic header bits.

Specialization makes field types available to provider layout. The current
generic object uses eight-byte slots; future worker/wrapper and scalar
replacement may eliminate the object or split fields into registers.

Every object projection entering native lowering already carries its checked
zero-based semantic field index. Heap-object load/store offset is
`header_size + index * slot_size`; the parser sentinel `-1` is never a valid LIR
index and must be rejected if it survives Stage-R. Class-owned algebra evidence
and ordinary method dispatch share the same checked method body, so neither can
retain an unresolved duplicate of a field projection.

```
-- Candidate generic Pair(a, b) layout
┌────────┬──────────────────┬──────────────────┐
│ header │ field0: word     │ field1: word     │
│ 8B     │ 8B               │ 8B               │
└────────┴──────────────────┴──────────────────┘
Total: 24 bytes, fields follow their frozen lifetime/layout plan

-- Specialized Pair(Int, Float64), before broader scalar replacement
┌────────┬──────────────────┬──────────────────┐
│ header │ field0: i64      │ field1: double   │
│ 8B     │ 8B (raw int)     │ 8B (raw double)  │
└────────┴──────────────────┴──────────────────┘
Total: 24 bytes, fields are raw machine values (no tag overhead)

-- After worker/wrapper (fully unboxed):
-- No heap allocation at all — just two registers: (i64, double)
```

### 6.2 Array Representation

```
┌──────────────────────────────────────────────┐
│ layout_id : u32 │ rc_state : u32             │
├──────────────────────────────────────────────┤
│ length : i64                                 │
├──────────────────────────────────────────────┤
│ element_size : i64                           │
├──────────────────────────────────────────────┤
│ Element 0 : element_size bytes               │
│ Element 1 : element_size bytes               │
│ ...                                          │
│ Element (length-1) : element_size bytes      │
└──────────────────────────────────────────────┘
```

The current native contiguous-array ABI has a 24-byte prefix: the common compact
header, length, and selected element width. The registered layout descriptor
states whether elements are strong, checked, or immediate and drives drop,
owned-load, replacement, and cycle behavior. Capacity is not part of this ABI.

After specialization, `element_size` is selected from the frozen provider
representation:
- `Array(Int)` → 8 bytes per element, no tagging
- `Array(Bool)` → 1 byte per element (packed)
- pointer/aggregate elements → pointer-width slots

Literal allocation, mutable-array storage, and immutable index/slice/update use
this selected width. Provider freezing validates the complete relational array
schema before pruning unused operations, then retains only operations reachable
from the closed optimized artifact. A monomorphic extern never stands in for a
generic evidence head. Future bulk operations extend the same schema.

### 6.3 String Representation

The native provider represents semantic `String` as one immutable managed
allocation containing validated canonical UTF-8:

```
┌──────────┬─────────────┬───────────────┬─────────────┬──────────────────┐
│ header   │ byte length │ scalar length │ stable hash │ UTF-8 payload... │
│ 8B       │ 8B          │ 8B            │ 8B          │ bytes + NUL      │
└──────────┴─────────────┴───────────────┴─────────────┴──────────────────┘
```

The 32-byte prefix matches `RuntimeString` in `runtime/LLVM/tlm_runtime.cpp`.
The trailing NUL is an ABI convenience only: byte length remains authoritative,
so equality, ordering, hashing, printing, slicing, and concatenation preserve
embedded NUL scalars. Scalar length and normative FNV-1a hash are cached at
construction. String literals use the same runtime-compatible aggregate layout
as dynamic strings.

The physical representation implements the target-independent `Textual(String)`
and `repr String as Utf8` contracts declared by the standard library and native
provider. LLVM lowering knows only the closed provider layout and operation
vocabulary; it does not redefine scalar semantics. Portable `Utf8` conversions
erase to identity on native.

Concatenation, canonical display, ASCII mapping, and replacement precompute the
result size and allocate once. Scalar-indexed operations scan UTF-8 boundaries;
an optional future scalar-offset index may refine large random-access workloads
without changing `Textual` semantics.

Small-string tagging is not implemented. Any future SSO must be selected by the
provider representation contract and preserve checked ownership at generic
boundaries; it cannot be inferred ad hoc by LLVM lowering.

---

## 7. Closure Representation & Planned Defunctionalization

### 7.1 Defunctionalization Strategy

The current provider uses the flat closure fallback described in section 7.2
and direct calls after specialization where possible. The following Reynolds/
MLton-style defunctionalization is a planned optimization, not a second semantic
pipeline.

**Phase 1: Identify all lambda creation sites**

Each `CLMLAM` in the program is assigned a unique closure tag. Free variables become constructor fields:

```
// tulam source:
function addN(n:Int) : Int -> Int = fn(x) = x + n;
function mulN(n:Int) : Int -> Int = fn(x) = x * n;

// After defunctionalization:
// Closure constructors (reuse CLMCON tag infrastructure):
//   Closure_addN = ConsTag "Closure_addN" 1000, fields: [n:Int]
//   Closure_mulN = ConsTag "Closure_mulN" 1001, fields: [n:Int]

// Dispatch function:
function apply_IntToInt(closure, x:Int) : Int = match closure
    | Closure_addN(n) -> x + n
    | Closure_mulN(n) -> x * n;
```

**Phase 2: Replace lambda creation with constructor creation**

```
-- Before:
addN(5)  -- creates CLMLAM closure

-- After:
Closure_addN(5)  -- creates CLMCON, no lambda
```

**Phase 3: Replace indirect calls with dispatch**

```
-- Before:
f(3)  -- indirect call through closure

-- After:
apply_IntToInt(f, 3)  -- direct call to dispatch function
```

### 7.2 When Defunctionalization is NOT Applied

Some closures cannot be defunctionalized:
- **Closures crossing module boundaries** in polymorphic positions
- **Closures stored in polymorphic data structures** (e.g., `List(a -> b)`)
- **Closures received from extern/FFI**

These retain the flat closure representation:

```
┌──────────────────────────────┐
│ layout_id:u32 │ rc_state:u32 │
├──────────────────────────────┤
│ Function pointer : ptr       │
│ Captured var 0 : word        │
│ Captured var 1 : word        │
│ ...                          │
└──────────────────────────────┘
```

The implemented native fallback currently uses the generic eight-byte object
header followed by a function-pointer word and one word per capture. Closure
calls pass the closure pointer followed by one word per argument and return one
word. Lifted entries restore checked provider-selected scalar types. `Unit` is
LLVM `void` for direct calls, but a `Unit` value crossing a closure boundary is
the canonical zero word; emitting a `void` operand at such a call is invalid.
Function-valued expressions remain pointers even when an older CLM annotation
records the function codomain rather than its complete Pi type.

### 7.3 Partial Application

Partial application creates a new closure containing the already-applied arguments:

```
// tulam: map(f)  -- partial application, missing array argument
// f is Closure_addN(5)

// After defunc:
// Creates: PAP_map { func: Closure_addN(5) }
// When called with remaining arg (arr):
//   map(PAP_map.func, arr) — direct call
```

For monomorphized call sites, partial application is often eliminated entirely by inlining.

---

## 8. Memory Management

The authoritative contract is
[MemoryManagementDesign.md](MemoryManagementDesign.md). This chapter only
summarizes LLVM-specific consequences; older occurrence-counting algorithms,
recursive-drop schemes, tag-indexed field bitmaps, strict-only assumptions, and
claims of universally zero pauses are not part of the design.

The native provider freezes `LayoutRep` and `LifetimeRep`, then lowers verified
optimized RuntimeCore to typed `NativeCore`. Escape, borrow, linear ownership,
safe n-ary open, drop, uniqueness reuse, sharing, and cycle-candidate passes run
and verify there before lowering to storage-level LIR.

Counted objects use a compact eight-byte header containing a layout ID and an
RC/state word. The registered layout descriptor supplies constructor identity,
field ownership, finalization, cycle, reuse, and ABI facts. Reclamation is
iterative and budgeted through release queues; it never recursively destroys an
unbounded graph on the mutator stack. Mutable owned fields use replacement
barriers, and cycle-capable layouts participate in a budgeted selective cycle
collector.

Uniqueness and borrowing can eliminate much of the reference-count traffic and
permit shape-compatible constructor reuse. These are verified optimizations,
not assumptions derived from raw occurrence counts. Reuse never releases a
parent before demanded owned fields have been moved or retained.

The memory profile selects balanced, throughput, low-latency, or memory-tight
budgets. It affects when reclamation work runs, not observable Tulam semantics.
Local/shared/persistent states establish the object protocol required by future
explicit laziness and concurrency without imposing atomic costs on proven-local
objects.

---

## 9. Monomorphization

### 9.1 Strategy

Monomorphization specializes polymorphic functions to concrete types, eliminating all dispatch overhead. This is the **single biggest performance win** for tulam.

**tulam-specific advantage**: Stage-R preserves semantic/evidence calls as
typed nodes, so specialization consumes the checker result instead of guessing
dispatch from executable CLM. A residual `CLMIAP` is invalid at the first
RuntimeCore verification boundary.

### 9.2 Algorithm

```
Input: closed Stage-R declarations, typed evidence obligations, target plan
Output: specialized Stage-R declarations with direct or explicit evidence calls

Phase 1: Collect specialization targets
    For each typed semantic/evidence call in Stage-R:
        Determine concrete type(s) from the typed Stage-R arguments,
        constructor identities, expected result, and explicit evidence.
        If all type params known → mark for specialization

Phase 2: Generate specialized variants
    For each (function, type_args) pair:
        Clone the function body
        Substitute type parameters with concrete types
        Rename: "funcName" → "funcName$Type1$Type2"
        If the function was an instance method:
            Inline the instance body (no dispatch needed)

Phase 3: Rewrite call sites
    Replace the semantic call with a direct specialized call before RuntimeCore
    construction.

Phase 4: Deduplication
    If two specializations produce identical code (common for
    pointer-sized types), merge them under a shared name.

Phase 5: Dead code elimination
    Remove unspecialized originals if no polymorphic callers remain.
    Keep originals that are:
      a. Exported from the module
      b. Used in existential/polymorphic contexts
      c. Stored in data structures as function values
```

### 9.3 Example

```
// tulam: algebra Eq(a) with instance Eq(Int) = intrinsic;
// function allEq(xs:List(a)) : Bool = match
//     | Nil -> True
//     | Cons(h, Cons(h2, t)) -> (h == h2) && allEq(Cons(h2, t))
//     | Cons(h, Nil) -> True;

// Call site: allEq(Cons(1, Cons(2, Cons(3, Nil))))

// After monomorphization:
function allEq$Int(xs:List(Int)) : Bool = match
    | Nil -> True
    | Cons(h, Cons(h2, t)) -> int_eq(h, h2) && allEq$Int(Cons(h2, t))
    //                        ^^^^^^^^^^^^^^ direct intrinsic call!
    | Cons(h, Nil) -> True;

// The Stage-R evidence call for (==) becomes a direct RuntimeCore call to
// int_eq — zero dispatch overhead.
```

### 9.4 Explicit Witness Tables for Retained Polymorphism

For genuinely polymorphic code (library exports, existentials), use Swift-style witness tables:

```
// Witness table struct:
struct Eq_witness {
    bool (*eq)(tagged_ptr, tagged_ptr);
    bool (*neq)(tagged_ptr, tagged_ptr);
};

// Concrete witness:
static Eq_witness Eq_Int = { .eq = int_eq_boxed, .neq = int_neq_boxed };

// Polymorphic function receives witness table as hidden first parameter:
bool allEq_poly(Eq_witness* w, tagged_ptr xs) {
    // ... w->eq(h, h2) ...
}

// At monomorphized call sites, the witness table is eliminated:
allEq(Cons(1, Cons(2, Nil)))
  → allEq$Int(Cons(1, Cons(2, Nil)))  // no witness table, direct call
```

### 9.5 Monomorphization vs Code Size

| Strategy | Call Overhead | Code Size | Compile Time |
|----------|-------------|-----------|-------------|
| Full monomorphization (MLton) | Zero | O(types x functions) | Slow (whole-program) |
| Dictionary passing (GHC) | 1 indirect call per method | O(1) per function | Fast |
| Witness tables (Swift) | 0-1 indirect calls | Moderate | Moderate |
| **tulam (mono + witness fallback)** | **Zero (known) / 1 (generic)** | **Moderate (dedup)** | **Moderate** |

Deduplication keeps code size manageable: specializations that produce identical machine code (common for pointer-sized types like `List(a)` instantiated at `List(Int)` vs `List(String)`) share a single implementation.

---

## 10. Unboxing & Worker/Wrapper

### 10.1 Worker/Wrapper Transformation

Based on Gill & Hutton (JFP 2009). Split functions into:
- **Wrapper**: public interface, handles boxing/unboxing at polymorphic boundaries
- **Worker**: internal, operates entirely on unboxed values

```
// tulam:
function dot(a:{x:Float64, y:Float64}, b:{x:Float64, y:Float64}) : Float64 =
    a.x * b.x + a.y * b.y;

// After worker/wrapper:

// Worker (what actually executes — pure registers, zero allocation):
define double @dot_worker(double %ax, double %ay, double %bx, double %by) {
    %t1 = fmul double %ax, %bx
    %t2 = fmul double %ay, %by
    %r  = fadd double %t1, %t2
    ret double %r
}

// Wrapper (only at polymorphic boundaries — inlined and eliminated when possible):
define %tagged @dot(%tagged %a, %tagged %b) {
    %ax = call double @unbox_float(%a, 0)
    %ay = call double @unbox_float(%a, 1)
    %bx = call double @unbox_float(%b, 0)
    %by = call double @unbox_float(%b, 1)
    %r  = call double @dot_worker(%ax, %ay, %bx, %by)
    ret %tagged (call %tagged @box_float(%r))
}
```

At monomorphized call sites:
```
// tulam: dot({1.0, 2.0}, {3.0, 4.0})
// Compiles to (after inlining wrapper + constructor cancellation):
call double @dot_worker(1.0, 2.0, 3.0, 4.0)
// Zero heap allocation. Same code as C.
```

### 10.2 Unboxing Rules

| Type Pattern | Unboxing | Representation |
|-------------|----------|----------------|
| Primitive type (`Int`, `Float64`, etc.) | Always unbox | Machine register |
| Single-constructor, single-field (`type Wrapper = val:Int`) | Newtype elimination | Same as inner type |
| Single-constructor, multi-field (`type Point = x:Float64 * y:Float64`) | Flatten to N registers | N machine values |
| Multi-constructor, all-primitive fields (`Maybe(Int)`) | Tag + fields in registers | `{i1, i64}` or `{i32, i64}` |
| Multi-constructor, mixed fields (`Either(Int, String)`) | Tag on stack, fields boxed | `{i32, tagged}` |
| Recursive type (`List(a)`) | Cannot fully unbox | Heap-allocated |
| Array | Header + contiguous elements | Heap-allocated |

### 10.3 Absent Field Elimination

From demand analysis: fields that are never accessed are erased entirely.

```
// tulam:
function getX(p:{x:Int, y:Int, z:Int}) : Int = p.x;

// Demand: p -> <S(S, A, A)> — only x is used
// After worker/wrapper:
define i64 @getX_worker(i64 %x) {
    ret i64 %x
}
// The tuple construction + y/z fields are completely eliminated
```

---

## 11. Pattern Matching Compilation

### 11.1 From CLMCASE to Decision Trees

tulam's CLM pattern matching:
```haskell
CLMLamCases [vars] [
    CLMCASE [CLMCheckTag (ConsTag "Nil" 0) scrutinee] body1,
    CLMCASE [CLMCheckTag (ConsTag "Cons" 1) scrutinee] body2
]
```

Compiles to an optimized decision tree:

```
// Step 1: Extract tag from scrutinee
%tag = call i16 @tlm_get_tag(ptr %scrutinee)  // descriptor semantic tag

// Step 2: Switch on tag
switch i32 %tag, label %unreachable [
    i32 0, label %case_Nil     ; Nil
    i32 1, label %case_Cons    ; Cons
]

case_Nil:
    ... body1 ...
    br label %merge

case_Cons:
    %h = getelementptr ptr, ptr %scrutinee, i64 1  ; field 0
    %t = getelementptr ptr, ptr %scrutinee, i64 2  ; field 1
    ... body2 using %h, %t ...
    br label %merge
```

### 11.2 Nested Pattern Compilation

For nested patterns, compile to a multi-level decision tree (Maranget, JFP 2008):

```
// tulam:
match xs
    | Cons(0, t) -> ...       // literal check nested in constructor
    | Cons(h, Nil) -> ...     // constructor check nested in constructor
    | Cons(h, t) -> ...       // catch-all
    | Nil -> ...

// Decision tree:
switch xs.tag:
    case 0 (Nil): → body4
    case 1 (Cons):
        %h = xs.field[0]
        %t = xs.field[1]
        if %h == 0:           // literal check
            → body1
        else:
            switch %t.tag:
                case 0 (Nil): → body2
                default:      → body3
```

### 11.3 Points-to Analysis for Branch Elimination

Using GRIN-style heap points-to analysis (Boquist 1999):

```
// If analysis proves: xs always points to Cons(_, _) at this call site
// Then: Nil branch is dead → emit only Cons case (no switch needed)

// Before:
switch xs.tag [Nil → ..., Cons → ...]

// After points-to:
// xs is always Cons → direct field access, no branch
%h = load ptr, ptr (xs + 8)
%t = load ptr, ptr (xs + 16)
... Cons body ...
```

### 11.4 Jump Table Optimization

For types with many constructors (e.g., large enums), use LLVM's switch instruction which compiles to a jump table:

```
// tulam: type Color = Red + Green + Blue + Yellow + Cyan + Magenta + White + Black;
// 8 constructors → dense range [0, 7] → jump table

switch i32 %tag, label %unreachable [
    i32 0, label %red
    i32 1, label %green
    i32 2, label %blue
    i32 3, label %yellow
    i32 4, label %cyan
    i32 5, label %magenta
    i32 6, label %white
    i32 7, label %black
]
// LLVM compiles this to a single indexed branch — O(1) dispatch
```

---

## 12. Algebra/Structure Dispatch Compilation

### 12.1 Three Compilation Strategies

Stage-R semantic calls are resolved before RuntimeCore construction:

| Type Knowledge | Strategy | Runtime Cost |
|---------------|----------|-------------|
| **Fully known** (after monomorphization) | Direct RuntimeCore call to instance method | Zero |
| **Partially known** (one of N possible types) | Explicit Stage-R evidence selects a generated switch | O(1) switch |
| **Unknown** (polymorphic boundary) | Explicit witness-table call | 1 indirect call |

### 12.2 Fully Monomorphized (Most Common Case)

```
// tulam: x + y  where x, y : Int
// Stage-R: typed semantic call "+" with Int evidence
// RuntimeCore after monomorphization:
// CLMAPP (CLMID "+$Int") [CLMID "x", CLMID "y"]

// LLVM IR:
%result = add i64 %x, %y    // Single machine instruction!
```

### 12.3 Switch Dispatch (Known Set of Types)

```
// tulam: show(x)  where x : Int | Float64 (from branch analysis)

// LLVM IR:
%tag = call i32 @infer_type_tag(%x)
switch i32 %tag, label %error [
    i32 0, label %show_int
    i32 1, label %show_float
]
show_int:
    %r1 = call %string @show$Int(%x)
    br label %merge
show_float:
    %r2 = call %string @show$Float64(%x)
    br label %merge
```

### 12.4 Witness Table Dispatch (Polymorphic)

```
// tulam: function printAll [a:Type] (xs:List(a)) : Unit  -- requires Show(a)
// Compiled with hidden witness table parameter:

// Witness table type:
%Show_witness = type { ptr }  ; { show: (tagged) -> string }

// Function signature:
define void @printAll(%Show_witness* %w, %tagged %xs) {
    ...
    %shown = call %string %w.show(%elem)  ; indirect call through witness
    ...
}

// At known call site: printAll(intList)
// → printAll(&Show_Int_witness, intList)   ; concrete witness, could inline
```

---

## 13. Class System Compilation

### 13.1 Object Layout

tulam classes compile to tagged constructors with method dispatch via vtable:

```
// tulam:
// class Animal(name:String) = {
//     function speak(self) : String = "...";
// };
// class Dog(breed:String) extends Animal = {
//     override function speak(self) : String = "Woof!";
// };

// Object layout (parent-first):
// Dog instance: CLMCON (ConsTag "Dog" tag) [name_string, breed_string]
//
// LLVM struct:
%Dog = type {
    i32,       ; constructor tag
    %String*,  ; field 0: name (inherited from Animal)
    %String*   ; field 1: breed (own field)
}
```

### 13.2 Method Dispatch

Method dispatch uses `ClassMeta.cmMethods` — a pre-merged HashMap of all methods including inherited ones:

```
// CLMMCALL obj "speak" []

// After compilation:
// 1. Extract class tag from object header
// 2. Index into class dispatch table
// 3. Call method

%tag = extractvalue %obj, 0
%method = getelementptr %dispatch_table, %tag, %speak_idx
call %String (%method)(%obj)
```

For `sealed` classes, the set of subclasses is known → dispatch compiles to a switch:

```
// sealed class Shape = { area(self):Float64 }
// class Circle extends Shape ...
// class Rect extends Shape ...

switch %tag [
    Circle_tag → call @Circle_area(%obj)
    Rect_tag   → call @Rect_area(%obj)
]
// Closed set → no default case needed (exhaustive)
```

### 13.3 `abstract` and `final` Optimizations

- `abstract` classes: constructor calls are compile-time errors (no CLMNEW)
- `final` methods: always direct call (no dispatch needed)
- `static` methods: plain function call (no `self` parameter)

---

## 14. Effect Handler Compilation

### 14.1 Current CLM Representation

```haskell
CLMHANDLE body effectName [(letName, letExpr)] [(opName, implementation)]
```

### 14.2 Compilation Strategy

Based on Xie et al. (2020) — *"Effect Handlers, Evidently"*:

**Option A: CPS Transformation** (simpler, moderate performance)
- Transform effect operations into continuation-passing style
- Handler becomes a function that receives the continuation
- Good for: simple effects (State, Reader, Exception)

**Option B: Segmented Stacks** (more complex, better performance)
- Each handler gets a stack segment
- Effect operation saves current continuation on the segment
- Resume restores the continuation
- Good for: coroutine-like effects, async/await

**Recommended for Phase A**: CPS transformation (simpler to implement, sufficient for initial backend). Migrate to segmented stacks if benchmarks show it matters.

```
// tulam:
// handle { putStrLn("hello"); readLine() }
//   with ConsoleHandler { putStrLn(s) = ...; readLine() = ... }

// After CPS:
ConsoleHandler_putStrLn("hello", fn() =
    ConsoleHandler_readLine(fn(line) =
        line))

// LLVM: standard function calls with continuation closures
```

### 14.3 Region-Based Local State (ST Monad Equivalent)

tulam's effect system provides a natural encoding of Haskell's `ST` monad — scoped
mutable state that is guaranteed pure from the outside. Rather than a special monad,
tulam uses a **Region effect** with a phantom type parameter to prevent refs from escaping.

```
// Region effect — phantom-tagged to prevent escape
effect Region(r:Type) {
    newRef(init:a) : Ref(r, a);
    read(ref:Ref(r, a)) : a;
    write(ref:Ref(r, a), val:a) : Unit;
    newArray(size:Int, init:a) : MutArray(r, a);
    arrayRead(arr:MutArray(r, a), idx:Int) : a;
    arrayWrite(arr:MutArray(r, a), idx:Int, val:a) : Unit;
}

// runRegion : (forall r. Region(r) => a) -> a
// The rank-2 forall r prevents refs from escaping the body.
function runRegion(body: forall r. () -> a requires Region(r)) : a = ...;
```

**Usage example (Bounce-style):**
```
function bounceBall(balls:MutArray(r, Int), idx:Int) : Int requires Region(r) =
    let {
        x = arrayRead(balls, idx * 4);
        y = arrayRead(balls, idx * 4 + 1);
        // ... pure computation, no heap-allocated Ref needed ...
    } in bounced;

function benchBounce() : Int =
    runRegion(fn() =
        let { balls = newArray(400, 0); seed = newRef(74755) } in
        // ... all refs are stack-local inside the region
        simulate(balls, 0, 50, 100)
    );
```

**Native backend compilation of `runRegion`:**

| Operation | Compilation |
|-----------|------------|
| `runRegion(body)` | Inline body; all region ops become direct memory ops |
| `newRef(init)` | `alloca` + store initial value (stack allocation) |
| `read(ref)` | Single `load` instruction |
| `write(ref, val)` | Single `store` instruction |
| `newArray(n, init)` | `alloca` for small arrays, arena bump for large |
| `arrayRead(arr, i)` | `getelementptr` + `load` |
| `arrayWrite(arr, i, v)` | `getelementptr` + `store` |

The key optimization: the compiler recognizes `Region` handlers as *static* — no
dynamic dispatch, no CPS. The handler is fully inlined and all effect operations
become direct LLVM instructions. This gives performance equivalent to C local
variables and Haskell's `ST` monad (which GHC compiles to the same thing).

**Escape prevention:** The phantom type `r` is existentially bound by `runRegion`.
A `Ref(r, Int)` cannot appear in the return type of the body because `r` is not
in scope outside. The type checker rejects programs that try to return a ref:

```
// Type error: r escapes its scope
let leaked = runRegion(fn() = newRef(42));  // ERROR
```

**Interaction with Perceus RC:** Region-local refs are stack-allocated and never
reference-counted. The region's lifetime is lexically scoped — everything is freed
when the stack frame pops. This is the fastest path: zero RC overhead, zero GC,
zero heap allocation.

---

## 15. SIMD & Numeric Fast Paths

### 15.1 SIMD Type Mapping

tulam's `Vec2`/`Vec4`/`Vec8`/`Vec16` types map directly to LLVM vector types:

| tulam Type | LLVM Type | Hardware |
|-----------|-----------|----------|
| `Vec2(Float64)` | `<2 x double>` | SSE2 (128-bit) |
| `Vec4(Float32)` | `<4 x float>` | SSE (128-bit) |
| `Vec4(Float64)` | `<4 x double>` | AVX2 (256-bit) |
| `Vec8(Float32)` | `<8 x float>` | AVX2 (256-bit) |
| `Vec16(Float32)` | `<16 x float>` | AVX-512 (512-bit) |

### 15.2 Lane Algebra Compilation

```
// tulam: instance Lane(Vec4) = intrinsic;
// splat(1.0) : Vec4(Float64)

// LLVM IR:
%v = insertelement <4 x double> undef, double 1.0, i32 0
%v2 = shufflevector <4 x double> %v, <4 x double> undef,
                    <4 x i32> zeroinitializer
// → <1.0, 1.0, 1.0, 1.0>
```

### 15.3 Auto-Vectorization Hints

For loops over `Array(Float64)`, emit LLVM metadata to enable auto-vectorization:

```llvm
; Loop over array with vectorization hint
loop:
    %i = phi i64 [0, %entry], [%i.next, %loop]
    %elem = load double, ptr %arr_ptr
    %result = fmul double %elem, %scalar
    store double %result, ptr %out_ptr
    %i.next = add i64 %i, 1
    %cond = icmp slt i64 %i.next, %len
    br i1 %cond, label %loop, label %exit, !llvm.loop !1

!1 = !{!1, !2}
!2 = !{!"llvm.loop.vectorize.enable", i1 true}
```

### 15.4 Math Intrinsic Mapping

| tulam (via algebras) | LLVM Intrinsic |
|---------------------|---------------|
| `sqrt(x:Float64)` | `@llvm.sqrt.f64` |
| `sin(x:Float64)` | `@llvm.sin.f64` |
| `cos(x:Float64)` | `@llvm.cos.f64` |
| `exp(x:Float64)` | `@llvm.exp.f64` |
| `log(x:Float64)` | `@llvm.log.f64` |
| `pow(x:Float64, y:Float64)` | `@llvm.pow.f64` |
| `abs(x:Float64)` | `@llvm.fabs.f64` |
| `abs(x:Int)` | Select on sign bit |
| `x + y` (Int) | `add i64` |
| `x * y` (Float64) | `fmul double` |
| `x .&. y` (Int) | `and i64` |
| `shiftL(x, n)` (Int) | `shl i64` |

After monomorphization, these are emitted as **single LLVM instructions** — zero dispatch overhead.

---

## 16. CLM IR Reference for Codegen

### 16.1 Complete CLM Node Types

```haskell
data CLMExpr
    = CLMEMPTY                                    -- erased (unit/type-level)
    | CLMERR String SourceInfo                    -- runtime error with location
    | CLMID Name                                  -- variable reference
    | CLMLAM CLMLam                               -- lambda abstraction
    | CLMBIND Name CLMExpr                        -- local binding
    | CLMAPP CLMExpr [CLMExpr]                    -- direct application (no dispatch)
    | CLMPAP CLMExpr [CLMExpr]                    -- partial application
    | CLMCON ConsTag [CLMExpr]                    -- constructor (tag + fields)
    | CLMIAP CLMExpr [CLMExpr]                    -- implicit-param dispatch
    | CLMFieldAccess (Name, Int) CLMExpr          -- field access (name, index)
    | CLMCASE [CLMPatternCheck] CLMExpr           -- pattern guard → body
    | CLMPROG [CLMExpr]                           -- sequential composition
    | CLMTYPED CLMExpr CLMExpr                    -- type-annotated expression
    | CLMPRIMCALL                                 -- intrinsic body marker
    | CLMLIT Literal                              -- literal value
    | CLMU Level                                  -- universe level
    | CLMARRAY [CLMExpr]                          -- immutable array
    | CLMREF Int                                  -- mutable reference handle
    | CLMMUTARRAY Int                             -- mutable array handle
    | CLMMCALL CLMExpr Name [CLMExpr]             -- method call (obj.method(args))
    | CLMSCALL CLMExpr Name [CLMExpr]             -- super method call
    | CLMNEW Name [CLMExpr]                       -- class construction
    | CLMHANDLE CLMExpr Name [(Name,CLMExpr)] [(Name,CLMExpr)]
                                                  -- effect handler
```

### 16.2 CLM → LIR Mapping

| CLM Node | LIR Lowering | Notes |
|----------|-------------|-------|
| `CLMEMPTY` | Erase (void/undef) | Type-level computation result |
| `CLMERR msg si` | `LIRError msg` | Runtime error with source location |
| `CLMID name` | `LIRVar name type` | Variable lookup (type from analysis) |
| `CLMLAM (CLMLam vars body)` | Closure allocation or defunc constructor | Depends on escape analysis |
| `CLMBIND name val` | `LIRLet name val body` | Local binding |
| `CLMAPP func args` | `LIRCall funcName args retType` | Direct call (function known) |
| `CLMPAP func args` | Closure with partial args | Or inline if arity known |
| `CLMCON tag fields` | `LIRAlloc structType fields` or unboxed | Tier 1/2/3 based on type |
| `CLMIAP func args` | Rejected | RuntimeCore verification forbids residual semantic dispatch |
| `CLMFieldAccess (_, idx) expr` | `LIRLoad expr idx fieldType` | Direct offset load |
| `CLMCASE checks body` | `LIRSwitch` or `LIRBranch` | Decision tree |
| `CLMPROG exprs` | `LIRSeq exprs` | Sequential evaluation |
| `CLMTYPED inner hint` | Same as inner (hint used during mono) | Type hint consumed by Pass 7 |
| `CLMPRIMCALL` | Rejected | Intrinsics are resolved while constructing RuntimeCore |
| `CLMLIT (LInt n)` | `LIRLit (LIRLitInt n)` | Immediate value |
| `CLMLIT (LFloat f)` | `LIRLit (LIRLitFloat f)` | Immediate value |
| `CLMLIT (LString s)` | Global string constant | Statically allocated |
| `CLMU level` | Erase | Type-level only |
| `CLMARRAY elems` | Array allocation + initialization | Heap object |
| `CLMREF _` | Rejected | Opaque process-local handle; never valid in an artifact |
| `CLMMUTARRAY _` | Rejected | Opaque process-local handle; never valid in an artifact |
| `CLMMCALL obj meth args` | Vtable dispatch or switch | Based on sealed/final |
| `CLMSCALL obj meth args` | Direct call to parent method | Always known |
| `CLMNEW cls args` | Allocation + field init | Tier 2/3 |
| `CLMHANDLE body eff lets ops` | CPS or segmented stack | Phase-dependent |

### 16.3 Literal Types

```haskell
data Literal
    = LInt !Int          -- → i64
    | LFloat !Double     -- → double
    | LChar !Char        -- → i32 (Unicode code point)
    | LString !String    -- → global constant string
    | LInt8 !Int8        -- → i8
    | LInt16 !Int16      -- → i16
    | LInt32 !Int32      -- → i32
    | LInt64 !Int64      -- → i64
    | LWord8 !Word8      -- → i8
    | LWord16 !Word16    -- → i16
    | LWord32 !Word32    -- → i32
    | LWord64 !Word64    -- → i64
    | LFloat32 !Float    -- → float
    | LList [Expr]       -- → array/list construction
    | LVec [Expr]        -- → LLVM vector
    | LNTuple [...]      -- → struct/tuple
```

---

## 17. LLVM IR Mapping

### 17.1 Runtime Types

```llvm
; Common compact managed header
%tlm_header = type { i32, i32 } ; layout_id, rc_state

; Fixed-field object; the descriptor owns field actions and semantic tag
%tlm_object = type { %tlm_header, [0 x i64] }

; Variable-width homogeneous array
%tlm_array = type {
    %tlm_header,
    i64,             ; length
    i64,             ; element width
    [0 x i8]         ; contiguous payload
}
```

### 17.2 Runtime Functions

```llvm
; Representative current memory ABI
declare ptr @tlm_alloc(i32 %layout_id, i32 %num_fields)
declare ptr @tlm_reuse_or_alloc_known(ptr %candidate,
                                      i32 %layout_id, i32 %num_fields)
declare void @tlm_rc_inc_known(ptr %obj)
declare void @tlm_rc_dec_known(ptr %obj)
declare void @tlm_rc_promote_shared(ptr %obj)
declare i64 @tlm_get_owned_field(ptr %obj, i32 %index)
declare void @tlm_replace_field(ptr %obj, i32 %index, i64 %value)
declare i16 @tlm_get_tag(ptr %obj)

; String operations
declare ptr @__string_concat(ptr %a, ptr %b)
declare i64 @__string_length(ptr %s)
declare i64 @__string_utf8_byte_length(ptr %s)
declare i64 @__string_hash(ptr %s)
; ... etc (compiled from Textual and Utf8 provider associations)

; Array operations
declare ptr @tlm_mutarray_alloc(i32 %layout_id, i64 %len,
                                i64 %initial, i64 %element_width)
declare ptr @tlm_array_get_owned_known(ptr %arr, i64 %idx)
declare void @tlm_array_replace_take_known(ptr %arr, i64 %idx, i64 %value)
declare ptr @tlm_array_slice(ptr %arr, i64 %start, i64 %end)
; ... etc

; Error handling
declare void @tlm_error(ptr %msg) noreturn  ; runtime error
declare void @tlm_unreachable() noreturn    ; impossible branch
```

### 17.3 Example: Complete Function Compilation

```
// tulam source:
function fibonacci(n:Int) : Int = match
    | 0 -> 0
    | 1 -> 1
    | n -> fibonacci(n - 1) + fibonacci(n - 2);
```

```llvm
; After monomorphization + unboxing (no boxing at all):
define i64 @fibonacci(i64 %n) {
entry:
    switch i64 %n, label %default [
        i64 0, label %case_0
        i64 1, label %case_1
    ]

case_0:
    ret i64 0

case_1:
    ret i64 1

default:
    %n1 = sub i64 %n, 1
    %n2 = sub i64 %n, 2
    %fib1 = call i64 @fibonacci(i64 %n1)
    %fib2 = call i64 @fibonacci(i64 %n2)
    %result = add i64 %fib1, %fib2
    ret i64 %result
}
; This is identical to what a C compiler would produce!
```

### 17.4 Target Example: Data Structure with Physical `OpenOwned`

```
// tulam:
function map(f: a -> b, xs:List(a)) : List(b) = match
    | f, Nil -> Nil
    | f, Cons(h, t) -> Cons(f(h), map(f, t));

// Call: map(fn(x) = x + 1, myList)  -- monomorphized to Int
```

```text
case Cons(h, t):
    (h, t, reuseToken) = OpenOwned(xs)
    hNew = h + 1
    tNew = map$Int$AddOne(t)
    result = reuse_or_alloc(reuseToken, ConsLayout, 2)
    initialize(result, 0, hNew)
    initialize(result, 1, tNew)
    return result
```

Phase 7D realizes this shape for proved local, nonescaping aggregates whose
strong field has one opening: the LIR ownership planner selects a consuming
field operation, the runtime moves the edge when the object is unique, and the
conservative shared fallback retains it. Same-block scalar replacement removes
the allocation entirely where the aggregate does not escape. Phase 7F also
reuses independently owned pointer phis and scalar-replaces fully initialized
immediate aggregates across strictly proved branch joins and linear lowering
trampolines. Borrowed aliases, managed fields, escaping values, arbitrary
inter-block opening, and general lifetime-region placement remain tracked in
`ImplementationPlan.md`; zero-allocation traversal is claimed only where the
verified transformation actually fires.

---

## 18. Historical Backend Milestones

These tables preserve the original LLVM work-package decomposition. They are
not current status or architecture: completion and cross-project order are
defined in `../ImplementationPlan.md`, and the canonical pipeline plus memory
design supersede old module names and interim runtime choices below.

### Phase A: Basic LLVM IR Emission (Foundation)

**Goal**: Compile a verified RuntimeCore subset to working LLVM IR with a simple runtime.

| Task | Description | Complexity |
|------|-------------|-----------|
| A.1 | Create `src/LIR.hs` with LIR types | Low |
| A.2 | Create `src/LIRToLLVM.hs` — emit LLVM IR text from LIR | Medium |
| A.3 | Create `src/LLVMRuntime.hs` — minimal runtime (alloc, error) | Medium |
| A.4 | Create `src/Backends/LLVM/CLMToLIR.hs` — verified RuntimeCore→LIR lowering (boxed, no native-only optimizations) | High |
| A.5 | Compile & link with LLVM toolchain (`llc` + `clang`) | Medium |
| A.6 | Test: fibonacci, factorial, basic pattern matching | Low |

**Supported in Phase A**: `CLMLIT`, `CLMAPP`, `CLMCON`, `CLMCASE`, `CLMLAM` (simple), `CLMFieldAccess`, `CLMPROG`, `CLMERR`.

**Not supported in Phase A**: residual `CLMIAP` or `CLMHANDLE` (rejected at
RuntimeCore verification), `CLMTYPED`, classes.

**Historical Phase A proposal**: use Boehm GC as a stopgap. The current native
provider does not use that design; it uses the verified Phase 7C runtime in
`MemoryManagementDesign.md`.

### Phase B: Decision Trees + Intrinsics

**Goal**: Efficient pattern matching and native math operations.

| Task | Description | Complexity |
|------|-------------|-----------|
| B.1 | Create `src/DecisionTree.hs` — compile CLMCASE to optimized switches | Medium |
| B.2 | Map arithmetic intrinsics to LLVM instructions | Medium |
| B.3 | Map comparison intrinsics to LLVM icmp/fcmp | Low |
| B.4 | Map bitwise intrinsics to LLVM and/or/xor/shl/shr | Low |
| B.5 | Map floating-point intrinsics to LLVM math intrinsics | Low |
| B.6 | Benchmark: numeric code should be within 2x of C | — |

### Phase C: Stage-R specialization and RuntimeCore closure

**Goal**: Resolve semantic/evidence calls in typed Stage-R and construct closed
RuntimeCore without residual dispatch.

| Task | Description | Complexity |
|------|-------------|-----------|
| C.1 | Collect typed Stage-R semantic/evidence call sites | High |
| C.2 | Generate specialized Stage-R function clones | High |
| C.3 | Replace resolved semantic calls with direct calls before RuntimeCore | Medium |
| C.4 | Deduplicate identical specializations | Medium |
| C.5 | Generate explicit witness calls for remaining polymorphic code | High |
| C.6 | Benchmark: algebra method calls should be zero-overhead | — |

### Phase D: Worker/Wrapper + Unboxing

**Goal**: Eliminate boxing for numeric code.

| Task | Description | Complexity |
|------|-------------|-----------|
| D.1 | Create `src/DemandAnalysis.hs` — per-parameter demand computation | High |
| D.2 | Create `src/WorkerWrapper.hs` — split boxed/unboxed function variants | High |
| D.3 | Newtype elimination (single-constructor, single-field) | Medium |
| D.4 | Product demand: flatten multi-field constructors to registers | Medium |
| D.5 | Absent field elimination | Medium |
| D.6 | Benchmark: `dot({x,y}, {x,y})` should be identical to C | — |

### Phase E: Perceus Reference Counting (superseded decomposition)

**Historical goal**: replace the proposed stopgap with precise, reuse-enabled
RC. The implemented architecture uses `NativeCore`, `LIROwnership`, frozen
lifetime/layout descriptors, bounded queues, and `runtime/LLVM`; the task names
in this table are retained only for design history.

| Task | Description | Complexity |
|------|-------------|-----------|
| E.1 | Create `src/PerceusRC.hs` — liveness analysis + dup/drop insertion | High |
| E.2 | Implement reuse analysis (same-shape detection) | High |
| E.3 | Implement borrowing optimization | Medium |
| E.4 | Implement drop specialization (recursive field dropping) | Medium |
| E.5 | Create runtime RC functions (`tlm_dup`, `tlm_drop`, `tlm_reset`, `tlm_reuse`) | Medium |
| E.6 | Remove Boehm GC dependency | Low |
| E.7 | Benchmark: `map f xs` with sole consumer should do zero allocs | — |

### Phase F: Defunctionalization

**Goal**: Eliminate indirect function calls for known closures.

| Task | Description | Complexity |
|------|-------------|-----------|
| F.1 | Create `src/Defunctionalize.hs` — lambda-to-constructor conversion | High |
| F.2 | Generate dispatch functions | Medium |
| F.3 | Partial application compilation | Medium |
| F.4 | Flat closure fallback for unresolvable HOFs | Medium |
| F.5 | Benchmark: HOF-heavy code should use direct calls | — |

### Phase G: Advanced Optimizations

**Goal**: Demand-driven laziness, points-to analysis, LTO.

| Task | Description | Complexity |
|------|-------------|-----------|
| G.1 | Selective laziness (thunk allocation for `lazy` bindings) | Medium |
| G.2 | GRIN-style points-to analysis for dead branch elimination | High |
| G.3 | LLVM LTO integration for release builds | Medium |
| G.4 | Escape analysis for stack-allocated closures | High |
| G.5 | Tail call optimization (LLVM `musttail`) | Medium |

### Phase H: SIMD + Platform

**Goal**: Activate SIMD types and platform-specific optimizations.

| Task | Description | Complexity |
|------|-------------|-----------|
| H.1 | Map Vec2/4/8/16 to LLVM vector types | Medium |
| H.2 | Compile Lane algebra methods to LLVM vector ops | Medium |
| H.3 | Auto-vectorization hints for array loops | Medium |
| H.4 | Platform-specific calling convention tuning | Medium |
| H.5 | AArch64 / x86-64 specific optimizations | Medium |

---

## 19. Research References

### Core References

1. **Perceus RC**: Reinking, Xie, de Moura, Leijen — *"Perceus: Garbage-Free Reference Counting with Reuse"* (ICFP 2021). Foundation for memory management.

2. **Demand Analysis**: Sergey, Peyton Jones, et al. — *"Demand Analysis with Strictness and Absence"* (JFP 2017). Adapted for strict language (absence + product demands).

3. **Worker/Wrapper**: Gill & Hutton — *"The Worker/Wrapper Transformation"* (JFP 2009). Foundation for unboxing.

4. **Defunctionalization**: Reynolds (1972); Danvy & Nielsen — *"Defunctionalization at Work"* (BRICS 2001). Closure elimination.

5. **Decision Trees**: Maranget — *"Compiling Pattern Matching to Good Decision Trees"* (JFP 2008). Optimal pattern match compilation.

6. **GRIN**: Boquist — *"Code Optimisation Techniques for Lazy Functional Languages"* (PhD thesis, 1999); Hruska et al. revival (2018-2023). Points-to analysis.

### Evaluation Strategy

7. **Clairvoyant CBV**: Hackett & Hutton — *"Call-by-Need is Clairvoyant Call-by-Value"* (ICFP 2019). Theoretical foundation for strict-with-selective-lazy.

8. **Optimistic Evaluation**: Ennals & Peyton Jones — *"Optimistic Evaluation: An Adaptive Evaluation Strategy for Non-Strict Programs"* (ICFP 2003). Speculative strict evaluation.

### Compilation Techniques

9. **Lean 4 RC**: Ullrich & de Moura — *"Counting Immutable Beans: Reference Counting Optimized for Purely Functional Programming"* (ITP 2020). RC for functional languages.

10. **Lean 4 Reuse**: Lorenzen, Leijen, et al. — *"Reference Counting with Frame-Limited Reuse"* (MSR 2023). Advanced reuse analysis.

11. **Levity Polymorphism**: Eisenberg & Peyton Jones — *"Levity Polymorphism"* (PLDI 2017). Runtime representation tracking.

12. **QTT**: Brady — *"Idris 2: Quantitative Type Theory in Practice"* (ECOOP 2021). Erasure via quantities.

13. **Calling Conventions**: Downen et al. — *"Kinds Are Calling Conventions"* (ICFP 2020). Type-directed calling convention selection.

### Packed Representations & Advanced

14. **Gibbon**: Vollmer et al. — *"Compiling Tree Transforms to Operate on Packed Representations"* (ICFP 2017). Cache-friendly data layout.

15. **Effect Compilation**: Xie, Brachthäuser, et al. — *"Effect Handlers, Evidently"* (2020). Efficient effect handler compilation.

16. **Staged Compilation**: Kovacs — *"Staged Compilation with Two-Level Type Theory"* (2022). Type-directed optimization via universes.

17. **MLton**: Cejtin, Jagannathan, Weeks — *"Flow-Directed Closure Conversion for Typed Languages"* (ESOP 2000). Whole-program defunctionalization.

18. **Flambda 2**: OCaml team (ongoing 2021-2025). Escape analysis and upward/downward closure classification.

---

## Appendix A: Comparison Summary Table

| Feature | GHC | OCaml | MLton | Lean 4 | Koka | Rust | **tulam** |
|---------|-----|-------|-------|--------|------|------|-----------|
| Evaluation | Lazy | Strict | Strict | Strict | Strict | Strict | **Strict + selective lazy** |
| GC | Gen. copying | Gen. semi-space | Copying | RC + reuse | Perceus RC | None (ownership) | **Verified RC + exact reuse + selective cycles** |
| Polymorphism | Dictionaries | Uniform repr | Monomorphize | Tagged ptrs | Tagged ptrs | Monomorphize | **Mono + witness tables** |
| Closures | Heap + info table | Heap flat | Defunctionalized | Flat + RC | Flat + RC | Stack/heap (borrow) | **Flat runtime closures; selected direct calls** |
| Unboxing | Worker/wrapper | Limited | Full | Tagged ptrs | Limited | Full (ownership) | **Primitives/typed arrays; broader W/W planned** |
| Pattern match | STG case | Decision trees | Decision trees | Switch | Switch | MIR switch | **Decision trees + points-to** |
| Separate comp | Yes | Yes | No (whole-prog) | Yes | Yes | Per-crate | **Project graph now; typed artifacts planned** |
| Effect system | IO monad | None (algebraic effects planned) | None | do notation | Algebraic effects | None | **Algebraic effects (CPS)** |
| SIMD | Limited | None | None | None | None | Excellent | **Designed; full provider lowering planned** |
| Target | NCG / LLVM | x86/ARM | x86 | C | C | LLVM | **LLVM** |
| Math performance | Good (after strictness) | Good | Excellent | Good | Good | Excellent | **Current AWFY geometric mean: 1.04x C++** |
