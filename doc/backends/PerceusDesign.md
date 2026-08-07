# Perceus Reference Counting Design

This is the native-runtime memory-management design. Its numbered rollout is a
subsystem checklist, not project phase ordering; project status and sequencing
are owned by `../ImplementationPlan.md` Phase 7.

Precise, deterministic memory management for the tulam native LLVM backend.
Replaces the Phase A.1 leak-and-exit arena strategy with per-object reference
counting following the Perceus algorithm (Reinking et al., OOPSLA 2021;
also used in production by Koka and Lean4).

## Table of Contents

1. [Goals & Non-Goals](#1-goals--non-goals)
2. [Background: Perceus in One Page](#2-background-perceus-in-one-page)
3. [Current State (Phase A.1 Baseline)](#3-current-state-phase-a1-baseline)
4. [Target Memory Model](#4-target-memory-model)
5. [Native Ownership IR](#5-native-ownership-ir)
6. [Compiler Passes](#6-compiler-passes)
7. [Runtime Design](#7-runtime-design)
8. [Codegen (LIR → LLVM)](#8-codegen-lir--llvm)
9. [Interactions With Existing Features](#9-interactions-with-existing-features)
10. [Testing Strategy](#10-testing-strategy)
11. [Phased Rollout (N7.0 – N7.6)](#11-phased-rollout-n70--n76)
12. [Risks & Mitigations](#12-risks--mitigations)
13. [File Plan](#13-file-plan)
14. [Open Questions](#14-open-questions)

---

## 1. Goals & Non-Goals

### 1.1 Goals

- **Bounded memory** for long-running programs (servers, workers, AWFY loops).
  Today the 64 MB arena runs out and we leak forever.
- **Deterministic reclamation** — dropping the last reference frees immediately.
  No stop-the-world pauses, predictable latency.
- **Free-list reuse** — recycle cells of the same size class to cut `malloc` calls.
- **In-place update (Perceus reuse)** — when destructuring and reconstructing the
  same shape (`Cons x xs → Cons (f x) xs`), overwrite the cell instead of allocating.
  This is the key win that makes functional-style List/Tree code match imperative
  performance; Koka's FBIP benchmarks.
- **Zero GC pauses**, no write barriers, no shadow stack, no card tables.
- **Compatible with future non-native targets** — Perceus lives after the native
  provider boundary and cannot alter shared RuntimeCore semantics.

### 1.2 Non-Goals (deferred)

- **Cycle collection.** Pure functional code cannot form cycles; `Ref`/`MutArray`
  can but we defer cycle detection (Koka punts similarly). Option for future:
  Bacon–Rajan trial deletion, or a simple "gc root" audit.
- **Concurrency / atomic RC.** Single-threaded only for Phase N7. See
  `LazinessAndThreadingDesign.md` §18 for the threading roadmap — biased RC or
  per-thread arenas come later.
- **Generational / nursery.** Perceus is non-generational by design. If bench
  data later justifies a nursery, add as a separate phase.
- **Lazy thunk integration in the first RC increment.** The language design
  includes `Lazy(a)`, but thread-safe thunk ownership and captured-environment
  drops are integrated after the base RC pass. See
  `LazinessAndThreadingDesign.md`.

### 1.3 Success Criteria

1. Every configured `BCTest_Core` assertion passes on LLVM native.
2. All configured AWFY benchmarks finish without OOM at their stress setting.
3. Peak RSS for `AWFY_List` ≤ 10 MB (currently grows unbounded).
4. Reverse of a 10M-element `List` completes without arena expansion beyond
   initial allocation (validates reuse).
5. No regression > 5% on AWFY geomean vs current leak-and-exit.
6. Target: on `AWFY_List` with reuse, at-parity or faster than C++ baseline.

### 1.4 Prerequisites

Perceus soundness depends on typed ownership and representation metadata, not a
separate Platform universe. Foreign and tulam classes remain ordinary nominal
types. For every runtime value the selected target representation records
whether the payload is:

- Perceus-owned and recursively droppable;
- borrowed for a statically bounded lifetime;
- managed by a foreign runtime and retained/released through target hooks;
- an opaque handle with an explicit finalizer/close effect; or
- immediate/immortal and therefore ignored by RC.

Generic containers may hold foreign objects when their representation supplies
the required ownership operations. The checker and target planner reject a
specialization only when no coherent ownership/representation evidence exists.
Bitmap/layout metadata and closure captures must retain this distinction through
Stage-R, target planning, and LLVM lowering.

---

## 2. Background: Perceus in One Page

Perceus ("PERfect reClamation with rEUSe") is a static compilation technique that
inserts precise `dup`/`drop` operations into a functional program and then
specializes drops to enable in-place updates.

**Core insight.** Reference counting's standard weakness — one atomic increment
per variable read, one decrement per scope exit — collapses under two observations:

1. **Drops at last use, not scope end.** If `x` is read for the last time on line 5
   but the scope extends to line 30, RC'd languages typically drop at line 30.
   Perceus drops at line 5 — so nested allocations in lines 6–29 can reuse `x`'s
   cell right away.

2. **Pattern-match destructuring is free.** `match xs | Cons h t -> ...` reads
   `h` and `t` *through* `xs`. Those reads don't need dups: when the match
   arm finishes, we drop `xs` once and its children inherit the refcount as
   they become live references. This is the "owned match" pattern.

**The reuse trick.** If the body of an arm re-constructs a same-sized constructor
(`Cons h' t'`), we don't need `drop xs + alloc Cons`: if `xs` had RC=1, we reclaim
the cell in place. Peruse emits:

```
r = drop_reuse(xs)      // if RC(xs) == 1, r := xs (reclaimed); else r := NULL + normal drop
... compute h', t' ...
result = reuse(r, Cons, [h', t'])   // if r != NULL, overwrite; else alloc fresh
```

The result: `List.map f xs` becomes in-place when the input is linear, no
allocations, matching mutable array performance. This is the headline
Perceus/FBIP result.

**Why it's tractable.** All dup/drop placement is done *after* monomorphization
on a typed, simply-typed IR. No global analysis required — a local, syntax-
directed traversal suffices. Correctness argument: a variable is consumed
exactly once along every execution path; dup/drop pairs match exactly.

---

## 3. Current State (Phase A.1 Baseline)

### 3.1 What exists today

**Header** (`runtime/LLVM/tlm_object.hpp`, already stable):

| Bytes | Field | Use |
|-------|-------|-----|
| 0–1   | `tag` (u16)   | Constructor discriminant |
| 2     | `arity` (u8)  | Number of 8-byte fields |
| 3     | `flags` (u8)  | Reserved (placeholder for future use) |
| 4–7   | `rc` (u32)    | Refcount, initialized to 1, bit 31 reserved |

8 bytes total. Each field is 8 bytes (pointer or NaN-boxable value).

**Allocator** (`runtime/LLVM/tlm_runtime.cpp`):

- 64 MB arena, inline bump-pointer in fast path (LLVM IR writes
  `tlm_arena_ptr`, checks overflow, calls `tlm_alloc_slow`).
- Size-class free lists already exist for 16/24/32/48/64/96/128/256 byte cells,
  but **no caller ever decrements to zero**, so nothing ever hits them.
- `tlm_rc_inc` bumps `rc`; `tlm_rc_dec` decrements but **never frees**
  (`// Phase A.1: leak — no free. Phase E: Perceus drop + reuse.`).
- `tlm_free` exists and pushes to the appropriate free list but is unused.

**Codegen invariants:**

- Every `CLMCON` and `CLMNEW` emits `LAllocInline tag n` → fast-path arena
  allocation. New cells have `rc = 1`.
- Nullary constructors with a single nullary sibling are optimized to null
  pointers (no allocation) — see `computeNullaryAsNull` in `NativeCompile.hs`.
  These have no RC; `tlm_rc_inc`/`tlm_rc_dec` short-circuit on null.
- Unboxed scalars (Int, Float64, Char, Bool, ...) are stored directly as `i64`
  without a header — no RC ever touches them.
- Strings: C-string pointers (null-terminated literal or heap-allocated via
  `tlm_string_concat`). Currently leak; Phase N7 will wrap them in header'd
  objects.

### 3.2 Known leaks

`grep -n 'leak\|Phase E' runtime/LLVM/` shows five explicit leak comments.
All will be closed in N7.

---

## 4. Target Memory Model

### 4.1 Ownership model

Every heap object has exactly one **owner** at any point. The owner is
responsible for dropping it when it's no longer needed. Functions consume
their arguments by default (*own* mode); a future borrow inference pass
(N7.4) will mark some parameters as *borrow*.

- **Own**: callee is responsible for the argument's RC. Caller dups before
  the call if it needs the value afterwards.
- **Borrow**: callee does not touch the argument's RC. Caller retains
  ownership across the call.

### 4.2 Per-class pointer bitmap

To recursively drop children, we need to know which fields are pointers. We
emit a global table at codegen time:

```llvm
@tlm_bitmap_table = private constant [NUM_CLASSES x i64] [
    ;; for each tag, a 64-bit mask; bit i = 1 if field i is a boxed pointer
    i64 0b000,  ;; tag 0: Unit (no fields)
    i64 0b011,  ;; tag 1: Pair (both fields boxed)
    i64 0b010,  ;; tag 2: IntCons (field 0 = Int, field 1 = List-ptr)
    ...
]
```

Supports up to 64 fields per class (far more than tulam ever uses; records
with > 16 fields are rare).

### 4.3 RC saturation

`rc = UINT32_MAX` means "saturated — never decrement." Extremely shared objects
(module-level globals, interned strings) will reach this and leak, but this
is far safer than overflow. Cost: one branch on dec, negligible.

### 4.4 Memory budget

| Cost | Before (leak) | After (Perceus) |
|------|---------------|------------------|
| Alloc fast path | 3 LLVM instrs | 3 LLVM instrs (unchanged) |
| Inc | n/a | 1 load + 1 add + 1 store (or null check + 3) |
| Dec (non-zero)  | n/a | 1 load + 1 cmp + 1 sub + 1 store |
| Dec (to zero)   | n/a | recursive dec over pointer fields + free-list push |
| Peak memory | unbounded | working set + free-list overhead |

---

## 5. Native Ownership IR Extensions

These nodes belong to a native-provider ownership IR derived from verified
RuntimeCore. They must not be added to shared `CLMExpr`, where another target
could accidentally observe or ignore native ownership semantics. N7.1
introduces them and native LIR lowering consumes them.

```haskell
data NativeOwnershipExpr
  = ...existing...
  | CLMDUP   Name NativeOwnershipExpr
    -- dup x in e   — increment x's RC, then evaluate e.
    -- Equivalent operationally to `seq (rc_inc x) e`.

  | CLMDROP  Name NativeOwnershipExpr
    -- drop x in e  — decrement x's RC (recursively dropping if last ref),
    -- then evaluate e.

  | CLMDROPREUSE Name Name NativeOwnershipExpr
    -- drop_reuse x as r in e
    -- Decrements x. If RC was 1 (sole owner), binds r to x's memory cell
    -- (as a reuse token); else binds r to null. Evaluates e.

  | CLMREUSE Name ConsTag [NativeOwnershipExpr]
    -- reuse r with Con[args]  — if r != null, overwrite r's tag/fields
    -- and return r. If r is null, fall back to normal allocation.
    -- The number of fields must be ≤ r's original arity (caller guarantees
    -- equality in the normal case; < arity is used for shrinking sum-type
    -- cell reuse — see §6.4).
```

The `CLM*` spellings in this document are historical mnemonics for
**native-provider-only** ownership nodes; they are not constructors of shared
`CLMExpr`. All four forms are expression-level for a direct, mechanical
translation from RuntimeCore.
`CLMDUP`/`CLMDROP` behave like `seq` (statement sequencing); `CLMDROPREUSE`
binds a new name; `CLMREUSE` is a rvalue (returns the cell).

### 5.1 Canonical example

```
  map f xs = match xs
    | Nil       -> Nil
    | Cons h t  -> Cons (f h) (map f t)
```

After N7.1 drop insertion (no reuse yet):

```
  map f xs = match xs
    | Nil       -> drop xs in drop f in Nil
    | Cons h t  -> drop xs in      -- scrutinee consumed; h, t now live owners
                   dup f in        -- f used twice (in (f h) and in (map f t))
                   Cons (f h) (map f t)
```

After N7.3 reuse pairing:

```
  map f xs = match xs
    | Nil       -> drop xs in drop f in Nil
    | Cons h t  -> drop_reuse xs as r in
                   dup f in
                   reuse r with Cons [f h, map f t]
```

---

## 6. Compiler Passes

All passes consume the verified, optimized, artifact-local `RuntimeCoreProgram`
after the shared compiler pipeline and before LLVM emission. They live under
`src/Backends/LLVM/` because they are native-specific and may not read Surface,
Stage-R, or mutable compiler environment state.

Pipeline insertion point:

```
  → closed RuntimeCore
  → shared verify → optimize → verify
  → native provider
  → [native only] Borrow inference     (N7.4)
  → [native only] Drop insertion        (N7.1)
  → [native only] Dup elision           (N7.2)
  → [native only] Reuse pairing         (N7.3)
  → [native only] Reuse specialization  (N7.5)
  → LIR → LLVM → native executable
```

### 6.1 Borrow inference (N7.4)

**Input:** native ownership functions translated from the closed, optimized
`RuntimeCoreProgram`.
**Output:** `Map Name [ParamMode]` where `ParamMode = Own | Borrow`.

Algorithm (iterative, bounded fixed-point):

1. Initialize all params to `Own`.
2. For each lambda, check each parameter `p`:
   - If `p` never appears in an "escaping" position (returned, stored in a
     constructor, passed to an `Own` parameter), mark `Borrow`.
   - Escaping positions: `CLMCON`, `CLMNEW`, `CLMAPP` call in `Own` slot,
     `CLMAPP` tail of return.
3. Iterate until fixed point. Bound: 3 iterations (rare need for more).
4. Seed: primitive intrinsics have all params `Borrow` (they peek at values
   but don't retain them). Standard-lib `Eq.==`, `Ord.<`, etc., are borrow.

**Worked example:**

```
  length xs = match xs
    | Nil       -> 0
    | Cons _ t  -> 1 + length t
```

`xs` escapes only via `t` (a pointer-aliased child), which flows into a
`length` recursive call — itself Borrow (after fixed-point). So `xs` can
be `Borrow`. Result: zero RC ops in `length`.

### 6.2 Drop insertion (N7.1)

**Input:** a native ownership function with borrow annotations.
**Output:** a native ownership function with `CLMDROP` nodes inserted.

Algorithm is the Reinking et al. bottom-up translation, adapted to CLM:

```
ins : Env × NativeOwnershipExpr → Set[Name] × NativeOwnershipExpr
-- Env maps names to Own|Borrow
-- Returns (used set, annotated expr)
```

**Key rules:**

- `CLMID x` with `Env(x) = Own`: returns `({x}, CLMID x)` (the variable is
  *consumed* at its last use; if used earlier we'll insert a `CLMDUP` at the
  copy site).
- `CLMID x` with `Env(x) = Borrow`: returns `({}, CLMID x)` — no ownership
  transfer.
- `CLMCASE pats body` for a destructuring pattern `Cons h t` over owned
  scrutinee `xs`:
  1. Recurse on body → `(usedB, body')`.
  2. After match, the scrutinee's cell is no longer needed. Its children
     `h`, `t` are now live references (they inherit from `xs`'s fields, which
     contributed to `xs`'s children list).
  3. Emit `CLMDROP xs body'`. Remove `xs` from used; add `h`, `t` if they
     appear in used.
- `CLMAPP f args`: for each own-mode arg that was used elsewhere in this
  subexpression, wrap in `CLMDUP`. For each own-mode arg whose last
  use is this call, no dup.
- Let-binding `CLMBIND x = e1 in e2`: recurse on `e2` → `(used2, e2')`. If
  `x ∉ used2`, emit `CLMDROP x` wrapping `e2'`. Recurse on `e1`.

**Branch balancing** (case-of-union): a variable live in branch A but dead in
branch B must be dropped at the top of branch B. Compute per-branch
used-sets, take union, and for each branch insert drops for `union \ branch-used`.

### 6.3 Dup elision (N7.2)

Most `CLMDUP` ops introduced by the naive insertion are redundant. For
each `let x = e; body` with N uses of `x` in `body`:

- Insert `CLMDUP x` before all but one (the "last") use.
- "Last use" chosen as the last occurrence in depth-first pre-order. If
  `x` appears in both branches of a case, the dup goes at the start of each
  branch except the "last" one — standardly the fallthrough.

Simpler strategy (v1): for each `let x =`, count uses; if N > 1 emit N-1 dups.
Refinements deferred to N7.5.

### 6.4 Reuse pairing (N7.3)

Scan pattern match arms. For each arm:

1. Find the owned scrutinee variable `s` (from the case's binder).
2. Walk the body, looking for a `CLMCON tag [args...]` whose arity equals
   `s`'s arity — a *reuse candidate*.
3. If found:
   - Rewrite `CLMDROP s body` → `CLMDROPREUSE s r body'` where body' replaces
     the reuse candidate's `CLMCON tag args` with `CLMREUSE r tag args`.
   - Only rewrite if the reuse candidate is in tail position (simpler) OR
     dominates the final use of `r`. Non-tail reuse is valid but more care
     needed for ordering (reuse reads `s`'s fields, so all args must be
     computed *before* `reuse` overwrites).

Safety: we must read all fields of `s` (via pattern-bound names) before
`reuse` overwrites the cell. The pattern binding extracts `h`, `t` into
new variables, so their values are already in registers/stack slots when
`reuse` writes — safe.

**Mixed-arity reuse (future):** sum types where two tags have different
arities (e.g., `Maybe`: `Nothing` = 0 fields, `Just` = 1 field) could reuse
if the smaller fits. Size-class-aligned allocation means `Maybe` cells are
all 16 bytes (header + 1 field), so reuse is valid. Defer to N7.5.

### 6.5 Verifier / sanity pass

After all passes, run a verifier:

- Every `CLMID x` is either (a) the unique "last use" of an owned `x`, or
  (b) follows a `CLMDUP x` on its path.
- Every owned name has exactly one `CLMDROP` or `CLMDROPREUSE` on every
  path from binder to function exit.
- `CLMREUSE r` is reachable only from the corresponding `CLMDROPREUSE _ r`.

Violations abort with an internal error — these indicate Perceus bugs, not
user errors.

---

## 7. Runtime Design

### 7.1 `tlm_rc_inc`

```c
extern "C" inline void tlm_rc_inc(tlm::Object* obj) {
    if (!obj) return;                             // null-pointer nullary opt
    if (obj->header.rc == UINT32_MAX) return;     // saturated
    obj->header.rc++;
}
```

Inlined (LLVM `alwaysinline`) — three instructions on the happy path.

### 7.2 `tlm_rc_dec`

```c
extern "C" void tlm_rc_dec(tlm::Object* obj) {
    if (!obj) return;
    if (obj->header.rc == UINT32_MAX) return;     // saturated, never freed
    if (obj->header.rc > 1) {
        obj->header.rc--;
        return;
    }
    // rc == 1: this was the last reference
    tlm_rc_free(obj);
}

static void tlm_rc_free(tlm::Object* obj) {
    uint16_t tag = obj->header.tag;
    uint8_t  arity = obj->header.arity;
    uint64_t bitmap = tlm_bitmap_table[tag];
    for (uint8_t i = 0; i < arity; i++) {
        if (bitmap & (1ULL << i)) {
            tlm::Object* child = reinterpret_cast<tlm::Object*>(obj->fields[i]);
            tlm_rc_dec(child);
        }
    }
    tlm_free(obj);   // returns to size-class free list
}
```

Not always-inlined (too large). The common path (rc > 1) is still small;
we can mark the rc==1 branch `cold` and the whole function `hot`.

### 7.3 `tlm_reuse`

```c
extern "C" tlm::Object* tlm_reuse_or_alloc(
    tlm::Object* cell, int32_t tag, int32_t num_fields)
{
    if (cell) {
        // Reclaimed: overwrite header. Fields will be written by caller.
        cell->header.tag   = (uint16_t) tag;
        cell->header.arity = (uint8_t)  num_fields;
        cell->header.rc    = 1;
        return cell;
    }
    return tlm_alloc(tag, num_fields);
}
```

Codegen can sometimes skip this helper entirely — if `cell` is provably
non-null (monomorphic same-tag reuse), just emit the field stores directly.

### 7.4 Size-class allocator refresh

`tlm_free` already exists but is unreachable. Wire it:

- `tlm_rc_free` → `tlm_free(obj)` on the last-ref path.
- Reuse paths bypass `tlm_free` and `tlm_alloc` both.
- Free lists remain as-is (8 classes, LIFO singly-linked). Arena is the
  upstream for first-time allocations.

### 7.5 `drop_reuse`

```c
extern "C" tlm::Object* tlm_drop_reuse(tlm::Object* obj) {
    if (!obj) return nullptr;
    if (obj->header.rc == UINT32_MAX) return nullptr;   // never reclaim saturated
    if (obj->header.rc > 1) {
        obj->header.rc--;
        return nullptr;                                  // still shared; can't reuse
    }
    // RC == 1: this is the sole owner; reclaim the cell but first drop children
    uint16_t tag   = obj->header.tag;
    uint8_t  arity = obj->header.arity;
    uint64_t bitmap = tlm_bitmap_table[tag];
    for (uint8_t i = 0; i < arity; i++) {
        if (bitmap & (1ULL << i)) {
            tlm_rc_dec(reinterpret_cast<tlm::Object*>(obj->fields[i]));
        }
    }
    return obj;    // caller will overwrite
}
```

### 7.6 Bitmap table emission

At codegen time, for every registered class/constructor, compute:

```haskell
classBitmap :: ClassMeta -> Word64
classBitmap cm = foldr (.|.) 0
    [ bit i
    | (i, (_, fieldTy)) <- zip [0..] (cmAllFields cm)
    , isBoxedRuntimeType fieldTy
    ]
```

`isBoxedRuntimeType`:
- `Int`, `Float64`, `Char`, `Bool`, `Int8..64`, `UInt8..64`, `Float32`, `Byte`
  → unboxed (bit = 0).
- `String` → **boxed** (after N7.0 changes — see §9.5).
- All class / sum-type references → boxed.
- Function / closure references → boxed.

Emit `@tlm_bitmap_table` as an LLVM private constant array. Size: 8 bytes *
`numClasses`. Even for 10 000 classes that's 80 KB — fine.

---

## 8. Codegen (LIR → LLVM)

### 8.1 New LIR ops

```haskell
data LInstr = ...existing...
  | LRcInc  Operand                   -- calls @tlm_rc_inc
  | LRcDec  Operand                   -- calls @tlm_rc_dec
  | LDropReuse Operand Operand        -- dst = @tlm_drop_reuse(src)
  | LReuseOrAlloc Operand Int Int Operand
    -- dst = tlm_reuse_or_alloc(cell, tag, n)
```

### 8.2 Lowering `CLMDUP`

```
CLMDUP x e
  =>
    call @tlm_rc_inc(%x)
    <lower e>
```

Because `tlm_rc_inc` is `alwaysinline`, the call site expands to the inline
sequence: null check + saturated check + load/inc/store.

### 8.3 Lowering `CLMDROP`

```
CLMDROP x e
  =>
    call @tlm_rc_dec(%x)      ; not inlined; keep call for code size
    <lower e>
```

### 8.4 Lowering `CLMDROPREUSE`

```
CLMDROPREUSE x r e
  =>
    %r = call @tlm_drop_reuse(%x)
    <lower e>
```

### 8.5 Lowering `CLMREUSE`

```
CLMREUSE r tag [a0, a1, ..., an]
  =>
    %cell = call @tlm_reuse_or_alloc(%r, i32 tag, i32 n)
    store i64 <a0>, ptr (getelementptr %cell, 0, 1, 0)   ; field 0
    store i64 <a1>, ptr (getelementptr %cell, 0, 1, 1)
    ...
    ret %cell
```

Optimization: if the reuse candidate's tag equals the original's tag (common
case — `Cons → Cons`), skip the tag/arity overwrite. The codegen sees this
statically for same-tag reuse; emit direct stores.

### 8.6 Per-arg dup at call sites

A function call `f(x, y)` where the callee owns its arguments and `x` is not
at last use: emit `CLMDUP x` before the call site (N7.2 handles this).

### 8.7 `ret` semantics

Returning an owned value transfers ownership to the caller. No `inc` needed.
The return register holds the value; the caller will drop when done.

---

## 9. Interactions With Existing Features

### 9.1 OOP classes (`CLMNEW`, `CLMMCALL`, `CLMSCALL`)

Perceus applies only to **tulam-native classes** (no extern parent). These are
`Type`-universe values by construction:

- `CLMNEW` allocates a fresh cell with RC=1 — same as `CLMCON`. No change.
- `CLMMCALL obj method args`: by default, `obj` is passed owned. Method
  dispatch is tag-based (`ClassMeta.cmMethods`); the method lambda's `self`
  parameter participates in borrow inference normally.
  - Common optimization: for pure-read methods (getters), borrow inference
    will mark `self` as `Borrow`, eliding inc/dec.
- `CLMSCALL` (super call): identical to `CLMMCALL` with an explicit method
  lookup in the parent class.
- Native codegen emits real C++ classes with layout `struct Dog : tlm::Object
  { ...fields... };` — the 8-byte Perceus header sits at offset 0, so the
  1-1 C++ mapping and the RC contract coexist. Method dispatch stays
  tag-indexed (not C++ vtable) so all tulam classes share a uniform layout.

**Foreign-backed classes** are ordinary class types whose selected target
representation is outside Perceus. Their retain/release, tracing, borrowing, or
explicit-close operations come from target metadata. A tulam object may contain
such a field because its drop bitmap points to the appropriate target ownership
hook rather than recursively treating the foreign pointer as a tulam cell.

### 9.2 Closures (`CLMLAM` with captures)

Closures are `CLMCON`-like cells holding a function pointer + captured values.
RC and dropping follow the same rules — the bitmap lists which captures are
boxed.

- Calling a closure: the closure itself is conceptually `Borrow` (calling
  doesn't consume it). The captured values have their own RC lifetimes
  driven by when the closure is dropped.
- When a closure is dropped (last ref), its captures are recursively dec'd
  via the bitmap.

### 9.3 Pattern matching

Already handled: the case-destructure rule in §6.2. Key invariant: pattern
variables `h, t` are treated as new owned names whose lifetime begins at
the match arm entry. The original scrutinee is dropped at the same point.

### 9.4 Effect handlers (`CLMHANDLE`)

`CLMHANDLE body effectName [lets] [ops]` installs a handler frame on a
dynamic handler stack. Open questions:

- **Continuations.** If a handler captures a continuation (current-style
  resumable), the continuation's closure owns the captured stack frame
  contents. Dup/drop rules apply to the captured env.
- **Linear/affine resumptions.** The continuation is consumed at most once.
  Perceus handles this cleanly: the final `resume` or abort path owns the
  captured environment.
- **Multi-shot resumptions.** Effects requiring `Resumption(Many)` need a
  persistent/copyable continuation representation and duplicate captured
  ownership on each resume. This is required by the language design even if the
  first native implementation supports only affine handlers.

The first increment may support only effects checked as linear or affine and
lower known Console/FileIO/State/Exception handlers directly. A program that
requires `Resumption(Many)` must be rejected by that target until persistent
continuations are implemented; it must never be silently treated as one-shot.

### 9.5 Strings

Currently: C strings, heap-allocated for concatenation, leak. Under N7:

- Wrap each heap string in a `tlm::Object`-compatible header:
  `{ header; length; data[] }` (flexible array).
- String literal constants: headers with `rc = UINT32_MAX` (saturated) to
  prevent any drop from freeing them.
- Concatenation result: RC = 1, freed normally.
- A new tag `TAG_STRING` is reserved; bitmap entry = 0 (no pointer fields).
- Update `print`, `tlm_string_concat`, `tlm_string_eq` to work with the
  header'd layout.

### 9.6 MutArray, Ref — write barrier

`Ref(a:Type)` and `MutArray(a:Type)` hold **Perceus-managed values in
mutable cells**. Writing a new value to a cell that already holds one is a
*write barrier*: the old contents must be dropped before (or as part of)
the overwrite, otherwise a tight loop that repeatedly rewrites a
`Ref(List(Int))` would leak every intermediate list.

**Write barrier contract** (applies whenever a boxed field of an owned
mutable cell is overwritten):

```
writeRef(r, new):              mutWrite(arr, i, new):
    old := r.contents              old := arr.elements[i]
    r.contents := new              arr.elements[i] := new
    tlm_rc_dec(old)                tlm_rc_dec(old)
```

`new` is supplied by the caller with its RC already bumped as appropriate
(the caller either owns it or dup'd it before the write). The barrier
releases the previous occupant.

**Unboxed element types** (e.g., `Ref(Int)`, `MutArray(Float64)`) skip the
barrier — the bitmap bit is zero and `tlm_rc_dec` is a no-op. Codegen
specializes away the dec call at monomorphization.

**`modifyRef(r, f)`** must sequence as `read → f → write-barrier`:

```
modifyRef(r, f):
    old := r.contents              -- borrowed read
    tlm_rc_inc(old)                -- transfer ownership into f
    new := f(old)                  -- f consumes old, produces new (may be same cell reused)
    r.contents := new
    tlm_rc_dec(<previous occupant, which f may have already reclaimed>)
```

Care needed when `f` performs in-place reuse of `old` — the reuse path
returns the same cell, so the final dec would double-free. Simplest fix
for Phase N7.1: treat `modifyRef` as a Perceus atomic (the whole
read-modify-write lowers to a single runtime helper that does the right
thing). Reuse-aware `modifyRef` is a N7.5 optimization.

**Runtime layout.**

- `Ref`: a 1-field `tlm::Object` with bitmap `{0: box-or-not by instantiation}`.
  Dropping a `Ref` recursively drops its contents.
- `MutArray`: variable-arity `tlm::Object` with a single pointer-bitmap bit
  that applies to *all* elements (monomorphization fixes the element type).
  Opaque `CLMMUTARRAY` handles are rejected by RuntimeCore verification. Native
  mutable-array operations lower directly to this provider-owned layout.

### 9.7 Primitives (Int, Float, ...)

Unboxed. Never RC'd. Never appear in a bitmap entry. Zero change.

### 9.8 Nullary / null-pointer optimization

Already present. `tlm_rc_inc` / `tlm_rc_dec` / `tlm_drop_reuse` all
no-op on null. Safe by construction.

### 9.10 The effect handler boundary

Tulam's type system separates three universes (see `doc/InteropDesign.md`
and `doc/EffectDesign.md`):

| Universe | Examples | Perceus role |
|----------|----------|--------------|
| `Type` (pure tulam) | `Int`, `List(a)`, closures, tulam-native `class Point`, `Ref(a)`, `MutArray(a)` | Fully managed |
| Effect rows | `Eff { fileio: FileIO \| r } a` — labels in the row, not values | TC-only; erased at CLM |
| Platform (extern) | `System.Windows.Forms.Button`, `Qt::Widget`, DOM `Node` | **Not managed** |

**Kind-level gate.** `List(a:Type)` cannot accept a platform class — they
are not of kind `Type`. By construction, no Perceus-managed container ever
holds a platform pointer. This is a TC responsibility (see §1.4) and must
be enforced before N7 ships.

**Runtime-level gate.** Platform values exist only inside handler-internal
state (captured by a handler closure) or inside `action` blocks. In both
cases they are **target-native lifetime** — C++ destructors, `.Dispose()`,
`g_object_unref`, etc. Perceus never inspects, dups, or drops a platform
pointer.

**Mixing tulam-native mutation with platform mutation.** Both coexist
freely in the same function body. They are tracked by distinct effect
labels in the row, not by value-level segregation. Worked example:

```tulam
class MyButton(label:String) extends Button(label) = {
    override function OnClick(self:MyButton, e:EventArgs)
        : Eff { gui: GUI, mutref: MutableRef | r } Unit
    = {
        let counter = newRef(0);                       // Ref(Int)     — Type
        let xs      = computeSomething();              // List(Int)    — Type
        forEach(fn(x) = modifyRef(counter, fn(c) = c+x), xs);   // MutableRef
        let n       = readRef(counter);                 // Int          — Type
        self.label = "Count: " ++ show(n)              // GUI (extern)
    }
};
```

Inside `OnClick`, Perceus manages `counter`, `xs`, and the closure
`fn(x) = ...` (and drops them at function exit). It does **not** manage
`self` — that's a `MyButton` pointer supplied by the platform event
dispatcher, held by the platform for however long the UI keeps it alive.
The `self.label = ...` assignment is an extern mutation through a GUI
effect — Perceus sees only an `Eff` operation with fully-Type arguments
(the string). The tulam String being assigned is itself Perceus-managed
up to the effect call; what happens to it after the handler hands it to
the platform depends on the effect mapping (typically: the platform
copies or retains per its own rules, outside Perceus).

**Handler-internal platform state: teardown.** A handler that captures
platform objects (e.g., a COM handle, a `Dictionary<K,V>`) needs to clean
them up when the handler scope exits. The effect system does not yet
specify teardown semantics — this is a gap flagged here and tracked
separately (see `doc/EffectTeardownDesign.md` once written). For Phase
N7, assume handlers rely on target-native RAII (C++ stack lifetime,
`using`/`IDisposable` on .NET) and revisit once the effect design spells
out `terminate()` / `finally` blocks.

**FFI-side RC (deferred).** Passing a pure tulam value out to extern code
that retains it (e.g., registering a tulam callback with a C++ library)
would require a small public C ABI (`tlm_retain`/`tlm_release` aliased to
`tlm_rc_inc`/`tlm_rc_dec`). Not on the Phase N7 critical path — add when
the first concrete use case appears.

---

## 10. Testing Strategy

### 10.1 Unit tests (`test/Spec.hs`, `test/LLVMSpec.hs`)

Add sections:

- **Drop-insertion correctness**: small CLM snippets, verify the expected
  drop pattern.
- **Borrow inference**: test cases for primitive intrinsics, recursive
  functions, escape detection.
- **Reuse pairing**: `List.map`, `Tree.map` — verify `CLMDROPREUSE`
  emitted.
- **Verifier**: negative tests, each violating one invariant.

Target: +60 hspec tests on top of current 556.

### 10.2 Runtime sanity

A new test harness: programs instrumented to print `tlm_stats()` (total
allocs, reuses, frees) at exit. Checked assertions:

- `List.reverse` of 1M elements: ~1M allocs, ~1M frees, ~0 reuses (tail-recursive
  reverse builds a new list).
- `List.map id` of 1M elements: ~1M allocs OR ~1M reuses (reuse should fire).
- `Tree.map f` on a 10K-node balanced tree: high reuse ratio.

### 10.3 Regression: BCTest_Core

Every assertion configured in `BCTest_Core` must pass on LLVM native.
The exact count is owned by the executable test file, not frozen in this design.

### 10.4 AWFY

The win/loss critical benchmarks:

| Benchmark | Expectation |
|-----------|-------------|
| Sieve | Unchanged (integer loop, no boxing) |
| Queens | Modest improvement (some heap chess-board reuse) |
| Bounce | Neutral (small working set) |
| Permute | Moderate improvement (list reuse) |
| Storage | **Big win** (tree rebuild — reuse friendly) |
| Towers | Small improvement |
| List | **Big win** (headline case; target parity with C++) |
| Mandelbrot | Unchanged (floats only) |
| NBody | Neutral (mostly floats and mutable arrays) |

Targets: geomean ≤ 1.1× C++ (same as today); `Storage` and `List` at parity.

### 10.5 Long-running soak test

New `tests/soak/soak_list_map.tl` — repeatedly map over a list for 60 seconds,
measure RSS. Acceptance: RSS ≤ 2× initial after 60s.

### 10.6 Valgrind / Address Sanitizer

Compile runtime with `-fsanitize=address` in a CI job; run BCTest_Core and a
few AWFY programs. Expect zero leaks, zero use-after-free.

---

## 11. Phased Rollout (N7.0 – N7.6)

Each phase ends with a green BCTest_Core run on native + hspec suite green.

### N7.0 — Runtime foundation (≈ 3 days)

- Bitmap emission: add `@tlm_bitmap_table` global, emit from `NativeCompile.hs`.
- `tlm_rc_dec` recursive free via bitmap.
- `tlm_drop_reuse` and `tlm_reuse_or_alloc` runtime functions.
- String wrapping (§9.5).
- **No compiler changes yet** — callers still don't drop, so in practice the
  runtime is still a leak. Validated by unit tests that call the new primitives
  from C++.

**Deliverable:** all five runtime primitives exist, tested, with stub bitmap
for existing classes.

### N7.1 — Naive drop insertion (≈ 4 days)

- `CLMDROP` IR node.
- Drop-insertion pass (no borrow, no reuse).
- LIR `LRcDec` lowering.
- All owned parameters drop at function exit.
- Verifier (basic: every owned name has ≥1 drop on every path).

**Deliverable:** programs free memory; RSS bounded on long-running loops.
AWFY may regress 1.5–2× from extra dec calls — fine, to be recovered in
N7.2+.

### N7.2 — Dup elision & last-use (≈ 3 days)

- `CLMDUP` IR node, inserted at multi-use copy sites.
- Last-use analysis elides drops at end of branches when scrutinee is
  consumed by destructuring match.
- LIR `LRcInc` lowering.

**Deliverable:** AWFY back to within 10% of pre-N7. BCTest_Core green.

### N7.3 — Reuse pairing (≈ 5 days)

- `CLMDROPREUSE`, `CLMREUSE` IR nodes.
- Reuse-pairing pass (same-tag, tail-position match).
- LIR lowering for reuse primitives.
- LLVM same-tag fast path (skip tag/arity rewrite).

**Deliverable:** `List.map id` of 1M runs with zero net allocations. AWFY
`List` / `Storage` at or better than pre-Perceus.

### N7.4 — Borrow inference (≈ 4 days)

- Analysis pass producing per-parameter `Own|Borrow`.
- Use borrow info to elide dup at call sites.
- Primitive / intrinsic seed map.

**Deliverable:** `length xs`, `sum xs`, `find p xs`, `Eq.== x y` emit zero
RC ops. Measurable AWFY wins.

### N7.5 — Specialization & tuning (≈ 3 days)

- Reuse specialization: when a function would enable reuse if called with
  owned args, duplicate it for the owned-arg call path.
- Mixed-arity reuse within a size class.
- Benchmark: drop-insertion heuristics, cold/hot attributes on `tlm_rc_dec`.

**Deliverable:** final benchmark run; geomean target 1.0×–1.1× vs C++.

### N7.6 — Soak testing & docs (≈ 2 days)

- Soak test suite in CI.
- ASAN run in CI.
- Update `doc/ImplementationPlan.md`, `doc/LanguageReference.md`,
  `doc/backends/LLVMBackendDesign.md` to reflect Perceus.
- MEMORY.md update.

**Deliverable:** production-ready native backend with bounded memory.

**Total:** ~24 working days (~5 calendar weeks at current pace).

---

## 12. Risks & Mitigations

| Risk | Likelihood | Impact | Mitigation |
|------|-----------|--------|------------|
| Drop-insertion bugs → UAF | Medium | High | Verifier pass; ASAN in CI; exhaustive tests on small CLM programs |
| Bitmap mis-synthesis | Medium | High | Unit test: codegen a class, inspect emitted bitmap, compare to hand computation |
| Closures capture fresh metas from TC | Low | Medium | All metas resolved post-N7.4 of tier 1+2; any residual forces opaque boxed treatment |
| Effect handlers break ownership | Medium | High | Start with statically checked affine handlers; reject `Many`; capture continuation env as a single owned closure; test on `FileIO` / `Console` |
| Perf regression vs leak baseline | High | Medium | Phased rollout; N7.1 measure expected 1.5–2× slowdown; dup elision (N7.2) reclaims most; borrow (N7.4) seals the gap |
| RC overflow in pathological cases | Low | Medium | Saturation at `UINT32_MAX`, documented leak; future work: 64-bit RC (16-byte header) |
| Mutable state cycles (MutArray of Ref cycles) | Low | Medium | Explicitly unsupported in N7; document; future cycle detector |
| Interaction with monomorphization reuse (same generic lambda, different types) | Medium | Medium | Monomorphization happens *before* Perceus, so each mono'd lambda sees its concrete field types |

---

## 13. File Plan

### New files

| File | Purpose |
|------|---------|
| `src/Backends/LLVM/Perceus.hs` | Drop insertion, borrow inference, reuse pairing, verifier |
| `src/Backends/LLVM/PerceusTypes.hs` | `ParamMode`, `LiveSet`, helper types |
| `runtime/LLVM/tlm_perceus.cpp` | `tlm_rc_dec` recursive free, `tlm_drop_reuse`, `tlm_reuse_or_alloc` |
| `runtime/LLVM/tlm_bitmap.hpp` | Bitmap table declarations |
| `test/PerceusSpec.hs` | hspec tests for drop insertion, reuse, borrow |
| `tests/soak/soak_list_map.tl` | Long-running list soak |
| `tests/soak/soak_tree.tl` | Tree-building soak |
| `tests/programs/P39_Perceus.tl` | Black-box program: verifies reuse via `tlm_stats()` |

### Modified files

| File | Change |
|------|--------|
| `src/Backends/LLVM/PerceusTypes.hs` | Define native ownership nodes; shared `CLMExpr` is unchanged |
| `src/Backends/LLVM/LIR.hs` | Add `LRcInc`, `LRcDec`, `LDropReuse`, `LReuseOrAlloc` |
| `src/Backends/LLVM/CLMToLIR.hs` | Translate RuntimeCore into the native ownership form, then LIR |
| `src/Backends/LLVM/LIRToLLVM.hs` | Emit LLVM for the four new LIR ops |
| `src/Backends/LLVM/NativeCompile.hs` | Insert Perceus; emit bitmap data; accept a native-only diagnostic/benchmark disable option |
| `runtime/LLVM/tlm_runtime.cpp` | Rewrite `tlm_rc_dec`; add `tlm_stats`; wire `tlm_free` |
| `runtime/LLVM/tlm_object.hpp` | (no change; header already supports Perceus) |
| `doc/ImplementationPlan.md` | Mark N7 in progress → done |

---

## 14. Open Questions

1. **64-bit vs 32-bit RC.** 32-bit saturates at ~4B references. For nearly
   all programs this is fine; for interned string tables it's at risk.
   Decision: stay at 32-bit; revisit if saturation is hit in practice.

2. **Atomic RC for future concurrency.** When we enable multi-threading
   (post-N7), do we switch to atomic `rc` or use biased-RC? Biased is
   2–5× faster when contention is low but requires mode flips on migration.
   Decision: out of scope for N7; leave RC as plain `u32` for now. Future
   phase N10 addresses.

3. **Reuse across tag changes.** Can `Cons → Nil` reuse? Currently no —
   arity differs (2 → 0) so the free list class differs. For same size class
   (both 16-byte cells via padding), reuse is sound. Decision: enable in
   N7.5 if benchmarks justify.

4. **Globally interned constructors.** Common case: `Nil`, `Nothing`,
   `True`, `False`, `Unit`. Already null-pointer optimized. No change.

5. **Borrow-polymorphic functions.** Could we let `length` be called both
   in own and borrow modes via duplication? Koka does this for some hot
   paths. Decision: N7.5 — specialize if benchmarks justify, otherwise
   default to borrow (cheaper).

6. **Interaction with inlining.** If `f` is inlined into `g`, dup/drop
   pairs at the call boundary can often cancel. Do this via a late
   LIR peephole pass or keep it in the native ownership optimizer? Decision:
   keep it in the provider-owned optimizer; add a "`dup x; drop x` → identity"
   rewrite after inlining. Shared RuntimeCore optimization remains unchanged.

7. **Debug mode.** Provide `-fperceus-audit` that inserts runtime checks:
   every `drop` verifies `rc > 0`; `reuse` verifies `rc == 1`. Useful for
   development; off by default. Decision: yes, land with N7.6.

---

## Appendix A — Worked Example: `List.map`

Input CLM (post-monomorphization, before Perceus):

```
map : (Int -> Int) -> List(Int) -> List(Int)
map f xs = match xs
  | Nil        -> Nil
  | Cons h t   -> Cons (f h) (map f t)
```

After N7.1 (drops only):

```
map f xs = match xs
  | Nil        -> drop f in drop xs in Nil          -- xs was Nil; drop is trivial
  | Cons h t   -> drop xs in                         -- scrutinee consumed
                  let v = f h in                     -- f consumed? no, reused
                  let r = map f t in                 -- f consumed (last use)
                  Cons v r
```

After N7.2 (dup elision + last-use — `f` used twice):

```
map f xs = match xs
  | Nil        -> drop f in drop xs in Nil
  | Cons h t   -> drop xs in
                  dup f in                           -- f used in both branches
                  let v = f h in                     -- 1st use: consumed
                  let r = map f t in                 -- 2nd use: consumed
                  Cons v r
```

After N7.3 (reuse):

```
map f xs = match xs
  | Nil        -> drop f in drop xs in Nil
  | Cons h t   -> drop_reuse xs as cell in
                  dup f in
                  let v = f h in
                  let r = map f t in
                  reuse cell with Cons [v, r]
```

After N7.4 (borrow inference on `f`):

Borrow analysis: `f` is called twice but never stored or returned — borrowed.

```
map [f: borrow] xs = match xs
  | Nil        -> drop xs in Nil                    -- no drop f; borrowed
  | Cons h t   -> drop_reuse xs as cell in
                  let v = f h in                     -- no dup on f; borrowed
                  let r = map f t in                 -- no dup on f; borrowed
                  reuse cell with Cons [v, r]
```

Generated LLVM (pseudo):

```llvm
define ptr @map(ptr %f, ptr %xs) {
entry:
    %tag = load i16, ptr (gep %xs, 0, 0)
    switch i16 %tag, label %cons [ i16 0, label %nil ]

nil:
    call void @tlm_rc_dec(ptr %xs)
    ret ptr null                                    ; Nil = null

cons:
    %h   = load i64, ptr (gep %xs, 0, 1, 0)         ; Int field, unboxed
    %t   = load ptr, ptr (gep %xs, 0, 1, 1)         ; List ptr
    %cell = call ptr @tlm_drop_reuse(ptr %xs)
    %v   = call i64 @apply_closure(ptr %f, i64 %h)  ; f is borrow
    %r   = call ptr @map(ptr %f, ptr %t)            ; tail call in hot path
    %out = call ptr @tlm_reuse_or_alloc(ptr %cell, i32 1, i32 2)   ; tag=Cons, arity=2
    store i64 %v, ptr (gep %out, 0, 1, 0)
    store ptr %r, ptr (gep %out, 0, 1, 1)
    ret ptr %out
}
```

On a linear list (RC=1 everywhere), this loop allocates **nothing** — the
original cells are reused in place. Matches the hand-written C loop.

---

*End of design document. Review and iterate before starting N7.0.*
