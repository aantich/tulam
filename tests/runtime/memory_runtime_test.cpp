#include "tlm_runtime.hpp"

#include <cstdint>
#include <cstdio>
#include <cstdlib>

namespace {

constexpr int32_t REF_LAYOUT = 101;
constexpr int32_t NODE_LAYOUT = 102;
constexpr int32_t LEAF_LAYOUT = 103;
constexpr int32_t ARRAY_LAYOUT = 104;
constexpr int32_t COMPAT_REF_LAYOUT = 105;
constexpr int32_t COMPAT_ARRAY_LAYOUT = 106;
constexpr int32_t STRING_LAYOUT = 107;
constexpr int32_t WIDE_LAYOUT = 108;
constexpr int32_t CHECKED_REF_LAYOUT = 109;
constexpr int32_t CHECKED_ARRAY_LAYOUT = 110;
constexpr int32_t ACYCLIC_ARRAY_LAYOUT = 111;

constexpr int32_t LAYOUT_CYCLE_CANDIDATE = 1 << 0;
constexpr int32_t LAYOUT_VARIABLE_ARRAY = 1 << 4;
constexpr int32_t LAYOUT_STRONG_ELEMENTS = 1 << 5;
constexpr int32_t LAYOUT_VARIABLE_STRING = 1 << 6;
constexpr int32_t LAYOUT_CHECKED_ELEMENTS = 1 << 7;

constexpr int32_t MEMORY_FREED = 1;
constexpr int32_t MEMORY_REUSED = 2;
constexpr int32_t MEMORY_CYCLE_RECLAIMED = 6;
constexpr int32_t MEMORY_ATOMIC_RC = 7;
constexpr int32_t MEMORY_LIVE_BYTES = 8;
constexpr int32_t MEMORY_MAX_RELEASE_SLICE = 10;
constexpr int32_t MEMORY_MAX_CYCLE_SLICE = 11;
constexpr int32_t MEMORY_REUSE_QUEUE_PROBES = 14;
constexpr int32_t MEMORY_READY_REUSE_HITS = 15;
constexpr int32_t MEMORY_CYCLE_ATTEMPTS = 17;
constexpr int32_t MEMORY_ARENAS_RELEASED = 20;
constexpr int32_t MEMORY_OWNED_TRANSFERS = 21;

[[noreturn]] void fail(const char* message) {
    std::fprintf(stderr, "FAIL: %s\n", message);
    std::exit(1);
}

void require(bool condition, const char* message) {
    if (!condition) fail(message);
}

uint64_t word(tlm::Object* object) {
    return static_cast<uint64_t>(reinterpret_cast<uintptr_t>(object));
}

extern "C" const char* __string_concat(const char*, const char*);
extern "C" const char* __string_show(const char*);
extern "C" int64_t __string_eq(const char*, const char*);
extern "C" int64_t __string_length(const char*);
extern "C" int64_t __string_utf8_byte_length(const char*);
extern "C" const char* __string_slice_unchecked(const char*, int64_t, int64_t);
extern "C" const char* tlm_string_from_utf8(const char*, int64_t);
extern "C" int64_t* __newref(int64_t);
extern "C" int64_t __readref(int64_t*);
extern "C" void __writeref(int64_t*, int64_t);
extern "C" int64_t* __newmutarray(int64_t, int64_t);
extern "C" int64_t __mutread(int64_t*, int64_t);
extern "C" void __mutwrite(int64_t*, int64_t, int64_t);
extern "C" int64_t __mutlength(int64_t*);

void registerLayouts() {
    static char widePlan[71] = {};
    for (size_t index = 0; index < 70; ++index) widePlan[index] = 'I';
    tlm_register_layout(REF_LAYOUT, 0, 1, LAYOUT_CYCLE_CANDIDATE,
        "test:ref", "S");
    tlm_register_layout(NODE_LAYOUT, 0, 1, 0, "test:node", "S");
    tlm_register_layout(LEAF_LAYOUT, 0, 0, 0, "test:leaf", "");
    tlm_register_layout(ARRAY_LAYOUT, 0, -1,
        LAYOUT_CYCLE_CANDIDATE | LAYOUT_VARIABLE_ARRAY
            | LAYOUT_STRONG_ELEMENTS,
        "test:strong-array", "");
    tlm_register_layout(COMPAT_REF_LAYOUT, 0, 1, 0,
        "runtime:ref:immediate", "I");
    tlm_register_layout(COMPAT_ARRAY_LAYOUT, 0, -1,
        LAYOUT_VARIABLE_ARRAY, "runtime:mut-array:immediate", "");
    tlm_register_layout(STRING_LAYOUT, 0, -1,
        LAYOUT_VARIABLE_STRING, "runtime:string", "");
    tlm_register_layout(WIDE_LAYOUT, 0, 70, 0,
        "test:wide", widePlan);
    tlm_register_layout(CHECKED_REF_LAYOUT, 0, 1,
        LAYOUT_CYCLE_CANDIDATE, "test:checked-ref", "C");
    tlm_register_layout(CHECKED_ARRAY_LAYOUT, 0, -1,
        LAYOUT_CYCLE_CANDIDATE | LAYOUT_VARIABLE_ARRAY
            | LAYOUT_CHECKED_ELEMENTS,
        "test:checked-array", "C");
    tlm_register_layout(ACYCLIC_ARRAY_LAYOUT, 0, -1,
        LAYOUT_VARIABLE_ARRAY | LAYOUT_STRONG_ELEMENTS,
        "test:acyclic-strong-array", "S");
}

void testExactReuseClasses() {
    tlm_memory_reset_counters();
    auto* pending = tlm_alloc_slow(NODE_LAYOUT, 1);
    tlm_set_field(pending, 0, 0);
    tlm_rc_dec(pending);
    auto* crossFunctionReuse = tlm_alloc_slow(NODE_LAYOUT, 1);
    require(crossFunctionReuse == pending,
        "a uniquely released exact-size cell was not reused before draining");
    tlm_rc_dec(crossFunctionReuse);
    tlm_memory_drain();

    auto* leaf = tlm_alloc_slow(LEAF_LAYOUT, 0);
    tlm_rc_dec(leaf);
    tlm_memory_drain();

    auto* node = tlm_alloc_slow(NODE_LAYOUT, 1);
    require(node != leaf,
        "an undersized released cell was reused for a larger object");
    auto* recycledLeaf = tlm_alloc_slow(LEAF_LAYOUT, 0);
    require(recycledLeaf == leaf,
        "an exact-size released cell was not reused");
    require(tlm_memory_counter(MEMORY_REUSED) >= 1,
        "exact-size reuse was not recorded");
    tlm_rc_dec(node);
    tlm_rc_dec(recycledLeaf);

    auto* wide = tlm_alloc_slow(WIDE_LAYOUT, 70);
    tlm_rc_dec(wide);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "large fixed-layout storage was not reclaimed");
}

void testLinearReuseOperation() {
    tlm_memory_reset_counters();

    auto* unique = tlm_alloc_slow(NODE_LAYOUT, 1);
    tlm_set_field(unique, 0, 0);
    const uint64_t reusedBefore = tlm_memory_counter(MEMORY_REUSED);
    auto* reused = tlm_reuse_or_alloc_known(unique, NODE_LAYOUT, 1);
    require(reused == unique,
        "a unique exact-size candidate was not reused in place");
    require(tlm_memory_counter(MEMORY_REUSED) == reusedBefore + 1,
        "direct linear reuse was not recorded");
    tlm_set_field(reused, 0, 0);
    tlm_rc_dec(reused);

    auto* shared = tlm_alloc_slow(NODE_LAYOUT, 1);
    tlm_set_field(shared, 0, 0);
    tlm_rc_inc(shared);
    auto* sharedFallback = tlm_reuse_or_alloc_known(
        shared, NODE_LAYOUT, 1);
    require(sharedFallback != shared,
        "a shared candidate was unsafely reused in place");
    tlm_set_field(sharedFallback, 0, 0);
    tlm_rc_dec(shared);
    tlm_rc_dec(sharedFallback);

    auto* wrongSize = tlm_alloc_slow(LEAF_LAYOUT, 0);
    auto* sizeFallback = tlm_reuse_or_alloc_known(
        wrongSize, NODE_LAYOUT, 1);
    require(sizeFallback != wrongSize,
        "a different-size candidate was unsafely reused in place");
    tlm_set_field(sizeFallback, 0, 0);
    tlm_rc_dec(sizeFallback);

    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "linear reuse fallbacks leaked live storage");
}

void testIndexedPendingReuse() {
    tlm_memory_drain();
    tlm_memory_reset_counters();
    tlm_memory_set_profile(1);
    tlm::Object* nodes[512] = {};
    tlm::Object* leaves[512] = {};
    for (size_t index = 0; index < 512; ++index) {
        nodes[index] = tlm_alloc_slow(NODE_LAYOUT, 1);
        tlm_set_field(nodes[index], 0, 0);
        leaves[index] = tlm_alloc_slow(LEAF_LAYOUT, 0);
    }
    for (size_t index = 0; index < 512; ++index) {
        tlm_rc_dec(nodes[index]);
        tlm_rc_dec(leaves[index]);
    }
    auto* reused = tlm_alloc_slow(NODE_LAYOUT, 1);
    require(tlm_memory_counter(MEMORY_READY_REUSE_HITS) == 1,
        "pending exact-size cell did not use the ready index");
    require(tlm_memory_counter(MEMORY_REUSE_QUEUE_PROBES) <= 2,
        "pending exact-size lookup scanned unrelated release work");
    tlm_set_field(reused, 0, 0);
    tlm_rc_dec(reused);
    tlm_memory_drain();
    tlm_memory_set_profile(0);
}

void testOwnedEdgeTransfers() {
    tlm_memory_drain();
    tlm_memory_reset_counters();

    auto* child = tlm_alloc_slow(LEAF_LAYOUT, 0);
    auto* parent = tlm_alloc_slow(NODE_LAYOUT, 1);
    tlm_set_field(parent, 0, word(child));
    auto* moved = reinterpret_cast<tlm::Object*>(static_cast<uintptr_t>(
        tlm_take_owned_field_known(parent, 0)));
    require(moved == child && tlm_get_field(parent, 0) == 0,
        "unique field ownership was not moved out of its container");
    tlm_rc_dec(parent);
    tlm_rc_dec(moved);

    auto* array = tlm_mutarray_alloc(ARRAY_LAYOUT, 1, 0, 8);
    auto* item = tlm_alloc_slow(LEAF_LAYOUT, 0);
    tlm_array_initialize_known(array, 0, word(item));
    tlm_rc_dec(item);
    auto* taken = static_cast<tlm::Object*>(tlm_array_take_known(array, 0));
    require(taken == item,
        "mutable slot ownership was not transferred to the caller");
    tlm_rc_dec(taken);
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(array));

    auto* next = tlm_alloc_slow(LEAF_LAYOUT, 0);
    auto* node = tlm_alloc_slow(NODE_LAYOUT, 1);
    tlm_set_field(node, 0, word(next));
    auto* linked = tlm_mutarray_alloc(ACYCLIC_ARRAY_LAYOUT, 1, 0, 8);
    tlm_array_initialize_known(linked, 0, word(node));
    tlm_array_replace_owned_field_acyclic_known(linked, 0, node, 0);
    require(tlm_get_field(node, 0) == 0
            && node->header.rc_state == 1,
        "linked slot replacement did not move the parent and child edges");
    auto* linkedItem = static_cast<tlm::Object*>(
        tlm_array_get_owned_known(linked, 0));
    require(linkedItem == next,
        "linked slot replacement installed the wrong child");
    tlm_array_replace_acyclic_known(linked, 0, 0);
    tlm_rc_dec_known(linkedItem);
    tlm_rc_dec_known(node);
    tlm_rc_dec_known(reinterpret_cast<tlm::Object*>(linked));

    auto* captured = tlm_alloc_slow(LEAF_LAYOUT, 0);
    auto* replacement = tlm_alloc_slow(NODE_LAYOUT, 1);
    tlm_set_field(replacement, 0, word(captured));
    auto* rebound = tlm_mutarray_alloc(ACYCLIC_ARRAY_LAYOUT, 1, 0, 8);
    tlm_array_initialize_known(rebound, 0, word(captured));
    tlm_array_replace_take_rebind_acyclic_known(
        rebound, 0, replacement, 0);
    auto* reboundItem = static_cast<tlm::Object*>(
        tlm_array_get_owned_known(rebound, 0));
    require(reboundItem == replacement
            && captured->header.rc_state == 1,
        "fresh aggregate did not rebind the old mutable-slot edge");
    tlm_array_replace_acyclic_known(rebound, 0, 0);
    tlm_rc_dec_known(reboundItem);
    tlm_rc_dec_known(reinterpret_cast<tlm::Object*>(rebound));
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_OWNED_TRANSFERS) >= 2,
        "owned field and slot transfers were not recorded");
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "owned edge transfer left live storage");
}

void testMemoryTightArenaReturn() {
    tlm_memory_drain();
    tlm_memory_reset_counters();
    tlm_memory_set_profile(3);
    auto* leaf = tlm_alloc_slow(LEAF_LAYOUT, 0);
    tlm_rc_dec(leaf);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_ARENAS_RELEASED) >= 1,
        "memory-tight profile did not return an empty arena");
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "memory-tight arena return left live storage");
    tlm_memory_set_profile(0);
}

void testCycleCollection() {
    tlm_memory_reset_counters();
    auto* reference = tlm_alloc_slow(REF_LAYOUT, 1);
    auto* node = tlm_alloc_slow(NODE_LAYOUT, 1);
    tlm_replace_field(reference, 0, word(node));
    tlm_replace_field(node, 0, word(reference));
    tlm_rc_dec(node);
    tlm_rc_dec(reference);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_CYCLE_RECLAIMED) >= 2,
        "localized trial deletion did not reclaim a two-object cycle");
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "cycle collection left live bytes");
}

void testStrongArrayBarrier() {
    tlm_memory_reset_counters();
    auto* leaf = tlm_alloc_slow(LEAF_LAYOUT, 0);
    auto* array = static_cast<tlm::Object*>(
        tlm_mutarray_alloc(ARRAY_LAYOUT, 2, 0, 8));
    tlm_array_replace(array, 0, word(leaf));
    tlm_rc_dec(leaf);
    auto* alias = static_cast<tlm::Object*>(tlm_array_get_owned(array, 0));
    tlm_array_replace(array, 0, 0);
    require(alias != nullptr, "strong array load lost its owned alias");
    tlm_rc_dec(alias);
    tlm_rc_dec(array);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "strong array or replaced element was not reclaimed");
}

void testKnownProviderArrayABI() {
    tlm_memory_reset_counters();
    auto* leaf = tlm_alloc_slow_known(LEAF_LAYOUT, 0);
    auto* array = static_cast<tlm::Object*>(
        tlm_mutarray_alloc(ARRAY_LAYOUT, 2, 0, 8));
    require(tlm_array_length_known(array) == 2,
        "known array length did not use the frozen provider layout");
    tlm_array_replace_known(array, 0, word(leaf));
    tlm_rc_dec_known(leaf);
    auto* alias = static_cast<tlm::Object*>(
        tlm_array_get_owned_known(array, 0));
    tlm_array_initialize_known(array, 1, word(alias));
    tlm_array_replace_known(array, 0, 0);
    tlm_array_replace_known(array, 1, 0);
    tlm_rc_dec_known(alias);

    auto* moved = tlm_alloc_slow_known(LEAF_LAYOUT, 0);
    tlm_array_replace_take_known(array, 0, word(moved));
    auto* movedAlias = static_cast<tlm::Object*>(
        tlm_array_get_owned_known(array, 0));
    require(movedAlias == moved,
        "consuming array replacement did not install the moved token");
    tlm_array_replace_known(array, 0, 0);
    tlm_rc_dec_known(movedAlias);

    tlm_rc_dec_known(array);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "known provider array ABI left owned storage live");
}

void testLiveMutationDefersCycleTrial() {
    tlm_memory_reset_counters();
    auto* array = static_cast<tlm::Object*>(
        tlm_mutarray_alloc(ARRAY_LAYOUT, 1, 0, 8));
    for (int index = 0; index < 128; ++index) {
        auto* leaf = tlm_alloc_slow(LEAF_LAYOUT, 0);
        tlm_array_replace(array, 0, word(leaf));
        tlm_rc_dec(leaf);
    }
    for (int index = 0; index < 128; ++index) {
        tlm_rc_inc(array);
        tlm_rc_dec(array);
    }
    tlm_array_replace(array, 0, 0);
    require(tlm_memory_counter(MEMORY_MAX_CYCLE_SLICE) == 0,
        "live mutable writes performed eager cycle trials");
    tlm_rc_dec(array);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "deferred-cycle mutation test left live storage");
}

void testOwnedOpaqueFieldLoad() {
    tlm_memory_reset_counters();
    auto* leaf = tlm_alloc_slow(LEAF_LAYOUT, 0);
    auto* opaque = tlm_alloc_slow(COMPAT_REF_LAYOUT, 1);
    tlm_set_field(opaque, 0, word(leaf));

    auto* alias = reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(tlm_get_owned_field(opaque, 0)));
    require(alias == leaf && (leaf->header.rc_state & 0x1fffffffU) == 2,
        "owned load from an opaque field did not acquire a reference");
    tlm_rc_dec(alias);
    require((leaf->header.rc_state & 0x1fffffffU) == 1,
        "dropping an opaque-field alias consumed the original owner");

    tlm_rc_dec(leaf);
    tlm_rc_dec(opaque);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "opaque owned-load test left live storage");
}

void testCheckedOpaqueStorage() {
    tlm_memory_reset_counters();
    auto* reference = tlm_alloc_slow(CHECKED_REF_LAYOUT, 1);
    tlm_replace_field(reference, 0, 42);
    require(tlm_get_owned_field(reference, 0) == 42,
        "checked reference did not preserve an immediate word");

    auto* leaf = tlm_alloc_slow(LEAF_LAYOUT, 0);
    tlm_replace_field(reference, 0, word(leaf));
    tlm_rc_dec(leaf);
    auto* referenceAlias = reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(tlm_get_owned_field(reference, 0)));
    tlm_replace_field(reference, 0, 7);
    require(referenceAlias == leaf,
        "checked reference replacement invalidated an owned alias");
    tlm_rc_dec(referenceAlias);
    tlm_rc_dec(reference);

    auto* array = static_cast<tlm::Object*>(
        tlm_mutarray_alloc(CHECKED_ARRAY_LAYOUT, 2, 42, 8));
    require(reinterpret_cast<uintptr_t>(tlm_array_get_owned(array, 0)) == 42,
        "checked array did not preserve an immediate word");
    auto* arrayLeaf = tlm_alloc_slow(LEAF_LAYOUT, 0);
    tlm_array_replace(array, 0, word(arrayLeaf));
    tlm_rc_dec(arrayLeaf);
    auto* arrayAlias = static_cast<tlm::Object*>(
        tlm_array_get_owned(array, 0));
    tlm_array_replace(array, 0, 9);
    require(arrayAlias == arrayLeaf,
        "checked array replacement invalidated an owned alias");
    tlm_rc_dec(arrayAlias);
    tlm_rc_dec(array);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "checked opaque storage left live managed values");
}

void testLowLatencyBudget() {
    tlm_memory_reset_counters();
    tlm_memory_set_profile(2);
    tlm::Object* root = nullptr;
    for (int index = 0; index < 128; ++index) {
        auto* next = tlm_alloc_slow(NODE_LAYOUT, 1);
        tlm_replace_field(next, 0, word(root));
        tlm_rc_dec(root);
        root = next;
    }
    tlm_rc_dec(root);
    require(tlm_memory_counter(MEMORY_MAX_RELEASE_SLICE) <= 8,
        "low-latency release work exceeded its bounded slice");
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_FREED) >= 128,
        "bounded release queue did not drain the complete chain");
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "bounded release queue left live chain storage");
    auto* recycled = tlm_alloc_slow(NODE_LAYOUT, 1);
    require(tlm_memory_counter(MEMORY_REUSED) >= 1,
        "compatible released storage was not reused");
    tlm_rc_dec(recycled);
    tlm_memory_drain();
    tlm_memory_set_profile(0);
}

void testSharedAtomicRC() {
    tlm_memory_reset_counters();
    auto* leaf = tlm_alloc_slow(LEAF_LAYOUT, 0);
    tlm_rc_promote_shared(leaf);
    tlm_rc_inc(leaf);
    tlm_rc_dec(leaf);
    tlm_rc_dec(leaf);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_ATOMIC_RC) >= 3,
        "shared object did not use atomic reference counting");
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "shared object was not reclaimed");
}

void testManagedCompatibilityABI() {
    tlm_memory_reset_counters();
    auto* reference = __newref(3);
    __writeref(reference, 9);
    require(__readref(reference) == 9,
        "first-class reference ABI did not use the managed reference layout");

    auto* array = __newmutarray(3, 7);
    __mutwrite(array, 1, 11);
    require(__mutlength(array) == 3 && __mutread(array, 1) == 11,
        "first-class mutable-array ABI did not use managed storage");

    tlm_rc_dec(reinterpret_cast<tlm::Object*>(reference));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(array));
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "compatibility reference or array escaped managed reclamation");
}

void testManagedStrings() {
    tlm_memory_reset_counters();
    tlm_rc_inc(reinterpret_cast<tlm::Object*>(
        const_cast<char*>("immortal-literal")));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(
        const_cast<char*>("immortal-literal")));
    const char* tuple = tlm_string_from_utf8("tuple", 5);
    const char* lambda = tlm_string_from_utf8("-lambda", 7);
    const char* expected = tlm_string_from_utf8("tuple-lambda", 12);
    const char* shownExpected = tlm_string_from_utf8("\"tuple-lambda\"", 14);
    const char unicodeBytes[] = {'A', static_cast<char>(0xCE),
        static_cast<char>(0xBB), '\0', static_cast<char>(0xF0),
        static_cast<char>(0x9F), static_cast<char>(0x98),
        static_cast<char>(0x80)};
    const char* unicode = tlm_string_from_utf8(unicodeBytes, 8);
    const char* unicodeSliceExpected = tlm_string_from_utf8(
        unicodeBytes + 1, 3);
    const char* joined = __string_concat(tuple, lambda);
    const char* shown = __string_show(joined);
    const char* unicodeSlice = __string_slice_unchecked(unicode, 1, 3);
    require(__string_eq(joined, expected) == 1,
        "managed string content did not preserve the string ABI");
    require(__string_eq(shown, shownExpected) == 1,
        "managed string operation did not accept another managed string");
    require(__string_length(unicode) == 4
            && __string_utf8_byte_length(unicode) == 8,
        "managed string metadata did not distinguish scalars and UTF-8 bytes");
    require(__string_eq(unicodeSlice, unicodeSliceExpected) == 1,
        "managed scalar slicing did not preserve Unicode or embedded NUL");
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(
        const_cast<char*>(unicodeSlice)));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(
        const_cast<char*>(unicodeSliceExpected)));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(const_cast<char*>(unicode)));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(const_cast<char*>(shown)));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(const_cast<char*>(joined)));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(const_cast<char*>(shownExpected)));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(const_cast<char*>(expected)));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(const_cast<char*>(lambda)));
    tlm_rc_dec(reinterpret_cast<tlm::Object*>(const_cast<char*>(tuple)));
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "managed dynamic strings were not reclaimed");
}

void testLargeCycleFinalDrain() {
    tlm_memory_reset_counters();
    tlm_memory_set_profile(2);
    constexpr size_t count = 256;
    tlm::Object* nodes[count] = {};
    for (size_t index = 0; index < count; ++index) {
        nodes[index] = tlm_alloc_slow(REF_LAYOUT, 1);
    }
    for (size_t index = 0; index < count; ++index) {
        tlm_replace_field(nodes[index], 0, word(nodes[(index + 1) % count]));
    }
    for (auto* node : nodes) tlm_rc_dec(node);
    require(tlm_memory_counter(MEMORY_MAX_CYCLE_SLICE) <= 8,
        "low-latency cycle safe points exceeded their bounded slice");
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_CYCLE_RECLAIMED) >= count,
        "final drain did not finish a cycle larger than the normal slice");
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "large localized cycle left live storage");
    tlm_memory_set_profile(0);
}

void testAcyclicMutationStaysUntracked() {
    tlm_memory_reset_counters();
    auto* first = tlm_alloc_slow(LEAF_LAYOUT, 0);
    auto* second = tlm_alloc_slow(LEAF_LAYOUT, 0);
    auto* array = static_cast<tlm::Object*>(
        tlm_mutarray_alloc(ACYCLIC_ARRAY_LAYOUT, 1, 0, 8));
    tlm_array_replace_take_acyclic_known(array, 0, word(first));
    tlm_array_replace_take_acyclic_known(array, 0, word(second));
    tlm_rc_dec_known(array);
    tlm_memory_drain();
    require(tlm_memory_counter(MEMORY_CYCLE_ATTEMPTS) == 0,
        "acyclic mutable storage re-entered cycle tracking");
    require(tlm_memory_counter(MEMORY_LIVE_BYTES) == 0,
        "acyclic mutable storage leaked after ownership transfers");
}

} // namespace

int main() {
    registerLayouts();
    testExactReuseClasses();
    testLinearReuseOperation();
    testIndexedPendingReuse();
    testOwnedEdgeTransfers();
    testMemoryTightArenaReturn();
    testCycleCollection();
    testStrongArrayBarrier();
    testKnownProviderArrayABI();
    testLiveMutationDefersCycleTrial();
    testOwnedOpaqueFieldLoad();
    testCheckedOpaqueStorage();
    testLowLatencyBudget();
    testSharedAtomicRC();
    testManagedCompatibilityABI();
    testManagedStrings();
    testLargeCycleFinalDrain();
    testAcyclicMutationStaysUntracked();
    std::puts("PASS: native memory runtime (17 checks)");
    return 0;
}
