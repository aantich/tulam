// tulam Runtime System - Implementation
#include "tlm_runtime.hpp"
#include <algorithm>
#include <cerrno>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <limits>
#include <new>
#include <sys/stat.h>

// ---- Allocation (bump-pointer arena with free lists) ----

// Exported arena globals for inline bump allocation from LLVM IR
extern "C" char* tlm_arena_ptr  = nullptr;
extern "C" char* tlm_arena_end  = nullptr;
extern "C" uint64_t tlm_arena_live = 0;
static char* arena_base = nullptr;
struct ArenaRange {
    char* begin;
    char* end;
    uint64_t live_objects;
};
static ArenaRange* arena_ranges = nullptr;
static size_t arena_range_count = 0;
static size_t arena_range_capacity = 0;
static int32_t memory_profile = 0; // balanced

static size_t arenaSizeForProfile() {
    switch (memory_profile) {
        case 1: return 64 * 1024 * 1024; // throughput
        case 2: return 4 * 1024 * 1024;  // low latency
        case 3: return 1 * 1024 * 1024;  // memory tight
        default: return 16 * 1024 * 1024; // balanced
    }
}

struct RuntimeArray {
    tlm::Header header;
    int64_t length;
    int64_t element_bytes;
    unsigned char payload[];
};
static_assert(offsetof(RuntimeArray, payload) == 24,
    "managed array payload offset must match LLVM lowering");

struct RuntimeString {
    tlm::Header header;
    int64_t byte_length;
    int64_t scalar_length;
    uint64_t stable_hash;
    char payload[];
};
static_assert(offsetof(RuntimeString, payload) == 32,
    "managed string payload offset must remain stable");

struct ExternalAllocation {
    tlm::Object* object;
    size_t bytes;
    ExternalAllocation* next;
};
static ExternalAllocation** external_buckets = nullptr;
static size_t external_bucket_count = 0;
static size_t external_allocation_count = 0;

struct LayoutDescriptor {
    uint16_t semantic_tag;
    int32_t field_count;
    uint32_t flags;
    const char* identity;
    const char* field_plan;
};

struct LayoutEntry {
    uint32_t layout_id;
    LayoutDescriptor descriptor;
};

static LayoutEntry* layout_descriptors = nullptr;
static size_t layout_descriptor_count = 0;
static size_t layout_descriptor_capacity = 0;
static volatile bool layout_table_locked = false;

// Layouts are immutable after registration. This append-only index publishes
// complete descriptors with a release store, so readers need neither the
// registration lock nor platform thread-local storage. Collisions probe to a
// fresh slot and published entries are never moved or overwritten.
static constexpr size_t FAST_LAYOUT_CAPACITY = 4096;
struct FastLayoutEntry {
    uint32_t layout_id;
    LayoutDescriptor descriptor;
};
static FastLayoutEntry fast_layouts[FAST_LAYOUT_CAPACITY] = {};

static constexpr uint32_t LAYOUT_CYCLE_CANDIDATE = 1u << 0;
static constexpr uint32_t LAYOUT_VARIABLE_ARRAY = 1u << 4;
static constexpr uint32_t LAYOUT_STRONG_ELEMENTS = 1u << 5;
static constexpr uint32_t LAYOUT_VARIABLE_STRING = 1u << 6;
static constexpr uint32_t LAYOUT_CHECKED_ELEMENTS = 1u << 7;
static constexpr uint32_t RC_CYCLE_TRACKED = 1u << 29;
static constexpr uint32_t RC_SHARED = 1u << 30;
static constexpr uint32_t RC_PERSISTENT = 1u << 31;
static constexpr uint32_t RC_COUNT_MASK = (1u << 29) - 1;

static bool hasOwnedArrayElements(const LayoutDescriptor& descriptor) {
    return (descriptor.flags
        & (LAYOUT_STRONG_ELEMENTS | LAYOUT_CHECKED_ELEMENTS)) != 0;
}

static bool hasCheckedArrayElements(const LayoutDescriptor& descriptor) {
    return (descriptor.flags & LAYOUT_CHECKED_ELEMENTS) != 0;
}

enum MemoryCounter : int32_t {
    MEMORY_ALLOCATED = 0,
    MEMORY_FREED = 1,
    MEMORY_REUSED = 2,
    MEMORY_RETAINS = 3,
    MEMORY_RELEASES = 4,
    MEMORY_CYCLE_BUFFERED = 5,
    MEMORY_CYCLE_RECLAIMED = 6,
    MEMORY_ATOMIC_RC = 7,
    MEMORY_LIVE_BYTES = 8,
    MEMORY_PEAK_LIVE_BYTES = 9,
    MEMORY_MAX_RELEASE_SLICE = 10,
    MEMORY_MAX_CYCLE_SLICE = 11,
    MEMORY_PENDING_RELEASE = 12,
    MEMORY_PEAK_PENDING_RELEASE = 13,
    MEMORY_REUSE_QUEUE_PROBES = 14,
    MEMORY_READY_REUSE_HITS = 15,
    MEMORY_CHECKED_RC = 16,
    MEMORY_CYCLE_ATTEMPTS = 17,
    MEMORY_CYCLE_DEFERRED = 18,
    MEMORY_PUBLICATIONS = 19,
    MEMORY_ARENAS_RELEASED = 20,
    MEMORY_OWNED_TRANSFERS = 21,
    MEMORY_COUNTER_COUNT = 22
};

static uint64_t memory_counters[MEMORY_COUNTER_COUNT] = {};

static void addCounter(MemoryCounter counter, uint64_t amount = 1) {
#if defined(TULAM_MEMORY_INSTRUMENT)
    memory_counters[static_cast<size_t>(counter)] += amount;
#else
    (void)counter;
    (void)amount;
#endif
}

static void noteMaximum(MemoryCounter counter, uint64_t value) {
#if defined(TULAM_MEMORY_INSTRUMENT)
    if (value > memory_counters[static_cast<size_t>(counter)]) {
        memory_counters[static_cast<size_t>(counter)] = value;
    }
#else
    (void)counter;
    (void)value;
#endif
}

static void noteAllocation(size_t bytes, bool reused) {
#if defined(TULAM_MEMORY_INSTRUMENT)
    addCounter(MEMORY_ALLOCATED);
    if (reused) addCounter(MEMORY_REUSED);
    addCounter(MEMORY_LIVE_BYTES, bytes);
    if (memory_counters[MEMORY_LIVE_BYTES]
            > memory_counters[MEMORY_PEAK_LIVE_BYTES]) {
        memory_counters[MEMORY_PEAK_LIVE_BYTES]
            = memory_counters[MEMORY_LIVE_BYTES];
    }
#else
    (void)bytes;
    (void)reused;
#endif
}

static void noteFree(size_t bytes) {
#if defined(TULAM_MEMORY_INSTRUMENT)
    addCounter(MEMORY_FREED);
    const uint64_t live = memory_counters[MEMORY_LIVE_BYTES];
    memory_counters[MEMORY_LIVE_BYTES] = live >= bytes ? live - bytes : 0;
#else
    (void)bytes;
#endif
}

static void lockLayoutTable() {
    while (__atomic_test_and_set(&layout_table_locked, __ATOMIC_ACQUIRE)) {}
}

static void unlockLayoutTable() {
    __atomic_clear(&layout_table_locked, __ATOMIC_RELEASE);
}

static const LayoutEntry* findLayoutUnlocked(uint32_t layout_id) {
    for (size_t index = 0; index < layout_descriptor_count; ++index) {
        if (layout_descriptors[index].layout_id == layout_id) {
            return &layout_descriptors[index];
        }
    }
    return nullptr;
}

static size_t fastLayoutStart(uint32_t layout_id) {
    return (static_cast<size_t>(layout_id) * 2654435761u)
        & (FAST_LAYOUT_CAPACITY - 1);
}

static const LayoutDescriptor* findFastLayout(uint32_t layout_id) {
    if (layout_id == 0) return nullptr;
    const size_t start = fastLayoutStart(layout_id);
    for (size_t offset = 0; offset < FAST_LAYOUT_CAPACITY; ++offset) {
        const FastLayoutEntry& entry =
            fast_layouts[(start + offset) & (FAST_LAYOUT_CAPACITY - 1)];
        const uint32_t published =
            __atomic_load_n(&entry.layout_id, __ATOMIC_ACQUIRE);
        if (published == layout_id) return &entry.descriptor;
        if (published == 0) return nullptr;
    }
    return nullptr;
}

static bool hasRegisteredHeader(const tlm::Object* object) {
    if (!object) return false;
    uint32_t layout_id = 0;
    std::memcpy(&layout_id, &object->header.layout_id, sizeof(layout_id));
    return findFastLayout(layout_id) != nullptr;
}

static void publishFastLayout(uint32_t layout_id,
                              const LayoutDescriptor& descriptor) {
    if (layout_id == 0) return;
    const size_t start = fastLayoutStart(layout_id);
    for (size_t offset = 0; offset < FAST_LAYOUT_CAPACITY; ++offset) {
        FastLayoutEntry& entry =
            fast_layouts[(start + offset) & (FAST_LAYOUT_CAPACITY - 1)];
        const uint32_t published =
            __atomic_load_n(&entry.layout_id, __ATOMIC_RELAXED);
        if (published == layout_id) return;
        if (published == 0) {
            entry.descriptor = descriptor;
            __atomic_store_n(&entry.layout_id, layout_id, __ATOMIC_RELEASE);
            return;
        }
    }
}

static LayoutDescriptor descriptorCopy(uint32_t layout_id,
                                       int32_t fallback_fields = -1) {
    if (const LayoutDescriptor* descriptor = findFastLayout(layout_id)) {
        return *descriptor;
    }
    lockLayoutTable();
    const LayoutEntry* found = findLayoutUnlocked(layout_id);
    const LayoutDescriptor result = found
        ? found->descriptor
        : LayoutDescriptor {
            static_cast<uint16_t>(layout_id & 0xffffu), fallback_fields, 0,
            nullptr, nullptr
        };
    unlockLayoutTable();
    return result;
}

static bool sameText(const char* left, const char* right) {
    if (left == right) return true;
    if (!left || !right) return false;
    return std::strcmp(left, right) == 0;
}

static uint32_t layoutIdByIdentity(const char* identity) {
    lockLayoutTable();
    uint32_t result = 0;
    for (size_t index = 0; index < layout_descriptor_count; ++index) {
        if (sameText(layout_descriptors[index].descriptor.identity, identity)) {
            result = layout_descriptors[index].layout_id;
            break;
        }
    }
    unlockLayoutTable();
    return result;
}

static uint32_t requiredLayoutId(const char* identity) {
    const uint32_t layout_id = layoutIdByIdentity(identity);
    if (layout_id == 0) {
        std::fprintf(stderr,
            "tulam: required runtime layout '%s' is not registered\n", identity);
        std::abort();
    }
    return layout_id;
}

static void appendLayout(uint32_t layout_id, const LayoutDescriptor& descriptor) {
    if (layout_descriptor_count == layout_descriptor_capacity) {
        const size_t next_capacity = layout_descriptor_capacity == 0
            ? 64 : layout_descriptor_capacity * 2;
        void* storage = std::realloc(layout_descriptors,
            next_capacity * sizeof(LayoutEntry));
        if (!storage) {
            std::fprintf(stderr, "tulam: out of memory registering layouts\n");
            std::abort();
        }
        layout_descriptors = static_cast<LayoutEntry*>(storage);
        layout_descriptor_capacity = next_capacity;
    }
    layout_descriptors[layout_descriptor_count++] = LayoutEntry {
        layout_id, descriptor
    };
}

extern "C" void tlm_register_layout(int32_t raw_layout_id,
                                      int32_t semantic_tag,
                                      int32_t field_count,
                                      int32_t flags,
                                      const char* identity,
                                      const char* field_plan) {
    const uint32_t layout_id = static_cast<uint32_t>(raw_layout_id);
    const char* stable_identity = identity ? identity : "<unnamed>";
    const char* stable_field_plan = field_plan ? field_plan : "";
    if (field_count >= 0
            && std::strlen(stable_field_plan) != static_cast<size_t>(field_count)) {
        std::fprintf(stderr,
            "tulam: layout '%s' has %d fields but an ownership plan of length %zu\n",
            stable_identity, field_count, std::strlen(stable_field_plan));
        std::abort();
    }
    lockLayoutTable();
    const LayoutEntry* found = findLayoutUnlocked(layout_id);
    if (found) {
        const auto& existing = found->descriptor;
        if (!sameText(existing.identity, stable_identity)
                || existing.semantic_tag != static_cast<uint16_t>(semantic_tag)
                || existing.field_count != field_count
                || existing.flags != static_cast<uint32_t>(flags)
                || !sameText(existing.field_plan, stable_field_plan)) {
            std::fprintf(stderr,
                "tulam: conflicting layout id %u for '%s' and '%s'\n",
                layout_id, existing.identity, stable_identity);
            unlockLayoutTable();
            std::abort();
        }
        unlockLayoutTable();
        return;
    }
    const LayoutDescriptor descriptor {
        static_cast<uint16_t>(semantic_tag), field_count,
        static_cast<uint32_t>(flags), stable_identity, stable_field_plan
    };
    appendLayout(layout_id, descriptor);
    publishFastLayout(layout_id, descriptor);
    unlockLayoutTable();
}

// Exact 8-byte size classes. Reusing threshold buckets would be unsound: a
// smaller cell in a bucket cannot safely satisfy a larger allocation from the
// same bucket.
static constexpr size_t MAX_REUSED_OBJECT_BYTES = 512;
static constexpr int NUM_SIZE_CLASSES =
    static_cast<int>(MAX_REUSED_OBJECT_BYTES / 8);
struct FreeCell {
    FreeCell* next;
};
static FreeCell* free_lists[NUM_SIZE_CLASSES] = {};
extern "C" uint64_t tlm_free_class_mask = 0;

static int sizeClass(size_t size) {
    if (size < 8 || size > MAX_REUSED_OBJECT_BYTES || (size & 7) != 0) {
        return -1;
    }
    return static_cast<int>(size / 8) - 1;
}

static bool hasPendingReleasedClass(int size_class);
static ArenaRange* findArenaAllocation(const tlm::Object* object);

static void removeFreeCellsInRange(const ArenaRange& range) {
    for (int size_class = 0; size_class < NUM_SIZE_CLASSES; ++size_class) {
        FreeCell** link = &free_lists[size_class];
        while (*link) {
            const uintptr_t address = reinterpret_cast<uintptr_t>(*link);
            if (address >= reinterpret_cast<uintptr_t>(range.begin)
                    && address < reinterpret_cast<uintptr_t>(range.end)) {
                *link = (*link)->next;
            } else {
                link = &(*link)->next;
            }
        }
        if (!free_lists[size_class]
                && !hasPendingReleasedClass(size_class)) {
            tlm_free_class_mask &= ~(uint64_t{1} << size_class);
        }
    }
}

static void noteArenaAllocation(tlm::Object* object) {
    ArenaRange* range = findArenaAllocation(object);
    if (!range) return;
    if (range->begin == arena_base) {
        ++tlm_arena_live;
        range->live_objects = tlm_arena_live;
    } else {
        ++range->live_objects;
    }
}

static void noteArenaFree(tlm::Object* object) {
    ArenaRange* range = findArenaAllocation(object);
    if (!range) return;
    const size_t range_index = static_cast<size_t>(range - arena_ranges);
    uint64_t& live = range->begin == arena_base
        ? tlm_arena_live : range->live_objects;
    if (live == 0) {
        std::fprintf(stderr, "tulam: arena live-object underflow\n");
        std::abort();
    }
    --live;
    range->live_objects = live;
    if (live != 0 || memory_profile != 3) return;

    const ArenaRange empty = *range;
    removeFreeCellsInRange(empty);
    if (empty.begin == arena_base) {
        arena_base = nullptr;
        tlm_arena_ptr = nullptr;
        tlm_arena_end = nullptr;
        tlm_arena_live = 0;
    }
    std::free(empty.begin);
    if (range_index + 1 < arena_range_count) {
        std::memmove(arena_ranges + range_index,
            arena_ranges + range_index + 1,
            (arena_range_count - range_index - 1) * sizeof(ArenaRange));
    }
    --arena_range_count;
    addCounter(MEMORY_ARENAS_RELEASED);
}

static tlm::Object* takeReleasedCell(size_t size, uint32_t layout_id,
                                     int32_t field_count, bool clear_fields);

static size_t externalBucketIndex(tlm::Object* object, size_t bucket_count) {
    uintptr_t value = reinterpret_cast<uintptr_t>(object) >> 3;
    value ^= value >> 17;
    value *= static_cast<uintptr_t>(0xed5ad4bbU);
    value ^= value >> 11;
    return static_cast<size_t>(value) & (bucket_count - 1);
}

static void zeroPointerTable(void* storage, size_t count) {
    volatile uintptr_t* words = static_cast<volatile uintptr_t*>(storage);
    for (size_t index = 0; index < count; ++index) words[index] = 0;
}

static void resizeExternalBuckets(size_t next_count) {
    auto** next = static_cast<ExternalAllocation**>(
        std::malloc(next_count * sizeof(ExternalAllocation*)));
    if (!next) {
        std::fprintf(stderr,
            "tulam: out of memory growing external allocation index\n");
        std::abort();
    }
    zeroPointerTable(next, next_count);
    for (size_t bucket = 0; bucket < external_bucket_count; ++bucket) {
        ExternalAllocation* entry = external_buckets[bucket];
        while (entry) {
            ExternalAllocation* following = entry->next;
            const size_t index = externalBucketIndex(entry->object, next_count);
            entry->next = next[index];
            next[index] = entry;
            entry = following;
        }
    }
    std::free(external_buckets);
    external_buckets = next;
    external_bucket_count = next_count;
}

static ExternalAllocation* findExternalAllocation(tlm::Object* object) {
    if (external_bucket_count == 0) return nullptr;
    ExternalAllocation* entry = external_buckets[
        externalBucketIndex(object, external_bucket_count)];
    while (entry && entry->object != object) entry = entry->next;
    return entry;
}

static void registerExternalAllocation(tlm::Object* object, size_t bytes) {
    if (external_bucket_count == 0) resizeExternalBuckets(256);
    if ((external_allocation_count + 1) * 4 > external_bucket_count * 3) {
        resizeExternalBuckets(external_bucket_count * 2);
    }
    const size_t index = externalBucketIndex(object, external_bucket_count);
    auto* entry = static_cast<ExternalAllocation*>(
        std::malloc(sizeof(ExternalAllocation)));
    if (!entry) {
        std::fprintf(stderr,
            "tulam: out of memory tracking external allocation\n");
        std::abort();
    }
    *entry = ExternalAllocation { object, bytes, external_buckets[index] };
    external_buckets[index] = entry;
    ++external_allocation_count;
}

static size_t unregisterExternalAllocation(tlm::Object* object) {
    if (external_bucket_count == 0) return 0;
    const size_t index = externalBucketIndex(object, external_bucket_count);
    ExternalAllocation** link = &external_buckets[index];
    while (*link && (*link)->object != object) link = &(*link)->next;
    if (!*link) return 0;
    ExternalAllocation* found = *link;
    const size_t bytes = found->bytes;
    *link = found->next;
    std::free(found);
    --external_allocation_count;
    return bytes;
}

static ArenaRange* findArenaAllocation(const tlm::Object* object) {
    const auto* address = reinterpret_cast<const char*>(object);
    const uintptr_t numeric_address = reinterpret_cast<uintptr_t>(address);
    size_t low = 0;
    size_t high = arena_range_count;
    while (low < high) {
        const size_t middle = low + (high - low) / 2;
        if (reinterpret_cast<uintptr_t>(arena_ranges[middle].begin)
                <= numeric_address) low = middle + 1;
        else high = middle;
    }
    if (low == 0) return nullptr;
    ArenaRange* candidate = &arena_ranges[low - 1];
    return numeric_address >= reinterpret_cast<uintptr_t>(candidate->begin)
        && numeric_address < reinterpret_cast<uintptr_t>(candidate->end)
        ? candidate : nullptr;
}

static void registerArenaRange(char* begin, size_t bytes) {
    if (arena_range_count == arena_range_capacity) {
        const size_t next_capacity = arena_range_capacity == 0
            ? 8 : arena_range_capacity * 2;
        void* next = std::realloc(arena_ranges,
            next_capacity * sizeof(ArenaRange));
        if (!next) {
            std::fprintf(stderr, "tulam: out of memory tracking arenas\n");
            std::abort();
        }
        arena_ranges = static_cast<ArenaRange*>(next);
        arena_range_capacity = next_capacity;
    }
    size_t position = 0;
    while (position < arena_range_count
            && reinterpret_cast<uintptr_t>(arena_ranges[position].begin)
                < reinterpret_cast<uintptr_t>(begin)) ++position;
    if (position < arena_range_count) {
        std::memmove(arena_ranges + position + 1,
            arena_ranges + position,
            (arena_range_count - position) * sizeof(ArenaRange));
    }
    arena_ranges[position] = ArenaRange { begin, begin + bytes, 0 };
    ++arena_range_count;
}

static bool isArenaAllocation(const tlm::Object* object) {
    return findArenaAllocation(object) != nullptr;
}

// Slow path: called when arena is exhausted or exact-size reuse is available.
// Compiler-owned inline allocations initialize every field themselves and use
// the non-clearing variant so their fast and slow paths have identical
// semantics. Opaque/public allocation remains defensively zero-initialized.
static tlm::Object* allocateSlow(int32_t raw_layout_id, int32_t num_fields,
                                 bool clear_fields) {
    const uint32_t layout_id = static_cast<uint32_t>(raw_layout_id);
    const auto descriptor = descriptorCopy(layout_id, num_fields);
    if (descriptor.field_count >= 0 && descriptor.field_count != num_fields) {
        std::fprintf(stderr, "tulam: layout %u expected %d fields, got %d\n",
            layout_id, descriptor.field_count, num_fields);
        std::abort();
    }
    size_t size = tlm::objectSize(num_fields);
    // Align to 8 bytes
    size = (size + 7) & ~static_cast<size_t>(7);

    // Check free list first
    int sc = sizeClass(size);
    if (sc >= 0) {
        if (auto* reused = takeReleasedCell(
                size, layout_id, num_fields, clear_fields)) {
            return reused;
        }
    }
    if (sc >= 0 && free_lists[sc]) {
        FreeCell* cell = free_lists[sc];
        auto* obj = reinterpret_cast<tlm::Object*>(cell);
        free_lists[sc] = cell->next;
        if (!free_lists[sc] && !hasPendingReleasedClass(sc)) {
            tlm_free_class_mask &= ~(uint64_t{1} << sc);
        }
        new (&obj->header) tlm::Header(layout_id);
        if (clear_fields && num_fields > 0) {
            std::memset(obj->fields, 0, static_cast<size_t>(num_fields) * sizeof(uint64_t));
        }
        noteArenaAllocation(obj);
        noteAllocation(size, true);
        return obj;
    }

    // Larger fixed layouts are individually reclaimable instead of consuming
    // arena space that can never return to a compatible exact-size free list.
    if (sc < 0) {
        auto* obj = static_cast<tlm::Object*>(std::malloc(size));
        if (!obj) {
            std::fprintf(stderr, "tulam: out of memory allocating %zu bytes\n", size);
            std::exit(1);
        }
        registerExternalAllocation(obj, size);
        new (&obj->header) tlm::Header(layout_id);
        if (clear_fields && num_fields > 0) {
            std::memset(obj->fields, 0,
                static_cast<size_t>(num_fields) * sizeof(uint64_t));
        }
        noteAllocation(size, false);
        return obj;
    }

    // Allocate new arena if needed
    if (!arena_base || tlm_arena_ptr + size > tlm_arena_end) {
        if (arena_base) {
            ArenaRange* current = findArenaAllocation(
                reinterpret_cast<tlm::Object*>(arena_base));
            if (current) current->live_objects = tlm_arena_live;
        }
        const size_t arena_size = arenaSizeForProfile();
        arena_base = static_cast<char*>(std::malloc(arena_size));
        if (!arena_base) {
            std::fprintf(stderr, "tulam: out of memory (arena %zu bytes)\n",
                arena_size);
            std::exit(1);
        }
        tlm_arena_ptr = arena_base;
        tlm_arena_end = arena_base + arena_size;
        tlm_arena_live = 0;
        registerArenaRange(arena_base, arena_size);
    }

    auto* obj = reinterpret_cast<tlm::Object*>(tlm_arena_ptr);
    tlm_arena_ptr += size;
    ++tlm_arena_live;
    ArenaRange* current = findArenaAllocation(obj);
    if (current) current->live_objects = tlm_arena_live;

    new (&obj->header) tlm::Header(layout_id);
    if (clear_fields && num_fields > 0) {
        std::memset(obj->fields, 0, static_cast<size_t>(num_fields) * sizeof(uint64_t));
    }
    noteAllocation(size, false);
    return obj;
}

extern "C" tlm::Object* tlm_alloc_slow(int32_t raw_layout_id,
                                          int32_t num_fields) {
    return allocateSlow(raw_layout_id, num_fields, true);
}

extern "C" tlm::Object* tlm_alloc_slow_known(int32_t raw_layout_id,
                                                int32_t num_fields) {
    return allocateSlow(raw_layout_id, num_fields, false);
}

// Backward-compatible wrapper (calls slow path)
extern "C" tlm::Object* tlm_alloc(int32_t layout_id, int32_t num_fields) {
    return tlm_alloc_slow(layout_id, num_fields);
}

// Free an object back to its size-class free list
extern "C" void tlm_free(tlm::Object* obj) {
    if (!obj) return;
    const auto descriptor = descriptorCopy(obj->header.layout_id);
    const size_t external_bytes = isArenaAllocation(obj)
        ? 0 : unregisterExternalAllocation(obj);
    if (external_bytes != 0) {
        obj->header.layout_id = 0;
        obj->header.rc_state = 0;
        noteFree(external_bytes);
        std::free(obj);
        return;
    }
    if (descriptor.flags & (LAYOUT_VARIABLE_ARRAY | LAYOUT_VARIABLE_STRING)) return;
    if (descriptor.field_count < 0) return;
    size_t size = tlm::objectSize(descriptor.field_count);
    size = (size + 7) & ~static_cast<size_t>(7);
    noteFree(size);
    int sc = sizeClass(size);
    if (sc >= 0) {
        obj->header.layout_id = 0;
        obj->header.rc_state = 0;
        auto* cell = reinterpret_cast<FreeCell*>(obj);
        cell->next = free_lists[sc];
        free_lists[sc] = cell;
        tlm_free_class_mask |= uint64_t{1} << sc;
        noteArenaFree(obj);
    }
    // Large fixed objects never enter the arena, so every arena object has an
    // exact reusable class.
}

// ---- Field access ----

extern "C" uint64_t tlm_get_field(tlm::Object* obj, int32_t index) {
    return obj->getField(index);
}

extern "C" uint64_t tlm_get_owned_field(tlm::Object* obj, int32_t index) {
    if (!obj) return 0;
    const auto descriptor = descriptorCopy(obj->header.layout_id);
    if (index < 0 || index >= descriptor.field_count) {
        std::fprintf(stderr, "tulam: owned load index out of bounds\n");
        std::abort();
    }
    const uint64_t value = (obj->header.rc_state & RC_SHARED)
        ? __atomic_load_n(&obj->fields[index], __ATOMIC_ACQUIRE)
        : obj->fields[index];
    // LLoadOwned is stronger than the container's storage plan. Opaque effect
    // payloads can carry a managed word through an immediate slot while a
    // separate token keeps it alive; loading that word as owned must still
    // acquire an independent token. tlm_rc_inc safely ignores non-pointers.
    tlm_rc_inc(reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(value)));
    return value;
}

extern "C" uint64_t tlm_take_owned_field_known(tlm::Object* obj,
                                                   int32_t index) {
    if (!obj) return 0;
    const auto descriptor = descriptorCopy(obj->header.layout_id);
    if (index < 0 || index >= descriptor.field_count) {
        std::fprintf(stderr, "tulam: owned take index out of bounds\n");
        std::abort();
    }
    const char kind = descriptor.field_plan
        ? descriptor.field_plan[static_cast<size_t>(index)] : 'I';
    if (kind != 'S') return tlm_get_owned_field(obj, index);
    const uint32_t state = __atomic_load_n(
        &obj->header.rc_state, __ATOMIC_ACQUIRE);
    if (state != 1) return tlm_get_owned_field(obj, index);
    const uint64_t value = obj->fields[index];
    obj->fields[index] = 0;
    addCounter(MEMORY_OWNED_TRANSFERS);
    return value;
}

extern "C" void tlm_set_field(tlm::Object* obj, int32_t index, uint64_t value) {
    obj->setField(index, value);
}

extern "C" uint16_t tlm_get_tag(tlm::Object* obj) {
    if (!obj) return std::numeric_limits<uint16_t>::max();
    return descriptorCopy(obj->header.layout_id).semantic_tag;
}

// ---- Printing ----

static const RuntimeString* runtimeString(const void* value);

extern "C" void tlm_print_int(int64_t val) {
    std::printf("%lld", static_cast<long long>(val));
}

extern "C" void tlm_print_float(double val) {
    std::printf("%g", val);
}

extern "C" void tlm_print_string(const char* s) {
    const RuntimeString* string = runtimeString(s);
    std::fwrite(string->payload, 1,
        static_cast<size_t>(string->byte_length), stdout);
}

extern "C" void tlm_print_newline() {
    std::putchar('\n');
    std::fflush(stdout);
}

extern "C" void tlm_print_char(int32_t codepoint) {
    // Simple ASCII for now; UTF-8 encoding in future phases
    if (codepoint < 128) {
        std::putchar(codepoint);
    } else {
        // UTF-8 encode
        if (codepoint < 0x800) {
            std::putchar(0xC0 | (codepoint >> 6));
            std::putchar(0x80 | (codepoint & 0x3F));
        } else if (codepoint < 0x10000) {
            std::putchar(0xE0 | (codepoint >> 12));
            std::putchar(0x80 | ((codepoint >> 6) & 0x3F));
            std::putchar(0x80 | (codepoint & 0x3F));
        } else {
            std::putchar(0xF0 | (codepoint >> 18));
            std::putchar(0x80 | ((codepoint >> 12) & 0x3F));
            std::putchar(0x80 | ((codepoint >> 6) & 0x3F));
            std::putchar(0x80 | (codepoint & 0x3F));
        }
    }
}

extern "C" void tlm_print_bool(int32_t val) {
    std::printf("%s", val ? "True" : "False");
}

// ---- String operations ----

static bool isManagedObject(const tlm::Object* obj);

static const RuntimeString* runtimeString(const void* value) {
    if (!value) {
        std::fprintf(stderr, "tulam runtime error: null String value\n");
        std::abort();
    }
    return static_cast<const RuntimeString*>(value);
}

static size_t utf8SequenceLength(unsigned char lead) {
    if (lead < 0x80) return 1;
    if (lead < 0xE0) return 2;
    if (lead < 0xF0) return 3;
    return 4;
}

static int64_t countUtf8Scalars(const char* source, size_t length) {
    int64_t count = 0;
    for (size_t offset = 0; offset < length;
            offset += utf8SequenceLength(
                static_cast<unsigned char>(source[offset]))) {
        ++count;
    }
    return count;
}

static uint64_t stableStringHash(const char* source, size_t length) {
    uint64_t hash = UINT64_C(14695981039346656037);
    for (size_t index = 0; index < length; ++index) {
        hash ^= static_cast<unsigned char>(source[index]);
        hash *= UINT64_C(1099511628211);
    }
    return hash;
}

static RuntimeString* allocateManagedString(size_t length,
                                             int64_t scalarLength,
                                             uint64_t stableHash) {
    if (length > std::numeric_limits<size_t>::max()
            - offsetof(RuntimeString, payload) - 1) {
        std::fprintf(stderr, "tulam runtime error: string size overflow\n");
        std::abort();
    }
    const size_t bytes = offsetof(RuntimeString, payload) + length + 1;
    auto* string = static_cast<RuntimeString*>(std::malloc(bytes));
    if (!string) {
        std::fprintf(stderr, "tulam runtime error: out of memory\n");
        std::abort();
    }
    new (&string->header) tlm::Header(requiredLayoutId("runtime:string"));
    string->byte_length = static_cast<int64_t>(length);
    string->scalar_length = scalarLength;
    string->stable_hash = stableHash;
    string->payload[length] = '\0';
    registerExternalAllocation(reinterpret_cast<tlm::Object*>(string), bytes);
    noteAllocation(bytes, false);
    return string;
}

static const char* makeManagedStringKnown(const char* source, size_t length,
                                           int64_t scalarLength,
                                           uint64_t stableHash) {
    RuntimeString* string = allocateManagedString(
        length, scalarLength, stableHash);
    std::memcpy(string->payload, source, length);
    return reinterpret_cast<const char*>(string);
}

static const char* makeManagedString(const char* source, size_t length) {
    return makeManagedStringKnown(source, length,
        countUtf8Scalars(source, length), stableStringHash(source, length));
}

extern "C" const char* tlm_string_from_utf8(const char* source,
                                               int64_t length) {
    if (!source || length < 0) {
        std::fprintf(stderr, "tulam runtime error: invalid UTF-8 input\n");
        std::abort();
    }
    return makeManagedString(source, static_cast<size_t>(length));
}

static const char* retainString(const RuntimeString* string) {
    tlm_rc_inc(reinterpret_cast<tlm::Object*>(
        const_cast<RuntimeString*>(string)));
    return reinterpret_cast<const char*>(string);
}

static size_t scalarByteOffset(const RuntimeString* string, int64_t index) {
    size_t offset = 0;
    for (int64_t scalar = 0; scalar < index; ++scalar) {
        offset += utf8SequenceLength(
            static_cast<unsigned char>(string->payload[offset]));
    }
    return offset;
}

static uint32_t decodeScalar(const char* source, size_t* width) {
    const auto first = static_cast<unsigned char>(source[0]);
    if (first < 0x80) {
        *width = 1;
        return first;
    }
    if (first < 0xE0) {
        *width = 2;
        return ((first & 0x1Fu) << 6)
            | (static_cast<unsigned char>(source[1]) & 0x3Fu);
    }
    if (first < 0xF0) {
        *width = 3;
        return ((first & 0x0Fu) << 12)
            | ((static_cast<unsigned char>(source[1]) & 0x3Fu) << 6)
            | (static_cast<unsigned char>(source[2]) & 0x3Fu);
    }
    *width = 4;
    return ((first & 0x07u) << 18)
        | ((static_cast<unsigned char>(source[1]) & 0x3Fu) << 12)
        | ((static_cast<unsigned char>(source[2]) & 0x3Fu) << 6)
        | (static_cast<unsigned char>(source[3]) & 0x3Fu);
}

static size_t encodeScalar(uint32_t scalar, char output[4]) {
    if (scalar < 0x80) {
        output[0] = static_cast<char>(scalar);
        return 1;
    }
    if (scalar < 0x800) {
        output[0] = static_cast<char>(0xC0u | (scalar >> 6));
        output[1] = static_cast<char>(0x80u | (scalar & 0x3Fu));
        return 2;
    }
    if (scalar < 0x10000) {
        output[0] = static_cast<char>(0xE0u | (scalar >> 12));
        output[1] = static_cast<char>(0x80u | ((scalar >> 6) & 0x3Fu));
        output[2] = static_cast<char>(0x80u | (scalar & 0x3Fu));
        return 3;
    }
    output[0] = static_cast<char>(0xF0u | (scalar >> 18));
    output[1] = static_cast<char>(0x80u | ((scalar >> 12) & 0x3Fu));
    output[2] = static_cast<char>(0x80u | ((scalar >> 6) & 0x3Fu));
    output[3] = static_cast<char>(0x80u | (scalar & 0x3Fu));
    return 4;
}

static int compareBytes(const char* left, const char* right, size_t length) {
    for (size_t index = 0; index < length; ++index) {
        const unsigned char leftByte = static_cast<unsigned char>(left[index]);
        const unsigned char rightByte = static_cast<unsigned char>(right[index]);
        if (leftByte < rightByte) return -1;
        if (leftByte > rightByte) return 1;
    }
    return 0;
}

static int compareStrings(const RuntimeString* left,
                          const RuntimeString* right) {
    const size_t shared = static_cast<size_t>(std::min(
        left->byte_length, right->byte_length));
    const int comparison = compareBytes(left->payload, right->payload, shared);
    if (comparison != 0) return comparison;
    if (left->byte_length < right->byte_length) return -1;
    if (left->byte_length > right->byte_length) return 1;
    return 0;
}

extern "C" const char* __string_concat(const char* a, const char* b) {
    const RuntimeString* left = runtimeString(a);
    const RuntimeString* right = runtimeString(b);
    const size_t la = static_cast<size_t>(left->byte_length);
    const size_t lb = static_cast<size_t>(right->byte_length);
    if (la == 0) return retainString(right);
    if (lb == 0) return retainString(left);
    if (la > std::numeric_limits<size_t>::max() - lb) {
        std::fprintf(stderr, "tulam runtime error: string size overflow\n");
        std::abort();
    }
    RuntimeString* result = allocateManagedString(la + lb,
        left->scalar_length + right->scalar_length, 0);
    std::memcpy(result->payload, left->payload, la);
    std::memcpy(result->payload + la, right->payload, lb);
    result->stable_hash = stableStringHash(result->payload, la + lb);
    return reinterpret_cast<const char*>(result);
}

extern "C" void __print_string(const char* s) {
    tlm_print_string(s);
}

extern "C" void __print_newline() {
    std::putchar('\n');
    std::fflush(stdout);
}

namespace {

static constexpr size_t IO_ERROR_MESSAGE_CAPACITY = 512;

static void copyIoMessage(char* destination, size_t capacity,
                          const char* source) {
    if (capacity == 0) return;
    const char* text = source ? source : "I/O failure";
    const size_t sourceLength = std::strlen(text);
    const size_t copied = sourceLength < capacity - 1
        ? sourceLength : capacity - 1;
    if (copied != 0) std::memcpy(destination, text, copied);
    destination[copied] = '\0';
}

struct ByteBuffer {
    unsigned char* data;
    size_t length;
    size_t capacity;
};

static void releaseByteBuffer(ByteBuffer* buffer) {
    std::free(buffer->data);
    buffer->data = nullptr;
    buffer->length = 0;
    buffer->capacity = 0;
}

static bool appendByteBuffer(ByteBuffer* buffer,
                             const unsigned char* source, size_t count) {
    if (count > std::numeric_limits<size_t>::max() - buffer->length) {
        return false;
    }
    const size_t required = buffer->length + count;
    if (required > buffer->capacity) {
        size_t next = buffer->capacity == 0 ? 256 : buffer->capacity;
        while (next < required) {
            if (next > std::numeric_limits<size_t>::max() / 2) {
                next = required;
                break;
            }
            next *= 2;
        }
        void* allocation = std::realloc(buffer->data, next);
        if (!allocation) return false;
        buffer->data = static_cast<unsigned char*>(allocation);
        buffer->capacity = next;
    }
    if (count != 0) std::memcpy(buffer->data + buffer->length, source, count);
    buffer->length = required;
    return true;
}

struct ConsoleIoState {
    int64_t status;
    int64_t platform_code;
    char message[IO_ERROR_MESSAGE_CAPACITY];
};

thread_local ConsoleIoState console_io_state = {};

static void setConsoleSuccess() {
    console_io_state.status = 0;
    console_io_state.platform_code = 0;
    console_io_state.message[0] = '\0';
}

static void setConsoleFailure(int64_t status, int platformCode,
                              const char* message) {
    console_io_state.status = status;
    console_io_state.platform_code = platformCode;
    copyIoMessage(console_io_state.message,
        sizeof(console_io_state.message),
        message ? message : "console I/O failure");
}

static bool isValidUtf8(const unsigned char* bytes, size_t length) {
    size_t offset = 0;
    while (offset < length) {
        const unsigned char first = bytes[offset];
        if (first <= 0x7F) {
            ++offset;
            continue;
        }

        size_t width = 0;
        uint32_t scalar = 0;
        uint32_t minimum = 0;
        if (first >= 0xC2 && first <= 0xDF) {
            width = 2;
            scalar = first & 0x1F;
            minimum = 0x80;
        } else if (first >= 0xE0 && first <= 0xEF) {
            width = 3;
            scalar = first & 0x0F;
            minimum = 0x800;
        } else if (first >= 0xF0 && first <= 0xF4) {
            width = 4;
            scalar = first & 0x07;
            minimum = 0x10000;
        } else {
            return false;
        }
        if (width > length - offset) return false;
        for (size_t index = 1; index < width; ++index) {
            const unsigned char continuation = bytes[offset + index];
            if ((continuation & 0xC0) != 0x80) return false;
            scalar = (scalar << 6) | (continuation & 0x3F);
        }
        if (scalar < minimum || scalar > 0x10FFFF
                || (scalar >= 0xD800 && scalar <= 0xDFFF)) {
            return false;
        }
        offset += width;
    }
    return true;
}

static int tryWriteConsoleString(const RuntimeString* string,
                                 bool newline) {
    setConsoleSuccess();
    errno = 0;
    const size_t length = static_cast<size_t>(string->byte_length);
    if (length != 0
            && std::fwrite(string->payload, 1, length, stdout) != length) {
        const int code = errno;
        setConsoleFailure(3, code,
            code == 0 ? "could not write console output" : std::strerror(code));
        std::clearerr(stdout);
        return 3;
    }
    if (newline && std::fputc('\n', stdout) == EOF) {
        const int code = errno;
        setConsoleFailure(3, code,
            code == 0 ? "could not write console newline" : std::strerror(code));
        std::clearerr(stdout);
        return 3;
    }
    return 0;
}

} // namespace

extern "C" const char* __console_try_read_line() {
    setConsoleSuccess();
    ByteBuffer bytes = {};
    errno = 0;
    while (true) {
        const int input = std::fgetc(stdin);
        if (input == '\n') break;
        if (input == EOF) {
            if (std::ferror(stdin)) {
                const int code = errno;
                setConsoleFailure(3, code,
                    code == 0 ? "could not read console input"
                              : std::strerror(code));
                std::clearerr(stdin);
            } else if (bytes.length == 0) {
                setConsoleFailure(1, 0, "end of console input");
            }
            break;
        }
        const unsigned char byte = static_cast<unsigned char>(input);
        if (!appendByteBuffer(&bytes, &byte, 1)) {
            setConsoleFailure(3, ENOMEM,
                "out of memory while reading console input");
            break;
        }
    }
    if (console_io_state.status == 0
            && !isValidUtf8(bytes.data, bytes.length)) {
        setConsoleFailure(2, 0, "console input is not valid UTF-8");
    }
    const char* result = console_io_state.status == 0
        ? makeManagedString(bytes.length == 0
              ? "" : reinterpret_cast<const char*>(bytes.data), bytes.length)
        : makeManagedString("", 0);
    releaseByteBuffer(&bytes);
    return result;
}

extern "C" const char* __read_line() {
    const char* result = __console_try_read_line();
    if (console_io_state.status != 0) {
        std::fprintf(stderr, "tulam runtime error: %s\n",
            console_io_state.message);
        std::exit(1);
    }
    return result;
}

extern "C" int64_t __console_try_write(const char* value) {
    return tryWriteConsoleString(runtimeString(value), false);
}

extern "C" int64_t __console_try_write_line(const char* value) {
    return tryWriteConsoleString(runtimeString(value), true);
}

extern "C" int64_t __console_last_status() {
    return console_io_state.status;
}

extern "C" int64_t __console_last_platform_code() {
    return console_io_state.platform_code;
}

extern "C" const char* __console_last_message() {
    return makeManagedString(console_io_state.message,
        std::strlen(console_io_state.message));
}

extern "C" const char* __show_i64(int64_t val) {
    char buf[32];
    std::snprintf(buf, sizeof(buf), "%lld", static_cast<long long>(val));
    return makeManagedString(buf, std::strlen(buf));
}

extern "C" const char* __show_f64(double val) {
    char buf[64];
    std::snprintf(buf, sizeof(buf), "%g", val);
    return makeManagedString(buf, std::strlen(buf));
}

extern "C" const char* __show_bool(int64_t val) {
    const char* text = val ? "True" : "False";
    return makeManagedString(text, std::strlen(text));
}

extern "C" const char* __show_char(int32_t c) {
    char buffer[24];
    const uint32_t scalar = static_cast<uint32_t>(c);
    if (scalar == 0) std::snprintf(buffer, sizeof(buffer), "'\\0'");
    else if (scalar == '\n') std::snprintf(buffer, sizeof(buffer), "'\\n'");
    else if (scalar == '\r') std::snprintf(buffer, sizeof(buffer), "'\\r'");
    else if (scalar == '\t') std::snprintf(buffer, sizeof(buffer), "'\\t'");
    else if (scalar == '\\') std::snprintf(buffer, sizeof(buffer), "'\\\\'");
    else if (scalar == '\'') std::snprintf(buffer, sizeof(buffer), "'\\''");
    else if (scalar >= 32 && scalar <= 126) {
        std::snprintf(buffer, sizeof(buffer), "'%c'", static_cast<char>(scalar));
    } else {
        std::snprintf(buffer, sizeof(buffer), "'\\u{%X}'", scalar);
    }
    return makeManagedString(buffer, std::strlen(buffer));
}

extern "C" const char* __string_show(const char* s) {
    const RuntimeString* source = runtimeString(s);
    const size_t sourceLength = static_cast<size_t>(source->byte_length);
    size_t shownLength = 2;
    size_t offset = 0;
    while (offset < sourceLength) {
        size_t width = 0;
        const uint32_t scalar = decodeScalar(source->payload + offset, &width);
        switch (scalar) {
        case 0:
        case '\n':
        case '\r':
        case '\t':
        case '\\':
        case '"':
            shownLength += 2;
            break;
        default:
            if (scalar >= 32 && scalar <= 126) shownLength += 1;
            else {
                uint32_t remaining = scalar;
                size_t digits = 1;
                while (remaining >= 16) {
                    remaining >>= 4;
                    ++digits;
                }
                shownLength += 4 + digits;
            }
            break;
        }
        offset += width;
    }
    RuntimeString* shown = allocateManagedString(
        shownLength, static_cast<int64_t>(shownLength), 0);
    size_t output = 0;
    shown->payload[output++] = '"';
    offset = 0;
    while (offset < sourceLength) {
        size_t width = 0;
        const uint32_t scalar = decodeScalar(source->payload + offset, &width);
        const bool escaped = scalar == 0 || scalar == '\n' || scalar == '\r'
            || scalar == '\t' || scalar == '\\' || scalar == '"';
        if (escaped) {
            shown->payload[output++] = '\\';
            switch (scalar) {
            case 0: shown->payload[output++] = '0'; break;
            case '\n': shown->payload[output++] = 'n'; break;
            case '\r': shown->payload[output++] = 'r'; break;
            case '\t': shown->payload[output++] = 't'; break;
            case '\\': shown->payload[output++] = '\\'; break;
            default: shown->payload[output++] = '"'; break;
            }
        } else {
            if (scalar >= 32 && scalar <= 126) {
                shown->payload[output++] = static_cast<char>(scalar);
            } else {
                static const char hex[] = "0123456789ABCDEF";
                char digits[8];
                size_t digitCount = 0;
                uint32_t remaining = scalar;
                do {
                    digits[digitCount++] = hex[remaining & 0xFu];
                    remaining >>= 4;
                } while (remaining != 0);
                shown->payload[output++] = '\\';
                shown->payload[output++] = 'u';
                shown->payload[output++] = '{';
                while (digitCount > 0) {
                    shown->payload[output++] = digits[--digitCount];
                }
                shown->payload[output++] = '}';
            }
        }
        offset += width;
    }
    shown->payload[output++] = '"';
    shown->stable_hash = stableStringHash(shown->payload, output);
    return reinterpret_cast<const char*>(shown);
}

// ---- String comparison & query ----

extern "C" int64_t __string_length(const char* s) {
    return runtimeString(s)->scalar_length;
}

extern "C" int64_t __string_utf8_byte_length(const char* s) {
    return runtimeString(s)->byte_length;
}

extern "C" int64_t __string_hash(const char* s) {
    const uint64_t hash = runtimeString(s)->stable_hash;
    int64_t result = 0;
    std::memcpy(&result, &hash, sizeof(result));
    return result;
}

extern "C" int64_t __string_eq(const char* a, const char* b) {
    const RuntimeString* left = runtimeString(a);
    const RuntimeString* right = runtimeString(b);
    return left->byte_length == right->byte_length
        && compareBytes(left->payload, right->payload,
            static_cast<size_t>(left->byte_length)) == 0 ? 1 : 0;
}

extern "C" int64_t __string_neq(const char* a, const char* b) {
    return __string_eq(a, b) ? 0 : 1;
}

extern "C" int64_t __string_lt(const char* a, const char* b) {
    return compareStrings(runtimeString(a), runtimeString(b)) < 0 ? 1 : 0;
}

extern "C" int64_t __string_le(const char* a, const char* b) {
    return compareStrings(runtimeString(a), runtimeString(b)) <= 0 ? 1 : 0;
}

extern "C" int64_t __string_gt(const char* a, const char* b) {
    return compareStrings(runtimeString(a), runtimeString(b)) > 0 ? 1 : 0;
}

extern "C" int64_t __string_ge(const char* a, const char* b) {
    return compareStrings(runtimeString(a), runtimeString(b)) >= 0 ? 1 : 0;
}

extern "C" int32_t __string_char_at_unchecked(const char* s, int64_t index) {
    const RuntimeString* string = runtimeString(s);
    size_t width = 0;
    return static_cast<int32_t>(decodeScalar(
        string->payload + scalarByteOffset(string, index), &width));
}

extern "C" const char* __string_slice_unchecked(const char* s,
                                                   int64_t start,
                                                   int64_t end) {
    const RuntimeString* string = runtimeString(s);
    if (start == 0 && end == string->scalar_length) return retainString(string);
    const size_t byteStart = scalarByteOffset(string, start);
    const size_t byteEnd = scalarByteOffset(string, end);
    return makeManagedStringKnown(string->payload + byteStart,
        byteEnd - byteStart, end - start,
        stableStringHash(string->payload + byteStart, byteEnd - byteStart));
}

extern "C" int64_t __string_index_of(const char* haystackValue,
                                        const char* needleValue) {
    const RuntimeString* haystack = runtimeString(haystackValue);
    const RuntimeString* needle = runtimeString(needleValue);
    if (needle->byte_length == 0) return 0;
    if (needle->byte_length > haystack->byte_length) return -1;
    size_t offset = 0;
    int64_t scalar = 0;
    const size_t last = static_cast<size_t>(
        haystack->byte_length - needle->byte_length);
    while (offset <= last) {
        if (compareBytes(haystack->payload + offset, needle->payload,
                static_cast<size_t>(needle->byte_length)) == 0) return scalar;
        offset += utf8SequenceLength(
            static_cast<unsigned char>(haystack->payload[offset]));
        ++scalar;
    }
    return -1;
}

static bool isAsciiWhitespaceByte(unsigned char byte) {
    return byte == 32 || (byte >= 9 && byte <= 13);
}

extern "C" const char* __string_trim_ascii(const char* s) {
    const RuntimeString* string = runtimeString(s);
    size_t start = 0;
    size_t end = static_cast<size_t>(string->byte_length);
    while (start < end && isAsciiWhitespaceByte(
            static_cast<unsigned char>(string->payload[start]))) ++start;
    while (end > start && isAsciiWhitespaceByte(
            static_cast<unsigned char>(string->payload[end - 1]))) --end;
    if (start == 0 && end == static_cast<size_t>(string->byte_length)) {
        return retainString(string);
    }
    return makeManagedString(string->payload + start, end - start);
}

static const char* mapAsciiCase(const RuntimeString* string, bool upper) {
    const size_t length = static_cast<size_t>(string->byte_length);
    bool changed = false;
    for (size_t index = 0; index < length; ++index) {
        const unsigned char byte =
            static_cast<unsigned char>(string->payload[index]);
        changed = changed || (upper && byte >= 'a' && byte <= 'z')
            || (!upper && byte >= 'A' && byte <= 'Z');
    }
    if (!changed) return retainString(string);
    RuntimeString* result = allocateManagedString(
        length, string->scalar_length, 0);
    for (size_t index = 0; index < length; ++index) {
        const unsigned char byte =
            static_cast<unsigned char>(string->payload[index]);
        if (upper && byte >= 'a' && byte <= 'z') {
            result->payload[index] = static_cast<char>(byte - ('a' - 'A'));
        } else if (!upper && byte >= 'A' && byte <= 'Z') {
            result->payload[index] = static_cast<char>(byte + ('a' - 'A'));
        } else {
            result->payload[index] = string->payload[index];
        }
    }
    result->stable_hash = stableStringHash(result->payload, length);
    return reinterpret_cast<const char*>(result);
}

extern "C" const char* __string_to_ascii_upper(const char* s) {
    return mapAsciiCase(runtimeString(s), true);
}

extern "C" const char* __string_to_ascii_lower(const char* s) {
    return mapAsciiCase(runtimeString(s), false);
}

extern "C" int64_t __string_starts_with(const char* s, const char* prefix) {
    const RuntimeString* string = runtimeString(s);
    const RuntimeString* wanted = runtimeString(prefix);
    return wanted->byte_length <= string->byte_length
        && compareBytes(string->payload, wanted->payload,
            static_cast<size_t>(wanted->byte_length)) == 0 ? 1 : 0;
}

extern "C" int64_t __string_ends_with(const char* s, const char* suffix) {
    const RuntimeString* string = runtimeString(s);
    const RuntimeString* wanted = runtimeString(suffix);
    if (wanted->byte_length > string->byte_length) return 0;
    return compareBytes(string->payload
            + static_cast<size_t>(string->byte_length - wanted->byte_length),
        wanted->payload, static_cast<size_t>(wanted->byte_length)) == 0 ? 1 : 0;
}

extern "C" const char* __string_replace(const char* s, const char* oldValue,
                                           const char* replacementValue) {
    const RuntimeString* string = runtimeString(s);
    const RuntimeString* old = runtimeString(oldValue);
    const RuntimeString* replacement = runtimeString(replacementValue);
    if (old->byte_length == 0 || old->byte_length > string->byte_length) {
        return retainString(string);
    }
    const size_t length = static_cast<size_t>(string->byte_length);
    const size_t oldLength = static_cast<size_t>(old->byte_length);
    const size_t replacementLength =
        static_cast<size_t>(replacement->byte_length);
    size_t offset = 0;
    size_t matches = 0;
    while (offset < length) {
        if (oldLength <= length - offset
                && compareBytes(string->payload + offset, old->payload,
                    oldLength) == 0) {
            offset += oldLength;
            ++matches;
        } else {
            offset += utf8SequenceLength(
                static_cast<unsigned char>(string->payload[offset]));
        }
    }
    if (matches == 0) return retainString(string);
    size_t resultLength = length;
    if (replacementLength >= oldLength) {
        const size_t growth = replacementLength - oldLength;
        if (growth != 0 && matches >
                (std::numeric_limits<size_t>::max() - length) / growth) {
            std::fprintf(stderr, "tulam runtime error: string size overflow\n");
            std::abort();
        }
        resultLength += matches * growth;
    } else {
        resultLength -= matches * (oldLength - replacementLength);
    }
    const int64_t scalarLength = string->scalar_length
        + static_cast<int64_t>(matches)
            * (replacement->scalar_length - old->scalar_length);
    RuntimeString* result = allocateManagedString(
        resultLength, scalarLength, 0);
    offset = 0;
    size_t output = 0;
    while (offset < length) {
        if (oldLength <= length - offset
                && compareBytes(string->payload + offset, old->payload,
                    oldLength) == 0) {
            std::memcpy(result->payload + output, replacement->payload,
                replacementLength);
            output += replacementLength;
            offset += oldLength;
        } else {
            const size_t width = utf8SequenceLength(
                static_cast<unsigned char>(string->payload[offset]));
            std::memcpy(result->payload + output,
                string->payload + offset, width);
            output += width;
            offset += width;
        }
    }
    result->stable_hash = stableStringHash(result->payload, output);
    return reinterpret_cast<const char*>(result);
}

extern "C" const char* __string_from_char(int32_t c) {
    char encoded[4];
    const size_t length = encodeScalar(static_cast<uint32_t>(c), encoded);
    return makeManagedStringKnown(encoded, length, 1,
        stableStringHash(encoded, length));
}

extern "C" const char* utf8AssumeValid(const void* bytesValue) {
    const RuntimeArray* bytes = static_cast<const RuntimeArray*>(bytesValue);
    if (!bytes || bytes->element_bytes != 1 || bytes->length < 0) {
        std::fprintf(stderr, "tulam runtime error: invalid UTF-8 byte array\n");
        std::abort();
    }
    return makeManagedString(reinterpret_cast<const char*>(bytes->payload),
        static_cast<size_t>(bytes->length));
}

extern "C" void* utf8Bytes(const char* value) {
    const RuntimeString* string = runtimeString(value);
    auto* bytes = static_cast<RuntimeArray*>(tlm_mutarray_alloc(
        static_cast<int32_t>(requiredLayoutId("runtime:array:immediate")),
        string->byte_length, 0, 1));
    std::memcpy(bytes->payload, string->payload,
        static_cast<size_t>(string->byte_length));
    return bytes;
}

// ---- Filesystem operations ----

namespace {

enum NativeFileErrorKind : int64_t {
    FileErrorOther = 0,
    FileErrorNotFound = 1,
    FileErrorPermissionDenied = 2,
    FileErrorAlreadyExists = 3,
    FileErrorIsDirectory = 4,
    FileErrorNotDirectory = 5,
    FileErrorInvalidPath = 6,
    FileErrorInterrupted = 7,
    FileErrorUnsupported = 8
};

struct FileIoState {
    int64_t status;
    int64_t kind;
    int64_t platform_code;
    char message[IO_ERROR_MESSAGE_CAPACITY];
};

thread_local FileIoState file_io_state = {};

static void setFileSuccess() {
    file_io_state.status = 0;
    file_io_state.kind = FileErrorOther;
    file_io_state.platform_code = 0;
    file_io_state.message[0] = '\0';
}

static int64_t classifyFileError(int code) {
    switch (code) {
        case ENOENT: return FileErrorNotFound;
        case EACCES:
        case EPERM: return FileErrorPermissionDenied;
        case EEXIST: return FileErrorAlreadyExists;
#ifdef EISDIR
        case EISDIR: return FileErrorIsDirectory;
#endif
#ifdef ENOTDIR
        case ENOTDIR: return FileErrorNotDirectory;
#endif
        case EINVAL: return FileErrorInvalidPath;
#ifdef ENAMETOOLONG
        case ENAMETOOLONG: return FileErrorInvalidPath;
#endif
        case EINTR: return FileErrorInterrupted;
#ifdef ENOSYS
        case ENOSYS: return FileErrorUnsupported;
#endif
#if defined(ENOTSUP) && (!defined(EOPNOTSUPP) || ENOTSUP != EOPNOTSUPP)
        case ENOTSUP: return FileErrorUnsupported;
#endif
#ifdef EOPNOTSUPP
        case EOPNOTSUPP: return FileErrorUnsupported;
#endif
        default: return FileErrorOther;
    }
}

static void setFileFailure(int code, const char* fallback) {
    file_io_state.status = 1;
    file_io_state.kind = classifyFileError(code);
    file_io_state.platform_code = code;
    copyIoMessage(file_io_state.message, sizeof(file_io_state.message),
        code == 0 ? (fallback ? fallback : "filesystem failure")
                  : std::strerror(code));
}

static const char* checkedPath(const RuntimeString* path) {
    const size_t length = static_cast<size_t>(path->byte_length);
    if (std::memchr(path->payload, '\0', length) != nullptr) {
        file_io_state.status = 1;
        file_io_state.kind = FileErrorInvalidPath;
        file_io_state.platform_code = 0;
        copyIoMessage(file_io_state.message, sizeof(file_io_state.message),
            "path contains an embedded NUL");
        return nullptr;
    }
    return path->payload;
}

static RuntimeArray* allocateByteArray(const unsigned char* bytes,
                                       size_t length) {
    if (length > static_cast<size_t>(std::numeric_limits<int64_t>::max())) {
        std::fprintf(stderr, "tulam runtime error: file is too large\n");
        std::abort();
    }
    auto* result = static_cast<RuntimeArray*>(tlm_mutarray_alloc(
        static_cast<int32_t>(requiredLayoutId("runtime:array:immediate")),
        static_cast<int64_t>(length), 0, 1));
    if (length != 0) std::memcpy(result->payload, bytes, length);
    return result;
}

static int writeFilePayload(const RuntimeString* path,
                            const unsigned char* content, size_t length,
                            bool append) {
    setFileSuccess();
    const char* rawPath = checkedPath(path);
    if (!rawPath) return 1;
    errno = 0;
    FILE* file = std::fopen(rawPath, append ? "ab" : "wb");
    if (!file) {
        setFileFailure(errno, "could not open file for writing");
        return 1;
    }
    errno = 0;
    const bool wrote = length == 0
        || std::fwrite(content, 1, length, file) == length;
    const int writeCode = errno;
    errno = 0;
    const int closeResult = std::fclose(file);
    const int closeCode = errno;
    if (!wrote) {
        setFileFailure(writeCode, "could not write file content");
        return 1;
    }
    if (closeResult != 0) {
        setFileFailure(closeCode, "could not close file after writing");
        return 1;
    }
    return 0;
}

static int writeFileBytes(const RuntimeString* path,
                          const RuntimeArray* content, bool append) {
    if (!content || content->length < 0 || content->element_bytes != 1) {
        setFileSuccess();
        file_io_state.status = 1;
        file_io_state.kind = FileErrorOther;
        copyIoMessage(file_io_state.message, sizeof(file_io_state.message),
            "filesystem byte content has an invalid layout");
        return 1;
    }
    return writeFilePayload(path, content->payload,
        static_cast<size_t>(content->length), append);
}

[[noreturn]] static void failLegacyFileOperation(const char* operation) {
    std::fprintf(stderr, "tulam runtime error: %s: %s\n", operation,
        file_io_state.message[0] == '\0' ? "filesystem failure"
                                         : file_io_state.message);
    std::exit(1);
}

} // namespace

extern "C" void* __file_try_read_bytes(const char* pathValue) {
    setFileSuccess();
    const RuntimeString* path = runtimeString(pathValue);
    const char* rawPath = checkedPath(path);
    if (!rawPath) return allocateByteArray(nullptr, 0);
    errno = 0;
    FILE* file = std::fopen(rawPath, "rb");
    if (!file) {
        setFileFailure(errno, "could not open file for reading");
        return allocateByteArray(nullptr, 0);
    }

    ByteBuffer content = {};
    unsigned char chunk[16384];
    while (true) {
        errno = 0;
        const size_t count = std::fread(chunk, 1, sizeof(chunk), file);
        if (!appendByteBuffer(&content, chunk, count)) {
            std::fclose(file);
            releaseByteBuffer(&content);
            setFileFailure(ENOMEM, "out of memory while reading file");
            return allocateByteArray(nullptr, 0);
        }
        if (count != sizeof(chunk)) {
            if (std::ferror(file)) {
                const int code = errno;
                std::fclose(file);
                releaseByteBuffer(&content);
                setFileFailure(code, "could not read file content");
                return allocateByteArray(nullptr, 0);
            }
            break;
        }
    }
    errno = 0;
    if (std::fclose(file) != 0) {
        releaseByteBuffer(&content);
        setFileFailure(errno, "could not close file after reading");
        return allocateByteArray(nullptr, 0);
    }
    RuntimeArray* result = allocateByteArray(content.data, content.length);
    releaseByteBuffer(&content);
    return result;
}

extern "C" int64_t __file_try_write_bytes(const char* path,
                                             const void* content) {
    return writeFileBytes(runtimeString(path),
        static_cast<const RuntimeArray*>(content), false);
}

extern "C" int64_t __file_try_append_bytes(const char* path,
                                              const void* content) {
    return writeFileBytes(runtimeString(path),
        static_cast<const RuntimeArray*>(content), true);
}

extern "C" int64_t __file_try_exists(const char* pathValue) {
    setFileSuccess();
    const RuntimeString* path = runtimeString(pathValue);
    const char* rawPath = checkedPath(path);
    if (!rawPath) return -1;
    struct stat information = {};
    errno = 0;
    if (::stat(rawPath, &information) == 0) return 1;
    const int code = errno;
    if (code == ENOENT || code == ENOTDIR) return 0;
    if (code != 0) {
        setFileFailure(code, "could not inspect path");
        return -1;
    }
    setFileFailure(0, "could not inspect path");
    return -1;
}

extern "C" int64_t __file_last_status() {
    return file_io_state.status;
}

extern "C" int64_t __file_last_error_kind() {
    return file_io_state.kind;
}

extern "C" int64_t __file_last_platform_code() {
    return file_io_state.platform_code;
}

extern "C" const char* __file_last_message() {
    return makeManagedString(file_io_state.message,
        std::strlen(file_io_state.message));
}

extern "C" const char* __file_read(const char* path) {
    const auto* bytes = static_cast<const RuntimeArray*>(
        __file_try_read_bytes(path));
    if (file_io_state.status != 0) failLegacyFileOperation("readFile");
    if (!isValidUtf8(bytes->payload, static_cast<size_t>(bytes->length))) {
        copyIoMessage(file_io_state.message, sizeof(file_io_state.message),
            "file content is not valid UTF-8");
        failLegacyFileOperation("readFile");
    }
    return makeManagedString(reinterpret_cast<const char*>(bytes->payload),
        static_cast<size_t>(bytes->length));
}

extern "C" void __file_write(const char* path, const char* contentValue) {
    const RuntimeString* content = runtimeString(contentValue);
    if (writeFilePayload(runtimeString(path),
            reinterpret_cast<const unsigned char*>(content->payload),
            static_cast<size_t>(content->byte_length), false) != 0) {
        failLegacyFileOperation("writeFile");
    }
}

extern "C" void __file_append(const char* path, const char* contentValue) {
    const RuntimeString* content = runtimeString(contentValue);
    if (writeFilePayload(runtimeString(path),
            reinterpret_cast<const unsigned char*>(content->payload),
            static_cast<size_t>(content->byte_length), true) != 0) {
        failLegacyFileOperation("appendFile");
    }
}

extern "C" int64_t __file_exists(const char* path) {
    const int64_t result = __file_try_exists(path);
    if (result < 0) failLegacyFileOperation("fileExists");
    return result;
}

// ---- Mutable arrays ----

static bool isManagedObject(const tlm::Object* obj);
static void bufferCycleCandidate(tlm::Object* obj);
static bool enqueueReleasedKnown(tlm::Object* obj);
static void markCycleTracked(tlm::Object* obj);
static void markCycleTrackedKnown(tlm::Object* obj);
static void markCycleTrackedKnownIfCandidate(tlm::Object* obj);

template <typename Element>
static void fill_mutable_payload(unsigned char* payload, size_t count,
                                 uint64_t initBits) {
    Element value{};
    std::memcpy(&value, &initBits, sizeof(value));
    std::fill_n(reinterpret_cast<Element*>(payload), count, value);
}

// Provider-internal allocation ABI. The descriptor selects ownership while
// the checked element representation selects payload width.
extern "C" void* tlm_mutarray_alloc(int32_t raw_layout_id, int64_t size,
                                      uint64_t initBits, int64_t elementBytes) {
    if (size < 0 || elementBytes <= 0 || elementBytes > 8) {
        std::fprintf(stderr, "tulam runtime error: invalid mutable-array layout\n");
        std::abort();
    }

    const uint32_t layout_id = static_cast<uint32_t>(raw_layout_id);
    const auto descriptor = descriptorCopy(layout_id);
    if (!(descriptor.flags & LAYOUT_VARIABLE_ARRAY)
            || (hasOwnedArrayElements(descriptor)
                && elementBytes != 8)) {
        std::fprintf(stderr, "tulam runtime error: array descriptor mismatch\n");
        std::abort();
    }

    const auto count = static_cast<size_t>(size);
    const auto stride = static_cast<size_t>(elementBytes);
    if (count > (std::numeric_limits<size_t>::max()
            - offsetof(RuntimeArray, payload)) / stride) {
        std::fprintf(stderr, "tulam runtime error: mutable-array size overflow\n");
        std::abort();
    }

    const size_t totalBytes = offsetof(RuntimeArray, payload) + count * stride;
    auto* array = static_cast<RuntimeArray*>(std::malloc(totalBytes));
    if (array == nullptr) {
        std::fprintf(stderr, "tulam runtime error: out of memory\n");
        std::abort();
    }
    new (&array->header) tlm::Header(layout_id);
    array->length = size;
    array->element_bytes = elementBytes;
    auto* payload = array->payload;
    if (initBits == 0) {
        std::memset(payload, 0, count * stride);
    } else {
        switch (stride) {
        case 1:
            fill_mutable_payload<uint8_t>(payload, count, initBits);
            break;
        case 2:
            fill_mutable_payload<uint16_t>(payload, count, initBits);
            break;
        case 4:
            fill_mutable_payload<uint32_t>(payload, count, initBits);
            break;
        case 8:
            fill_mutable_payload<uint64_t>(payload, count, initBits);
            break;
        default:
            for (size_t index = 0; index < count; ++index) {
                std::memcpy(payload + index * stride, &initBits, stride);
            }
            break;
        }
    }
    registerExternalAllocation(reinterpret_cast<tlm::Object*>(array), totalBytes);
    noteAllocation(totalBytes, false);
    if (descriptor.flags & LAYOUT_STRONG_ELEMENTS) {
        auto* initial = reinterpret_cast<tlm::Object*>(
            static_cast<uintptr_t>(initBits));
        for (size_t index = 0; index < count; ++index) {
            tlm_rc_inc_known(initial);
        }
    } else if (descriptor.flags & LAYOUT_CHECKED_ELEMENTS) {
        auto* initial = reinterpret_cast<tlm::Object*>(
            static_cast<uintptr_t>(initBits));
        for (size_t index = 0; index < count; ++index) tlm_rc_inc(initial);
    }
    return array;
}

static size_t checked_array_bytes(int64_t size, int64_t elementBytes) {
    if (size < 0 || elementBytes <= 0 || elementBytes > 8) {
        std::fprintf(stderr, "tulam runtime error: invalid array layout\n");
        std::abort();
    }
    const auto count = static_cast<size_t>(size);
    const auto stride = static_cast<size_t>(elementBytes);
    if (count > (std::numeric_limits<size_t>::max()
            - offsetof(RuntimeArray, payload)) / stride) {
        std::fprintf(stderr, "tulam runtime error: array size overflow\n");
        std::abort();
    }
    return offsetof(RuntimeArray, payload) + count * stride;
}

static RuntimeArray* checkedRuntimeArray(const void* source) {
    auto* array = const_cast<RuntimeArray*>(
        static_cast<const RuntimeArray*>(source));
    if (!isManagedObject(reinterpret_cast<tlm::Object*>(array))) {
        std::fprintf(stderr, "tulam runtime error: invalid managed array\n");
        std::abort();
    }
    const auto descriptor = descriptorCopy(array->header.layout_id);
    if (!(descriptor.flags & LAYOUT_VARIABLE_ARRAY)) {
        std::fprintf(stderr, "tulam runtime error: object is not an array\n");
        std::abort();
    }
    return array;
}

extern "C" int64_t tlm_array_length(const void* source) {
    return checkedRuntimeArray(source)->length;
}

extern "C" int64_t tlm_array_length_known(const void* source) {
    return static_cast<const RuntimeArray*>(source)->length;
}

extern "C" void* tlm_array_get_owned(const void* source, int64_t index) {
    RuntimeArray* array = checkedRuntimeArray(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    const auto descriptor = descriptorCopy(array->header.layout_id);
    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    const uint64_t value = (array->header.rc_state & RC_SHARED)
        ? __atomic_load_n(&words[index], __ATOMIC_ACQUIRE)
        : words[index];
    if (hasOwnedArrayElements(descriptor)) {
        tlm_rc_inc(reinterpret_cast<tlm::Object*>(
            static_cast<uintptr_t>(value)));
    }
    return reinterpret_cast<void*>(static_cast<uintptr_t>(value));
}

// Provider-generated calls have already proved the array layout and element
// ownership. Keep dynamic bounds checks, but do not rediscover those frozen
// facts through the opaque runtime boundary on every access.
extern "C" void* tlm_array_get_owned_known(const void* source, int64_t index) {
    auto* array = const_cast<RuntimeArray*>(
        static_cast<const RuntimeArray*>(source));
    if (index < 0 || index >= array->length || array->element_bytes != 8) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    const uint64_t value = (array->header.rc_state & RC_SHARED)
        ? __atomic_load_n(&words[index], __ATOMIC_ACQUIRE)
        : words[index];
    tlm_rc_inc_known(reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(value)));
    return reinterpret_cast<void*>(static_cast<uintptr_t>(value));
}

// Remove one strong slot edge and return that same ownership token. This is
// selected only when the LIR verifier proves that the read and clear form one
// linear transfer; shared arrays use an atomic exchange but keep the contract.
extern "C" void* tlm_array_take_known(void* source, int64_t index) {
    auto* array = static_cast<RuntimeArray*>(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    uint64_t value = words[index];
    if (array->header.rc_state & RC_SHARED) {
        value = __atomic_exchange_n(&words[index], 0, __ATOMIC_ACQ_REL);
    } else {
        words[index] = 0;
    }
    addCounter(MEMORY_OWNED_TRANSFERS);
    return reinterpret_cast<void*>(static_cast<uintptr_t>(value));
}

extern "C" uint64_t tlm_array_get_bits(const void* source, int64_t index,
                                         int64_t elementBytes) {
    RuntimeArray* array = checkedRuntimeArray(source);
    if (index < 0 || index >= array->length
            || array->element_bytes != elementBytes) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    uint64_t value = 0;
    std::memcpy(&value,
        array->payload + static_cast<size_t>(index * elementBytes),
        static_cast<size_t>(elementBytes));
    return value;
}

extern "C" void tlm_array_replace(void* source, int64_t index,
                                    uint64_t value) {
    RuntimeArray* array = checkedRuntimeArray(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    const auto descriptor = descriptorCopy(array->header.layout_id);
    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    uint64_t old_value = words[index];
    if (hasOwnedArrayElements(descriptor)) {
        auto* replacement = reinterpret_cast<tlm::Object*>(
            static_cast<uintptr_t>(value));
        if (descriptor.flags & LAYOUT_CYCLE_CANDIDATE) {
            markCycleTracked(reinterpret_cast<tlm::Object*>(array));
        }
        if (array->header.rc_state & RC_SHARED) {
            tlm_rc_promote_shared(replacement);
            old_value = __atomic_load_n(&words[index], __ATOMIC_ACQUIRE);
        }
        tlm_rc_inc(replacement);
    }
    if (array->header.rc_state & RC_SHARED) {
        old_value = __atomic_exchange_n(&words[index], value, __ATOMIC_ACQ_REL);
    } else {
        words[index] = value;
    }
    if (hasOwnedArrayElements(descriptor)) {
        tlm_rc_dec(reinterpret_cast<tlm::Object*>(
            static_cast<uintptr_t>(old_value)));
    }
}

extern "C" void tlm_array_replace_known(void* source, int64_t index,
                                           uint64_t value) {
    auto* array = static_cast<RuntimeArray*>(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    auto* replacement = reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(value));
    markCycleTrackedKnownIfCandidate(reinterpret_cast<tlm::Object*>(array));
    const bool shared = (array->header.rc_state & RC_SHARED) != 0;
    if (shared) tlm_rc_promote_shared(replacement);
    tlm_rc_inc_known(replacement);
    uint64_t replaced = words[index];
    if (shared) {
        replaced = __atomic_exchange_n(&words[index], value, __ATOMIC_ACQ_REL);
    } else {
        words[index] = value;
    }
    tlm_rc_dec_known(reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(replaced)));
}

extern "C" void tlm_array_replace_acyclic_known(void* source, int64_t index,
                                                   uint64_t value) {
    auto* array = static_cast<RuntimeArray*>(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    auto* replacement = reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(value));
    const bool shared = (array->header.rc_state & RC_SHARED) != 0;
    if (shared) tlm_rc_promote_shared(replacement);
    tlm_rc_inc_known(replacement);
    uint64_t replaced = words[index];
    if (shared) {
        replaced = __atomic_exchange_n(&words[index], value, __ATOMIC_ACQ_REL);
    } else {
        words[index] = value;
    }
    tlm_rc_dec_known(reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(replaced)));
}

// Replace one strong array edge by consuming the caller's ownership token.
// The compiler selects this ABI only after its independent token verifier has
// proved that the replacement is a local value at its final use.
extern "C" void tlm_array_replace_take_known(void* source, int64_t index,
                                               uint64_t value) {
    auto* array = static_cast<RuntimeArray*>(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    auto* replacement = reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(value));
    markCycleTrackedKnownIfCandidate(reinterpret_cast<tlm::Object*>(array));
    const bool shared = (array->header.rc_state & RC_SHARED) != 0;
    if (shared) tlm_rc_promote_shared(replacement);
    uint64_t replaced = words[index];
    if (shared) {
        replaced = __atomic_exchange_n(&words[index], value, __ATOMIC_ACQ_REL);
    } else {
        words[index] = value;
    }
    tlm_rc_dec_known(reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(replaced)));
}

extern "C" void tlm_array_replace_take_acyclic_known(void* source,
                                                        int64_t index,
                                                        uint64_t value) {
    auto* array = static_cast<RuntimeArray*>(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    auto* replacement = reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(value));
    const bool shared = (array->header.rc_state & RC_SHARED) != 0;
    if (shared) tlm_rc_promote_shared(replacement);
    uint64_t replaced = words[index];
    if (shared) {
        replaced = __atomic_exchange_n(&words[index], value, __ATOMIC_ACQ_REL);
    } else {
        words[index] = value;
    }
    tlm_rc_dec_known(reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(replaced)));
}

static void arrayReplaceTakeRebindKnown(void* source, int64_t index,
                                        tlm::Object* replacement,
                                        int32_t fieldIndex,
                                        bool trackCycles) {
    auto* array = static_cast<RuntimeArray*>(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8
            || replacement == nullptr || fieldIndex < 0) {
        std::fprintf(stderr,
            "tulam runtime error: invalid rebinding array replacement\n");
        std::abort();
    }
    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    const uint32_t arrayState = __atomic_load_n(
        &array->header.rc_state, __ATOMIC_ACQUIRE);
    const uint32_t replacementState = __atomic_load_n(
        &replacement->header.rc_state, __ATOMIC_ACQUIRE);
    const uint64_t current = (arrayState & RC_SHARED)
        ? __atomic_load_n(&words[index], __ATOMIC_ACQUIRE)
        : words[index];
    const uint64_t captured = replacement->fields[fieldIndex];
    const bool currentTransferable = current == 0
        || __atomic_load_n(
            &reinterpret_cast<tlm::Object*>(
              static_cast<uintptr_t>(current))->header.rc_state,
            __ATOMIC_ACQUIRE) == 2;

    if (trackCycles) {
        markCycleTrackedKnownIfCandidate(reinterpret_cast<tlm::Object*>(array));
    }
    if ((arrayState & RC_SHARED) == 0 && replacementState == 1
            && current == captured && currentTransferable) {
        words[index] = static_cast<uint64_t>(
            reinterpret_cast<uintptr_t>(replacement));
        if (current != 0) {
            reinterpret_cast<tlm::Object*>(
                static_cast<uintptr_t>(current))->header.rc_state = 1;
        }
        addCounter(MEMORY_OWNED_TRANSFERS);
        return;
    }

    const uint64_t replacementWord = static_cast<uint64_t>(
        reinterpret_cast<uintptr_t>(replacement));
    if (trackCycles) {
        tlm_array_replace_take_known(source, index, replacementWord);
    } else {
        tlm_array_replace_take_acyclic_known(
            source, index, replacementWord);
    }
}

extern "C" void tlm_array_replace_take_rebind_known(void* source,
                                                       int64_t index,
                                                       tlm::Object* replacement,
                                                       int32_t fieldIndex) {
    arrayReplaceTakeRebindKnown(
        source, index, replacement, fieldIndex, true);
}

extern "C" void tlm_array_replace_take_rebind_acyclic_known(
        void* source, int64_t index, tlm::Object* replacement,
        int32_t fieldIndex) {
    arrayReplaceTakeRebindKnown(
        source, index, replacement, fieldIndex, false);
}

// Replace a strong slot by a strong field of the object currently stored in
// that slot. With exactly the slot edge and the caller's owned token, both
// edges move using raw stores. Aliased or shared values take the ordinary
// ownership barrier path, preserving the same semantics conservatively.
static void arrayReplaceOwnedFieldKnown(void* source, int64_t index,
                                        tlm::Object* owner,
                                        int32_t fieldIndex,
                                        bool trackCycles) {
    auto* array = static_cast<RuntimeArray*>(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8
            || owner == nullptr || fieldIndex < 0) {
        std::fprintf(stderr,
            "tulam runtime error: invalid owned-field array replacement\n");
        std::abort();
    }

    auto* words = reinterpret_cast<uint64_t*>(array->payload);
    const uint64_t ownerWord = static_cast<uint64_t>(
        reinterpret_cast<uintptr_t>(owner));
    const uint32_t arrayState = __atomic_load_n(
        &array->header.rc_state, __ATOMIC_ACQUIRE);
    const uint32_t ownerState = __atomic_load_n(
        &owner->header.rc_state, __ATOMIC_ACQUIRE);
    const uint64_t current = (arrayState & RC_SHARED)
        ? __atomic_load_n(&words[index], __ATOMIC_ACQUIRE)
        : words[index];
    const uint64_t replacement = (ownerState & RC_SHARED)
        ? __atomic_load_n(&owner->fields[fieldIndex], __ATOMIC_ACQUIRE)
        : owner->fields[fieldIndex];

    if (trackCycles) {
        markCycleTrackedKnownIfCandidate(reinterpret_cast<tlm::Object*>(array));
    }
    if ((arrayState & RC_SHARED) == 0 && ownerState == 2
            && current == ownerWord) {
        owner->fields[fieldIndex] = 0;
        words[index] = replacement;
        owner->header.rc_state = 1;
        addCounter(MEMORY_OWNED_TRANSFERS);
        return;
    }

    if (trackCycles) tlm_array_replace_known(source, index, replacement);
    else tlm_array_replace_acyclic_known(source, index, replacement);
}

extern "C" void tlm_array_replace_owned_field_known(void* source,
                                                       int64_t index,
                                                       tlm::Object* owner,
                                                       int32_t fieldIndex) {
    arrayReplaceOwnedFieldKnown(source, index, owner, fieldIndex, true);
}

extern "C" void tlm_array_replace_owned_field_acyclic_known(void* source,
                                                               int64_t index,
                                                               tlm::Object* owner,
                                                               int32_t fieldIndex) {
    arrayReplaceOwnedFieldKnown(source, index, owner, fieldIndex, false);
}

extern "C" void tlm_array_initialize_known(void* source, int64_t index,
                                              uint64_t value) {
    auto* array = static_cast<RuntimeArray*>(source);
    if (index < 0 || index >= array->length || array->element_bytes != 8) {
        std::fprintf(stderr, "tulam runtime error: array index out of bounds\n");
        std::abort();
    }
    auto* replacement = reinterpret_cast<tlm::Object*>(
        static_cast<uintptr_t>(value));
    tlm_rc_inc_known(replacement);
    reinterpret_cast<uint64_t*>(array->payload)[index] = value;
}

extern "C" void* tlm_array_slice(const void* source, int64_t start,
                                  int64_t end, int64_t elementBytes) {
    RuntimeArray* input = checkedRuntimeArray(source);
    const int64_t length = input->length;
    if (start < 0 || end < start || end > length) {
        std::fprintf(stderr, "tulam runtime error: array slice out of bounds\n");
        std::abort();
    }
    const int64_t resultLength = end - start;
    if (input->element_bytes != elementBytes) {
        std::fprintf(stderr, "tulam runtime error: array element layout mismatch\n");
        std::abort();
    }
    auto* result = static_cast<RuntimeArray*>(tlm_mutarray_alloc(
        static_cast<int32_t>(input->header.layout_id), resultLength, 0,
        elementBytes));
    const auto descriptor = descriptorCopy(input->header.layout_id);
    if (hasOwnedArrayElements(descriptor)) {
        const auto* sourceWords = reinterpret_cast<const uint64_t*>(input->payload);
        for (int64_t index = 0; index < resultLength; ++index) {
            tlm_array_replace(result, index, sourceWords[start + index]);
        }
    } else {
        std::memcpy(result->payload,
            input->payload + static_cast<size_t>(start * elementBytes),
            static_cast<size_t>(resultLength * elementBytes));
    }
    return result;
}

extern "C" void* tlm_array_update(const void* source, int64_t index,
                                   uint64_t valueBits, int64_t elementBytes) {
    RuntimeArray* input = checkedRuntimeArray(source);
    const int64_t length = input->length;
    if (index < 0 || index >= length) {
        std::fprintf(stderr, "tulam runtime error: array update out of bounds\n");
        std::abort();
    }
    if (input->element_bytes != elementBytes) {
        std::fprintf(stderr, "tulam runtime error: array element layout mismatch\n");
        std::abort();
    }
    auto* result = static_cast<RuntimeArray*>(tlm_mutarray_alloc(
        static_cast<int32_t>(input->header.layout_id), length, 0,
        elementBytes));
    const auto descriptor = descriptorCopy(input->header.layout_id);
    if (hasOwnedArrayElements(descriptor)) {
        const auto* sourceWords = reinterpret_cast<const uint64_t*>(input->payload);
        for (int64_t element = 0; element < length; ++element) {
            tlm_array_replace(result, element, sourceWords[element]);
        }
        tlm_array_replace(result, index, valueBits);
    } else {
        const size_t payloadBytes = static_cast<size_t>(length * elementBytes);
        std::memcpy(result->payload, input->payload, payloadBytes);
        std::memcpy(result->payload + static_cast<size_t>(index * elementBytes),
            &valueBits, static_cast<size_t>(elementBytes));
    }
    return result;
}

// Compatibility ABI for declarative externs used as first-class values. The
// specialized direct path above is the canonical mutable-array lowering.

extern "C" int64_t* __newmutarray(int64_t size, int64_t initVal) {
    return static_cast<int64_t*>(tlm_mutarray_alloc(
        static_cast<int32_t>(requiredLayoutId("runtime:mut-array:immediate")),
        size, static_cast<uint64_t>(initVal), 8));
}

extern "C" int64_t __mutread(int64_t* arr, int64_t index) {
    return static_cast<int64_t>(tlm_array_get_bits(arr, index, 8));
}

extern "C" void __mutwrite(int64_t* arr, int64_t index, int64_t value) {
    tlm_array_replace(arr, index, static_cast<uint64_t>(value));
}

extern "C" int64_t __mutlength(int64_t* arr) {
    return tlm_array_length(arr);
}

// ---- Mutable references ----

extern "C" int64_t* __newref(int64_t initVal) {
    auto* ref = tlm_alloc_slow(static_cast<int32_t>(
        requiredLayoutId("runtime:ref:immediate")), 1);
    tlm_set_field(ref, 0, static_cast<uint64_t>(initVal));
    return reinterpret_cast<int64_t*>(ref);
}

extern "C" int64_t __readref(int64_t* ref) {
    return static_cast<int64_t>(tlm_get_field(
        reinterpret_cast<tlm::Object*>(ref), 0));
}

extern "C" void __writeref(int64_t* ref, int64_t val) {
    tlm_replace_field(reinterpret_cast<tlm::Object*>(ref), 0,
        static_cast<uint64_t>(val));
}

// ---- Error handling ----

extern "C" [[noreturn]] void tlm_error(const char* msg) {
    std::fprintf(stderr, "tulam runtime error: %s\n", msg ? msg : "<null>");
    std::exit(1);
}

// ---- Clock ----

#if defined(__APPLE__)
#include <mach/mach_time.h>
extern "C" int64_t __clock_nanos() {
    static mach_timebase_info_data_t info = {0, 0};
    if (info.denom == 0) mach_timebase_info(&info);
    uint64_t ticks = mach_absolute_time();
    return static_cast<int64_t>(ticks * info.numer / info.denom);
}
#else
#include <time.h>
extern "C" int64_t __clock_nanos() {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return static_cast<int64_t>(ts.tv_sec) * 1000000000LL + ts.tv_nsec;
}
#endif

// ---- Reference counting and bounded reclamation ----

// The current native provider is single-worker. The queue is process-local so
// the standalone runtime needs no platform TLS runtime. Phase 13 replaces this
// storage behind the same ABI with worker-local queues before threads activate.
struct ReleaseEntry {
    tlm::Object* object;
    int16_t size_class;
    bool active;
    uint64_t generation;
};
struct ReleaseClassRef {
    size_t index;
    uint64_t generation;
};
static ReleaseEntry* release_queue = nullptr;
static size_t release_queue_size = 0;
static size_t release_queue_capacity = 0;
static size_t pending_release_count = 0;
static ReleaseClassRef* release_class_entries[NUM_SIZE_CLASSES] = {};
static size_t release_class_sizes[NUM_SIZE_CLASSES] = {};
static size_t release_class_capacities[NUM_SIZE_CLASSES] = {};
static uint64_t release_generation = 0;
static bool draining_releases = false;
static tlm::Object** cycle_candidates = nullptr;
static size_t cycle_candidate_size = 0;
static size_t cycle_candidate_capacity = 0;
static size_t cycle_candidate_active = 0;
struct CycleCandidateIndex {
    tlm::Object* object;
    size_t index;
    CycleCandidateIndex* next;
};
static CycleCandidateIndex** cycle_candidate_buckets = nullptr;
static size_t cycle_candidate_bucket_count = 0;
static tlm::Object** cycle_trial_members = nullptr;
static size_t cycle_trial_capacity = 0;
static tlm::Object** cycle_deferred = nullptr;
static size_t cycle_deferred_capacity = 0;
static size_t cycle_safe_point_ticks = 0;

static bool isManagedObject(const tlm::Object* obj) {
    if (!obj) return false;
    const auto* address = reinterpret_cast<const char*>(obj);
    if (findExternalAllocation(const_cast<tlm::Object*>(obj))) {
        return findFastLayout(obj->header.layout_id) != nullptr;
    }
    const ArenaRange* range = findArenaAllocation(obj);
    if (range && ((address - range->begin) & 7) == 0) {
        return findFastLayout(obj->header.layout_id) != nullptr;
    }
    return false;
}

static size_t releaseBudget() {
    switch (memory_profile) {
        case 1: return 4096; // throughput
        case 2: return 8;    // low latency
        case 3: return 8192; // memory tight
        default: return 64;  // balanced
    }
}

static size_t releasePressure() {
    switch (memory_profile) {
        case 1: return 4096; // throughput
        case 2: return 8;    // low latency
        case 3: return 1;    // memory tight
        default: return 64;  // balanced
    }
}

static size_t cycleBudget() {
    switch (memory_profile) {
        case 1: return 2048; // throughput
        case 2: return 8;    // low latency
        case 3: return 8192; // memory tight
        default: return 64;  // balanced
    }
}

static size_t cycleSafePointInterval() {
    switch (memory_profile) {
        case 1: return 262144; // throughput
        case 2: return 1024;   // low latency
        case 3: return 1;    // memory tight
        default: return 65536; // balanced
    }
}

static size_t cycleCandidatePressure() {
    switch (memory_profile) {
        case 1: return 256; // throughput
        case 2: return 8;   // low latency
        case 3: return 1;   // memory tight
        default: return 64; // balanced
    }
}

static size_t strongEdgeSlots(const tlm::Object* object,
                              const LayoutDescriptor& descriptor) {
    if (descriptor.flags & LAYOUT_VARIABLE_ARRAY) {
        const auto* array = reinterpret_cast<const RuntimeArray*>(object);
        return hasOwnedArrayElements(descriptor)
            ? static_cast<size_t>(std::max<int64_t>(0, array->length)) : 0;
    }
    return descriptor.field_count > 0
        ? static_cast<size_t>(descriptor.field_count) : 0;
}

static tlm::Object* strongEdgeAt(tlm::Object* object,
                                 const LayoutDescriptor& descriptor,
                                 size_t index) {
    uint64_t value = 0;
    if (descriptor.flags & LAYOUT_VARIABLE_ARRAY) {
        if (!hasOwnedArrayElements(descriptor)) return nullptr;
        auto* array = reinterpret_cast<RuntimeArray*>(object);
        if (index >= static_cast<size_t>(array->length)) return nullptr;
        std::memcpy(&value,
            array->payload + index * static_cast<size_t>(array->element_bytes),
            sizeof(value));
    } else {
        if (index >= static_cast<size_t>(std::max(0, descriptor.field_count))
                || !descriptor.field_plan
                || (descriptor.field_plan[index] != 'S'
                    && descriptor.field_plan[index] != 'C')) return nullptr;
        value = object->fields[index];
    }
    return reinterpret_cast<tlm::Object*>(static_cast<uintptr_t>(value));
}

static uint32_t loadRCState(const tlm::Object* obj) {
    return __atomic_load_n(&obj->header.rc_state, __ATOMIC_ACQUIRE);
}

static void markCycleTrackedKnown(tlm::Object* obj) {
    if (!obj) return;
    uint32_t state = loadRCState(obj);
    while (!(state & (RC_CYCLE_TRACKED | RC_PERSISTENT))) {
        const uint32_t next = state | RC_CYCLE_TRACKED;
        if (state & RC_SHARED) {
            if (__atomic_compare_exchange_n(&obj->header.rc_state, &state, next,
                    false, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) return;
        } else {
            obj->header.rc_state = next;
            return;
        }
    }
}

static void markCycleTrackedKnownIfCandidate(tlm::Object* obj) {
    if (!obj) return;
    const auto descriptor = descriptorCopy(obj->header.layout_id);
    if (descriptor.flags & LAYOUT_CYCLE_CANDIDATE) {
        markCycleTrackedKnown(obj);
    }
}

static void markCycleTracked(tlm::Object* obj) {
    if (!isManagedObject(obj)) return;
    markCycleTrackedKnown(obj);
}

static void appendObject(tlm::Object*** storage, size_t* size,
                         size_t* capacity, tlm::Object* obj,
                         const char* purpose) {
    if (*size == *capacity) {
        const size_t next_capacity = *capacity == 0 ? 256 : *capacity * 2;
        void* next = std::realloc(*storage,
            next_capacity * sizeof(tlm::Object*));
        if (!next) {
            std::fprintf(stderr, "tulam: out of memory growing %s\n", purpose);
            std::abort();
        }
        *storage = static_cast<tlm::Object**>(next);
        *capacity = next_capacity;
    }
    (*storage)[(*size)++] = obj;
}

static void notePendingReleaseCount() {
#if defined(TULAM_MEMORY_INSTRUMENT)
    memory_counters[MEMORY_PENDING_RELEASE] = pending_release_count;
    noteMaximum(MEMORY_PEAK_PENDING_RELEASE, pending_release_count);
#endif
}

static void appendReleaseClassIndex(int size_class, size_t entry_index) {
    if (size_class < 0) return;
    auto& size = release_class_sizes[size_class];
    auto& capacity = release_class_capacities[size_class];
    if (size == capacity) {
        const size_t next_capacity = capacity == 0 ? 64 : capacity * 2;
        void* next = std::realloc(release_class_entries[size_class],
            next_capacity * sizeof(ReleaseClassRef));
        if (!next) {
            std::fprintf(stderr,
                "tulam: out of memory growing release size-class index\n");
            std::abort();
        }
        release_class_entries[size_class] =
            static_cast<ReleaseClassRef*>(next);
        capacity = next_capacity;
    }
    release_class_entries[size_class][size++] = ReleaseClassRef {
        entry_index, release_queue[entry_index].generation
    };
    tlm_free_class_mask |= uint64_t{1} << size_class;
}

static void appendReleaseEntry(tlm::Object* object, int size_class) {
    if (release_queue_size == release_queue_capacity) {
        const size_t next_capacity = release_queue_capacity == 0
            ? 256 : release_queue_capacity * 2;
        void* next = std::realloc(release_queue,
            next_capacity * sizeof(ReleaseEntry));
        if (!next) {
            std::fprintf(stderr,
                "tulam: out of memory growing release queue\n");
            std::abort();
        }
        release_queue = static_cast<ReleaseEntry*>(next);
        release_queue_capacity = next_capacity;
    }
    const size_t index = release_queue_size++;
    release_queue[index] = ReleaseEntry { object,
        static_cast<int16_t>(size_class), true, ++release_generation };
    ++pending_release_count;
    notePendingReleaseCount();
    appendReleaseClassIndex(size_class, index);
}

static void deactivateReleaseEntry(size_t index) {
    if (index >= release_queue_size || !release_queue[index].active) return;
    release_queue[index].active = false;
    if (pending_release_count > 0) --pending_release_count;
    notePendingReleaseCount();
}

static void trimInactiveReleaseTail() {
    while (release_queue_size > 0
            && !release_queue[release_queue_size - 1].active) {
        --release_queue_size;
    }
}

static size_t takeReleaseClassEntry(int size_class) {
    auto& size = release_class_sizes[size_class];
    while (size > 0) {
        const ReleaseClassRef ref = release_class_entries[size_class][--size];
        addCounter(MEMORY_REUSE_QUEUE_PROBES);
        if (ref.index < release_queue_size
                && release_queue[ref.index].active
                && release_queue[ref.index].size_class == size_class
                && release_queue[ref.index].generation == ref.generation) {
            return ref.index;
        }
    }
    if (!free_lists[size_class]) {
        tlm_free_class_mask &= ~(uint64_t{1} << size_class);
    }
    return std::numeric_limits<size_t>::max();
}

static size_t cycleCandidateBucket(tlm::Object* object, size_t bucket_count) {
    return externalBucketIndex(object, bucket_count);
}

static void resizeCycleCandidateBuckets(size_t next_count) {
    auto** next = static_cast<CycleCandidateIndex**>(
        std::malloc(next_count * sizeof(CycleCandidateIndex*)));
    if (!next) {
        std::fprintf(stderr,
            "tulam: out of memory growing cycle candidate index\n");
        std::abort();
    }
    zeroPointerTable(next, next_count);
    for (size_t bucket = 0; bucket < cycle_candidate_bucket_count; ++bucket) {
        CycleCandidateIndex* entry = cycle_candidate_buckets[bucket];
        while (entry) {
            CycleCandidateIndex* following = entry->next;
            const size_t index = cycleCandidateBucket(entry->object, next_count);
            entry->next = next[index];
            next[index] = entry;
            entry = following;
        }
    }
    std::free(cycle_candidate_buckets);
    cycle_candidate_buckets = next;
    cycle_candidate_bucket_count = next_count;
}

static CycleCandidateIndex* findCycleCandidate(tlm::Object* object) {
    if (cycle_candidate_bucket_count == 0) return nullptr;
    CycleCandidateIndex* entry = cycle_candidate_buckets[
        cycleCandidateBucket(object, cycle_candidate_bucket_count)];
    while (entry && entry->object != object) entry = entry->next;
    return entry;
}

static void indexCycleCandidate(tlm::Object* object, size_t candidate_index) {
    if (cycle_candidate_bucket_count == 0) resizeCycleCandidateBuckets(256);
    if ((cycle_candidate_active + 1) * 4
            > cycle_candidate_bucket_count * 3) {
        resizeCycleCandidateBuckets(cycle_candidate_bucket_count * 2);
    }
    const size_t bucket = cycleCandidateBucket(
        object, cycle_candidate_bucket_count);
    auto* entry = static_cast<CycleCandidateIndex*>(
        std::malloc(sizeof(CycleCandidateIndex)));
    if (!entry) {
        std::fprintf(stderr, "tulam: out of memory indexing cycle candidate\n");
        std::abort();
    }
    *entry = CycleCandidateIndex {
        object, candidate_index, cycle_candidate_buckets[bucket]
    };
    cycle_candidate_buckets[bucket] = entry;
    ++cycle_candidate_active;
}

static void unindexCycleCandidate(tlm::Object* object, bool clear_slot) {
    if (cycle_candidate_bucket_count == 0) return;
    const size_t bucket = cycleCandidateBucket(
        object, cycle_candidate_bucket_count);
    CycleCandidateIndex** link = &cycle_candidate_buckets[bucket];
    while (*link && (*link)->object != object) link = &(*link)->next;
    if (!*link) return;
    CycleCandidateIndex* found = *link;
    if (clear_slot && found->index < cycle_candidate_size) {
        cycle_candidates[found->index] = nullptr;
    }
    *link = found->next;
    std::free(found);
    if (cycle_candidate_active > 0) --cycle_candidate_active;
}

static void trimCycleCandidateTail() {
    while (cycle_candidate_size > 0
            && !cycle_candidates[cycle_candidate_size - 1]) {
        --cycle_candidate_size;
    }
}

static void ensureObjectScratch(tlm::Object*** storage, size_t* capacity,
                                size_t required, const char* purpose) {
    if (*capacity >= required) return;
    size_t next_capacity = *capacity == 0 ? 64 : *capacity;
    while (next_capacity < required) {
        if (next_capacity > std::numeric_limits<size_t>::max() / 2) {
            next_capacity = required;
            break;
        }
        next_capacity *= 2;
    }
    void* next = std::realloc(*storage,
        next_capacity * sizeof(tlm::Object*));
    if (!next) {
        std::fprintf(stderr, "tulam: out of memory growing %s\n", purpose);
        std::abort();
    }
    *storage = static_cast<tlm::Object**>(next);
    *capacity = next_capacity;
}

static bool hasPendingReleasedClass(int size_class) {
    if (size_class < 0 || size_class >= NUM_SIZE_CLASSES) return false;
    auto& size = release_class_sizes[size_class];
    while (size > 0) {
        const ReleaseClassRef& ref =
            release_class_entries[size_class][size - 1];
        if (ref.index < release_queue_size
                && release_queue[ref.index].active
                && release_queue[ref.index].size_class == size_class
                && release_queue[ref.index].generation == ref.generation) {
            return true;
        }
        --size;
    }
    return false;
}

static void bufferTrackedCycleCandidate(tlm::Object* obj, uint32_t state) {
    if ((state & (RC_PERSISTENT | RC_COUNT_MASK)) == 0
            || (state & RC_PERSISTENT) != 0) return;
    if (!(state & RC_CYCLE_TRACKED)) return;
    if (findCycleCandidate(obj)) return;
    appendObject(&cycle_candidates, &cycle_candidate_size,
        &cycle_candidate_capacity, obj, "cycle candidate buffer");
    indexCycleCandidate(obj, cycle_candidate_size - 1);
    addCounter(MEMORY_CYCLE_BUFFERED);
}

static void bufferCycleCandidate(tlm::Object* obj) {
    if (!isManagedObject(obj)) return;
    const uint32_t state = loadRCState(obj);
    if ((state & (RC_PERSISTENT | RC_COUNT_MASK)) == 0
            || (state & RC_PERSISTENT) != 0) return;
    const auto descriptor = descriptorCopy(obj->header.layout_id);
    if (!(descriptor.flags & LAYOUT_CYCLE_CANDIDATE)
            && !(state & RC_CYCLE_TRACKED)) return;
    if (!(state & RC_CYCLE_TRACKED)) markCycleTracked(obj);
    bufferTrackedCycleCandidate(obj, loadRCState(obj));
}

static void removeCycleCandidate(tlm::Object* object) {
    unindexCycleCandidate(object, true);
    trimCycleCandidateTail();
}

static uint32_t decrementReference(tlm::Object* obj, uint32_t state) {
    for (;;) {
        if (state & RC_PERSISTENT) return state & RC_COUNT_MASK;
        const uint32_t count = state & RC_COUNT_MASK;
        if (count == 0) return 0;
        const uint32_t next = (state & ~RC_COUNT_MASK) | (count - 1);
        if (state & RC_SHARED) {
            addCounter(MEMORY_ATOMIC_RC);
            if (__atomic_compare_exchange_n(&obj->header.rc_state, &state, next,
                    false, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
                return count - 1;
            }
        } else {
            obj->header.rc_state = next;
            return count - 1;
        }
    }
}

static bool enqueueReleasedKnown(tlm::Object* obj) {
    if (!obj) return false;
    const uint32_t initial = loadRCState(obj);
    if ((initial & RC_PERSISTENT) != 0
            || (initial & RC_COUNT_MASK) == 0) return false;
    addCounter(MEMORY_RELEASES);
    const uint32_t count = decrementReference(obj, initial);
    if (count == 0) {
        if (initial & RC_CYCLE_TRACKED) removeCycleCandidate(obj);
        const auto descriptor = descriptorCopy(obj->header.layout_id);
        int size_class = -1;
        if (!(descriptor.flags
                & (LAYOUT_VARIABLE_ARRAY | LAYOUT_VARIABLE_STRING))
                && descriptor.field_count >= 0) {
            size_class = sizeClass(
                tlm::objectSize(descriptor.field_count));
        }
        appendReleaseEntry(obj, size_class);
        return true;
    } else if (initial & RC_CYCLE_TRACKED) {
        bufferTrackedCycleCandidate(obj, loadRCState(obj));
        return true;
    }
    return false;
}

static void enqueueReleased(tlm::Object* obj) {
    if (!isManagedObject(obj)) return;
    enqueueReleasedKnown(obj);
}

static void enqueueReleasedEdge(tlm::Object* object,
                                const LayoutDescriptor& descriptor,
                                size_t index) {
    auto* child = strongEdgeAt(object, descriptor, index);
    const bool checked = descriptor.field_plan
        && descriptor.field_count >= 0
        && index < static_cast<size_t>(descriptor.field_count)
        && descriptor.field_plan[index] == 'C';
    const bool checkedArray = (descriptor.flags & LAYOUT_VARIABLE_ARRAY)
        && hasCheckedArrayElements(descriptor);
    if (checked || checkedArray) enqueueReleased(child);
    else enqueueReleasedKnown(child);
}

// Reuse a uniquely dead exact-size cell before it reaches the allocator free
// list. Releasing the old edges first preserves ownership while allowing a
// producer in another function to consume the physical cell immediately.
static tlm::Object* takeReleasedCell(size_t size, uint32_t layout_id,
                                     int32_t field_count, bool clear_fields) {
    const int size_class = sizeClass(size);
    if (pending_release_count == 0 || size_class < 0) return nullptr;
    for (;;) {
        const size_t index = takeReleaseClassEntry(size_class);
        if (index == std::numeric_limits<size_t>::max()) return nullptr;
        tlm::Object* candidate = release_queue[index].object;
        const auto descriptor = descriptorCopy(candidate->header.layout_id);
        if ((descriptor.flags
                & (LAYOUT_VARIABLE_ARRAY | LAYOUT_VARIABLE_STRING))
                || descriptor.field_count < 0
                || tlm::objectSize(descriptor.field_count) != size) {
            std::fprintf(stderr,
                "tulam: corrupt release size-class index for layout %u\n",
                candidate->header.layout_id);
            std::abort();
        }
        deactivateReleaseEntry(index);
        trimInactiveReleaseTail();
        const size_t slots = strongEdgeSlots(candidate, descriptor);
        for (size_t field = 0; field < slots; ++field) {
            enqueueReleasedEdge(candidate, descriptor, field);
        }
        noteFree(size);
        new (&candidate->header) tlm::Header(layout_id);
        if (clear_fields && field_count > 0) {
            std::memset(candidate->fields, 0,
                static_cast<size_t>(field_count) * sizeof(uint64_t));
        }
        noteAllocation(size, true);
        addCounter(MEMORY_READY_REUSE_HITS);
        if (!free_lists[size_class]
                && !hasPendingReleasedClass(size_class)) {
            tlm_free_class_mask &= ~(uint64_t{1} << size_class);
        }
        return candidate;
    }
}

// Consume one compiler-proved owned candidate and produce one fresh ownership
// token. A unique fixed-size object can be reinitialized in place; every
// other case preserves semantics by releasing the candidate and allocating.
extern "C" tlm::Object* tlm_reuse_or_alloc_known(
        tlm::Object* candidate, int32_t raw_layout_id, int32_t field_count) {
    const uint32_t layout_id = static_cast<uint32_t>(raw_layout_id);
    const auto target_descriptor = descriptorCopy(layout_id, field_count);
    if (target_descriptor.field_count >= 0
            && target_descriptor.field_count != field_count) {
        std::fprintf(stderr, "tulam: layout %u expected %d fields, got %d\n",
            layout_id, target_descriptor.field_count, field_count);
        std::abort();
    }
    const size_t target_size = tlm::objectSize(field_count);

    if (candidate) {
        const uint32_t state = candidate->header.rc_state;
        const auto old_descriptor = descriptorCopy(candidate->header.layout_id);
        const bool fixed = old_descriptor.field_count >= 0
            && !(old_descriptor.flags
                & (LAYOUT_CYCLE_CANDIDATE
                    | LAYOUT_VARIABLE_ARRAY | LAYOUT_VARIABLE_STRING));
        const bool exact_size = fixed
            && tlm::objectSize(old_descriptor.field_count) == target_size;
        if (state == 1 && exact_size) {
            const size_t slots = strongEdgeSlots(candidate, old_descriptor);
            for (size_t field = 0; field < slots; ++field) {
                enqueueReleasedEdge(candidate, old_descriptor, field);
            }
            noteFree(target_size);
            new (&candidate->header) tlm::Header(layout_id);
            noteAllocation(target_size, true);
            return candidate;
        }
        tlm_rc_dec_known(candidate);
    }
    return allocateSlow(raw_layout_id, field_count, false);
}

static void drainReleaseBudget(size_t budget) {
    if (draining_releases) return;
    draining_releases = true;
    size_t work = 0;
    while (pending_release_count > 0 && work < budget) {
        trimInactiveReleaseTail();
        if (release_queue_size == 0) break;
        const size_t index = release_queue_size - 1;
        ReleaseEntry& entry = release_queue[index];
        tlm::Object* obj = entry.object;
        deactivateReleaseEntry(index);
        trimInactiveReleaseTail();
        const auto descriptor = descriptorCopy(obj->header.layout_id);
        const size_t slots = strongEdgeSlots(obj, descriptor);
        for (size_t index = 0; index < slots; ++index) {
            enqueueReleasedEdge(obj, descriptor, index);
        }
        tlm_free(obj);
        ++work;
    }
    noteMaximum(MEMORY_MAX_RELEASE_SLICE, work);
    draining_releases = false;
}

static bool containsObject(tlm::Object* const* objects, size_t count,
                           const tlm::Object* object) {
    for (size_t index = 0; index < count; ++index) {
        if (objects[index] == object) return true;
    }
    return false;
}

static void removeCycleMembers(tlm::Object* const* members, size_t count) {
    for (size_t index = 0; index < count; ++index) {
        unindexCycleCandidate(members[index], true);
    }
    trimCycleCandidateTail();
}

enum CycleResult { CycleStale, CycleReachable, CycleDeferred, CycleReclaimed };

static CycleResult collectCycleCandidate(tlm::Object* root, size_t budget,
                                         size_t* work_done) {
    *work_done = 1;
    if (!isManagedObject(root)) return CycleStale;
    const uint32_t root_state = loadRCState(root);
    if ((root_state & RC_PERSISTENT) != 0
            || (root_state & RC_COUNT_MASK) == 0) return CycleStale;

    const size_t capacity = budget == 0 ? 1 : budget;
    ensureObjectScratch(&cycle_trial_members, &cycle_trial_capacity,
        capacity, "cycle trial storage");
    tlm::Object** members = cycle_trial_members;
    size_t member_count = 1;
    members[0] = root;
    bool exceeded = false;
    for (size_t cursor = 0; cursor < member_count && !exceeded; ++cursor) {
        tlm::Object* object = members[cursor];
        const auto descriptor = descriptorCopy(object->header.layout_id);
        const size_t slots = strongEdgeSlots(object, descriptor);
        for (size_t index = 0; index < slots; ++index) {
            auto* child = strongEdgeAt(object, descriptor, index);
            if (!isManagedObject(child)
                    || (loadRCState(child) & RC_COUNT_MASK) == 0
                    || containsObject(members, member_count, child)) {
                continue;
            }
            if (member_count == capacity) {
                exceeded = true;
                break;
            }
            members[member_count++] = child;
        }
    }
    *work_done = member_count;
    if (exceeded) {
        return CycleDeferred;
    }

    uint64_t references = 0;
    uint64_t internal_edges = 0;
    for (size_t cursor = 0; cursor < member_count; ++cursor) {
        tlm::Object* object = members[cursor];
        const uint32_t state = loadRCState(object);
        if (state & RC_PERSISTENT) {
            return CycleReachable;
        }
        references += state & RC_COUNT_MASK;
        const auto descriptor = descriptorCopy(object->header.layout_id);
        const size_t slots = strongEdgeSlots(object, descriptor);
        for (size_t index = 0; index < slots; ++index) {
            auto* child = strongEdgeAt(object, descriptor, index);
            if (containsObject(members, member_count, child)) ++internal_edges;
        }
    }
    if (references != internal_edges) {
        for (size_t cursor = 0; cursor < member_count; ++cursor) {
            markCycleTracked(members[cursor]);
        }
        return CycleReachable;
    }

    removeCycleMembers(members, member_count);
    for (size_t cursor = 0; cursor < member_count; ++cursor) {
        tlm::Object* object = members[cursor];
        const auto descriptor = descriptorCopy(object->header.layout_id);
        const size_t slots = strongEdgeSlots(object, descriptor);
        for (size_t index = 0; index < slots; ++index) {
            auto* child = strongEdgeAt(object, descriptor, index);
            if (!containsObject(members, member_count, child)) {
                const bool checked = descriptor.field_plan
                    && descriptor.field_count >= 0
                    && index < static_cast<size_t>(descriptor.field_count)
                    && descriptor.field_plan[index] == 'C';
                const bool checkedArray =
                    (descriptor.flags & LAYOUT_VARIABLE_ARRAY)
                    && hasCheckedArrayElements(descriptor);
                if (checked || checkedArray) enqueueReleased(child);
                else enqueueReleasedKnown(child);
            }
        }
    }
    for (size_t cursor = 0; cursor < member_count; ++cursor) {
        tlm_free(members[cursor]);
    }
    addCounter(MEMORY_CYCLE_RECLAIMED, member_count);
    return CycleReclaimed;
}

static size_t drainCycleBudget(size_t budget) {
    if (budget == 0 || cycle_candidate_active == 0) return 0;
    const size_t attempts = std::min(cycle_candidate_active, budget);
    ensureObjectScratch(&cycle_deferred, &cycle_deferred_capacity,
        attempts, "deferred cycle storage");
    size_t deferred_count = 0;
    size_t work = 0;
    size_t reclaimed = 0;
    for (size_t attempt = 0;
            attempt < attempts && work < budget && cycle_candidate_active > 0;
            ++attempt) {
        trimCycleCandidateTail();
        if (cycle_candidate_size == 0) break;
        tlm::Object* root = cycle_candidates[--cycle_candidate_size];
        if (!root) continue;
        unindexCycleCandidate(root, false);
        size_t candidate_work = 0;
        addCounter(MEMORY_CYCLE_ATTEMPTS);
        const CycleResult result = collectCycleCandidate(
            root, budget - work, &candidate_work);
        work += std::max<size_t>(1, candidate_work);
        if (result == CycleDeferred) {
            cycle_deferred[deferred_count++] = root;
            addCounter(MEMORY_CYCLE_DEFERRED);
        } else if (result == CycleReclaimed) {
            ++reclaimed;
        }
    }
    for (size_t index = 0; index < deferred_count; ++index) {
        appendObject(&cycle_candidates, &cycle_candidate_size,
            &cycle_candidate_capacity, cycle_deferred[index],
            "cycle candidate buffer");
        indexCycleCandidate(cycle_deferred[index], cycle_candidate_size - 1);
    }
    noteMaximum(MEMORY_MAX_CYCLE_SLICE, work);
    return reclaimed;
}

static void reachCycleSafePoint() {
    if (cycle_candidate_active == 0) return;
    ++cycle_safe_point_ticks;
    if (cycle_safe_point_ticks < cycleSafePointInterval()
            && cycle_candidate_active < cycleCandidatePressure()) return;
    cycle_safe_point_ticks = 0;
    drainCycleBudget(cycleBudget());
}

extern "C" void tlm_rc_inc_known(tlm::Object* obj) {
    if (!obj) return;
    addCounter(MEMORY_RETAINS);
    uint32_t state = loadRCState(obj);
    for (;;) {
        if (state & RC_PERSISTENT) return;
        const uint32_t count = state & RC_COUNT_MASK;
        const uint32_t next = count == RC_COUNT_MASK
            ? RC_PERSISTENT
            : (state & ~RC_COUNT_MASK) | (count + 1);
        if (state & RC_SHARED) {
            addCounter(MEMORY_ATOMIC_RC);
            if (__atomic_compare_exchange_n(&obj->header.rc_state, &state, next,
                    false, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) return;
        } else {
            obj->header.rc_state = next;
            return;
        }
    }
}

extern "C" void tlm_rc_inc(tlm::Object* obj) {
    addCounter(MEMORY_CHECKED_RC);
    if (!isManagedObject(obj)) return;
    tlm_rc_inc_known(obj);
}

extern "C" void tlm_rc_dec_known(tlm::Object* obj) {
    if (!obj) return;
    const bool scheduled = enqueueReleasedKnown(obj);
    if (pending_release_count >= releasePressure()) {
        drainReleaseBudget(releaseBudget());
    }
    if (scheduled) reachCycleSafePoint();
}

extern "C" void tlm_rc_dec(tlm::Object* obj) {
    addCounter(MEMORY_CHECKED_RC);
    if (!isManagedObject(obj)) return;
    tlm_rc_dec_known(obj);
}

extern "C" void tlm_rc_promote_shared(tlm::Object* obj) {
    if (!isManagedObject(obj)) return;
    addCounter(MEMORY_PUBLICATIONS);
    tlm::Object** pending = nullptr;
    size_t pending_size = 0;
    size_t pending_capacity = 0;
    appendObject(&pending, &pending_size, &pending_capacity, obj,
        "publication queue");
    for (size_t cursor = 0; cursor < pending_size; ++cursor) {
        tlm::Object* current = pending[cursor];
        uint32_t state = loadRCState(current);
        while (!(state & (RC_SHARED | RC_PERSISTENT))) {
            const uint32_t next = state | RC_SHARED;
            if (__atomic_compare_exchange_n(&current->header.rc_state,
                    &state, next, false, __ATOMIC_RELEASE, __ATOMIC_ACQUIRE)) {
                state = next;
                break;
            }
        }
        const auto descriptor = descriptorCopy(current->header.layout_id);
        const size_t slots = strongEdgeSlots(current, descriptor);
        for (size_t index = 0; index < slots; ++index) {
            auto* child = strongEdgeAt(current, descriptor, index);
            if (isManagedObject(child)
                    && !containsObject(pending, pending_size, child)) {
                appendObject(&pending, &pending_size, &pending_capacity, child,
                    "publication queue");
            }
        }
    }
    std::free(pending);
}

extern "C" void tlm_replace_field(tlm::Object* obj, int32_t index,
                                    uint64_t value) {
    if (!isManagedObject(obj)) return;
    const auto descriptor = descriptorCopy(obj->header.layout_id);
    if (index < 0 || index >= descriptor.field_count) {
        std::fprintf(stderr, "tulam: field replacement index out of bounds\n");
        std::abort();
    }
    const char field_kind = descriptor.field_plan
        ? descriptor.field_plan[static_cast<size_t>(index)] : 'I';
    const bool strong = field_kind == 'S' || field_kind == 'C';
    const bool checked = field_kind == 'C';
    const uint64_t old_value = obj->fields[index];
    if (strong) {
        auto* new_object = reinterpret_cast<tlm::Object*>(
            static_cast<uintptr_t>(value));
        if (descriptor.flags & LAYOUT_CYCLE_CANDIDATE) {
            markCycleTracked(obj);
        }
        if (loadRCState(obj) & RC_SHARED) tlm_rc_promote_shared(new_object);
        if (checked) tlm_rc_inc(new_object);
        else tlm_rc_inc_known(new_object);
    }
    const bool shared = (loadRCState(obj) & RC_SHARED) != 0;
    const uint64_t replaced = shared
        ? __atomic_exchange_n(&obj->fields[index], value, __ATOMIC_ACQ_REL)
        : (obj->fields[index] = value, old_value);
    if (strong) {
        auto* replaced_object = reinterpret_cast<tlm::Object*>(
            static_cast<uintptr_t>(replaced));
        if (checked) enqueueReleased(replaced_object);
        else enqueueReleasedKnown(replaced_object);
        drainReleaseBudget(releaseBudget());
        reachCycleSafePoint();
    }
}

extern "C" void tlm_memory_set_profile(int32_t profile) {
    memory_profile = profile < 0 ? 0 : (profile > 3 ? 3 : profile);
    cycle_safe_point_ticks = 0;
}

extern "C" void tlm_memory_drain() {
    while (pending_release_count > 0) {
        drainReleaseBudget(std::numeric_limits<size_t>::max());
    }
    size_t full_budget = std::max<size_t>(cycleBudget(), 64);
    while (cycle_candidate_active > 0) {
        const size_t before = cycle_candidate_active;
        drainCycleBudget(full_budget);
        if (cycle_candidate_active >= before) {
            if (full_budget == std::numeric_limits<size_t>::max()) break;
            full_budget = full_budget > std::numeric_limits<size_t>::max() / 2
                ? std::numeric_limits<size_t>::max() : full_budget * 2;
        }
    }
    while (pending_release_count > 0) {
        drainReleaseBudget(std::numeric_limits<size_t>::max());
    }
}

extern "C" void tlm_memory_reset_counters() {
    cycle_safe_point_ticks = 0;
#if defined(TULAM_MEMORY_INSTRUMENT)
    std::memset(memory_counters, 0, sizeof(memory_counters));
#endif
}

extern "C" uint64_t tlm_memory_counter(int32_t counter) {
#if defined(TULAM_MEMORY_INSTRUMENT)
    if (counter < 0 || counter >= MEMORY_COUNTER_COUNT) return 0;
    return memory_counters[static_cast<size_t>(counter)];
#else
    (void)counter;
    return 0;
#endif
}
