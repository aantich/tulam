// tulam Runtime System — Implementation
// Phase A.1: malloc-based allocation, no real GC.
#include "tlm_runtime.hpp"
#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <limits>
#include <new>

// ---- Allocation (bump-pointer arena with free lists) ----

static constexpr size_t ARENA_SIZE = 64 * 1024 * 1024;  // 64 MB

// Exported arena globals for inline bump allocation from LLVM IR
extern "C" char* tlm_arena_ptr  = nullptr;
extern "C" char* tlm_arena_end  = nullptr;
static char* arena_base = nullptr;

// Size-class free lists: 16, 24, 32, 48, 64, 96, 128, 256 bytes
static constexpr int NUM_SIZE_CLASSES = 8;
static constexpr size_t SIZE_CLASSES[NUM_SIZE_CLASSES] = {16, 24, 32, 48, 64, 96, 128, 256};
static void* free_lists[NUM_SIZE_CLASSES] = {};

static int sizeClass(size_t size) {
    for (int i = 0; i < NUM_SIZE_CLASSES; i++) {
        if (size <= SIZE_CLASSES[i]) return i;
    }
    return -1;  // too large for free list
}

// Slow path: called when arena is exhausted or first allocation
extern "C" tlm::Object* tlm_alloc_slow(int32_t tag, int32_t num_fields) {
    size_t size = tlm::objectSize(num_fields);
    // Align to 8 bytes
    size = (size + 7) & ~static_cast<size_t>(7);

    // Check free list first
    int sc = sizeClass(size);
    if (sc >= 0 && free_lists[sc]) {
        auto* obj = static_cast<tlm::Object*>(free_lists[sc]);
        free_lists[sc] = *reinterpret_cast<void**>(obj);
        new (&obj->header) tlm::Header(static_cast<uint16_t>(tag),
                                        static_cast<uint8_t>(num_fields));
        if (num_fields > 0) {
            std::memset(obj->fields, 0, static_cast<size_t>(num_fields) * sizeof(uint64_t));
        }
        return obj;
    }

    // Allocate new arena if needed
    if (!arena_base || tlm_arena_ptr + size > tlm_arena_end) {
        arena_base = static_cast<char*>(std::malloc(ARENA_SIZE));
        if (!arena_base) {
            std::fprintf(stderr, "tulam: out of memory (arena %zu bytes)\n", ARENA_SIZE);
            std::exit(1);
        }
        tlm_arena_ptr = arena_base;
        tlm_arena_end = arena_base + ARENA_SIZE;
    }

    auto* obj = reinterpret_cast<tlm::Object*>(tlm_arena_ptr);
    tlm_arena_ptr += size;

    new (&obj->header) tlm::Header(static_cast<uint16_t>(tag),
                                    static_cast<uint8_t>(num_fields));
    if (num_fields > 0) {
        std::memset(obj->fields, 0, static_cast<size_t>(num_fields) * sizeof(uint64_t));
    }
    return obj;
}

// Backward-compatible wrapper (calls slow path)
extern "C" tlm::Object* tlm_alloc(int32_t tag, int32_t num_fields) {
    return tlm_alloc_slow(tag, num_fields);
}

// Free an object back to its size-class free list
extern "C" void tlm_free(tlm::Object* obj) {
    if (!obj) return;
    size_t size = tlm::objectSize(obj->header.arity);
    size = (size + 7) & ~static_cast<size_t>(7);
    int sc = sizeClass(size);
    if (sc >= 0) {
        *reinterpret_cast<void**>(obj) = free_lists[sc];
        free_lists[sc] = obj;
    }
    // Objects too large for free list are leaked (arena reclaimed on exit)
}

// ---- Field access ----

extern "C" uint64_t tlm_get_field(tlm::Object* obj, int32_t index) {
    return obj->getField(index);
}

extern "C" void tlm_set_field(tlm::Object* obj, int32_t index, uint64_t value) {
    obj->setField(index, value);
}

extern "C" uint16_t tlm_get_tag(tlm::Object* obj) {
    return obj->getTag();
}

// ---- Printing ----

extern "C" void tlm_print_int(int64_t val) {
    std::printf("%lld", static_cast<long long>(val));
}

extern "C" void tlm_print_float(double val) {
    std::printf("%g", val);
}

extern "C" void tlm_print_string(const char* s) {
    std::printf("%s", s);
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

extern "C" const char* __string_concat(const char* a, const char* b) {
    size_t la = std::strlen(a);
    size_t lb = std::strlen(b);
    char* result = static_cast<char*>(std::malloc(la + lb + 1));
    std::memcpy(result, a, la);
    std::memcpy(result + la, b, lb + 1);
    return result;
}

extern "C" void __print_string(const char* s) {
    std::printf("%s", s);
}

extern "C" void __print_newline() {
    std::putchar('\n');
    std::fflush(stdout);
}

extern "C" const char* __show_i64(int64_t val) {
    char buf[32];
    std::snprintf(buf, sizeof(buf), "%lld", static_cast<long long>(val));
    return strdup(buf);
}

extern "C" const char* __show_f64(double val) {
    char buf[64];
    std::snprintf(buf, sizeof(buf), "%g", val);
    return strdup(buf);
}

extern "C" const char* __show_bool(int64_t val) {
    return val ? "True" : "False";
}

extern "C" const char* __show_char(int32_t c) {
    char buf[16];
    if (c == '\n')      std::snprintf(buf, sizeof(buf), "'\\n'");
    else if (c == '\t') std::snprintf(buf, sizeof(buf), "'\\t'");
    else if (c == '\r') std::snprintf(buf, sizeof(buf), "'\\r'");
    else if (c == '\\') std::snprintf(buf, sizeof(buf), "'\\\\'" );
    else if (c == '\'') std::snprintf(buf, sizeof(buf), "'\\''" );
    else if (c >= 32 && c < 127) std::snprintf(buf, sizeof(buf), "'%c'", static_cast<char>(c));
    else std::snprintf(buf, sizeof(buf), "'\\x%X'", static_cast<unsigned>(c));
    return strdup(buf);
}

extern "C" const char* __string_show(const char* s) {
    size_t len = std::strlen(s);
    char* result = static_cast<char*>(std::malloc(len + 3)); // " + s + " + \0
    result[0] = '"';
    std::memcpy(result + 1, s, len);
    result[len + 1] = '"';
    result[len + 2] = '\0';
    return result;
}

// ---- String comparison & query ----

extern "C" int64_t __string_length(const char* s) {
    return static_cast<int64_t>(std::strlen(s));
}

extern "C" int64_t __string_eq(const char* a, const char* b) {
    return std::strcmp(a, b) == 0 ? 1 : 0;
}

extern "C" int64_t __string_neq(const char* a, const char* b) {
    return std::strcmp(a, b) != 0 ? 1 : 0;
}

extern "C" int64_t __string_lt(const char* a, const char* b) {
    return std::strcmp(a, b) < 0 ? 1 : 0;
}

extern "C" int64_t __string_le(const char* a, const char* b) {
    return std::strcmp(a, b) <= 0 ? 1 : 0;
}

extern "C" int64_t __string_gt(const char* a, const char* b) {
    return std::strcmp(a, b) > 0 ? 1 : 0;
}

extern "C" int64_t __string_ge(const char* a, const char* b) {
    return std::strcmp(a, b) >= 0 ? 1 : 0;
}

extern "C" void* __string_compare(const char* a, const char* b) {
    int cmp = std::strcmp(a, b);
    // Return an allocated Ordering ADT object: tag 0=LessThan, 1=Equal, 2=GreaterThan
    int tag = cmp < 0 ? 0 : (cmp == 0 ? 1 : 2);
    auto* obj = tlm_alloc(static_cast<uint16_t>(tag), 0);
    return obj;
}

// ---- Char operations ----

extern "C" int32_t __char_succ(int32_t c) { return c + 1; }
extern "C" int32_t __char_pred(int32_t c) { return c - 1; }
extern "C" int32_t __int_to_char(int64_t i) { return static_cast<int32_t>(i); }
extern "C" int64_t __char_to_int(int32_t c) { return static_cast<int64_t>(c); }

// ---- Mutable arrays ----

template <typename Element>
static void fill_mutable_payload(unsigned char* payload, size_t count,
                                 uint64_t initBits) {
    Element value{};
    std::memcpy(&value, &initBits, sizeof(value));
    std::fill_n(reinterpret_cast<Element*>(payload), count, value);
}

// Provider-internal allocation ABI. The compiler selects elementBytes from
// the frozen element representation; this runtime merely realizes a length
// header followed by a contiguous homogeneous payload.
extern "C" void* tlm_mutarray_alloc(int64_t size, uint64_t initBits,
                                      int64_t elementBytes) {
    if (size < 0 || elementBytes <= 0 || elementBytes > 8) {
        std::fprintf(stderr, "tulam runtime error: invalid mutable-array layout\n");
        std::abort();
    }

    const auto count = static_cast<size_t>(size);
    const auto stride = static_cast<size_t>(elementBytes);
    if (count > (std::numeric_limits<size_t>::max() - sizeof(int64_t)) / stride) {
        std::fprintf(stderr, "tulam runtime error: mutable-array size overflow\n");
        std::abort();
    }

    const size_t totalBytes = sizeof(int64_t) + count * stride;
    auto* storage = static_cast<unsigned char*>(std::malloc(totalBytes));
    if (storage == nullptr) {
        std::fprintf(stderr, "tulam runtime error: out of memory\n");
        std::abort();
    }
    std::memcpy(storage, &size, sizeof(size));
    auto* payload = storage + sizeof(int64_t);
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
    return storage;
}

static size_t checked_array_bytes(int64_t size, int64_t elementBytes) {
    if (size < 0 || elementBytes <= 0 || elementBytes > 8) {
        std::fprintf(stderr, "tulam runtime error: invalid array layout\n");
        std::abort();
    }
    const auto count = static_cast<size_t>(size);
    const auto stride = static_cast<size_t>(elementBytes);
    if (count > (std::numeric_limits<size_t>::max() - sizeof(int64_t)) / stride) {
        std::fprintf(stderr, "tulam runtime error: array size overflow\n");
        std::abort();
    }
    return sizeof(int64_t) + count * stride;
}

extern "C" void* tlm_array_slice(const void* source, int64_t start,
                                  int64_t end, int64_t elementBytes) {
    int64_t length = 0;
    std::memcpy(&length, source, sizeof(length));
    if (start < 0 || end < start || end > length) {
        std::fprintf(stderr, "tulam runtime error: array slice out of bounds\n");
        std::abort();
    }
    const int64_t resultLength = end - start;
    const size_t resultBytes = checked_array_bytes(resultLength, elementBytes);
    auto* result = static_cast<unsigned char*>(std::malloc(resultBytes));
    if (result == nullptr) {
        std::fprintf(stderr, "tulam runtime error: out of memory\n");
        std::abort();
    }
    std::memcpy(result, &resultLength, sizeof(resultLength));
    const auto* sourcePayload = static_cast<const unsigned char*>(source)
        + sizeof(int64_t) + static_cast<size_t>(start * elementBytes);
    std::memcpy(result + sizeof(int64_t), sourcePayload,
                static_cast<size_t>(resultLength * elementBytes));
    return result;
}

extern "C" void* tlm_array_update(const void* source, int64_t index,
                                   uint64_t valueBits, int64_t elementBytes) {
    int64_t length = 0;
    std::memcpy(&length, source, sizeof(length));
    if (index < 0 || index >= length) {
        std::fprintf(stderr, "tulam runtime error: array update out of bounds\n");
        std::abort();
    }
    const size_t totalBytes = checked_array_bytes(length, elementBytes);
    auto* result = static_cast<unsigned char*>(std::malloc(totalBytes));
    if (result == nullptr) {
        std::fprintf(stderr, "tulam runtime error: out of memory\n");
        std::abort();
    }
    std::memcpy(result, source, totalBytes);
    std::memcpy(result + sizeof(int64_t)
                    + static_cast<size_t>(index * elementBytes),
                &valueBits, static_cast<size_t>(elementBytes));
    return result;
}

// Compatibility ABI for declarative externs used as first-class values. The
// specialized direct path above is the canonical mutable-array lowering.

extern "C" int64_t* __newmutarray(int64_t size, int64_t initVal) {
    auto* arr = static_cast<int64_t*>(std::malloc(static_cast<size_t>(size + 1) * sizeof(int64_t)));
    arr[0] = size;  // store length at index 0
    for (int64_t i = 1; i <= size; i++) {
        arr[i] = initVal;
    }
    return arr;
}

extern "C" int64_t __mutread(int64_t* arr, int64_t index) {
    return arr[index + 1];  // skip length header
}

extern "C" void __mutwrite(int64_t* arr, int64_t index, int64_t value) {
    arr[index + 1] = value;  // skip length header
}

extern "C" int64_t __mutlength(int64_t* arr) {
    return arr[0];
}

// ---- Mutable references ----

extern "C" int64_t* __newref(int64_t initVal) {
    auto* ref = static_cast<int64_t*>(std::malloc(sizeof(int64_t)));
    *ref = initVal;
    return ref;
}

extern "C" int64_t __readref(int64_t* ref) {
    return *ref;
}

extern "C" void __writeref(int64_t* ref, int64_t val) {
    *ref = val;
}

// ---- Error handling ----

extern "C" [[noreturn]] void tlm_error(const char* msg) {
    std::fprintf(stderr, "tulam runtime error: %s\n", msg);
    std::exit(1);
}

// ---- RC operations ----
// Phase A.1: increment/decrement for debugging, no actual freeing.
// Phase E will replace with Perceus drop + reuse.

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

// ---- Reference counting (stub) ----

extern "C" void tlm_rc_inc(tlm::Object* obj) {
    if (obj) obj->header.rc++;
}

extern "C" void tlm_rc_dec(tlm::Object* obj) {
    if (obj) {
        obj->header.rc--;
        // Phase A.1: leak — no free. Phase E: Perceus drop + reuse.
    }
}
