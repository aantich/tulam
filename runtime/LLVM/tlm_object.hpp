// tulam Runtime System — Object Layout
// Compact provider-owned header. Constructor and field metadata live in the
// registered layout descriptor selected by layout_id.
#pragma once
#include <cstdint>
#include <cstddef>

namespace tlm {

/// Object header: 8 bytes total.
/// Bytes 0-3: exact provider layout ID
/// Bytes 4-7: reference count plus local/shared/persistent state
struct Header {
    uint32_t layout_id;
    uint32_t rc_state;

    explicit Header(uint32_t layout)
        : layout_id(layout), rc_state(1) {}
};

static_assert(sizeof(Header) == 8, "Header must be exactly 8 bytes");

/// A heap-allocated tulam object: header + N fields (each 8 bytes).
/// Fields store either unboxed values (int64, double via bitcast) or pointers.
struct Object {
    Header header;
    uint64_t fields[];  // flexible array member

    uint32_t getLayoutId() const { return header.layout_id; }

    uint64_t getField(int index) const { return fields[index]; }
    void     setField(int index, uint64_t value) { fields[index] = value; }

    Object* getFieldPtr(int index) const {
        return reinterpret_cast<Object*>(static_cast<uintptr_t>(fields[index]));
    }
    void setFieldPtr(int index, Object* ptr) {
        fields[index] = static_cast<uint64_t>(reinterpret_cast<uintptr_t>(ptr));
    }
};

/// Compute allocation size for an object with N fields.
constexpr size_t objectSize(int numFields) {
    return sizeof(Header) + static_cast<size_t>(numFields) * sizeof(uint64_t);
}

} // namespace tlm
