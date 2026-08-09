// tulam Runtime System — Public API
// All functions use extern "C" linkage for LLVM IR interop.
#pragma once
#include "tlm_object.hpp"

extern "C" {

// ---- Allocation ----
tlm::Object* tlm_alloc(int32_t layout_id, int32_t num_fields);
tlm::Object* tlm_alloc_slow(int32_t layout_id, int32_t num_fields);
tlm::Object* tlm_alloc_slow_known(int32_t layout_id, int32_t num_fields);
tlm::Object* tlm_reuse_or_alloc_known(tlm::Object* candidate,
                                      int32_t layout_id, int32_t num_fields);
void tlm_free(tlm::Object* obj);
void tlm_register_layout(int32_t layout_id, int32_t semantic_tag,
                         int32_t field_count, int32_t flags,
                         const char* identity, const char* field_plan);

// ---- Arena globals (for inline bump allocation from LLVM IR) ----
extern char* tlm_arena_ptr;
extern char* tlm_arena_end;
extern uint64_t tlm_arena_live;
extern uint64_t tlm_free_class_mask;

// ---- Field access ----
uint64_t tlm_get_field(tlm::Object* obj, int32_t index);
uint64_t tlm_get_owned_field(tlm::Object* obj, int32_t index);
uint64_t tlm_take_owned_field_known(tlm::Object* obj, int32_t index);
void     tlm_set_field(tlm::Object* obj, int32_t index, uint64_t value);
uint16_t tlm_get_tag(tlm::Object* obj);
void     tlm_replace_field(tlm::Object* obj, int32_t index, uint64_t value);

// ---- Managed contiguous storage ----
void* tlm_mutarray_alloc(int32_t layout_id, int64_t size,
                         uint64_t init_bits, int64_t element_bytes);
int64_t tlm_array_length(const void* array);
int64_t tlm_array_length_known(const void* array);
void* tlm_array_get_owned(const void* array, int64_t index);
void* tlm_array_get_owned_known(const void* array, int64_t index);
void* tlm_array_take_known(void* array, int64_t index);
uint64_t tlm_array_get_bits(const void* array, int64_t index,
                            int64_t element_bytes);
void tlm_array_replace(void* array, int64_t index, uint64_t value);
void tlm_array_replace_known(void* array, int64_t index, uint64_t value);
void tlm_array_replace_acyclic_known(void* array, int64_t index,
                                     uint64_t value);
void tlm_array_replace_take_known(void* array, int64_t index, uint64_t value);
void tlm_array_replace_take_acyclic_known(void* array, int64_t index,
                                          uint64_t value);
void tlm_array_replace_take_rebind_known(void* array, int64_t index,
                                         tlm::Object* replacement,
                                         int32_t field_index);
void tlm_array_replace_take_rebind_acyclic_known(void* array, int64_t index,
                                                 tlm::Object* replacement,
                                                 int32_t field_index);
void tlm_array_replace_owned_field_known(void* array, int64_t index,
                                         tlm::Object* owner,
                                         int32_t field_index);
void tlm_array_replace_owned_field_acyclic_known(void* array, int64_t index,
                                                 tlm::Object* owner,
                                                 int32_t field_index);
void tlm_array_initialize_known(void* array, int64_t index, uint64_t value);

// ---- Printing ----
void tlm_print_int(int64_t val);
void tlm_print_float(double val);
void tlm_print_string(const char* s);
void tlm_print_newline();
void tlm_print_char(int32_t codepoint);
void tlm_print_bool(int32_t val);
const char* tlm_string_from_utf8(const char* source, int64_t length);

// ---- Error handling ----
[[noreturn]] void tlm_error(const char* msg);

// ---- Ownership and bounded reclamation ----
void tlm_rc_inc(tlm::Object* obj);
void tlm_rc_dec(tlm::Object* obj);
void tlm_rc_inc_known(tlm::Object* obj);
void tlm_rc_dec_known(tlm::Object* obj);
void tlm_rc_promote_shared(tlm::Object* obj);
void tlm_memory_set_profile(int32_t profile);
void tlm_memory_drain();
void tlm_memory_reset_counters();
uint64_t tlm_memory_counter(int32_t counter);

} // extern "C"
