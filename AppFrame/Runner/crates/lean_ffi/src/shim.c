#include <lean/lean.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>

lean_obj_res lean_ffi_box(size_t n) {
    return lean_box(n);
}

lean_obj_res lean_ffi_box_uint64(uint64_t n) {
    return lean_box_uint64(n);
}

lean_external_class *lean_ffi_register_external_class(
    lean_external_finalize_proc finalize,
    lean_external_foreach_proc foreach_fn
) {
    return lean_register_external_class(finalize, foreach_fn);
}

lean_obj_res lean_ffi_alloc_external(lean_external_class *cls, void *data) {
    return lean_alloc_external(cls, data);
}

void *lean_ffi_get_external_data(b_lean_obj_arg o) {
    return lean_get_external_data(o);
}

void lean_ffi_inc(lean_obj_arg o) {
    lean_inc(o);
}

void lean_ffi_dec(lean_obj_arg o) {
    lean_dec(o);
}

lean_obj_res lean_ffi_io_mk_world(void) {
    return lean_io_mk_world();
}

uint8_t lean_ffi_io_result_is_ok(b_lean_obj_arg r) {
    return lean_io_result_is_ok(r) ? 1 : 0;
}

b_lean_obj_res lean_ffi_io_result_get_value(b_lean_obj_arg r) {
    return lean_io_result_get_value(r);
}

lean_obj_res lean_ffi_io_result_mk_ok(lean_obj_arg a) {
    return lean_io_result_mk_ok(a);
}

lean_obj_res lean_ffi_io_result_mk_error_str(const char *s, size_t len) {
    lean_obj_res lstr = lean_mk_string_from_bytes(s, len);
    lean_obj_res err = lean_mk_io_user_error(lstr);
    return lean_io_result_mk_error(err);
}

const char *lean_ffi_string_cstr(b_lean_obj_arg s) {
    return lean_string_cstr(s);
}

size_t lean_ffi_string_byte_len(b_lean_obj_arg s) {
    // lean_string_size includes the trailing NUL byte.
    size_t sz = lean_string_size(s);
    return sz > 0 ? sz - 1 : 0;
}

lean_obj_res lean_ffi_mk_string(const char *s, size_t len) {
    return lean_mk_string_from_bytes(s, len);
}

size_t lean_ffi_array_size(b_lean_obj_arg a) {
    return lean_array_size(a);
}

b_lean_obj_res lean_ffi_array_get_core(b_lean_obj_arg a, size_t i) {
    return lean_array_get_core(a, i);
}

size_t lean_ffi_unbox(b_lean_obj_arg o) {
    return lean_unbox(o);
}

lean_obj_res lean_ffi_alloc_ctor(unsigned tag, unsigned num_objs, unsigned scalar_sz) {
    return lean_alloc_ctor(tag, num_objs, scalar_sz);
}

void lean_ffi_ctor_set(b_lean_obj_arg o, unsigned i, lean_obj_arg v) {
    lean_ctor_set(o, i, v);
}

b_lean_obj_res lean_ffi_ctor_get(b_lean_obj_arg o, unsigned i) {
    return lean_ctor_get(o, i);
}

lean_obj_res lean_ffi_mk_empty_array_with_capacity(size_t capacity) {
    return lean_mk_empty_array_with_capacity(lean_box(capacity));
}

lean_obj_res lean_ffi_array_push(lean_obj_arg a, lean_obj_arg v) {
    return lean_array_push(a, v);
}

unsigned lean_ffi_obj_tag(b_lean_obj_arg o) {
    return lean_obj_tag(o);
}

uint8_t lean_ffi_ctor_get_uint8(b_lean_obj_arg o, unsigned offset) {
    return lean_ctor_get_uint8(o, offset);
}

uint16_t lean_ffi_ctor_get_uint16(b_lean_obj_arg o, unsigned offset) {
    return lean_ctor_get_uint16(o, offset);
}

uint32_t lean_ffi_ctor_get_uint32(b_lean_obj_arg o, unsigned offset) {
    return lean_ctor_get_uint32(o, offset);
}

uint64_t lean_ffi_ctor_get_uint64(b_lean_obj_arg o, unsigned offset) {
    return lean_ctor_get_uint64(o, offset);
}

double lean_ffi_ctor_get_float(b_lean_obj_arg o, unsigned offset) {
    return lean_ctor_get_float(o, offset);
}

float lean_ffi_ctor_get_float32(b_lean_obj_arg o, unsigned offset) {
    return lean_ctor_get_float32(o, offset);
}

void lean_ffi_ctor_set_uint8(b_lean_obj_arg o, unsigned offset, uint8_t v) {
    lean_ctor_set_uint8(o, offset, v);
}

void lean_ffi_ctor_set_uint16(b_lean_obj_arg o, unsigned offset, uint16_t v) {
    lean_ctor_set_uint16(o, offset, v);
}

void lean_ffi_ctor_set_uint32(b_lean_obj_arg o, unsigned offset, uint32_t v) {
    lean_ctor_set_uint32(o, offset, v);
}

void lean_ffi_ctor_set_uint64(b_lean_obj_arg o, unsigned offset, uint64_t v) {
    lean_ctor_set_uint64(o, offset, v);
}

void lean_ffi_ctor_set_float(b_lean_obj_arg o, unsigned offset, double v) {
    lean_ctor_set_float(o, offset, v);
}

void lean_ffi_ctor_set_float32(b_lean_obj_arg o, unsigned offset, float v) {
    lean_ctor_set_float32(o, offset, v);
}

const uint8_t *lean_ffi_sarray_cptr(b_lean_obj_arg a) {
    return lean_sarray_cptr(a);
}

size_t lean_ffi_sarray_size(b_lean_obj_arg a) {
    return lean_sarray_size(a);
}

lean_obj_res lean_ffi_mk_byte_array(const uint8_t *data, size_t len) {
    lean_obj_res arr = lean_alloc_sarray(1, len, len);
    if (len > 0 && data != NULL) {
        memcpy(lean_sarray_cptr(arr), data, len);
    }
    return arr;
}
