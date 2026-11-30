#include <lean/lean.h>
#include <stddef.h>
#include <stdint.h>

lean_obj_res lean_ffi_box(size_t n) {
    return lean_box(n);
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
