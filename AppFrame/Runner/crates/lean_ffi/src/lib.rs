//! Lightweight Lean 4 FFI bindings compiled directly against `<lean/lean.h>`.
//!
//! Borrows ideas from https://github.com/argumentcomputer/lean-ffi/ (MIT Licensed)

use std::ffi::c_void;
use std::marker::PhantomData;
use std::mem::ManuallyDrop;

/// Opaque Lean object pointer.
pub type LeanObjPtr = *mut c_void;

pub mod raw {
    use super::LeanObjPtr;
    use std::ffi::c_void;

    unsafe extern "C" {
        pub fn lean_apply_1(f: LeanObjPtr, a: LeanObjPtr) -> LeanObjPtr;
        pub fn lean_mark_mt(o: LeanObjPtr);
        pub fn lean_initialize_thread();
        pub fn lean_finalize_thread();

        pub fn lean_ffi_box(n: usize) -> LeanObjPtr;
        pub fn lean_ffi_box_uint64(n: u64) -> LeanObjPtr;
        pub fn lean_ffi_register_external_class(
            finalize: unsafe extern "C" fn(*mut c_void),
            foreach_fn: unsafe extern "C" fn(*mut c_void, LeanObjPtr),
        ) -> *mut c_void;
        pub fn lean_ffi_alloc_external(cls: *mut c_void, data: *mut c_void) -> LeanObjPtr;
        pub fn lean_ffi_get_external_data(o: LeanObjPtr) -> *mut c_void;
        pub fn lean_ffi_inc(o: LeanObjPtr);
        pub fn lean_ffi_dec(o: LeanObjPtr);
        pub fn lean_ffi_io_mk_world() -> LeanObjPtr;
        pub fn lean_ffi_io_result_is_ok(r: LeanObjPtr) -> u8;
        pub fn lean_ffi_io_result_get_value(r: LeanObjPtr) -> LeanObjPtr;
        pub fn lean_ffi_io_result_mk_ok(a: LeanObjPtr) -> LeanObjPtr;
        pub fn lean_ffi_io_result_mk_error_str(s: *const u8, len: usize) -> LeanObjPtr;
        pub fn lean_ffi_string_cstr(s: LeanObjPtr) -> *const u8;
        pub fn lean_ffi_string_byte_len(s: LeanObjPtr) -> usize;
        pub fn lean_ffi_mk_string(s: *const u8, len: usize) -> LeanObjPtr;
        pub fn lean_ffi_array_size(a: LeanObjPtr) -> usize;
        pub fn lean_ffi_array_get_core(a: LeanObjPtr, i: usize) -> LeanObjPtr;
    }

    #[inline]
    pub unsafe fn lean_box(n: usize) -> LeanObjPtr {
        unsafe { lean_ffi_box(n) }
    }

    #[inline]
    pub unsafe fn lean_io_mk_world() -> LeanObjPtr {
        unsafe { lean_ffi_io_mk_world() }
    }

    #[inline]
    pub unsafe fn lean_io_result_is_ok(r: LeanObjPtr) -> bool {
        unsafe { lean_ffi_io_result_is_ok(r) != 0 }
    }

    #[inline]
    pub unsafe fn lean_io_result_get_value(r: LeanObjPtr) -> LeanObjPtr {
        unsafe { lean_ffi_io_result_get_value(r) }
    }
}

/// Non-owning borrowed Lean object (`@& T` in Lean FFI).
#[repr(transparent)]
#[derive(Copy, Clone)]
pub struct LeanBorrowed<'a> {
    ptr: LeanObjPtr,
    _marker: PhantomData<&'a LeanObjPtr>,
}

impl<'a> LeanBorrowed<'a> {
    /// Wrap a raw borrowed pointer.
    ///
    /// # Safety
    /// `ptr` must be a valid Lean object pointer for lifetime `'a`.
    pub unsafe fn from_raw(ptr: LeanObjPtr) -> Self {
        Self {
            ptr,
            _marker: PhantomData,
        }
    }

    pub fn as_raw(&self) -> LeanObjPtr {
        self.ptr
    }

    /// Increment reference count and return an owned handle.
    pub fn to_owned_ref(&self) -> LeanOwned {
        unsafe {
            raw::lean_ffi_inc(self.ptr);
            LeanOwned::from_raw(self.ptr)
        }
    }

    /// View a Lean `String` as `&str`.
    pub fn as_str(&self) -> &'a str {
        unsafe {
            let ptr = raw::lean_ffi_string_cstr(self.ptr);
            let len = raw::lean_ffi_string_byte_len(self.ptr);
            let bytes = std::slice::from_raw_parts(ptr, len);
            std::str::from_utf8_unchecked(bytes)
        }
    }

    /// View a Lean `Array` as a slice-like wrapper.
    pub fn as_array(&self) -> LeanArray<'a> {
        LeanArray { arr: *self }
    }

    /// Access the data pointer stored inside a Lean external object.
    ///
    /// # Safety
    /// `self` must be a valid external object created with `LeanOwned::from_external::<T>`.
    pub unsafe fn external_data<T>(&self) -> &'a T {
        unsafe { &*(raw::lean_ffi_get_external_data(self.ptr) as *const T) }
    }
}

/// Owning Lean object handle. Calls `lean_dec` on drop.
#[repr(transparent)]
pub struct LeanOwned {
    ptr: LeanObjPtr,
}

impl LeanOwned {
    /// Wrap a raw owned pointer.
    ///
    /// # Safety
    /// Caller transfers ownership of one reference count to `LeanOwned`.
    pub unsafe fn from_raw(ptr: LeanObjPtr) -> Self {
        Self { ptr }
    }

    /// Create an owned Lean `String` from a Rust `&str`.
    pub fn from_str(s: &str) -> Self {
        unsafe { Self::from_raw(raw::lean_ffi_mk_string(s.as_ptr(), s.len())) }
    }

    /// Create an owned Lean `UInt64` from a Rust `u64`.
    pub fn from_u64(n: u64) -> Self {
        unsafe { Self::from_raw(raw::lean_ffi_box_uint64(n)) }
    }

    /// Wrap a Rust value in a Lean external object whose finalizer drops `Box<T>`.
    pub fn from_external<T>(cls: &LeanExternalClass, value: T) -> Self {
        let data = Box::into_raw(Box::new(value)) as *mut c_void;
        unsafe { Self::from_raw(raw::lean_ffi_alloc_external(cls.ptr, data)) }
    }

    pub fn as_raw(&self) -> LeanObjPtr {
        self.ptr
    }

    /// Consume without decrementing reference count, returning the raw pointer.
    pub fn into_raw(self) -> LeanObjPtr {
        let me = ManuallyDrop::new(self);
        me.ptr
    }
}

impl Drop for LeanOwned {
    fn drop(&mut self) {
        unsafe { raw::lean_ffi_dec(self.ptr) }
    }
}

/// Registered Lean external object class (`lean_external_class *`).
pub struct LeanExternalClass {
    ptr: *mut c_void,
}

unsafe impl Send for LeanExternalClass {}
unsafe impl Sync for LeanExternalClass {}

impl LeanExternalClass {
    /// Register an external class whose finalizer drops a `Box<T>`.
    pub fn register<T>() -> Self {
        unsafe extern "C" fn finalize<T>(data: *mut c_void) {
            if !data.is_null() {
                unsafe { drop(Box::from_raw(data as *mut T)) };
            }
        }
        unsafe extern "C" fn foreach_noop(_data: *mut c_void, _fn_ptr: LeanObjPtr) {}

        let ptr = unsafe { raw::lean_ffi_register_external_class(finalize::<T>, foreach_noop) };
        Self { ptr }
    }
}

/// Multi-thread-safe Lean object handle (`lean_mark_mt`).
pub struct LeanShared {
    ptr: LeanObjPtr,
}

unsafe impl Send for LeanShared {}
unsafe impl Sync for LeanShared {}

impl LeanShared {
    /// Mark `obj` as multi-threaded and take ownership of it.
    pub fn new(obj: LeanOwned) -> Self {
        let ptr = obj.into_raw();
        unsafe { raw::lean_mark_mt(ptr) };
        Self { ptr }
    }

    /// Consume into an owned handle.
    pub fn into_owned(self) -> LeanOwned {
        let me = ManuallyDrop::new(self);
        unsafe { LeanOwned::from_raw(me.ptr) }
    }
}

impl Clone for LeanShared {
    fn clone(&self) -> Self {
        unsafe { raw::lean_ffi_inc(self.ptr) };
        Self { ptr: self.ptr }
    }
}

impl Drop for LeanShared {
    fn drop(&mut self) {
        unsafe { raw::lean_ffi_dec(self.ptr) }
    }
}

/// Borrowed view of a Lean `Array`.
pub struct LeanArray<'a> {
    arr: LeanBorrowed<'a>,
}

impl<'a> LeanArray<'a> {
    pub fn len(&self) -> usize {
        unsafe { raw::lean_ffi_array_size(self.arr.ptr) }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub fn get(&self, index: usize) -> Option<LeanBorrowed<'a>> {
        if index < self.len() {
            Some(unsafe {
                LeanBorrowed::from_raw(raw::lean_ffi_array_get_core(self.arr.ptr, index))
            })
        } else {
            None
        }
    }

    pub fn iter(&self) -> impl Iterator<Item = LeanBorrowed<'a>> + '_ {
        let len = self.len();
        (0..len).map(move |i| unsafe {
            LeanBorrowed::from_raw(raw::lean_ffi_array_get_core(self.arr.ptr, i))
        })
    }
}

/// Lean `IO` result returned across FFI.
#[repr(transparent)]
pub struct LeanIOResult<T> {
    ptr: LeanObjPtr,
    _marker: PhantomData<T>,
}

impl LeanIOResult<LeanOwned> {
    pub fn ok(val: LeanOwned) -> Self {
        Self {
            ptr: unsafe { raw::lean_ffi_io_result_mk_ok(val.into_raw()) },
            _marker: PhantomData,
        }
    }

    pub fn error_string(msg: &str) -> Self {
        Self {
            ptr: unsafe { raw::lean_ffi_io_result_mk_error_str(msg.as_ptr(), msg.len()) },
            _marker: PhantomData,
        }
    }
}
