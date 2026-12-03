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
        pub fn lean_apply_2(f: LeanObjPtr, a1: LeanObjPtr, a2: LeanObjPtr) -> LeanObjPtr;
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
        pub fn lean_ffi_unbox(o: LeanObjPtr) -> usize;
        pub fn lean_ffi_alloc_ctor(tag: u32, num_objs: u32, scalar_sz: u32) -> LeanObjPtr;
        pub fn lean_ffi_ctor_set(o: LeanObjPtr, i: u32, v: LeanObjPtr);
        pub fn lean_ffi_ctor_get(o: LeanObjPtr, i: u32) -> LeanObjPtr;
        pub fn lean_ffi_mk_empty_array_with_capacity(capacity: usize) -> LeanObjPtr;
        pub fn lean_ffi_array_push(a: LeanObjPtr, v: LeanObjPtr) -> LeanObjPtr;
        pub fn lean_ffi_obj_tag(o: LeanObjPtr) -> u32;
        pub fn lean_ffi_ctor_get_uint8(o: LeanObjPtr, offset: u32) -> u8;
        pub fn lean_ffi_ctor_get_uint16(o: LeanObjPtr, offset: u32) -> u16;
        pub fn lean_ffi_ctor_get_uint32(o: LeanObjPtr, offset: u32) -> u32;
        pub fn lean_ffi_ctor_get_uint64(o: LeanObjPtr, offset: u32) -> u64;
        pub fn lean_ffi_ctor_get_float(o: LeanObjPtr, offset: u32) -> f64;
        pub fn lean_ffi_ctor_get_float32(o: LeanObjPtr, offset: u32) -> f32;
        pub fn lean_ffi_ctor_set_uint8(o: LeanObjPtr, offset: u32, v: u8);
        pub fn lean_ffi_ctor_set_uint16(o: LeanObjPtr, offset: u32, v: u16);
        pub fn lean_ffi_ctor_set_uint32(o: LeanObjPtr, offset: u32, v: u32);
        pub fn lean_ffi_ctor_set_uint64(o: LeanObjPtr, offset: u32, v: u64);
        pub fn lean_ffi_ctor_set_float(o: LeanObjPtr, offset: u32, v: f64);
        pub fn lean_ffi_ctor_set_float32(o: LeanObjPtr, offset: u32, v: f32);
        pub fn lean_ffi_sarray_cptr(a: LeanObjPtr) -> *const u8;
        pub fn lean_ffi_sarray_size(a: LeanObjPtr) -> usize;
        pub fn lean_ffi_mk_byte_array(data: *const u8, len: usize) -> LeanObjPtr;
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

    /// Unbox a small scalar Lean value (e.g. small `Nat`).
    pub fn as_unboxed_usize(&self) -> usize {
        unsafe { raw::lean_ffi_unbox(self.ptr) }
    }

    /// Borrow the `i`-th object field of a Lean constructor.
    ///
    /// # Safety
    /// `self` must be a valid constructor object with at least `i + 1` object fields.
    pub unsafe fn ctor_get(&self, i: u32) -> LeanBorrowed<'a> {
        unsafe { LeanBorrowed::from_raw(raw::lean_ffi_ctor_get(self.ptr, i)) }
    }

    /// Return the constructor tag of a Lean object (works for both boxed and scalar objects).
    pub fn obj_tag(&self) -> u32 {
        unsafe { raw::lean_ffi_obj_tag(self.ptr) }
    }

    /// Read a `u8` scalar field at byte `offset` from the start of constructor payload.
    ///
    /// # Safety
    /// `self` must be a valid constructor with scalar bytes at `offset`.
    pub unsafe fn ctor_get_u8(&self, offset: u32) -> u8 {
        unsafe { raw::lean_ffi_ctor_get_uint8(self.ptr, offset) }
    }

    /// Read a `u16` scalar field at byte `offset`.
    ///
    /// # Safety
    /// `self` must be a valid constructor with scalar bytes at `offset`.
    pub unsafe fn ctor_get_u16(&self, offset: u32) -> u16 {
        unsafe { raw::lean_ffi_ctor_get_uint16(self.ptr, offset) }
    }

    /// Read a `u32` scalar field at byte `offset`.
    ///
    /// # Safety
    /// `self` must be a valid constructor with scalar bytes at `offset`.
    pub unsafe fn ctor_get_u32(&self, offset: u32) -> u32 {
        unsafe { raw::lean_ffi_ctor_get_uint32(self.ptr, offset) }
    }

    /// Read a `u64` scalar field at byte `offset`.
    ///
    /// # Safety
    /// `self` must be a valid constructor with scalar bytes at `offset`.
    pub unsafe fn ctor_get_u64(&self, offset: u32) -> u64 {
        unsafe { raw::lean_ffi_ctor_get_uint64(self.ptr, offset) }
    }

    /// Read an `f64` scalar field at byte `offset`.
    ///
    /// # Safety
    /// `self` must be a valid constructor with scalar bytes at `offset`.
    pub unsafe fn ctor_get_f64(&self, offset: u32) -> f64 {
        unsafe { raw::lean_ffi_ctor_get_float(self.ptr, offset) }
    }

    /// Read an `f32` scalar field at byte `offset`.
    ///
    /// # Safety
    /// `self` must be a valid constructor with scalar bytes at `offset`.
    pub unsafe fn ctor_get_f32(&self, offset: u32) -> f32 {
        unsafe { raw::lean_ffi_ctor_get_float32(self.ptr, offset) }
    }

    /// View a Lean `ByteArray` (`sarray` of `u8`) as a byte slice.
    ///
    /// # Safety
    /// `self` must be a valid Lean `ByteArray`.
    pub unsafe fn as_byte_slice(&self) -> &'a [u8] {
        unsafe {
            let len = raw::lean_ffi_sarray_size(self.ptr);
            if len == 0 {
                &[]
            } else {
                let ptr = raw::lean_ffi_sarray_cptr(self.ptr);
                std::slice::from_raw_parts(ptr, len)
            }
        }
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

    /// Allocate a Lean constructor object with `fields.len()` object fields and no scalar bytes.
    pub fn from_ctor(tag: u32, fields: Vec<LeanOwned>) -> Self {
        unsafe {
            let obj = raw::lean_ffi_alloc_ctor(tag, fields.len() as u32, 0);
            for (i, field) in fields.into_iter().enumerate() {
                raw::lean_ffi_ctor_set(obj, i as u32, field.into_raw());
            }
            Self::from_raw(obj)
        }
    }

    /// Build a Lean `Array` from owned elements.
    pub fn from_array(items: Vec<LeanOwned>) -> Self {
        unsafe {
            let mut arr = raw::lean_ffi_mk_empty_array_with_capacity(items.len());
            for item in items {
                arr = raw::lean_ffi_array_push(arr, item.into_raw());
            }
            Self::from_raw(arr)
        }
    }

    /// Create a boxed scalar Lean value (e.g. nullary constructor tag).
    pub fn from_box(n: usize) -> Self {
        unsafe { Self::from_raw(raw::lean_box(n)) }
    }

    /// Create a Lean `ByteArray` from a Rust byte slice.
    pub fn from_bytes(bytes: &[u8]) -> Self {
        unsafe { Self::from_raw(raw::lean_ffi_mk_byte_array(bytes.as_ptr(), bytes.len())) }
    }

    /// Allocate a Lean constructor with `num_objs = 0` and `scalar_sz` scalar bytes,
    /// populated by `fill`.
    pub fn from_scalar_ctor<F>(tag: u32, scalar_sz: u32, fill: F) -> Self
    where
        F: FnOnce(LeanObjPtr),
    {
        unsafe {
            let obj = raw::lean_ffi_alloc_ctor(tag, 0, scalar_sz);
            fill(obj);
            Self::from_raw(obj)
        }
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
