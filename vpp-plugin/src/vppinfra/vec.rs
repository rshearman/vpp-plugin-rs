//! Dynamically resizable arrays
//!
//! This module provides abstractions around VPP's vector type, which is a
//! dynamically resizable array similar to Rust's `Vec<T>`.
//!
//! # Memory layout
//!
//! ```text
//! +-------------------+----------------+----------------+----------------+
//! | vec_header_t hdr  | T elem[0]      | T elem[1]      | T elem[2]      | ...
//! +-------------------+----------------+----------------+----------------+
//!                     ^
//!                     +---------------- User pointer
//! ```
//! # Relationship between `Vec<T>` and `VecRef<T>`
//!
//! The `Vec<T>` type is an owning vector type that manages the memory
//! allocation and deallocation for the vector. It provides methods for
//! modifying the vector, such as `push`, `pop`, and `insert_mut`.
//! The `VecRef<T>` type is a non-owning reference type that provides
//! read-only access to the elements of the vector. It is used when
//! you want to pass around a reference to a vector without taking ownership of it.
//!
//! Note that there may be some times when you don't own the vector, but you need
//! to perform operations which may resize it, such as to push an element. Be careful about
//! updating the original pointer because if the vector is resized the pointer may change and
//! the original pointer may no longer be valid. In these cases, you can temporarily take
//! ownership of the vector by doing:
//!
//! ```rust
//! use vpp_plugin::vppinfra::vec::Vec;
//! # use vpp_plugin::vec;
//!
//! # vpp_plugin::vppinfra::clib_mem_init();
//! # let mut ptr = vec![1, 2, 3].into_raw();
//! let mut v = unsafe { Vec::from_raw(ptr) };
//! v.push(1);
//! ptr = v.into_raw();
//! # unsafe { Vec::from_raw(ptr); } // prevent leak
//! ```

use std::{
    borrow::{Borrow, BorrowMut},
    cmp::Ordering,
    fmt,
    iter::FromIterator,
    mem::{ManuallyDrop, MaybeUninit},
    ops::{Deref, DerefMut},
    ptr, slice,
};

use crate::{
    bindings::{
        _vec_alloc_internal, _vec_resize_internal, VEC_MIN_ALIGN, vec_attr_t, vec_free_not_inline,
        vec_header_t, vec_mem_size,
    },
    opaque::Opaque,
};

#[cfg(vpp_asan)]
unsafe extern "C" {
    fn __asan_poison_memory_region(addr: *const std::ffi::c_void, size: usize);
    fn __asan_unpoison_memory_region(addr: *const std::ffi::c_void, size: usize);
}

/// Marks `n` elements starting at `p` as inaccessible to AddressSanitizer
///
/// When built with AddressSanitizer, VPP poisons the memory of vectors beyond their length, and
/// `_vec_set_len` poisons and unpoisons elements as the length changes. Code that changes the
/// length of a vector, or writes beyond its length, must do the same, or AddressSanitizer will
/// report accesses to the spare capacity as `use-after-poison`. This mirrors VPP's
/// `clib_mem_poison` and is a no-op unless built with AddressSanitizer.
///
/// # Safety
///
/// The elements must be within the allocation of a vector.
#[inline(always)]
#[cfg_attr(not(vpp_asan), allow(unused_variables))]
unsafe fn poison_elts<T>(p: *const T, n: usize) {
    #[cfg(vpp_asan)]
    // SAFETY: the caller ensures the memory is within a vector allocation
    unsafe {
        __asan_poison_memory_region(p.cast(), n * std::mem::size_of::<T>())
    }
}

/// Marks `n` elements starting at `p` as accessible to AddressSanitizer
///
/// See [`poison_elts`]. This mirrors VPP's `clib_mem_unpoison` and is a no-op unless built with
/// AddressSanitizer.
///
/// # Safety
///
/// The elements must be within the allocation of a vector.
#[inline(always)]
#[cfg_attr(not(vpp_asan), allow(unused_variables))]
unsafe fn unpoison_elts<T>(p: *const T, n: usize) {
    #[cfg(vpp_asan)]
    // SAFETY: the caller ensures the memory is within a vector allocation
    unsafe {
        __asan_unpoison_memory_region(p.cast(), n * std::mem::size_of::<T>())
    }
}

/// Reference to a dynamically resizable array
///
/// A `&VecRef<T>` is equivalent to a `T *` pointer in VPP (`*mut T` in Rust parlance).
///
/// Due to the memory layout of VPP vectors, this type provides methods to access the vector and
/// modify it as long as it never needs resizing. If resizing is needed, you must use the
/// [`Vec<T>`] type.
#[repr(transparent)]
pub struct VecRef<T>(Opaque, std::marker::PhantomData<T>);

impl<T> VecRef<T> {
    /// Creates a `&VecRef<T>` directly from a pointer
    ///
    /// # Safety
    /// - The pointer must be valid and point to a VPP vector of type `T`.
    /// - `T` needs to have the alignment that is less than or equal to the alignment of elements
    ///   used when allocating the vector.
    /// - The pointer must stay valid for the lifetime of the returned reference, and during that
    ///   lifetime the vector, including its header, must not be mutated other than through the
    ///   returned reference (or references and pointers derived from it).
    ///
    /// See also [`Self::from_raw_mut`].
    #[inline(always)]
    pub unsafe fn from_raw<'a>(ptr: *const T) -> &'a Self {
        // SAFETY: The safety requirements are documented in the function's safety comment.
        unsafe { &*(ptr as *mut _) }
    }

    /// Creates a `&mut VecRef<T>` directly from a pointer
    ///
    /// # Safety
    /// - The pointer must be valid and point to a VPP vector of type `T`.
    /// - `T` needs to have the alignment that is less than or equal to the alignment of elements
    ///   used when allocating the vector.
    /// - The pointer must stay valid for the lifetime of the returned reference, and during that
    ///   lifetime the vector, including its header, must not be mutated other than through the
    ///   returned reference (or references and pointers derived from it).
    ///
    /// See also [`Self::from_raw`].
    #[inline(always)]
    pub unsafe fn from_raw_mut<'a>(ptr: *mut T) -> &'a mut Self {
        // SAFETY: The safety requirements are documented in the function's safety comment.
        unsafe { &mut *(ptr as *mut _) }
    }

    /// Creates an `Option<&VecRef<T>>` directly from a pointer
    ///
    /// # Safety
    ///
    /// Either the pointer must be null or all of the following must be true:
    /// - The pointer must be valid and point to a VPP vector of type `T`.
    /// - `T` needs to have the alignment that is less than or equal to the alignment of elements
    ///   used when allocating the vector.
    /// - The pointer must stay valid for the lifetime of the returned reference, and during that
    ///   lifetime the vector, including its header, must not be mutated other than through the
    ///   returned reference (or references and pointers derived from it).
    ///
    /// See also [`Self::from_raw_mut`].
    #[inline(always)]
    pub unsafe fn from_raw_opt<'a>(ptr: *const T) -> Option<&'a Self> {
        // SAFETY: The safety requirements are documented in the function's safety comment.
        unsafe {
            if ptr.is_null() {
                None
            } else {
                Some(&*(ptr as *mut _))
            }
        }
    }

    /// Creates an `Option<&mut VecRef<T>>` directly from a pointer
    ///
    /// # Safety
    ///
    /// Either the pointer must be null or all of the following must be true:
    /// - The pointer must be valid and point to a VPP vector of type `T`.
    /// - `T` needs to have the alignment that is less than or equal to the alignment of elements
    ///   used when allocating the vector.
    /// - The pointer must stay valid for the lifetime of the returned reference, and during that
    ///   lifetime the vector, including its header, must not be mutated other than through the
    ///   returned reference (or references and pointers derived from it).
    ///
    /// See also [`Self::from_raw_mut`].
    #[inline(always)]
    pub unsafe fn from_raw_mut_opt<'a>(ptr: *mut T) -> Option<&'a mut Self> {
        // SAFETY: The safety requirements are documented in the function's safety comment.
        unsafe {
            if ptr.is_null() {
                None
            } else {
                Some(&mut *(ptr as *mut _))
            }
        }
    }

    /// Returns a raw pointer to the first element of the vector
    ///
    /// The caller must ensure that the vector outlives the returned pointer. Modifying the vector
    /// may invalidate the pointer.
    ///
    /// The caller must ensure that the pointer is not used to mutate the vector (except inside an
    /// `UnsafeCell`).
    ///
    /// If you need a mutable pointer, use [`Self::as_mut_ptr`] instead.
    #[inline(always)]
    pub const fn as_ptr(&self) -> *const T {
        self as *const _ as *const _
    }

    /// Returns a raw pointer to the first element of the vector
    ///
    /// The caller must ensure that the vector outlives the returned pointer. Modifying the vector
    /// may invalidate the pointer.
    ///
    /// The caller must ensure that the pointer is not used to mutate the vector (except inside an
    /// `UnsafeCell`).
    ///
    /// If you need a mutable pointer, use [`Self::as_mut_ptr`] instead.
    #[inline(always)]
    pub const fn as_mut_ptr(&self) -> *mut T {
        self as *const _ as *mut _
    }

    fn as_vec_header_ptr(&self) -> *mut vec_header_t {
        // SAFETY: creation preconditions mean this is a valid object and so the vec_header_t is
        // located just before the user pointer
        unsafe {
            let ptr: *mut vec_header_t = self.as_mut_ptr().cast();
            ptr.sub(1)
        }
    }

    /// Returns the length of the vector
    #[inline]
    pub fn len(&self) -> usize {
        // SAFETY: creation preconditions mean this is a valid object and it's safe to read the
        // len field
        unsafe { (*self.as_vec_header_ptr()).len as usize }
    }

    /// Returns true if the vector is empty
    #[inline]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Returns the capacity of the vector
    ///
    /// This is the total number of elements that can be stored in the vector without resizing.
    pub fn capacity(&self) -> usize {
        // SAFETY: creation preconditions mean this is a valid object and it's safe to access the
        // header. This mirrors VPP's vec_max_len: vec_mem_size takes the user pointer and returns
        // the size of the whole allocation, which includes the vector header, any user header
        // and any padding for alignment, all of which are covered by hdr_size.
        unsafe {
            let header_size =
                (*self.as_vec_header_ptr()).hdr_size as usize * VEC_MIN_ALIGN as usize;
            (vec_mem_size(self.as_mut_ptr().cast()) as usize - header_size)
                / std::mem::size_of::<T>()
        }
    }

    /// Returns the number of elements the vector can grow by
    ///
    /// This is the total number of elements that can be stored in the vector without calling
    /// `_vec_resize_internal`.
    fn grow_elts(&self) -> u8 {
        // SAFETY: creation preconditions mean this is a valid object and it's safe to access the
        // header
        unsafe { (*self.as_vec_header_ptr()).grow_elts }
    }

    /// Removes and returns the element at the specified index
    ///
    /// # Panics
    ///
    /// Panics if `index` is out of bounds.
    pub fn remove(&mut self, index: usize) -> T {
        let hdr = self.as_vec_header_ptr();
        // SAFETY: creation preconditions mean this is a valid object, we ensure index is in
        // bounds and on exit the length is decremented so the dropped element cannot be accessed
        // again
        unsafe {
            let len = (*hdr).len as usize;

            assert!(
                index < len,
                "removal index (is {index}) should be < len (is {len})"
            );

            // the place we are taking from.
            let ptr = self.as_mut_ptr().add(index);
            // copy it out, unsafely having a copy of the value on
            // the stack and in the vector at the same time.
            let ret = ptr::read(ptr);

            // Shift everything down to fill in that spot.
            ptr::copy(ptr.add(1), ptr, len - index - 1);

            poison_elts(self.as_ptr().add(len - 1), 1);
            (*hdr).len = len as u32 - 1;
            // grow_elts saturates, as with VPP's _vec_set_grow_elts
            (*hdr).grow_elts = (*hdr).grow_elts.saturating_add(1);
            ret
        }
    }

    /// Removes and returns the last element of the vector, if any
    pub fn pop(&mut self) -> Option<T> {
        let hdr = self.as_vec_header_ptr();
        // SAFETY: creation preconditions mean this is a valid object, and on exit the length is
        // decremented so the dropped element cannot be accessed again
        unsafe {
            let len = (*hdr).len as usize;
            if len == 0 {
                None
            } else {
                let last = self.as_ptr().add(len - 1);
                let item = ptr::read(last);
                poison_elts(last, 1);
                (*hdr).len = len as u32 - 1;
                // grow_elts saturates, as with VPP's _vec_set_grow_elts
                (*hdr).grow_elts = (*hdr).grow_elts.saturating_add(1);
                Some(item)
            }
        }
    }

    /// Clears the vector, removing all elements
    ///
    /// Note this has no effect on the capacity of the vector.
    pub fn clear(&mut self) {
        let elems: *mut [T] = self.as_mut_slice();
        // SAFETY: creation preconditions mean this is a valid object, and on exit the length is
        // set to zero so the dropped elements cannot be accessed again
        unsafe {
            let hdr = self.as_vec_header_ptr();
            // Preserve total capacity (len + grow_elts) when clearing. Save
            // the old capacity and set grow_elts to that value so capacity
            // does not shrink.
            let len = (*hdr).len;
            let old_grow = (*hdr).grow_elts as u32;
            let cap = len.saturating_add(old_grow);
            (*hdr).len = 0;
            (*hdr).grow_elts = cap.try_into().unwrap_or(u8::MAX);
            ptr::drop_in_place(elems);
            poison_elts(self.as_ptr(), len as usize);
        }
    }

    /// Returns the contents of the vector as a slice
    ///
    /// Equivalent to `&vec[..]`.
    ///
    /// See also [`Self::as_mut_slice`].
    pub fn as_slice(&self) -> &[T] {
        // SAFETY: creation preconditions mean this is a valid object and contiguous and
        // initialised up to len
        unsafe { slice::from_raw_parts(self.as_ptr(), self.len()) }
    }

    /// Returns the contents of the vector as a mutable slice
    ///
    /// Equivalent to `&mut vec[..]`.
    ///
    /// See also [`Self::as_slice`].
    pub fn as_mut_slice(&mut self) -> &mut [T] {
        // SAFETY: creation preconditions mean this is a valid object and contiguous and
        // initialised up to len
        unsafe { slice::from_raw_parts_mut(self.as_mut_ptr(), self.len()) }
    }

    /// Returns the allocated spare capacity of the vector as a slice of `MaybeUninit<T>`
    ///
    /// This can be used to initialize multiple elements at once before updating the length
    /// using [`Self::set_len`].
    pub fn spare_capacity_mut(&mut self) -> &mut [MaybeUninit<T>] {
        let len = self.len();
        let spare = self.capacity() - len;
        // SAFETY: creation preconditions mean this is a valid object and contiguous and
        // memory is allocated up to capacity, and the use of MaybeUninit<T> ensures that the
        // uninitialised elements cannot be read by safe code. The spare capacity is unpoisoned
        // since the caller may write to any of it.
        unsafe {
            let spare_ptr = self.as_mut_ptr().add(len);
            unpoison_elts(spare_ptr, spare);
            slice::from_raw_parts_mut(spare_ptr as *mut MaybeUninit<T>, spare)
        }
    }

    /// Sets the length of the vector
    ///
    /// # Safety
    /// - `new_len` must be less than or equal to the capacity of the vector.
    /// - The elements up to `new_len` must be initialized.
    pub unsafe fn set_len(&mut self, new_len: usize) {
        // SAFETY: The safety requirements are documented in the function's safety comment.
        unsafe {
            let capacity = self.capacity();
            debug_assert!(new_len <= capacity);
            let hdr = self.as_vec_header_ptr();
            let old_len = (*hdr).len as usize;
            if new_len > old_len {
                unpoison_elts(self.as_ptr().add(old_len), new_len - old_len);
            } else if new_len < old_len {
                poison_elts(self.as_ptr().add(new_len), old_len - new_len);
            }
            let new_grow_elts = capacity - new_len;
            (*hdr).len = new_len as u32;
            (*hdr).grow_elts = new_grow_elts.try_into().unwrap_or(u8::MAX);
        }
    }
}

impl<T> Deref for VecRef<T> {
    type Target = [T];

    fn deref(&self) -> &[T] {
        self.as_slice()
    }
}

impl<T> DerefMut for VecRef<T> {
    fn deref_mut(&mut self) -> &mut [T] {
        self.as_mut_slice()
    }
}

impl<T: fmt::Debug> fmt::Debug for VecRef<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.as_slice(), f)
    }
}

impl<T> AsRef<VecRef<T>> for VecRef<T> {
    fn as_ref(&self) -> &VecRef<T> {
        self
    }
}

impl<T> AsMut<VecRef<T>> for VecRef<T> {
    fn as_mut(&mut self) -> &mut VecRef<T> {
        self
    }
}

impl<T> AsRef<[T]> for VecRef<T> {
    fn as_ref(&self) -> &[T] {
        self
    }
}

impl<T> AsMut<[T]> for VecRef<T> {
    fn as_mut(&mut self) -> &mut [T] {
        self
    }
}

impl<T> PartialOrd<VecRef<T>> for VecRef<T>
where
    T: PartialOrd,
{
    #[inline]
    fn partial_cmp(&self, other: &VecRef<T>) -> Option<Ordering> {
        PartialOrd::partial_cmp(&**self, &**other)
    }
}

impl<T: Eq> Eq for VecRef<T> {}

impl<T: Ord> Ord for VecRef<T> {
    #[inline]
    fn cmp(&self, other: &Self) -> Ordering {
        Ord::cmp(&**self, &**other)
    }
}

// SAFETY: a `VecRef<T>` is never owned by value, only accessed through references created by
// `from_raw*` or `Vec::as_vec_ref*`, so this impl only makes `&mut VecRef<T>` Send. A
// `&mut VecRef<T>` on another thread lets elements be read, written, moved out and dropped there,
// and lets the vector header be updated, but never lets the vector be reallocated or freed, and the
// vector's memory is not tied to the thread that allocated it. Sending a `&mut VecRef<T>` is
// therefore equivalent to sending a `&mut [T]`, which is sound as long as T is Send.
unsafe impl<T> Send for VecRef<T> where T: Send {}

// SAFETY: a `&VecRef<T>` only permits read-only access: the methods taking `&self` read the
// vector header (and, for `capacity`, the allocator's metadata for the allocation) and expose the
// elements as `&[T]`. All mutation of the header or elements requires `&mut VecRef<T>`, and the
// `from_raw*` constructors require that nothing else mutates the vector for the lifetime of the
// returned reference. The `UnsafeCell` inside `foreign_types::Opaque` is only a marker and is never
// used for interior mutability. Sharing a `&VecRef<T>` across threads is therefore equivalent to
// sharing a `&[T]`, which is sound as long as T is Sync.
unsafe impl<T> Sync for VecRef<T> where T: Sync {}

/// Owned dynamically resizable array
///
/// A `Vec<T>` is equivalent to a `T *` pointer in VPP (`*mut T` in Rust parlance).
pub struct Vec<T>(*mut T);

impl<T> Vec<T> {
    /// Return the length of the vector (0 for null/empty vectors)
    pub fn len(&self) -> usize {
        if self.as_ptr().is_null() {
            0
        } else {
            // SAFETY: pointer is non-null and points to a VPP vector
            unsafe { VecRef::from_raw(self.as_ptr()).len() }
        }
    }

    /// Returns true if the vector is empty
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Return the capacity for this vector (0 for null/empty vectors)
    pub fn capacity(&self) -> usize {
        if self.as_ptr().is_null() {
            0
        } else {
            // SAFETY: pointer is non-null and points to a VPP vector
            unsafe { VecRef::from_raw(self.as_ptr()).capacity() }
        }
    }

    /// Returns the number of elements the vector can grow by
    ///
    /// This is the total number of elements that can be stored in the vector without calling
    /// `_vec_resize_internal`.
    fn grow_elts(&self) -> u8 {
        if self.as_ptr().is_null() {
            0
        } else {
            // SAFETY: pointer is non-null and points to a VPP vector
            unsafe { VecRef::from_raw(self.as_ptr()).grow_elts() }
        }
    }

    unsafe fn as_vec_header_ptr(&self) -> *mut vec_header_t {
        // SAFETY: caller ensures pointer is non-null, and this is a valid vector and so has a
        // vector header immediately before it
        unsafe { (self.as_mut_ptr() as *mut vec_header_t).sub(1) }
    }

    /// Returns the contents of the vector as a slice (safe for empty vectors)
    pub fn as_slice(&self) -> &[T] {
        let len = self.len();
        if len == 0 {
            &[]
        } else {
            // SAFETY: non-null pointer and len elements are initialized
            unsafe { slice::from_raw_parts(self.as_ptr(), len) }
        }
    }

    /// Returns the contents of the vector as a mutable slice (safe for empty vectors)
    pub fn as_mut_slice(&mut self) -> &mut [T] {
        let len = self.len();
        if len == 0 {
            &mut []
        } else {
            // SAFETY: non-null pointer and len elements are initialized
            unsafe { slice::from_raw_parts_mut(self.as_mut_ptr(), len) }
        }
    }

    /// Returns the allocated spare capacity as MaybeUninit slice (0-length for empty vectors)
    pub fn spare_capacity_mut(&mut self) -> &mut [MaybeUninit<T>] {
        if self.as_ptr().is_null() {
            &mut []
        } else {
            // SAFETY: pointer is non-null and points to a VPP vector
            unsafe { VecRef::from_raw_mut(self.as_mut_ptr()).spare_capacity_mut() }
        }
    }

    /// Sets the length of the vector
    ///
    /// # Safety
    ///
    /// Caller must ensure new_len <= capacity and elements 0..new_len are initialized.
    pub unsafe fn set_len(&mut self, new_len: usize) {
        if self.as_ptr().is_null() {
            debug_assert_eq!(new_len, 0);
            return;
        }
        // SAFETY: pointer is non-null and points to a VPP vector
        unsafe { VecRef::from_raw_mut(self.as_mut_ptr()).set_len(new_len) }
    }

    /// Creates a `Vec<T>` directly from a pointer
    ///
    /// # Safety
    ///
    /// Either the pointer must be null or all of the following must be true:
    /// - The pointer must be valid and point to a VPP vector of type `T`.
    /// - `T` needs to have the alignment that is less than or equal to the alignment of elements
    ///   used when allocating the vector.
    /// - The pointer must stay valid and the contents must not be mutated for the duration of the
    ///   lifetime of the returned object.
    pub unsafe fn from_raw(ptr: *mut T) -> Vec<T> {
        Vec(ptr)
    }

    /// Creates a new vector with the at least the specified capacity
    ///
    /// The created vector will have a length of 0.
    ///
    /// Note that the capacity of the created vector may be larger than the requested capacity.
    pub fn with_capacity(capacity: usize) -> Self {
        let align = std::mem::align_of::<T>() as u16;
        let attr = vec_attr_t {
            align: align.max(VEC_MIN_ALIGN as u16),
            hdr_sz: 0, // TODO
            heap: std::ptr::null_mut(),
            elt_sz: std::mem::size_of::<T>() as u32,
        };
        // SAFETY: we ensure that the attributes are valid for T, and _vec_alloc_internal returns a valid
        // pointer or aborts, and the pointer has memory laid out as we expect, i.e. the
        // vec_header_t before it.
        unsafe {
            let mut v = Self(_vec_alloc_internal(capacity as u64, &attr).cast());
            // vpp sets len to the alloc'd len, but the semantics of this method is such that len should only be those that are in use
            v.set_len(0);
            v
        }
    }

    /// Creates a new, empty vector
    pub const fn new() -> Self {
        Self(std::ptr::null_mut())
    }

    /// Reserves capacity for at least `additional` more elements to be inserted
    ///
    /// # Panics
    ///
    /// Panics if the new capacity overflows `u32`.
    pub fn reserve(&mut self, additional: usize) {
        let align = std::mem::align_of::<T>() as u16;
        let len = self.len();
        let new_len = len.checked_add(additional).unwrap_or_else(|| {
            panic!("Overflow on adding {additional} elements to vec of len {len}")
        });
        // u32 is the len field in the header, despite _vec_size_internal taking a u64
        let new_len = u32::try_from(new_len).unwrap_or_else(|_| {
            panic!("Overflow on adding {additional} elements to vec of len {len}")
        });
        let attr = vec_attr_t {
            align: align.max(VEC_MIN_ALIGN as u16),
            hdr_sz: 0, // TODO
            heap: std::ptr::null_mut(),
            elt_sz: std::mem::size_of::<T>() as u32,
        };
        // SAFETY: we ensure that the attributes are valid for T, pass a valid pointer (with a
        // vec_header_t before it) to _vec_resize_internal and _vec_resize_internal returns a valid
        // pointer or aborts, and the pointer has memory laid out as we expect, i.e. the
        // vec_header_t before it, and we preserve len to avoid uninitialised element access.
        unsafe {
            // If this vector is currently empty (null pointer), ask the allocator to allocate
            // space via _vec_alloc_internal by calling _vec_resize_internal with a null pointer.
            let ptr = _vec_resize_internal(self.as_mut_ptr().cast(), new_len.into(), &attr);
            self.0 = ptr.cast();
            // Preserve len, since _vec_resize_internal adds to it, whereas it's unallocated space for us
            self.set_len(len);
        }
    }

    /// Pushes an element to the end of the vector
    ///
    /// # Panics
    ///
    /// Panics if the new capacity overflows `u32`.
    pub fn push(&mut self, value: T) {
        let len = self.len();
        if self.grow_elts() == 0 {
            self.reserve(1);
        }
        // SAFETY: creation preconditions mean this is a valid object, and we have reserved
        // space for at least one more element and len is set correctly, with grow_elts
        // updated so the capacity is correct.
        unsafe {
            let end = self.as_mut_ptr().add(len);
            unpoison_elts(end, 1);
            ptr::write(end, value);
            let hdr = self.as_vec_header_ptr();
            (*hdr).len = len as u32 + 1;
            (*hdr).grow_elts -= 1;
        }
    }

    /// Inserts an element at the specified index, shifting all elements after it to the right
    ///
    /// # Panics
    ///
    /// Panics if `index > len` or if the new capacity overflows `u32`.
    pub fn insert_mut(&mut self, index: usize, element: T) -> &mut T {
        let len = self.len();

        assert!(
            index <= len,
            "insertion index (is {index}) should be <= len (is {len})"
        );

        if self.grow_elts() == 0 {
            self.reserve(1);
        }
        // SAFETY: creation preconditions mean this is a valid object, index is valid and we have
        // reserved space for at least one more element and len is set correctly, with grow_elts
        // updated so the capacity is correct, and the returned reference is valid until the next
        // mutation of the vector.
        unsafe {
            unpoison_elts(self.as_ptr().add(len), 1);
            let p = self.as_mut_ptr().add(index);
            if index < len {
                // Shift everything over to make space. (Duplicating the
                // `index`th element into two consecutive places.)
                ptr::copy(p, p.add(1), len - index);
            }
            ptr::write(p, element);
            let hdr = self.as_vec_header_ptr();
            (*hdr).len = len as u32 + 1;
            (*hdr).grow_elts -= 1;
            &mut *p
        }
    }

    /// Consumes the vector, returning a raw pointer to the first element
    ///
    /// After calling this method, the caller is responsible for managing the memory of the
    /// vector. In particular, the caller should call the destructor (if any) for each element
    /// and free the memory allocated for the vector.
    #[must_use = "losing the pointer will leak the vector"]
    pub fn into_raw(self) -> *mut T {
        let v = ManuallyDrop::new(self);
        v.as_mut_ptr()
    }

    /// Returns a raw pointer to the first element of the vector
    ///
    /// The caller must ensure that the vector outlives the returned pointer. Modifying the vector
    /// may invalidate the pointer.
    ///
    /// The caller must ensure that the pointer is not used to mutate the vector (except inside an
    /// `UnsafeCell`).
    ///
    /// If you need a mutable pointer, use [`Self::as_mut_ptr`] instead.
    #[inline(always)]
    pub const fn as_ptr(&self) -> *const T {
        self.0
    }

    /// Returns a raw pointer to the first element of the vector
    ///
    /// The caller must ensure that the vector outlives the returned pointer. Modifying the vector
    /// may invalidate the pointer.
    ///
    /// The caller must ensure that the pointer is not used to mutate the vector (except inside an
    /// `UnsafeCell`).
    ///
    /// If you need a mutable pointer, use [`Self::as_mut_ptr`] instead.
    #[inline(always)]
    pub const fn as_mut_ptr(&self) -> *mut T {
        self.0
    }
}

impl<T> Default for Vec<T> {
    fn default() -> Vec<T> {
        Vec::new()
    }
}

impl<T: Clone> Vec<T> {
    /// Extend the vector by `n` clones of value.
    pub fn extend_with(&mut self, n: usize, value: T) {
        self.reserve(n);
        let new_len = self.len() + n;

        // SAFETY: creation preconditions mean this is a valid object, we have reserved
        // space for n more elements, the new elements are initialised by writing the value and
        // set_len is called with the correct new length.
        unsafe {
            let mut ptr = self.as_mut_ptr().add(self.len());
            unpoison_elts(ptr, n);

            // Write all elements except the last one
            for _ in 1..n {
                ptr::write(ptr, value.clone());
                ptr = ptr.add(1);
            }

            if n > 0 {
                // We can write the last element directly without cloning needlessly
                ptr::write(ptr, value);
            }

            self.set_len(new_len);
        }
    }
}

impl<T> Extend<T> for Vec<T> {
    #[track_caller]
    fn extend<I: IntoIterator<Item = T>>(&mut self, iter: I) {
        let mut iter = iter.into_iter();
        while let Some(element) = iter.next() {
            let len = self.len();
            if self.grow_elts() == 0 {
                let (lower, _) = iter.size_hint();
                self.reserve(lower.saturating_add(1));
            }
            // SAFETY: creation preconditions mean this is a valid object, and we have reserved
            // space for at least one more element the new element is initialised by writing the
            // value and set_len is called with the correct new length.
            unsafe {
                let end = self.as_mut_ptr().add(len);
                unpoison_elts(end, 1);
                ptr::write(end, element);
                self.set_len(len + 1);
            }
        }
    }
}

impl<'a, T: Copy + 'a> Extend<&'a T> for Vec<T> {
    #[track_caller]
    fn extend<I: IntoIterator<Item = &'a T>>(&mut self, iter: I) {
        let mut iter = iter.into_iter();
        while let Some(element) = iter.next() {
            let len = self.len();
            if self.grow_elts() == 0 {
                let (lower, _) = iter.size_hint();
                self.reserve(lower.saturating_add(1));
            }
            // SAFETY: creation preconditions mean this is a valid object, and we have reserved
            // space for at least one more element the new element is initialised by writing the
            // value and set_len is called with the correct new length.
            unsafe {
                let end = self.as_mut_ptr().add(len);
                unpoison_elts(end, 1);
                ptr::write(end, *element);
                self.set_len(len + 1);
            }
        }
    }
}

impl<T> Drop for Vec<T> {
    fn drop(&mut self) {
        // If the vector is empty it's represented as a null pointer; nothing to do.
        if self.as_mut_ptr().is_null() {
            return;
        }

        // SAFETY: pointer is non-null and we own the allocation
        unsafe {
            let elems: *mut [T] = self.as_mut_slice();
            ptr::drop_in_place(elems);
            vec_free_not_inline(self.as_mut_ptr().cast())
        }
    }
}

impl<T> Deref for Vec<T> {
    type Target = [T];

    fn deref(&self) -> &[T] {
        self.as_slice()
    }
}

impl<T> DerefMut for Vec<T> {
    fn deref_mut(&mut self) -> &mut [T] {
        self.as_mut_slice()
    }
}

impl<T> Vec<T> {
    /// Removes and returns the element at `index`.
    /// For empty (null) vectors this will panic as index is out of bounds.
    pub fn remove(&mut self, index: usize) -> T {
        if self.as_mut_ptr().is_null() {
            panic!("removal index (is {index}) should be <= len (is 0)");
        }
        // SAFETY: pointer non-null
        unsafe { VecRef::from_raw_mut(self.as_mut_ptr()).remove(index) }
    }

    /// Pops the last element if any
    pub fn pop(&mut self) -> Option<T> {
        if self.as_mut_ptr().is_null() {
            None
        } else {
            // SAFETY: pointer non-null
            unsafe { VecRef::from_raw_mut(self.as_mut_ptr()).pop() }
        }
    }

    /// Clears the vector
    pub fn clear(&mut self) {
        if self.as_mut_ptr().is_null() {
            return;
        }
        // SAFETY: pointer non-null
        unsafe { VecRef::from_raw_mut(self.as_mut_ptr()).clear() }
    }

    /// Returns an optional `&VecRef<T>` for this vector.
    ///
    /// Returns `None` when the vector is empty (null pointer), otherwise returns a
    /// `&VecRef<T>` constructed from the internal pointer.
    pub fn as_vec_ref(&self) -> Option<&VecRef<T>> {
        if self.as_ptr().is_null() {
            None
        } else {
            // SAFETY: pointer is non-null and points to a valid VecRef layout
            Some(unsafe { VecRef::from_raw(self.as_ptr()) })
        }
    }

    /// Returns an optional `&mut VecRef<T>` for this vector.
    ///
    /// Returns `None` when the vector is empty (null pointer), otherwise returns a
    /// `&mut VecRef<T>` constructed from the internal pointer.
    pub fn as_vec_ref_mut(&mut self) -> Option<&mut VecRef<T>> {
        if self.as_mut_ptr().is_null() {
            None
        } else {
            // SAFETY: pointer is non-null and points to a valid VecRef layout
            Some(unsafe { VecRef::from_raw_mut(self.as_mut_ptr()) })
        }
    }
}

// Note: we intentionally do not implement Deref/DerefMut to VecRef<T> because owned vectors may
// be empty (null pointer) and VecRef<T>::from_raw requires a valid non-null pointer.

impl<T: Clone> Clone for Vec<T> {
    fn clone(&self) -> Self {
        self.as_slice().to_vpp_vec()
    }
}

impl<T: fmt::Debug> fmt::Debug for Vec<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.as_slice(), f)
    }
}

impl<T> AsRef<Vec<T>> for Vec<T> {
    fn as_ref(&self) -> &Vec<T> {
        self
    }
}

impl<T> AsMut<Vec<T>> for Vec<T> {
    fn as_mut(&mut self) -> &mut Vec<T> {
        self
    }
}

impl<T> AsRef<[T]> for Vec<T> {
    fn as_ref(&self) -> &[T] {
        self
    }
}

impl<T> AsMut<[T]> for Vec<T> {
    fn as_mut(&mut self) -> &mut [T] {
        self
    }
}

impl<T> Borrow<[T]> for Vec<T> {
    fn borrow(&self) -> &[T] {
        &self[..]
    }
}

impl<T> BorrowMut<[T]> for Vec<T> {
    fn borrow_mut(&mut self) -> &mut [T] {
        &mut self[..]
    }
}

impl<T> PartialOrd<Vec<T>> for Vec<T>
where
    T: PartialOrd,
{
    #[inline]
    fn partial_cmp(&self, other: &Vec<T>) -> Option<Ordering> {
        PartialOrd::partial_cmp(&**self, &**other)
    }
}

impl<T: Eq> Eq for Vec<T> {}

impl<T: Ord> Ord for Vec<T> {
    #[inline]
    fn cmp(&self, other: &Self) -> Ordering {
        Ord::cmp(&**self, &**other)
    }
}

impl<T> FromIterator<T> for Vec<T> {
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
        let iter = iter.into_iter();
        let (lower_size, upper_size) = iter.size_hint();
        let size = upper_size.unwrap_or(lower_size);
        let mut vec = Vec::with_capacity(size);
        for item in iter {
            vec.push(item);
        }
        vec
    }
}

impl<T> IntoIterator for Vec<T> {
    type Item = T;
    type IntoIter = IntoIter<T>;

    fn into_iter(self) -> Self::IntoIter {
        let ptr = self.0;
        let len = self.len();
        // Prevent the Vec's Drop from running
        std::mem::forget(self);
        let end_ptr = if len == 0 {
            ptr
        } else {
            // SAFETY: ptr is a valid pointer to the start of the allocated vector,
            // and len is the number of initialized elements, so ptr.add(len) is within bounds.
            unsafe { ptr.add(len) }
        };
        IntoIter {
            start_ptr: ptr,
            ptr,
            end_ptr,
            len,
        }
    }
}

/// An iterator that moves out of a VPP vector
///
/// This `struct` is created by the [`into_iter`](IntoIterator::into_iter) method on [`Vec<T>`]
/// (provided by the [`IntoIterator`] trait).
///
/// Any elements not yielded by the iterator are dropped, and the vector's memory is freed back
/// to VPP's allocator, when the iterator is dropped.
///
/// # Examples
///
/// ```
/// # use vpp_plugin::vec;
/// # vpp_plugin::vppinfra::clib_mem_init();
/// let v = vec![1, 2, 3];
/// let mut iter = v.into_iter();
/// assert_eq!(iter.next(), Some(1));
/// assert_eq!(iter.next_back(), Some(3));
/// assert_eq!(iter.len(), 1);
/// ```
pub struct IntoIter<T> {
    start_ptr: *mut T,
    ptr: *mut T,
    end_ptr: *mut T,
    len: usize,
}

impl<T> Iterator for IntoIter<T> {
    type Item = T;

    fn next(&mut self) -> Option<T> {
        if self.len == 0 {
            None
        } else {
            // SAFETY: len > 0 ensures ptr points to a valid, initialized element.
            // Reading moves the value out, then ptr is advanced and len decremented.
            unsafe {
                let item = ptr::read(self.ptr);
                self.ptr = self.ptr.add(1);
                self.len -= 1;
                Some(item)
            }
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        (self.len, Some(self.len))
    }
}

impl<T> DoubleEndedIterator for IntoIter<T> {
    fn next_back(&mut self) -> Option<T> {
        if self.len == 0 {
            None
        } else {
            // SAFETY: len > 0 ensures end_ptr points to a valid, initialized element.
            // Decrement end_ptr to point to the last element, read it, then decrement len.
            unsafe {
                self.end_ptr = self.end_ptr.sub(1);
                let item = ptr::read(self.end_ptr);
                self.len -= 1;
                Some(item)
            }
        }
    }
}

impl<T> ExactSizeIterator for IntoIter<T> {}

impl<T> std::iter::FusedIterator for IntoIter<T> {}

impl<T> Default for IntoIter<T> {
    fn default() -> Self {
        IntoIter {
            start_ptr: std::ptr::null_mut(),
            ptr: std::ptr::null_mut(),
            end_ptr: std::ptr::null_mut(),
            len: 0,
        }
    }
}

impl<T: Clone> Clone for IntoIter<T> {
    fn clone(&self) -> Self {
        if self.len == 0 {
            return IntoIter::default();
        }
        // Create a new Vec with cloned remaining elements
        let mut new_vec = Vec::with_capacity(self.len);
        // SAFETY: self.ptr points to valid memory, and i < self.len ensures
        // ptr.add(i) is within the initialized remaining elements.
        unsafe {
            for i in 0..self.len {
                let item = &*self.ptr.add(i);
                new_vec.push(item.clone());
            }
        }
        new_vec.into_iter()
    }
}

impl<T> Drop for IntoIter<T> {
    fn drop(&mut self) {
        if self.len > 0 {
            // SAFETY: self.ptr points to the start of len initialized elements that need to be
            // dropped.
            unsafe {
                let slice = slice::from_raw_parts_mut(self.ptr, self.len);
                ptr::drop_in_place(slice);
            }
        }
        if !self.start_ptr.is_null() {
            // SAFETY: since self.start_ptr isn't null it's the original allocation pointer from
            // VPP's allocator.
            unsafe {
                vec_free_not_inline(self.start_ptr.cast());
            }
        }
    }
}

// SAFETY: an `IntoIter<T>` owns its allocation and the remaining elements, just as a `Vec<T>` does.
// Moving it to another thread means the remaining elements are moved out or dropped there and the
// allocation is freed there, which is fine since the memory is not tied to the thread that
// allocated it, as long as T is Send.
unsafe impl<T> Send for IntoIter<T> where T: Send {}

// SAFETY: an `&IntoIter<T>` only permits read-only access: the methods taking `&self` read `len`
// and (for `Clone`) read the remaining elements as `&T`. Advancing the iterator, moving elements out
// and freeing the allocation all require `&mut IntoIter<T>` or ownership. Sharing an
// `&IntoIter<T>` across threads is therefore equivalent to sharing a `&[T]`, which is sound as long
// as T is Sync.
unsafe impl<T> Sync for IntoIter<T> where T: Sync {}

/// Extension trait for slices to convert to VPP vectors
pub trait SliceExt<T> {
    /// Converts the slice to a VPP vector by cloning each element
    fn to_vpp_vec(&self) -> Vec<T>
    where
        T: Clone;
}

impl<T> SliceExt<T> for [T] {
    fn to_vpp_vec(&self) -> Vec<T>
    where
        T: Clone,
    {
        let len = self.len();
        let mut vec = Vec::with_capacity(len);
        let slots = vec.spare_capacity_mut();
        // .take(slots.len()) is necessary for LLVM to remove bounds checks
        // and has better codegen than zip.
        for (i, b) in self.iter().enumerate().take(slots.len()) {
            slots[i].write(b.clone());
        }
        // SAFETY:
        // the vec was allocated and initialized above to at least this length.
        unsafe {
            vec.set_len(self.len());
        }
        vec
    }
}

macro_rules! __impl_slice_eq {
    ([$($vars:tt)*] $lhs:ty, $rhs:ty $(where $ty:ty: $bound:ident)?) => {
        impl<T, U, $($vars)*> PartialEq<$rhs> for $lhs
        where
            T: PartialEq<U>,
            $($ty: $bound)?
        {
            #[inline]
            fn eq(&self, other: &$rhs) -> bool { self[..] == other[..] }
        }
    }
}

__impl_slice_eq! { [] VecRef<T>, VecRef<U> }
__impl_slice_eq! { [] VecRef<T>, std::vec::Vec<U> }
__impl_slice_eq! { [] VecRef<T>, &[U] }
__impl_slice_eq! { [] VecRef<T>, &mut [U] }
__impl_slice_eq! { [] VecRef<T>, [U] }
__impl_slice_eq! { [] VecRef<T>, Vec<U> }
__impl_slice_eq! { [] Vec<T>, Vec<U> }
__impl_slice_eq! { [] Vec<T>, VecRef<U> }
__impl_slice_eq! { [] Vec<T>, std::vec::Vec<U> }
__impl_slice_eq! { [] Vec<T>, &[U] }
__impl_slice_eq! { [] Vec<T>, &mut [U] }
__impl_slice_eq! { [] Vec<T>, [U] }
__impl_slice_eq! { [const N: usize] VecRef<T>, [U; N] }
__impl_slice_eq! { [const N: usize] VecRef<T>, &[U; N] }
__impl_slice_eq! { [const N: usize] Vec<T>, [U; N] }
__impl_slice_eq! { [const N: usize] Vec<T>, &[U; N] }

// SAFETY: it's fine to deallocate the memory from another thread, and fine to access Vec<T> from
// another thread as long as T is Send
unsafe impl<T> Send for Vec<T> where T: Send {}

// SAFETY: a `&Vec<T>` only permits read-only access: the methods taking `&self` (including those
// reached via `as_vec_ref` and `Deref`) read the vector header and expose the elements as `&[T]`,
// and there is no interior mutability in the vector or its header. Mutation (including
// reallocation and deallocation) requires `&mut Vec<T>` or ownership. Sharing a `&Vec<T>` across
// threads is therefore equivalent to sharing a `&[T]`, which is sound as long as T is Sync.
unsafe impl<T> Sync for Vec<T> where T: Sync {}

/// Creates a [`Vec<T>`] from a list of elements
///
/// Allows creating a VPP vector in a similar way to the standard library's `vec!` macro.
#[macro_export]
macro_rules! vec {
    () => (
        $crate::vppinfra::vec::Vec::new()
    );
    ($elem:expr; $n:expr) => ({
        let mut v = $crate::vppinfra::vec::Vec::with_capacity($n);
        v.extend_with($n, $elem);
        v
    });
    ($($x:expr),+ $(,)?) => (
        $crate::vppinfra::vec::SliceExt::to_vpp_vec(
            [$($x),+].as_slice()
        )
    );
}

#[cfg(test)]
mod tests {
    use crate::vppinfra::{
        VecRef, clib_mem_init,
        vec::{IntoIter, SliceExt, Vec},
    };

    fn assert_send<T: Send + ?Sized>() {}
    fn assert_sync<T: Sync + ?Sized>() {}
    fn assert_unpin<T: Unpin + ?Sized>() {}

    /// Fails to compile if `$ty` implements `$trait`
    ///
    /// If `$ty: $trait` then both blanket impls apply and the type parameter of `AmbiguousIfImpl`
    /// can't be inferred.
    macro_rules! assert_not_impl {
        ($ty:ty: $trait:path) => {{
            trait AmbiguousIfImpl<A> {
                fn some_item() {}
            }
            impl<T: ?Sized> AmbiguousIfImpl<()> for T {}
            impl<T: ?Sized + $trait> AmbiguousIfImpl<u8> for T {}
            let _ = <$ty as AmbiguousIfImpl<_>>::some_item;
        }};
    }

    #[test]
    fn auto_traits() {
        use std::{cell::Cell, marker::PhantomPinned, rc::Rc, sync::MutexGuard};

        assert_send::<Vec<u32>>();
        assert_sync::<Vec<u32>>();
        assert_unpin::<Vec<u32>>();
        assert_send::<VecRef<u32>>();
        assert_sync::<VecRef<u32>>();
        // VecRef is !Unpin so that rustc doesn't mark &mut VecRef as noalias
        assert_not_impl!(VecRef<u32>: Unpin);
        assert_send::<IntoIter<u32>>();
        assert_sync::<IntoIter<u32>>();
        assert_unpin::<IntoIter<u32>>();

        // Send requires T: Send, but not T: Sync
        assert_send::<Vec<Cell<u32>>>();
        assert_send::<VecRef<Cell<u32>>>();
        assert_send::<IntoIter<Cell<u32>>>();
        assert_not_impl!(Vec<Rc<u32>>: Send);
        assert_not_impl!(VecRef<Rc<u32>>: Send);
        assert_not_impl!(IntoIter<Rc<u32>>: Send);
        assert_not_impl!(Vec<MutexGuard<'static, u32>>: Send);
        assert_not_impl!(VecRef<MutexGuard<'static, u32>>: Send);
        assert_not_impl!(IntoIter<MutexGuard<'static, u32>>: Send);

        // Sync requires T: Sync, but not T: Send
        assert_sync::<Vec<MutexGuard<'static, u32>>>();
        assert_sync::<VecRef<MutexGuard<'static, u32>>>();
        assert_sync::<IntoIter<MutexGuard<'static, u32>>>();
        assert_not_impl!(Vec<Cell<u32>>: Sync);
        assert_not_impl!(VecRef<Cell<u32>>: Sync);
        assert_not_impl!(IntoIter<Cell<u32>>: Sync);
        assert_not_impl!(Vec<Rc<u32>>: Sync);
        assert_not_impl!(VecRef<Rc<u32>>: Sync);
        assert_not_impl!(IntoIter<Rc<u32>>: Sync);

        // Vec<T> and IntoIter<T> hold pointers, so moving them doesn't move the elements
        assert_unpin::<Vec<PhantomPinned>>();
        assert_unpin::<IntoIter<PhantomPinned>>();
    }

    #[test]
    fn share_across_threads() {
        clib_mem_init();

        let v: Vec<u32> = (0..100).collect();
        let expected_sum: u32 = (0..100).sum();
        let v_ref: &VecRef<u32> = v.as_vec_ref().unwrap();

        std::thread::scope(|s| {
            for _ in 0..4 {
                s.spawn(|| {
                    assert_eq!(v.len(), 100);
                    assert!(v.capacity() >= 100);
                    assert_eq!(v.iter().sum::<u32>(), expected_sum);
                    assert_eq!(v_ref.len(), 100);
                    assert!(v_ref.capacity() >= 100);
                    assert_eq!(v_ref.iter().sum::<u32>(), expected_sum);
                });
            }
        });
    }

    #[test]
    fn send_across_threads() {
        clib_mem_init();

        let mut v: Vec<u32> = (0..100).collect();
        v = std::thread::spawn(move || {
            v.push(100);
            v
        })
        .join()
        .unwrap();
        assert_eq!(v.len(), 101);
        assert_eq!(v[100], 100);

        // Deallocate on a different thread from the one that allocated
        std::thread::spawn(move || drop(v)).join().unwrap();
    }

    #[test]
    fn into_iter_share_across_threads() {
        clib_mem_init();

        let v: Vec<u32> = (0..100).collect();
        let mut iter = v.into_iter();
        assert_eq!(iter.next(), Some(0));

        std::thread::scope(|s| {
            for _ in 0..4 {
                s.spawn(|| {
                    assert_eq!(iter.len(), 99);
                    assert!(iter.clone().eq(1..100));
                });
            }
        });
    }

    #[test]
    fn into_iter_send_across_threads() {
        clib_mem_init();

        let v: Vec<String> = (0..100).map(|i| i.to_string()).collect();
        let mut iter = v.into_iter();
        assert_eq!(iter.next().as_deref(), Some("0"));

        let mut iter = std::thread::spawn(move || {
            assert_eq!(iter.next().as_deref(), Some("1"));
            assert_eq!(iter.next_back().as_deref(), Some("99"));
            iter
        })
        .join()
        .unwrap();
        assert_eq!(iter.next().as_deref(), Some("2"));

        // Drop the remaining elements and deallocate on a different thread from the one that
        // allocated
        std::thread::spawn(move || drop(iter)).join().unwrap();
    }

    #[test]
    fn push_pop() {
        clib_mem_init();

        let mut v = Vec::new();
        v.push(1);
        v.push(2);
        v.push(3);
        assert_eq!(v.len(), 3);
        assert!(v.capacity() >= 3);

        assert_eq!(v.pop(), Some(3));
        assert_eq!(v.pop(), Some(2));
        assert_eq!(v.pop(), Some(1));
        assert_eq!(v.pop(), None);
    }

    #[test]
    fn test_macro() {
        clib_mem_init();

        let v: Vec<u8> = vec![];
        assert_eq!(v.len(), 0);

        let v = vec![1, 2, 3];
        assert_eq!(v[0], 1);
        assert_eq!(v[1], 2);
        assert_eq!(v[2], 3);

        let v = vec![1; 3];
        assert_eq!(v[0], 1);
        assert_eq!(v[1], 1);
        assert_eq!(v[2], 1);
    }

    #[test]
    fn extend_from() {
        clib_mem_init();

        let mut v: Vec<u32> = Vec::new();
        v.extend(&[1, 2, 3]);
        assert_eq!(v, [1, 2, 3]);

        let mut v = vec![1u32];
        v.extend([2, 3].as_slice());
        assert_eq!(v, [1, 2, 3]);

        let mut v = Vec::new();
        v.extend([1u32, 2, 3]);
        assert_eq!(v, [1, 2, 3]);

        let mut v = vec![1u32];
        v.extend([2, 3]);
        assert_eq!(v, [1, 2, 3]);
    }

    #[test]
    fn remove() {
        clib_mem_init();

        let mut v = vec![1, 2, 3, 4];
        // Remove from the middle and shift
        let removed = v.remove(1);
        assert_eq!(removed, 2);
        assert_eq!(v.len(), 3);
        assert_eq!(v[0], 1);
        assert_eq!(v[1], 3);
        assert_eq!(v[2], 4);

        // Remove from the end
        let removed = v.remove(2);
        assert_eq!(removed, 4);
        assert_eq!(v.len(), 2);
        assert_eq!(v[0], 1);
        assert_eq!(v[1], 3);
    }

    #[test]
    fn insert_mut() {
        clib_mem_init();

        let mut v = vec![1, 3];
        // Insert in the middle
        let slot = v.insert_mut(1, 2);
        // slot should point to the newly-inserted element
        assert_eq!(*slot, 2);
        assert_eq!(v.len(), 3);
        assert_eq!(v[0], 1);
        assert_eq!(v[1], 2);
        assert_eq!(v[2], 3);

        // Insert at the end
        let slot = v.insert_mut(3, 4);
        // slot should point to the newly-inserted element
        assert_eq!(*slot, 4);
        assert_eq!(v.len(), 4);
        assert_eq!(v[0], 1);
        assert_eq!(v[1], 2);
        assert_eq!(v[2], 3);
        assert_eq!(v[3], 4);
    }

    #[test]
    fn clear_preserves_capacity() {
        clib_mem_init();

        let mut v = vec![10, 20, 30];
        let cap = v.capacity();
        v.clear();
        assert_eq!(v.len(), 0);
        assert!(
            v.capacity() >= cap,
            "New capacity {} should be >= old capacity {}",
            v.capacity(),
            cap
        );
    }

    #[test]
    fn clear_preserves_large_capacity() {
        clib_mem_init();

        let mut v = Vec::with_capacity(300);
        for i in 0..300 {
            v.push(i as u32);
        }
        let cap = v.capacity();
        assert!(cap >= 300, "Capacity should be at least 300, got {}", cap);
        v.clear();
        assert_eq!(v.len(), 0);
        assert_eq!(
            v.capacity(),
            cap,
            "Capacity should be preserved after clear, expected {}, got {}",
            cap,
            v.capacity()
        );
    }

    #[test]
    fn pop_and_remove_with_large_spare_capacity() {
        clib_mem_init();

        // Leave more than 255 spare elements so that grow_elts saturates
        let mut v = Vec::with_capacity(1000);
        v.extend([1u32, 2, 3]);
        assert_eq!(v.pop(), Some(3));
        assert_eq!(v.remove(0), 1);
        assert_eq!(&v[..], &[2]);
        assert!(v.capacity() >= 1000);
    }

    #[test]
    fn capacity_over_aligned() {
        clib_mem_init();

        #[derive(Clone, Copy, Debug, PartialEq)]
        #[repr(align(64))]
        struct Aligned(u32);

        // The vector data is padded for alignment, so the header size is larger than
        // vec_header_t
        let mut v = Vec::with_capacity(4);
        let cap = v.capacity();
        assert!(
            (4..64).contains(&cap),
            "Capacity should be at least 4 and plausible, got {}",
            cap
        );
        assert_eq!(v.as_ptr() as usize % 64, 0);
        assert_eq!(v.spare_capacity_mut().len(), cap);
        for i in 0..cap {
            v.push(Aligned(i as u32));
        }
        assert_eq!(v.capacity(), cap);
        assert!(v.iter().enumerate().all(|(i, a)| a.0 == i as u32));
    }

    #[test]
    fn into_raw_and_from_raw_roundtrip() {
        clib_mem_init();

        let mut v = Vec::new();
        v.push(7);
        v.push(8);
        let raw = v.into_raw();

        // SAFETY: raw was produced by Vec::into_raw above and is valid to
        // reconstruct into a Vec here within the same process.
        unsafe {
            let v2 = Vec::from_raw(raw);
            assert_eq!(v2.len(), 2);
            assert_eq!(v2[0], 7);
            assert_eq!(v2[1], 8);
            // v2 drops here and frees the memory
        }
    }

    #[test]
    fn extend_with_clones() {
        clib_mem_init();

        let mut v: Vec<String> = Vec::new();
        v.extend_with(3, "x".to_string());
        assert_eq!(v.len(), 3);
        assert_eq!(v[0], "x");
        assert_eq!(v[1], "x");
        assert_eq!(v[2], "x");
    }

    #[test]
    fn slice_to_vpp_vec() {
        clib_mem_init();

        let s = [42u16, 43u16];
        let v = s.as_slice().to_vpp_vec();
        assert_eq!(v.len(), 2);
        assert_eq!(v[0], 42);
        assert_eq!(v[1], 43);
    }

    #[test]
    fn clone_vec() {
        clib_mem_init();

        let v = vec![5u8, 6u8];
        let v2 = v.clone();
        assert_eq!(v2.len(), 2);
        assert_eq!(v2[0], 5);
        assert_eq!(v2[1], 6);
    }

    #[test]
    fn spare_capacity_and_set_len() {
        clib_mem_init();

        let mut v: Vec<u32> = Vec::with_capacity(4);
        let slots = v.spare_capacity_mut();
        // write two values into spare capacity
        slots[0].write(100);
        slots[1].write(200);
        // SAFETY: we've initialised two elements and set_len is used to expose them
        unsafe { v.set_len(2) }
        assert_eq!(v.len(), 2);
        assert_eq!(v[0], 100);
        assert_eq!(v[1], 200);
    }

    #[test]
    fn empty_vec_is_null() {
        clib_mem_init();

        let mut v: Vec<u8> = Vec::new();
        assert_eq!(v.len(), 0);
        assert_eq!(v.capacity(), 0);
        assert_eq!(v.as_slice(), &[]);
        assert!(
            v.as_ptr().is_null(),
            "expected pointer for empty Vec to be null"
        );

        assert_eq!(v.spare_capacity_mut().len(), 0);
        assert_eq!(v.pop(), None);
        v.clear();

        let raw = v.into_raw();
        assert!(
            raw.is_null(),
            "expected raw pointer for empty Vec to be null"
        );

        // SAFETY: the pointer is null and it's documented this is allowed
        let v = unsafe { Vec::from_raw(raw) };
        assert_eq!(v.as_vec_ref(), None);

        // SAFETY: passing a null pointer to the function is documented as allowed
        let v = unsafe { VecRef::from_raw_opt(std::ptr::null::<u8>()) };
        assert_eq!(v, None);

        // SAFETY: passing a null pointer to the function is documented as allowed
        let v = unsafe { VecRef::from_raw_mut_opt(std::ptr::null_mut::<u8>()) };
        assert_eq!(v, None);
    }

    #[test]
    fn test_from_iterator() {
        clib_mem_init();

        let data = vec![1, 2, 3, 4, 5];
        let v: Vec<_> = data.into_iter().collect();
        assert_eq!(v.as_slice(), &[1, 2, 3, 4, 5]);
    }

    #[test]
    fn test_into_iter() {
        clib_mem_init();

        let data = vec!["A".to_string(), "B".to_string(), "C".to_string()];
        let mut iter = data.into_iter();
        assert_eq!(iter.next().as_deref(), Some("A"));
    }

    #[test]
    fn test_into_iter_default() {
        clib_mem_init();

        let mut iter: IntoIter<i32> = Default::default();
        assert_eq!(iter.next(), None);
        assert_eq!(iter.len(), 0);
    }

    #[test]
    fn test_into_iter_clone() {
        clib_mem_init();

        let v = vec![1, 2, 3, 4, 5];
        let mut iter1 = v.into_iter();
        assert_eq!(iter1.next(), Some(1));

        let mut iter2 = iter1.clone();

        assert_eq!(iter1.next(), Some(2));
        assert_eq!(iter2.next(), Some(2));

        assert_eq!(iter1.next(), Some(3));
        assert_eq!(iter2.next(), Some(3));

        assert_eq!(iter1.collect::<Vec<_>>(), vec![4, 5]);
        assert_eq!(iter2.collect::<Vec<_>>(), vec![4, 5]);

        let mut iter1: IntoIter<i32> = IntoIter::default();
        let mut iter2 = iter1.clone();
        assert_eq!(iter2.next(), None);
        assert_eq!(iter1.next(), None);
    }

    #[test]
    fn test_into_iter_double_ended() {
        clib_mem_init();

        let v = vec![1, 2, 3, 4, 5];
        let mut iter = v.into_iter();

        assert_eq!(iter.next(), Some(1));
        assert_eq!(iter.next_back(), Some(5));
        assert_eq!(iter.next(), Some(2));
        assert_eq!(iter.next_back(), Some(4));
        assert_eq!(iter.next(), Some(3));
        assert_eq!(iter.next_back(), None);
        assert_eq!(iter.next(), None);
    }
}
