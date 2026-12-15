//! Zero-sized marker for wrapping objects owned by VPP

use std::{
    cell::UnsafeCell,
    marker::{PhantomData, PhantomPinned},
};

use crate::const_assert;

/// Zero-sized stand-in for an object owned by VPP that Rust code only accesses by reference
///
/// Wrappers around VPP C types (e.g. `vlib_main_t`) are declared as
/// `#[repr(transparent)] pub struct FooRef(Opaque);` and only ever created by casting a raw
/// pointer to a reference, so `&FooRef`/`&mut FooRef` is a thin pointer to the C object.
///
/// This removes the assumptions Rust would otherwise make about the memory behind such a
/// reference, which don't hold for memory that VPP's C code also accesses:
///
/// - `UnsafeCell` makes the type `!Freeze`, so the memory may be mutated while a `&FooRef`
///   exists (whether by C code, or by Rust through a pointer derived from the reference) and
///   rustc doesn't mark `&FooRef` arguments as `noalias readonly`.
/// - `PhantomPinned` makes the type `!Unpin`, so rustc doesn't mark `&mut FooRef` arguments as
///   `noalias`. This allows C code to access the object through other pointers (e.g. one
///   obtained from a global) while a `&mut FooRef` exists.
/// - `PhantomData<*mut ()>` makes the type `!Send` and `!Sync`, since VPP objects are typically
///   per-thread or protected by VPP-specific synchronisation. Wrappers that are safe to share
///   or send can opt back in with an `unsafe impl`.
///
/// Being zero-sized, the type doesn't depend on the layout of the C type, and safe code with
/// two `&mut FooRef` can't move the underlying objects (e.g. with [`std::mem::swap`]). The
/// flip side is that the reference itself covers no bytes, so accessing the object through a
/// pointer derived from it is permitted under the Tree Borrows aliasing model, but not under
/// Stacked Borrows.
///
/// `foreign_types::Opaque` isn't suitable for this, since it only contains
/// `PhantomData<UnsafeCell<_>>`, which doesn't make the type `!Freeze`, and it's `Unpin`.
pub(crate) struct Opaque(UnsafeCell<[u8; 0]>, PhantomData<*mut ()>, PhantomPinned);

const_assert!(std::mem::size_of::<Opaque>() == 0);
const_assert!(std::mem::align_of::<Opaque>() == 1);
