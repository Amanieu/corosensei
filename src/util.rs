//! Utility functions for encoding arbitrary values in a `MaybeUninit<usize>` so
//! that they can be passed in and out of coroutines through a register in
//! inline assembly.
//!
//! The basic idea is that we try to place the value directly in the word if
//! it fits, and otherwise pass a pointer to the value instead. This pointer can
//! safely be dereferenced while the other context is suspended.

use core::mem::{self, ManuallyDrop, MaybeUninit};
use core::ptr;

/// Internal type for a value encoded in a single word. Moving the word as
/// `MaybeUninit<usize>` preserves uninitialized bytes and pointer provenance.
pub type EncodedValue = MaybeUninit<usize>;

/// Encodes the given value either directly or as a pointer to the argument.
/// This function logically takes ownership of the value, so the caller must
/// not drop it afterwards.
pub unsafe fn encode_val<T>(val: &mut ManuallyDrop<T>) -> EncodedValue {
    let mut out = EncodedValue::uninit();
    if mem::size_of::<T>() <= mem::size_of::<EncodedValue>() {
        out.as_mut_ptr()
            .cast::<T>()
            .write_unaligned(ManuallyDrop::take(val));
    } else {
        out.as_mut_ptr()
            .cast::<*const T>()
            .write((val as *mut ManuallyDrop<T>).cast());
    }
    out
}

/// Decodes a value produced by `encode_val` for the same `T`, either by reading
/// it directly from the word or by dereferencing the pointer stored there.
pub unsafe fn decode_val<T>(val: EncodedValue) -> T {
    if mem::size_of::<T>() <= mem::size_of::<EncodedValue>() {
        val.as_ptr().cast::<T>().read_unaligned()
    } else {
        ptr::read(val.as_ptr().cast::<*const T>().read())
    }
}
