/// An error returned when trying to allocate some memory
#[derive(Debug)]
pub enum ApisError {
    /// No enough memory in the [Allocator](crate::Allocator) for the operation
    OutOfMemory,
    /// Could not format the [String]. Probably due to a [ApisError::OutOfMemory]
    Fmt,
}

impl From<AllocError> for ApisError {
    fn from(_: AllocError) -> Self {
        Self::OutOfMemory
    }
}

mod vec;
mod string;
use core::alloc::AllocError;

pub use vec::Vec;
pub use string::String;
