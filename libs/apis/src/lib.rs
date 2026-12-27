//! Apis is a bump allocator, heavily inspired in it's API by the bumpallo crate
//!
//! Apis is an egyptian god taking the form of a bull, in order to stay in the bumpallo theme
#![no_std]

use core::{
    alloc::{AllocError, Layout},
    cell::RefCell,
    marker::PhantomData,
    mem::MaybeUninit,
    ptr::NonNull,
    slice,
};

/// Owned pointers in [Allocator]
pub mod boxed;
/// Collections using [Allocator]
pub mod collections;

core::arch::global_asm!(
    r#"
.pushsection ".debug_gdb_scripts", "MS",@progbits,1
.byte 1
.asciz "pantheon_load_apis.py"
.popsection
"#
);

/// Bump allocator, stores a region of memory to give out pointers.
///
/// Only the last allocation may be de-allocated or re-allocated in place.
pub struct Allocator<'a> {
    inner: RefCell<AllocatorInner>,
    _life: PhantomData<&'a mut [MaybeUninit<u8>]>,
}

struct AllocatorInner {
    backing: *mut u8,
    len: usize,
    current: usize,
    last: Option<NonNull<u8>>,
}

const ZST: NonNull<[u8]> =
    unsafe { NonNull::new_unchecked(core::ptr::slice_from_raw_parts_mut(!0usize as *mut u8, 0)) };

unsafe impl<'a> core::alloc::Allocator for Allocator<'a> {
    fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
        if layout.size() == 0 {
            return Ok(ZST);
        }

        let mut s = self.inner.borrow_mut();

        // SAFETY: all memory from &s.backing[s.current] is not yet allocated
        unsafe {
            let start = s.backing.add(s.current);

            let offset = start.align_offset(layout.align());
            if s.current + offset + layout.size() > s.len {
                return Err(AllocError);
            }

            let aligned_start = start.add(offset);

            s.last = Some(NonNull::new_unchecked(aligned_start));
            s.current += layout.size() + offset;
            Ok(slice::from_raw_parts_mut(aligned_start, layout.size()).into())
        }
    }

    unsafe fn deallocate(&self, ptr: NonNull<u8>, layout: Layout) {
        if layout.size() == 0 {
            assert_eq!(ptr, ZST.cast());
            return;
        }

        let mut s = self.inner.borrow_mut();

        if Some(ptr) == s.last {
            s.last = None;
            s.current -= layout.size();
        }
    }

    unsafe fn grow(
        &self,
        ptr: NonNull<u8>,
        old_layout: Layout,
        new_layout: Layout,
    ) -> Result<NonNull<[u8]>, AllocError> {
        if new_layout.align() > old_layout.align() {
            unsafe {
                return self.realloc_copy(ptr, old_layout, new_layout);
            }
        }

        let mut s = self.inner.borrow_mut();

        match s.last {
            Some(p) if p == ptr => {
                let added = new_layout.size() - old_layout.size();

                if s.current + added >= s.len {
                    return Err(AllocError);
                }

                s.current += added;

                unsafe { Ok(slice::from_raw_parts_mut(ptr.as_ptr(), new_layout.size()).into()) }
            }
            _ => {
                drop(s);
                unsafe { self.realloc_copy(ptr, old_layout, new_layout) }
            }
        }
    }

    unsafe fn shrink(
        &self,
        ptr: NonNull<u8>,
        old_layout: Layout,
        new_layout: Layout,
    ) -> Result<NonNull<[u8]>, AllocError> {
        if new_layout.align() > old_layout.align() {
            unsafe {
                return self.realloc_copy(ptr, old_layout, new_layout);
            }
        }

        let mut s = self.inner.borrow_mut();

        match s.last {
            Some(p) if p == ptr => {
                s.current -= old_layout.size() - new_layout.size();

                unsafe { Ok(slice::from_raw_parts_mut(ptr.as_ptr(), new_layout.size()).into()) }
            }
            _ => {
                drop(s);
                unsafe { self.realloc_copy(ptr, old_layout, new_layout) }
            }
        }
    }
}

impl<'a> Allocator<'a> {
    unsafe fn realloc_copy(
        &self,
        ptr: NonNull<u8>,
        old_layout: Layout,
        new_layout: Layout,
    ) -> Result<NonNull<[u8]>, AllocError> {
        let new_ptr = core::alloc::Allocator::allocate(&self, new_layout)?;

        // SAFETY: the previously allocated block cannot overlap the newly allocated block.
        // The safety contract for `dealloc` must be upheld by the caller.
        unsafe {
            core::ptr::copy_nonoverlapping(
                ptr.as_ptr(),
                new_ptr.as_ptr().cast(),
                core::cmp::min(old_layout.size(), new_layout.size()),
            );
            core::alloc::Allocator::deallocate(&self, ptr, old_layout);
        }

        Ok(new_ptr)
    }

    /// Initialize an allocator from a memory region
    pub fn new(backing: &'a mut [MaybeUninit<u8>]) -> Self {
        Self {
            inner: RefCell::new(AllocatorInner {
                backing: backing.as_mut_ptr() as *mut _,
                len: backing.len(),
                current: 0,
                last: None,
            }),
            _life: PhantomData,
        }
    }

    /// Returns the amount of space still available in the [Allocator](Self)
    pub fn available(&self) -> usize {
        let s = self.inner.borrow();

        s.len - s.current
    }

    #[expect(
        clippy::mut_from_ref,
        reason = "The allocator manipulates raw pointers"
    )]
    /// Allocate a slot in the [Allocator](Self) for the value T, and return a pointer to it.
    pub fn alloc_val<T>(&self, v: T) -> Result<&mut T, AllocError> {
        let layout = Layout::new::<T>();

        let mut p = core::alloc::Allocator::allocate(&self, layout)?.cast();
        unsafe {
            p.write(v);
            Ok(p.as_mut())
        }
    }
}

#[cfg(test)]
mod test {
    use crate::Allocator;
    use core::alloc::{Allocator as _, Layout};

    #[macro_export]
    macro_rules! mem_test {
        (fn $name:ident($a:ident: &mut Allocator) { $($body:tt)* }) => {
            #[test]
            fn $name() {
                let mut mem = [core::mem::MaybeUninit::uninit(); 128];
                let $a = &mut Allocator::new(&mut mem);

                $($body)*
            }
        };
    }

    #[macro_rules_attribute::apply(mem_test)]
    fn allocate(a: &mut Allocator) {
        a.allocate(Layout::from_size_align(1, 1).unwrap()).unwrap();

        assert_eq!(a.available(), 127);
    }

    #[macro_rules_attribute::apply(mem_test)]
    fn allocate_all(a: &mut Allocator) {
        for _ in 0..128 {
            assert!(!a.allocate(Layout::from_size_align(1, 1).unwrap()).is_err());
        }

        assert!(a.allocate(Layout::from_size_align(1, 1).unwrap()).is_err());
    }

    #[macro_rules_attribute::apply(mem_test)]
    fn deallocate_last(a: &mut Allocator) {
        let layout = Layout::from_size_align(64, 1).unwrap();
        let ptr = a.allocate(layout).unwrap();
        assert_eq!(a.available(), 64);

        unsafe { a.deallocate(ptr.cast(), layout) };

        assert_eq!(a.available(), 128);
    }

    #[macro_rules_attribute::apply(mem_test)]
    fn reallocate_non_last(a: &mut Allocator) {
        let layout = Layout::from_size_align(32, 1).unwrap();
        let ptr = a.allocate(layout).unwrap();

        let data = b"abcdefghijklmnopqrstuvwxyz012345";
        unsafe {
            core::ptr::copy_nonoverlapping(data.as_ptr(), ptr.as_ptr().cast(), 32);
        }

        a.allocate(layout).unwrap();

        unsafe {
            let new = a
                .grow(ptr.cast(), layout, Layout::from_size_align(64, 1).unwrap())
                .unwrap();
            assert_eq!(
                core::slice::from_raw_parts(new.as_ptr().cast::<u8>(), 32),
                data
            );
            assert_eq!(a.available(), 0);
        };
    }

    #[macro_rules_attribute::apply(mem_test)]
    fn reallocate_last(a: &mut Allocator) {
        let layout = Layout::from_size_align(32, 1).unwrap();
        let ptr = a.allocate(layout).unwrap();
        unsafe {
            a.grow(ptr.cast(), layout, Layout::from_size_align(64, 1).unwrap())
                .unwrap();
        }
        assert_eq!(a.available(), 64);
    }

    #[macro_rules_attribute::apply(mem_test)]
    fn reallocate_last_shrink(a: &mut Allocator) {
        let layout = Layout::from_size_align(64, 1).unwrap();
        let ptr = a.allocate(layout).unwrap();
        unsafe {
            a.shrink(ptr.cast(), layout, Layout::from_size_align(32, 1).unwrap())
                .unwrap();
        }
        assert_eq!(a.available(), 96);
    }
}
