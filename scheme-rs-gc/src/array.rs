use std::{
    alloc::Layout,
    marker::PhantomData,
    mem::{DropGuard, MaybeUninit},
    ops::Deref,
    ptr::{self, NonNull},
    slice,
};

use allocator_api2::alloc::AllocError;

use crate::{Brand, GcScope, HeapObject, SlotValue, Trace, VTable};

#[repr(C)]
struct HeapArrayInner<T> {
    len: usize,
    data: [T; 0],
}

impl<T> HeapArrayInner<T> {
    fn layout(len: usize) -> Layout {
        Layout::new::<Self>()
            .extend(Layout::array::<T>(len).unwrap())
            .unwrap()
            .0
            .pad_to_align()
    }

    unsafe fn as_slice<'a>(this: *const Self) -> &'a [T] {
        unsafe {
            let len = (*this).len;
            let data = (&raw const (*this).data).cast::<T>();

            slice::from_raw_parts(data, len)
        }
    }

    unsafe fn as_mut_slice<'a>(this: *mut Self) -> &'a mut [T] {
        unsafe {
            let len = (*this).len;
            let data = (&raw mut (*this).data).cast::<T>();

            slice::from_raw_parts_mut(data, len)
        }
    }
}

/// GC-managed array of `T`, carrying `'gc` directly since `T` may not.
pub struct HeapArray<'gc, T>(HeapObject, PhantomData<(Brand<'gc>, *const T)>);

// SAFETY: clones share the elements, like `Arc<[T]>`.
unsafe impl<T: Send + Sync> Send for HeapArray<'_, T> {}
unsafe impl<T: Send + Sync> Sync for HeapArray<'_, T> {}

unsafe impl<'gc, T> SlotValue<'gc> for HeapArray<'gc, T> {
    #[inline]
    fn to_raw(self) -> *mut () {
        self.0.as_raw().as_ptr().cast()
    }

    #[inline]
    unsafe fn from_raw(raw: *mut ()) -> Self {
        let obj = unsafe { HeapObject::from_raw(NonNull::new_unchecked(raw.cast())) };

        Self(obj, PhantomData)
    }

    #[inline]
    fn object_of_raw(raw: *mut ()) -> Option<HeapObject> {
        NonNull::new(raw.cast()).map(|ptr| unsafe { HeapObject::from_raw(ptr) })
    }
}

impl<T> Clone for HeapArray<'_, T> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<T> Copy for HeapArray<'_, T> {}

impl<'gc, T> HeapArray<'gc, T> {
    #[inline]
    pub fn object(&self) -> HeapObject {
        self.0
    }
}

impl<'gc, T: Trace> HeapArray<'gc, T> {
    unsafe fn alloc_raw<F>(
        scope: &GcScope<'gc>,
        len: usize,
        fill: F,
    ) -> Result<Self, (AllocError, F)>
    where
        F: FnOnce(*mut T, &mut usize),
    {
        let mut fill = Some(fill);
        let obj = unsafe {
            HeapObject::alloc_init(
                scope,
                HeapArrayInner::<T>::layout(len),
                Self::VTABLE,
                |data| {
                    let inner = data.cast::<HeapArrayInner<T>>();
                    let len_ptr = &raw mut (*inner.as_ptr()).len;
                    let data_ptr = (&raw mut (*inner.as_ptr()).data).cast::<T>();

                    // Finalize any initialized prefix if `fill` panics; `alloc_init`
                    // keeps `INVALID_VTABLE` so the collector never sees a partial array.
                    let mut written = DropGuard::new(0usize, |written| {
                        for i in 0..written {
                            (*data_ptr.add(i)).finalize();
                        }
                    });
                    fill.take().unwrap()(data_ptr, &mut written);
                    let count = DropGuard::dismiss(written);
                    len_ptr.write(count);
                },
            )
        };

        match obj {
            Ok(obj) => Ok(Self(obj, PhantomData)),
            Err((err, _)) => Err((err, fill.unwrap())),
        }
    }

    pub fn from_iter_with_len<I>(
        scope: &GcScope<'gc>,
        items: I,
        len: usize,
    ) -> Result<Self, (AllocError, I)>
    where
        I: Iterator<Item = T>,
    {
        let mut items = Some(items);
        let result = unsafe {
            Self::alloc_raw(scope, len, |data_ptr, written| {
                for item in items.take().unwrap().take(len) {
                    data_ptr.add(*written).write(item);
                    *written += 1;
                }

                assert_eq!(
                    *written, len,
                    "Iterator gave different amount of items than specified by len"
                );
            })
        };

        match result {
            Ok(array) => Ok(array),
            Err((err, closure)) => {
                drop(closure);
                Err((err, items.unwrap()))
            }
        }
    }

    pub fn from_slice(scope: &GcScope<'gc>, slice: &[T]) -> Result<Self, AllocError>
    where
        T: Copy,
    {
        unsafe {
            Self::alloc_raw(scope, slice.len(), |data_ptr, written| {
                ptr::copy_nonoverlapping(slice.as_ptr(), data_ptr, slice.len());
                *written = slice.len();
            })
            .map_err(|(err, _)| err)
        }
    }

    /// # Safety
    ///
    /// `fill` must initialize every element before returning normally.
    pub unsafe fn from_uninitialized<F>(
        scope: &GcScope<'gc>,
        len: usize,
        fill: F,
    ) -> Result<Self, (AllocError, F)>
    where
        T: Copy,
        F: FnOnce(&mut [MaybeUninit<T>]),
    {
        let mut fill = Some(fill);
        let result = unsafe {
            Self::alloc_raw(scope, len, |data_ptr, written| {
                fill.take().unwrap()(slice::from_raw_parts_mut(data_ptr.cast(), len));
                *written = len;
            })
        };

        match result {
            Ok(array) => Ok(array),
            Err((err, _)) => Err((err, fill.unwrap())),
        }
    }

    pub fn from_iter<I>(scope: &GcScope<'gc>, items: I) -> Result<Self, AllocError>
    where
        I: IntoIterator<Item = T>,
        I::IntoIter: ExactSizeIterator,
    {
        let items = items.into_iter();
        // Read `len` once since safe `ExactSizeIterator`s may lie across calls.
        let len = items.len();

        Self::from_iter_with_len(scope, items, len).map_err(|(err, _)| err)
    }

    fn as_slice(&self) -> &[T] {
        unsafe { HeapArrayInner::as_slice(self.0.data().cast::<HeapArrayInner<T>>()) }
    }

    const VTABLE: &'static VTable = &VTable {
        needs_finalize: T::needs_finalize,
        visit_children: |this, visitor| unsafe {
            for e in HeapArrayInner::<T>::as_slice(this.cast()) {
                e.visit_children(visitor);
            }
        },
        finalize: |this| unsafe {
            for e in HeapArrayInner::<T>::as_mut_slice(this.cast()) {
                e.finalize();
            }
        },
    };
}

unsafe impl<T: Trace> Trace for HeapArray<'_, T> {
    /// Handle itself needs no finalization; the array object carries `T::needs_finalize`.
    fn needs_finalize() -> bool {
        false
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        visitor(self.0)
    }

    unsafe fn finalize(&mut self) {}
}

impl<T: Trace> Deref for HeapArray<'_, T> {
    type Target = [T];

    fn deref(&self) -> &[T] {
        self.as_slice()
    }
}

impl<'a, T: Trace> IntoIterator for &'a HeapArray<'_, T> {
    type Item = &'a T;
    type IntoIter = slice::Iter<'a, T>;

    fn into_iter(self) -> Self::IntoIter {
        self.as_slice().iter()
    }
}

#[cfg(test)]
mod array_tests {
    use std::sync::atomic::{AtomicUsize, Ordering};

    use crate::{Arena, Header, HeapArray, HeapObject, PAGE_SIZE, Trace};

    #[test]
    fn tracing_arrays_visits_every_slot() {
        let arena = Box::leak(Box::new(Arena::<Header>::new(4 * PAGE_SIZE).unwrap()));
        let mut m = arena.mutator();

        m.enter(|scope| {
            let children: Vec<_> = (0..5)
                .map(|_| HeapArray::<usize>::from_iter(scope, []).unwrap())
                .collect();
            let expected: Vec<HeapObject> = children.iter().map(|c| c.0).collect();
            let parent = HeapArray::from_iter(scope, children).unwrap();

            let mut seen = Vec::new();
            unsafe {
                (HeapArray::<HeapArray<usize>>::VTABLE.visit_children)(
                    parent.0.data().cast(),
                    &mut |o| seen.push(o),
                );
            }

            assert_eq!(seen, expected);
        });
    }

    static FINALIZED: AtomicUsize = AtomicUsize::new(0);
    struct Counted;
    unsafe impl Trace for Counted {
        unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}
        unsafe fn finalize(&mut self) {
            FINALIZED.fetch_add(1, Ordering::Relaxed);
        }
    }

    #[test]
    fn finalizing_array_finalizes_each_child() {
        let arena = Box::leak(Box::new(Arena::<Header>::new(4 * PAGE_SIZE).unwrap()));
        let mut m = arena.mutator();

        m.enter(|scope| {
            let array = HeapArray::from_iter(scope, (0..5).map(|_| Counted)).unwrap();
            unsafe {
                (HeapArray::<Counted>::VTABLE.finalize)(array.0.data_mut().cast());
            }
        });

        assert_eq!(FINALIZED.load(Ordering::Relaxed), 5);
    }

    #[test]
    fn an_array_is_finalized_if_its_items_are() {
        let arena = Box::leak(Box::new(Arena::<Header>::new(4 * PAGE_SIZE).unwrap()));

        arena.mutator().enter(|scope| {
            let plain = HeapArray::from_iter(scope, [1, 2]).unwrap();
            let owned = HeapArray::from_iter(scope, [String::new()]).unwrap();
            let edges = HeapArray::from_iter(scope, [owned]).unwrap();
            let flags = [plain.0, owned.0, edges.0].map(|array| unsafe { array.needs_finalize() });

            assert_eq!(flags, [false, true, false]);
        });
    }
}
