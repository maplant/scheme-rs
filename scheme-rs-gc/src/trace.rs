//! The `Trace` trait and its impls for std and third-party types.

use std::{
    collections::{BTreeMap, BTreeSet, HashMap, HashSet},
    mem::{ManuallyDrop, needs_drop},
    ops::Deref,
    path::PathBuf,
    ptr::drop_in_place,
};

use crate::HeapObject;

/// A type that can be traced for garbage collection. Types that implement this
/// trait can be converted into a `Gc` for automatic garbage collection.
///
/// # Safety
///
/// This trait should _not_ be manually implemented! Instead, use the
/// `Trace` derive macro from scheme-rs.
///
/// The collector finalizes a value at any time after its last use. So the type
/// may have the lifetime of its heap's values, but borrows nothing else. Its
/// finalizer does not wait for a lock that a thread can hold while it enters a
/// scope: that thread waits for the pause, which can wait for the finalizer.
///
/// Locks are not `Trace`: a write through a lock has no barrier, and a pause
/// cannot see through a held lock. Keep a value that changes in a `HeapSlot`,
/// and skip a lock around other data with `#[trace(skip)]`.
///
/// `needs_finalize` is `true` unless `finalize` has no effect.
pub unsafe trait Trace {
    /// Whether `finalize` must run when a value dies. If this is `false`, the
    /// collector can free the value without a call of `finalize`, and what
    /// `finalize` would release leaks. The type gives the same answer each time.
    fn needs_finalize() -> bool
    where
        Self: Sized,
    {
        true
    }

    /// # Safety
    ///
    /// This function may _ONLY_ be called by the garbage collector! Calling this
    /// function **ANYWHERE ELSE** is a **RACE CONDITION**!
    ///
    /// **DO NOT CALL THIS FUNCTION!!**
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject));

    /// # Safety
    ///
    /// This function may _ONLY_ be called by the garbage collector! Calling this
    /// function **ANYWHERE ELSE** is a **RACE CONDITION**!
    ///
    /// **DO NOT CALL THIS FUNCTION!!**
    unsafe fn finalize(&mut self);
}

macro_rules! impl_empty_trace {
    ( $( $x:ty ),* ) => {
        $(
            unsafe impl Trace for $x {
                fn needs_finalize() -> bool {
                    needs_drop::<Self>()
                }

                unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

                #[allow(dropping_copy_types, dropping_references)]
                unsafe fn finalize(&mut self) {
                    unsafe {
                        drop_in_place(self as *mut Self);
                    }
                }
            }
        )*
    }
}

impl_empty_trace! {
    (),
    bool,
    char,
    f32,
    f64,
    // fn
    i8,
    i16,
    i32,
    i64,
    i128,
    isize,
    // pointer
    // reference
    // slice,
    // tuple
    u8,
    u16,
    u32,
    u64,
    u128,
    usize,
    &'static str,
    String,
    PathBuf
}

// Function pointer impls:
unsafe impl<A, B> Trace for fn(A) -> B
where
    A: ?Sized + 'static,
    B: ?Sized + 'static,
{
    fn needs_finalize() -> bool {
        false
    }

    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {}
}

/// # Safety
///
/// This function is _not_ safe to implement!
pub unsafe trait GcOrTrace {
    /// [`Trace::needs_finalize`], or `false` for a `Gc`.
    fn needs_finalize_or_skip() -> bool
    where
        Self: Sized;

    /// # Safety
    ///
    /// This function may _ONLY_ be called by the garbage collector!
    unsafe fn visit_or_recurse(&self, visitor: &mut dyn FnMut(HeapObject));

    /// # Safety
    ///
    /// This function may _ONLY_ be called by the garbage collector!
    unsafe fn finalize_or_skip(&mut self);
}

unsafe impl<T: Trace + ?Sized> GcOrTrace for T {
    fn needs_finalize_or_skip() -> bool
    where
        Self: Sized,
    {
        T::needs_finalize()
    }

    unsafe fn visit_or_recurse(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            self.visit_children(visitor);
        }
    }

    unsafe fn finalize_or_skip(&mut self) {
        unsafe {
            self.finalize();
        }
    }
}

unsafe impl<A, B> Trace for (A, B)
where
    A: GcOrTrace,
    B: GcOrTrace,
{
    fn needs_finalize() -> bool {
        A::needs_finalize_or_skip() || B::needs_finalize_or_skip()
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            self.0.visit_or_recurse(visitor);
            self.1.visit_or_recurse(visitor);
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            self.0.finalize_or_skip();
            self.1.finalize_or_skip();
        }
    }
}

unsafe impl<A, B, C> Trace for (A, B, C)
where
    A: GcOrTrace,
    B: GcOrTrace,
    C: GcOrTrace,
{
    fn needs_finalize() -> bool {
        A::needs_finalize_or_skip() || B::needs_finalize_or_skip() || C::needs_finalize_or_skip()
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            self.0.visit_or_recurse(visitor);
            self.1.visit_or_recurse(visitor);
            self.2.visit_or_recurse(visitor);
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            self.0.finalize_or_skip();
            self.1.finalize_or_skip();
            self.2.finalize_or_skip();
        }
    }
}

unsafe impl<T, const N: usize> Trace for [T; N]
where
    T: GcOrTrace,
{
    fn needs_finalize() -> bool {
        T::needs_finalize_or_skip()
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for item in self {
                item.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for item in self {
                item.finalize_or_skip();
            }
        }
    }
}

unsafe impl<T> Trace for Vec<T>
where
    T: GcOrTrace,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for child in self {
                child.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for mut child in std::mem::take(self).into_iter().map(ManuallyDrop::new) {
                child.finalize_or_skip();
            }
        }
    }
}

unsafe impl<K, S> Trace for HashSet<K, S>
where
    K: GcOrTrace,
    S: Default + 'static,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for k in self {
                k.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for mut k in std::mem::take(self).into_iter().map(ManuallyDrop::new) {
                k.finalize_or_skip();
            }
        }
    }
}

unsafe impl<K, V, S> Trace for HashMap<K, V, S>
where
    K: GcOrTrace,
    V: GcOrTrace,
    S: Default + 'static,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for (k, v) in self {
                k.visit_or_recurse(visitor);
                v.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for (k, v) in std::mem::take(self) {
                let mut k = ManuallyDrop::new(k);
                let mut v = ManuallyDrop::new(v);
                k.finalize_or_skip();
                v.finalize_or_skip();
            }
        }
    }
}

unsafe impl<K> Trace for hashbrown::HashTable<K>
where
    K: GcOrTrace,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for k in self {
                k.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for k in std::mem::take(self) {
                let mut k = ManuallyDrop::new(k);
                k.finalize_or_skip();
            }
        }
    }
}

unsafe impl<K> Trace for indexmap::IndexSet<K>
where
    K: GcOrTrace,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for k in self {
                k.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for mut k in std::mem::take(self).into_iter().map(ManuallyDrop::new) {
                k.finalize_or_skip();
            }
        }
    }
}

unsafe impl<K, V> Trace for indexmap::IndexMap<K, V>
where
    K: GcOrTrace,
    V: GcOrTrace,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for (k, v) in self {
                k.visit_or_recurse(visitor);
                v.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for (k, v) in std::mem::take(self) {
                let mut k = ManuallyDrop::new(k);
                let mut v = ManuallyDrop::new(v);
                k.finalize_or_skip();
                v.finalize_or_skip();
            }
        }
    }
}

unsafe impl<K> Trace for BTreeSet<K>
where
    K: GcOrTrace,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for k in self {
                k.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for mut k in std::mem::take(self).into_iter().map(ManuallyDrop::new) {
                k.finalize_or_skip();
            }
        }
    }
}

unsafe impl<K, V> Trace for BTreeMap<K, V>
where
    K: GcOrTrace,
    V: GcOrTrace,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for (k, v) in self {
                k.visit_or_recurse(visitor);
                v.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for (k, v) in std::mem::take(self).into_iter() {
                let mut k = ManuallyDrop::new(k);
                let mut v = ManuallyDrop::new(v);
                k.finalize_or_skip();
                v.finalize_or_skip();
            }
        }
    }
}

unsafe impl<T> Trace for Option<T>
where
    T: GcOrTrace,
{
    fn needs_finalize() -> bool {
        T::needs_finalize_or_skip()
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            if let Some(inner) = self {
                inner.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            if let Some(inner) = self {
                inner.finalize_or_skip();
            }
        }
    }
}

unsafe impl<V, E> Trace for Result<V, E>
where
    V: GcOrTrace,
    E: GcOrTrace,
{
    fn needs_finalize() -> bool {
        V::needs_finalize_or_skip() || E::needs_finalize_or_skip()
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            match self {
                Ok(inner) => inner.visit_or_recurse(visitor),
                Err(inner) => inner.visit_or_recurse(visitor),
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            match self {
                Ok(inner) => inner.finalize_or_skip(),
                Err(inner) => inner.finalize_or_skip(),
            }
        }
    }
}

unsafe impl<T> Trace for Box<T>
where
    T: GcOrTrace,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            self.as_ref().visit_or_recurse(visitor);
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            self.as_mut().finalize_or_skip();
            drop(Box::from_raw(
                self.as_mut() as *mut T as *mut ManuallyDrop<T>
            ));
        }
    }
}

unsafe impl<T> Trace for Box<[T]>
where
    T: GcOrTrace,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            for child in self.as_ref() {
                child.visit_or_recurse(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            for child in self.as_mut() {
                child.finalize_or_skip();
            }
            drop(Box::from_raw(
                self.as_mut() as *mut [T] as *mut ManuallyDrop<[T]>
            ));
        }
    }
}

unsafe impl<T> Trace for by_address::ByAddress<T>
where
    T: ?Sized + GcOrTrace + Deref,
{
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe { self.0.visit_or_recurse(visitor) }
    }

    unsafe fn finalize(&mut self) {
        unsafe { self.0.finalize_or_skip() }
    }
}

unsafe impl<T> Trace for std::sync::Arc<T>
where
    T: ?Sized + 'static,
{
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {
        // We cannot visit the children for an Arc, as it may lead to situations
        // were we incorrectly decrement a child twice.
        // An Arc wrapping a Gc effectively creates an additional ref count for
        // that Gc that we cannot access.
    }

    unsafe fn finalize(&mut self) {
        unsafe { drop_in_place(self as *mut Self) }
    }
}

unsafe impl<T> Trace for std::sync::Weak<T>
where
    T: ?Sized + 'static,
{
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {
        // Same reasoning as Arc. If we're not visiting Arcs, we shouldn't visit Weak.
        // Let it handle its own ref count.
    }

    unsafe fn finalize(&mut self) {
        unsafe { drop_in_place(self as *mut Self) }
    }
}

#[cfg(feature = "async")]
unsafe impl<T> Trace for futures::future::Shared<T>
where
    T: std::future::Future + 'static,
{
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {
        unsafe { drop_in_place(self as *mut Self) }
    }
}

unsafe impl<T> Trace for std::sync::mpsc::Sender<T>
where
    T: 'static,
{
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {
        unsafe { drop_in_place(self as *mut Self) }
    }
}

unsafe impl<T> Trace for std::sync::mpsc::SyncSender<T>
where
    T: 'static,
{
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {
        unsafe { drop_in_place(self as *mut Self) }
    }
}

#[cfg(feature = "tokio")]
unsafe impl<T> Trace for tokio::sync::mpsc::Sender<T>
where
    T: 'static,
{
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {
        unsafe {
            drop_in_place(self as *mut Self);
        }
    }
}

#[cfg(test)]
mod needs_finalize_tests {
    use std::{collections::HashMap, path::PathBuf, sync::Arc};

    use crate::{GcOrTrace, HeapArray, HeapObject, HeapSlot, Root, Trace};

    /// Says nothing about its finalizer.
    struct Silent;

    unsafe impl Trace for Silent {
        unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}
        unsafe fn finalize(&mut self) {}
    }

    fn flag<T: GcOrTrace>() -> bool {
        T::needs_finalize_or_skip()
    }

    #[test]
    fn a_type_that_says_nothing_is_finalized() {
        assert!(flag::<Silent>());
        assert!(flag::<Option<Silent>>());
    }

    #[test]
    fn a_type_that_owns_memory_is_finalized() {
        assert!(flag::<String>());
        assert!(flag::<PathBuf>());
        assert!(flag::<Vec<usize>>());
        assert!(flag::<Box<usize>>());
        assert!(flag::<Box<[usize]>>());
        assert!(flag::<Arc<usize>>());
        assert!(flag::<HashMap<usize, usize>>());
        assert!(flag::<Root<'static, usize>>());
    }

    #[test]
    fn plain_data_and_edges_are_not_finalized() {
        assert!(!flag::<()>());
        assert!(!flag::<usize>());
        assert!(!flag::<&'static str>());
        assert!(!flag::<fn(usize) -> usize>());
        assert!(!flag::<HeapArray<'static, String>>());
        assert!(!flag::<HeapSlot<HeapArray<'static, String>>>());
    }

    #[test]
    fn a_container_without_memory_of_its_own_is_as_its_items() {
        assert!(!flag::<Option<usize>>());
        assert!(!flag::<[usize; 2]>());
        assert!(!flag::<(usize, usize)>());
        assert!(!flag::<(usize, usize, usize)>());
        assert!(!flag::<Result<usize, usize>>());
        assert!(flag::<Option<String>>());
        assert!(flag::<[String; 2]>());
        assert!(flag::<(String, usize)>() && flag::<(usize, String)>());
        assert!(flag::<(String, usize, usize)>());
        assert!(flag::<(usize, String, usize)>());
        assert!(flag::<(usize, usize, String)>());
        assert!(flag::<Result<String, usize>>() && flag::<Result<usize, String>>());
    }
}
