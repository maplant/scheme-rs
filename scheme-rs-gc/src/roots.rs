use std::{
    fmt,
    ptr::drop_in_place,
    sync::{
        LazyLock, OnceLock,
        atomic::{AtomicU64, Ordering},
    },
};

use hashbrown::HashMap;
use parking_lot::{Mutex, MutexGuard};

use crate::{GcScope, HeapObject, SlotValue, Trace};

/// # Safety
/// visit_roots is called during a pause.
/// Be careful that mutators are not holding locks that are then acquired inside visit_roots.
pub unsafe trait Roots: Send + Sync {
    fn visit_roots(&self, visitor: &mut dyn FnMut(HeapObject));
}

pub struct RootedStatic<T: Trace>(LazyLock<Mutex<T>>);

unsafe impl<T: Trace + Send> Roots for RootedStatic<T> {
    fn visit_roots(&self, visitor: &mut dyn FnMut(HeapObject)) {
        if let Some(m) = LazyLock::get(&self.0) {
            unsafe { m.lock().visit_children(visitor) }
        }
    }
}

impl<T: Trace + Send> RootedStatic<T> {
    pub const fn new(init: fn() -> Mutex<T>) -> Self {
        RootedStatic(LazyLock::new(init))
    }

    pub fn lock<'a>(&'a self, _: &'a GcScope<'_>) -> MutexGuard<'a, T> {
        self.0.lock()
    }
}

unsafe impl<T: Trace + Send + Sync> Roots for LazyLock<T> {
    fn visit_roots(&self, visitor: &mut dyn FnMut(HeapObject)) {
        if let Some(t) = LazyLock::get(self) {
            unsafe { t.visit_children(visitor) }
        }
    }
}

unsafe impl<T: Trace + Send + Sync> Roots for OnceLock<T> {
    fn visit_roots(&self, visitor: &mut dyn FnMut(HeapObject)) {
        if let Some(t) = self.get() {
            unsafe { t.visit_children(visitor) }
        }
    }
}

pub struct RootTable<V> {
    next: AtomicU64,
    map: Mutex<HashMap<u64, V>>,
}

impl<V> Default for RootTable<V> {
    fn default() -> Self {
        Self::new()
    }
}

impl<V> RootTable<V> {
    pub fn new() -> Self {
        RootTable {
            next: AtomicU64::new(0),
            map: Mutex::new(HashMap::new()),
        }
    }

    fn create(&self, value: V) -> Root<'_, V> {
        let key = self.next.fetch_add(1, Ordering::Relaxed);
        self.map.lock().insert(key, value);

        Root { table: self, key }
    }

    /// Creates a root that keeps `value` alive after its scope ends.
    pub fn root(&self, _: &GcScope<'_>, value: V) -> Root<'_, V> {
        self.create(value)
    }
}

unsafe impl<V: SlotValue<'static> + Send> Roots for RootTable<V> {
    fn visit_roots(&self, visitor: &mut dyn FnMut(HeapObject)) {
        self.map
            .lock()
            .values()
            .filter_map(V::object)
            .for_each(visitor);
    }
}

pub struct Root<'h, V> {
    table: &'h RootTable<V>,
    key: u64,
}

impl<V> Drop for Root<'_, V> {
    fn drop(&mut self) {
        // A finalizer can run on the collector thread because `visit_roots`
        // releases this lock before finalizers run. Dropping a `Root` inside a
        // root visitor would deadlock.
        self.table.map.lock().remove(&self.key);
    }
}

impl<V: Clone> Root<'_, V> {
    pub fn read(&self, _: &GcScope<'_>) -> V {
        self.value()
    }

    fn value(&self) -> V {
        self.table.map.lock()[&self.key].clone()
    }
}

/// Creates a new root for the same value.
impl<V: Clone> Clone for Root<'_, V> {
    fn clone(&self) -> Self {
        self.table.create(self.value())
    }
}

/// Compares the rooted values.
impl<V: Clone + PartialEq> PartialEq for Root<'_, V> {
    fn eq(&self, rhs: &Self) -> bool {
        self.value() == rhs.value()
    }
}

impl<V: Clone + fmt::Debug> fmt::Debug for Root<'_, V> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.value().fmt(f)
    }
}

/// A `Root` is a GC root, not a heap edge, so it has no children.
unsafe impl<V: 'static> Trace for Root<'static, V> {
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {
        unsafe { drop_in_place(self) }
    }
}
