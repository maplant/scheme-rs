use std::{cell::UnsafeCell, ptr::NonNull, vec::IntoIter};

use crate::HeapObject;

pub(crate) struct LogEntry {
    pub(crate) host: HeapObject,
    pub(crate) slot_addr: NonNull<u8>,
    // Decodes the slot's current atomic word (tagged `Value`, raw `HeapObject`, etc.).
    pub(crate) read_current: unsafe fn(NonNull<u8>) -> Option<HeapObject>,
    pub(crate) old: Option<HeapObject>,
}

/// One mutator's write-barrier log, new finalizable objects, and new large objects.
pub(crate) struct BarrierLog {
    entries: UnsafeCell<Vec<LogEntry>>,
    finalizers: UnsafeCell<Vec<HeapObject>>,
    large: UnsafeCell<Vec<HeapObject>>,
}

// SAFETY: the entries are `HeapObject`s and slot addresses, which any thread may
// hold. Only code with the mutator's `GcScope` writes the log. A mutator has one
// scope at a time, and a scope stays on its thread, so there is one writer. The
// collector reads the log only while the world is stopped, when no scope exists.
// Entering and leaving a scope take the registry lock, which orders the two.
unsafe impl Send for BarrierLog {}
unsafe impl Sync for BarrierLog {}

impl BarrierLog {
    pub(crate) fn new() -> Self {
        Self {
            entries: UnsafeCell::new(Vec::new()),
            finalizers: UnsafeCell::new(Vec::new()),
            large: UnsafeCell::new(Vec::new()),
        }
    }

    /// # Safety
    ///
    /// Called through the mutator's current scope.
    pub(crate) unsafe fn log_mutation(&self, entry: LogEntry) {
        unsafe { (*self.entries.get()).push(entry) };
    }

    /// # Safety
    ///
    /// Called inside the mutator's current scope.
    #[inline]
    pub(crate) unsafe fn log_finalizer(&self, obj: HeapObject) {
        unsafe { (*self.finalizers.get()).push(obj) }
    }

    /// # Safety
    ///
    /// Called through the mutator's current scope.
    #[cold]
    #[inline(never)]
    pub(crate) unsafe fn log_large(&self, obj: HeapObject) {
        unsafe { (*self.large.get()).push(obj) }
    }

    /// # Safety
    ///
    /// The mutator is not in a scope, and the caller holds the registry lock.
    pub(crate) unsafe fn is_empty(&self) -> bool {
        unsafe {
            (*self.entries.get()).is_empty()
                && (*self.finalizers.get()).is_empty()
                && (*self.large.get()).is_empty()
        }
    }

    /// # Safety
    ///
    /// The world is stopped.
    pub(crate) unsafe fn drain_log_entries(&self) -> IntoIter<LogEntry> {
        // this does remake a new vec, instead of reusing the already existing
        // vec which has probably been appropriately sized.
        // TODO:
        unsafe { self.entries.replace(Vec::new()) }.into_iter()
    }

    /// # Safety
    ///
    /// The world is stopped.
    pub(crate) unsafe fn drain_finalizers(&self) -> IntoIter<HeapObject> {
        unsafe { self.finalizers.replace(Vec::new()) }.into_iter()
    }

    /// # Safety
    ///
    /// The world is stopped.
    pub(crate) unsafe fn drain_large(&self) -> IntoIter<HeapObject> {
        unsafe { self.large.replace(Vec::new()) }.into_iter()
    }
}
