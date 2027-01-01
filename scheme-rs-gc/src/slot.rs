#[cfg(feature = "barrier_count")]
use std::cell::Cell;
use std::{
    cell::UnsafeCell,
    fmt::{self, Debug, Display, Formatter},
    marker::PhantomData,
    ptr::NonNull,
    sync::atomic::{AtomicPtr, Ordering},
};

use crate::{
    GcScope, HeapObject, Trace,
    barrier_log::LogEntry,
    page::{barrier_log_bit, try_barrier_log},
};

/// A word-sized value of the heap branded `'gc` that can be stored in a `HeapSlot`.
///
/// # Safety
///
/// `to_raw` and `from_raw` must round-trip losslessly (preserving pointer
/// provenance). `object_of_raw` returns the heap object encoded by `raw`, and
/// `None` exactly for raw values that point to no heap object. The write
/// barrier relies on it. A type that can point to an object has the brand `'gc`
/// of its heap.
pub unsafe trait SlotValue<'gc>: Copy {
    fn to_raw(self) -> *mut ();
    /// # Safety
    ///
    /// `raw` must have been produced by `to_raw` for a value that is still live.
    unsafe fn from_raw(raw: *mut ()) -> Self;
    fn object_of_raw(raw: *mut ()) -> Option<HeapObject>;

    #[inline]
    fn object(&self) -> Option<HeapObject> {
        Self::object_of_raw(self.to_raw())
    }
}

/// A single atomic word stored inside a heap object. Every write goes through
/// the write barrier. The barrier finds its log bit from the slot's address,
/// so a slot must live in a heap object: writing to one on the stack or in a
/// `Box` is undefined behavior.
///
/// A slot is never added to, moved in or removed from a published object: a
/// container that grows makes a new array. `SlotValue: Copy` guarantees slots
/// carry no drop glue.
#[repr(transparent)]
pub struct HeapSlot<V> {
    value: AtomicPtr<()>,
    // Preserves invariance over `V` (required for `'gc` brand soundness) and
    // disables auto-`Sync` (re-enabled below with explicit bounds).
    _marker: PhantomData<UnsafeCell<V>>,
}

const _: () = assert!(size_of::<HeapSlot<*mut ()>>() == size_of::<*mut ()>());

// SAFETY: `HeapSlot` stores a single atomic word whose `V` payload moves
// between threads according to `V`'s own `Send`/`Sync` bounds.
unsafe impl<V: Send> Send for HeapSlot<V> {}
unsafe impl<V: Send + Sync> Sync for HeapSlot<V> {}

/// Formats as the current value, so a slot prints the same as the value it holds.
impl<'gc, V: SlotValue<'gc> + Debug> Debug for HeapSlot<V> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        self.get().fmt(f)
    }
}

/// Displays as the current value.
impl<'gc, V: SlotValue<'gc> + Display> Display for HeapSlot<V> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        self.get().fmt(f)
    }
}

impl<V> HeapSlot<V> {
    /// A slot of an object that is not yet published.
    ///
    /// # Safety
    ///
    /// The slot goes into an unpublished heap object before the first write,
    /// and is not moved or replaced after that.
    #[inline]
    pub unsafe fn new<'gc>(v: V) -> Self
    where
        V: SlotValue<'gc>,
    {
        HeapSlot {
            value: AtomicPtr::new(v.to_raw()),
            _marker: PhantomData,
        }
    }

    #[inline]
    pub fn get<'gc>(&self) -> V
    where
        V: SlotValue<'gc>,
    {
        unsafe { V::from_raw(self.value.load(Ordering::Acquire)) }
    }

    #[inline]
    pub fn set<'gc>(&self, scope: &GcScope<'gc>, host: HeapObject, v: V)
    where
        V: SlotValue<'gc>,
    {
        barrier_before_write(scope, host, self, v);
        self.value.store(v.to_raw(), Ordering::Release);
    }

    #[inline]
    pub fn replace<'gc>(&self, scope: &GcScope<'gc>, host: HeapObject, v: V) -> V
    where
        V: SlotValue<'gc>,
    {
        barrier_before_write(scope, host, self, v);
        unsafe { V::from_raw(self.value.swap(v.to_raw(), Ordering::AcqRel)) }
    }

    #[inline]
    pub fn compare_exchange<'gc>(
        &self,
        scope: &GcScope<'gc>,
        host: HeapObject,
        expected: V,
        desired: V,
    ) -> V
    where
        V: SlotValue<'gc>,
    {
        let expected_raw = expected.to_raw();
        let cur = self.value.load(Ordering::Acquire);
        if cur != expected_raw {
            return unsafe { V::from_raw(cur) };
        }
        barrier_before_write(scope, host, self, desired);
        match self.value.compare_exchange(
            expected_raw,
            desired.to_raw(),
            Ordering::AcqRel,
            Ordering::Acquire,
        ) {
            Ok(prev) | Err(prev) => unsafe { V::from_raw(prev) },
        }
    }
}

unsafe fn read_slot_object<'gc, V: SlotValue<'gc>>(ptr: NonNull<u8>) -> Option<HeapObject> {
    V::object_of_raw(
        unsafe { ptr.cast::<HeapSlot<V>>().as_ref() }
            .value
            .load(Ordering::Relaxed),
    )
}

unsafe impl<'gc, V: SlotValue<'gc>> Trace for HeapSlot<V> {
    fn needs_finalize() -> bool {
        false
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        if let Some(obj) = V::object_of_raw(self.value.load(Ordering::Relaxed)) {
            visitor(obj);
        }
    }

    unsafe fn finalize(&mut self) {}
}

#[cfg(feature = "barrier_count")]
thread_local! { static BARRIER_COUNT: Cell<usize> = const { Cell::new(0) }; }

#[cfg(feature = "barrier_count")]
pub fn barrier_count() -> usize {
    BARRIER_COUNT.get()
}

/// Whether a write to the word at `addr` inside `host` must go through the
/// barrier: true once the object's log bit is cleared, that is, after its first
/// pause.
///
/// # Safety
///
/// `host` is a live heap object header, and `addr` belongs to `host`.
pub unsafe fn needs_barrier(host: HeapObject, addr: NonNull<u8>) -> bool {
    if let Some((bits, mask)) = unsafe { barrier_log_bit(host.as_raw(), addr) } {
        return bits.load(Ordering::Relaxed) & mask == 0;
    }
    false
}

/// Claims/checks the barrier log bit *before* mutating `slot.value`.
///
/// Ordering: the log-bit winner reads `old_obj` (`Acquire`) sequenced-before
/// its `fetch_or(AcqRel)`, which synchronizes-with every other writer's
/// `bits.load(Acquire)` or `fetch_or(AcqRel)` sequenced-before their store,
/// swap, or CAS. `Acquire` on the cold `slot.value` load also synchronizes
/// with `Release` immediate stores so the fast-skip path cannot break the
/// formal happens-before chain.
#[inline]
fn barrier_before_write<'gc, V: SlotValue<'gc>>(
    scope: &GcScope<'gc>,
    host: HeapObject,
    slot: &HeapSlot<V>,
    new: V,
) {
    count_barrier();
    let slot_addr = NonNull::from(slot).cast();
    let Some((bits, mask)) = (unsafe { barrier_log_bit(host.as_raw(), slot_addr) }) else {
        unreachable!("slot outside the logged range");
    };
    if bits.load(Ordering::Acquire) & mask != 0 {
        return;
    }
    let old_obj = V::object_of_raw(slot.value.load(Ordering::Acquire));
    if old_obj.is_none() && new.object().is_none() {
        return;
    }
    if bits.fetch_or(mask, Ordering::AcqRel) & mask == 0 {
        unsafe {
            scope.log().log_mutation(LogEntry {
                host,
                slot_addr,
                read_current: read_slot_object::<V>,
                old: old_obj,
            });
        }
    }
}

#[inline]
fn log(scope: &GcScope<'_>, entry: LogEntry) {
    match unsafe { try_barrier_log(entry.host.as_raw(), entry.slot_addr) } {
        // got a claim
        Some(true) => unsafe { scope.log().log_mutation(entry) },
        // was already claimed
        Some(false) => {}
        None => unreachable!("slot outside the logged range"),
    }
}

/// The barrier of a value that a raw store put in a heap object, for an object
/// that did not trace the word at `slot` before and does so from now on. Does
/// nothing before the first pause of the object.
///
/// # Safety
///
/// `host` is a live object header in the heap of `scope`, `slot` is a `V`
/// belonging to `host`, and does not change while the object lives. The object
/// did not trace it before, and traces it by the next pause.
#[inline]
pub unsafe fn log_traced<'gc, V: SlotValue<'gc>>(
    scope: &GcScope<'gc>,
    host: HeapObject,
    slot: NonNull<V>,
) {
    if unsafe { slot.as_ref() }.object().is_some() {
        log(
            scope,
            LogEntry {
                host,
                slot_addr: slot.cast(),
                read_current: |slot| unsafe { slot.cast::<V>().as_ref() }.object(),
                old: None,
            },
        );
    }
}

#[inline]
fn count_barrier() {
    #[cfg(feature = "barrier_count")]
    BARRIER_COUNT.set(BARRIER_COUNT.get() + 1);
}

#[cfg(test)]
mod test_slot_value {
    use std::ptr::without_provenance_mut;

    #[cfg(feature = "barrier_count")]
    use super::barrier_count;
    use crate::{
        Arena, GcScope, Header, HeapArray, HeapObject, HeapSlot, PAGE_SIZE, SlotValue, Trace,
    };

    #[derive(Clone, Copy, Debug, PartialEq)]
    struct TestValue(u32);

    unsafe impl SlotValue<'_> for TestValue {
        fn to_raw(self) -> *mut () {
            without_provenance_mut(self.0 as usize)
        }

        unsafe fn from_raw(raw: *mut ()) -> Self {
            Self(raw.addr() as u32)
        }

        fn object_of_raw(_raw: *mut ()) -> Option<HeapObject> {
            None
        }
    }

    unsafe impl Trace for TestValue {
        unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}
        unsafe fn finalize(&mut self) {}
    }

    fn with_slot(
        value: u32,
        f: impl for<'gc> FnOnce(&GcScope<'gc>, HeapObject, &HeapSlot<TestValue>),
    ) {
        let arena = Box::leak(Box::new(Arena::<Header>::new(4 * PAGE_SIZE).unwrap()));
        arena.mutator().enter(|scope| {
            // SAFETY: the slot moves into the array.
            let slot = unsafe { HeapSlot::new(TestValue(value)) };
            let array = HeapArray::from_iter(scope, [slot]).unwrap();
            f(scope, array.object(), &array[0]);
        });
    }

    #[test]
    pub fn set_and_replace_mutates() {
        with_slot(5, |scope, host, value| {
            let old = value.replace(scope, host, TestValue(6));
            assert_eq!(value.get(), TestValue(6));
            assert_eq!(old, TestValue(5));

            value.set(scope, host, TestValue(7));
            assert_eq!(value.get(), TestValue(7));
        });
    }

    #[test]
    pub fn compare_exchange_matches_or_returns_current() {
        with_slot(1, |scope, host, slot| {
            #[cfg(feature = "barrier_count")]
            let before = barrier_count();
            assert_eq!(
                slot.compare_exchange(scope, host, TestValue(2), TestValue(9)),
                TestValue(1)
            );
            assert_eq!(slot.get(), TestValue(1));
            #[cfg(feature = "barrier_count")]
            assert_eq!(barrier_count(), before);

            assert_eq!(
                slot.compare_exchange(scope, host, TestValue(1), TestValue(9)),
                TestValue(1)
            );
            assert_eq!(slot.get(), TestValue(9));
            #[cfg(feature = "barrier_count")]
            assert_eq!(barrier_count(), before + 1);
        });
    }

    #[cfg(feature = "barrier_count")]
    #[test]
    pub fn only_writes_reaches_barrier() {
        with_slot(1, |scope, host, slot| {
            let before = barrier_count();
            let _ = slot.get();
            assert_eq!(barrier_count(), before);
            slot.set(scope, host, TestValue(2));
            slot.replace(scope, host, TestValue(3));
            assert_eq!(barrier_count(), before + 2);
        });
    }
}
