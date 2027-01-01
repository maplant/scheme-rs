//! The control stack for scheme-rs.
//!
//! Implementation of segmented stacks from "Representing Control in the
//! Presence of First-Class Continuations" by Robert Hieb, R. Kent Dybvig, and
//! Carl Bruggeman.

use crate::{
    gc::{Gc, GcScope, HeapObject, Trace},
    value::Value,
};
use scheme_rs_gc::log_traced;
use std::{
    cell::UnsafeCell,
    mem,
    ptr::NonNull,
    sync::atomic::{AtomicUsize, Ordering},
};

const BLOCK_SIZE: usize = 2048;

/// 16 Kb block of memory.
struct StackBlock<'gc> {
    slots: [UnsafeCell<Value<'gc>>; BLOCK_SIZE],
    sealed: AtomicUsize,
}

unsafe impl<'gc> Send for StackBlock<'gc> {}
unsafe impl<'gc> Sync for StackBlock<'gc> {}

impl<'gc> StackBlock<'gc> {
    fn new(scope: &GcScope<'gc>) -> Gc<'gc, Self> {
        unsafe { Gc::new_zeroed(scope) }
    }
}

unsafe impl<'gc> Trace for StackBlock<'gc> {
    fn needs_finalize() -> bool {
        false
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        let sealed = self.sealed.load(Ordering::Acquire);
        for slot in self.slots.iter().take(sealed) {
            unsafe {
                (*slot.get()).visit_children(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        let sealed = self.sealed.load(Ordering::Acquire);
        for slot in &mut self.slots[..sealed] {
            unsafe {
                slot.get_mut().finalize();
            }
        }
    }
}

#[derive(Trace, Clone)]
#[repr(transparent)]
pub struct SealedStackRecord<'gc>(Gc<'gc, SealedStackRecordInner<'gc>>);

impl<'gc> SealedStackRecord<'gc> {
    fn split(&self, scope: &GcScope<'gc>) -> Option<SealedStackRecord<'gc>> {
        const MAX_CAP: usize = 1024;

        (self.0.cap > MAX_CAP).then(|| {
            // Split the next stack record into two
            Self(Gc::new(
                scope,
                SealedStackRecordInner {
                    segment: unsafe { self.0.segment().add(self.0.cap - MAX_CAP) }.cast(),
                    cap: MAX_CAP,
                    block: self.0.block,
                    // Second part of the split:
                    next: Some(SealedStackRecord(Gc::new(
                        scope,
                        SealedStackRecordInner {
                            next: self.0.next.clone(),
                            segment: self.0.segment,
                            cap: self.0.cap - MAX_CAP,
                            block: self.0.block,
                        },
                    ))),
                },
            ))
        })
    }

    fn relink(&self, scope: &GcScope<'gc>, skip: usize, next: Option<Self>) -> Option<Self> {
        let cap = self.0.cap - skip;
        if cap == 0 {
            next
        } else {
            Some(Self(Gc::new(
                scope,
                SealedStackRecordInner {
                    next,
                    segment: unsafe { self.0.segment().add(skip) }.cast(),
                    cap,
                    block: self.0.block,
                },
            )))
        }
    }

    #[stacksafe::stacksafe]
    pub fn delimit(&self, scope: &GcScope<'gc>, base: &Self) -> Option<Self> {
        let next = self.0.next.as_ref().unwrap();
        if next == base {
            // Drop the exit return address
            self.relink(scope, 1, None)
        } else {
            self.relink(scope, 0, next.delimit(scope, base))
        }
    }

    #[stacksafe::stacksafe]
    pub fn splice_onto(&self, scope: &GcScope<'gc>, bottom: Self) -> Self {
        let below = match &self.0.next {
            Some(next) => next.splice_onto(scope, bottom),
            None => bottom,
        };
        self.relink(scope, 0, Some(below)).unwrap()
    }
}

impl<'gc> PartialEq for SealedStackRecord<'gc> {
    fn eq(&self, other: &Self) -> bool {
        Gc::ptr_eq(&self.0, &other.0)
    }
}

#[derive(Trace)]
struct SealedStackRecordInner<'gc> {
    next: Option<SealedStackRecord<'gc>>,
    /// Points to values in `block`, which traces them.
    #[trace(skip)]
    segment: NonNull<()>,
    cap: usize,
    block: Gc<'gc, StackBlock<'gc>>,
}

impl<'gc> SealedStackRecordInner<'gc> {
    fn segment(&self) -> NonNull<Value<'gc>> {
        self.segment.cast()
    }
}

unsafe impl<'gc> Send for SealedStackRecordInner<'gc> {}
unsafe impl<'gc> Sync for SealedStackRecordInner<'gc> {}

/// A one-shot suspended stack that keeps exclusive claim on the unsealed tail of
/// the execution's own [`StackBlock`] so resuming avoids allocating a new 16 KiB block.
#[cfg(feature = "async")]
#[derive(Trace)]
pub(crate) struct SuspendedStack<'gc> {
    sealed: SealedStackRecord<'gc>,
    block: Gc<'gc, StackBlock<'gc>>,
    #[trace(skip)]
    offset: usize,
    #[trace(skip)]
    cap: AtomicUsize,
}

#[cfg(feature = "async")]
impl<'gc> StackRecord<'gc> {
    /// Seals pushed values and transfers the remaining unsealed tail of `self.block`
    /// to a one-shot [`SuspendedStack`].
    pub(crate) fn suspend(&mut self, scope: &GcScope<'gc>) -> SuspendedStack<'gc> {
        let sealed = self.seal(scope);
        let offset = BLOCK_SIZE - self.cap;
        debug_assert_eq!(offset, self.block.sealed.load(Ordering::Acquire));
        let cap = mem::replace(&mut self.cap, 0);
        SuspendedStack {
            sealed,
            block: self.block,
            offset,
            cap: AtomicUsize::new(cap),
        }
    }

    /// Resumes from a [`SuspendedStack`], reusing its [`StackBlock`] tail on the first
    /// resume and falling back to a fresh allocation if already claimed or full.
    pub(crate) fn resume(scope: &GcScope<'gc>, suspended: &SuspendedStack<'gc>) -> Self {
        let cap = suspended.cap.swap(0, Ordering::AcqRel);
        if cap == 0 {
            return Self::alloc(scope, Some(suspended.sealed.clone()));
        }
        let segment = unsafe {
            NonNull::from_ref(&suspended.block.slots)
                .cast::<Value<'gc>>()
                .add(suspended.offset)
        };
        Self {
            next: Some(suspended.sealed.clone()),
            segment,
            len: 0,
            cap,
            block: suspended.block,
        }
    }
}

pub struct StackRecord<'gc> {
    next: Option<SealedStackRecord<'gc>>,
    segment: NonNull<Value<'gc>>,
    len: usize,
    cap: usize,
    block: Gc<'gc, StackBlock<'gc>>,
}

unsafe impl<'gc> Send for StackRecord<'gc> {}
unsafe impl<'gc> Sync for StackRecord<'gc> {}

impl<'gc> StackRecord<'gc> {
    pub(crate) const LEN_OFFSET: usize = mem::offset_of!(Self, len);
    pub(crate) const CAP_OFFSET: usize = mem::offset_of!(Self, cap);
    pub(crate) const SEGMENT_OFFSET: usize = mem::offset_of!(Self, segment);

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    fn next(&self) -> &SealedStackRecord<'gc> {
        self.next.as_ref().unwrap()
    }

    pub fn alloc(scope: &GcScope<'gc>, next: Option<SealedStackRecord<'gc>>) -> Self {
        let block = StackBlock::new(scope);
        Self {
            next,
            segment: NonNull::from_ref(&block.slots).cast(),
            len: 0,
            cap: BLOCK_SIZE,
            block,
        }
    }

    pub fn seal(&mut self, scope: &GcScope<'gc>) -> SealedStackRecord<'gc> {
        if self.is_empty() {
            return self.next().clone();
        }

        let sealed = SealedStackRecord(Gc::new(
            scope,
            SealedStackRecordInner {
                next: self.next.clone(),
                cap: self.len,
                segment: self.segment.cast(),
                block: self.block,
            },
        ));

        // Until now the block did not trace these slots, so its last pause did not
        // count their values.
        for i in 0..self.len {
            unsafe { log_traced(scope, self.block.object(), self.segment.add(i)) };
        }
        self.block.sealed.fetch_add(self.len, Ordering::Release);

        self.next = Some(sealed.clone());
        self.segment = unsafe { self.segment.add(self.len) };
        self.cap -= self.len;
        self.len = 0;

        sealed
    }

    #[inline]
    pub fn reinstate(&mut self, scope: &GcScope<'gc>, new_stack: SealedStackRecord<'gc>) {
        let new_stack = if let Some(new_next) = new_stack.split(scope) {
            new_next
        } else {
            new_stack
        };

        // Drop any leftover values on the stack:
        for i in 0..self.len {
            unsafe {
                let _ = self.segment.add(i).replace(Value::undefined());
            }
        }

        // Copy the next segment into the current stack; allocate a new
        // segment if there's no room (or just enough room).
        if new_stack.0.cap >= self.cap {
            *self = Self::alloc(scope, self.next.clone());
        }
        self.len = new_stack.0.cap;

        // Clone over all of the values:
        for i in 0..new_stack.0.cap {
            unsafe {
                self.segment.add(i).write(Value::from_raw(Value::as_raw(
                    new_stack.0.segment().add(i).as_ref(),
                )));
            }
        }

        // Point to the next region:
        self.next = new_stack.0.next.clone();
    }

    #[inline]
    pub fn pop(&mut self, scope: &GcScope<'gc>) -> Value<'gc> {
        // Check for underflow
        if self.len == 0 {
            let next = self.next().clone();
            self.reinstate(scope, next);
        }

        // Pop the value
        self.len -= 1;

        unsafe { self.segment.add(self.len).replace(Value::undefined()) }
    }

    #[inline]
    pub fn push(&mut self, scope: &GcScope<'gc>, value: Value<'gc>) {
        unsafe {
            self.segment.add(self.len).write(value);
        }

        self.len += 1;

        if self.cap == self.len {
            // Overflow: seal the current segment and allocate a new one
            self.seal(scope);
            let next = self.next.take();
            *self = Self::alloc(scope, next);
        }
    }

    /// Returns the value on the top of the stack, panicking if none exists
    #[inline]
    pub fn top(&self) -> &Value<'gc> {
        if self.len == 0 {
            let next_record = self.next.as_ref().unwrap();
            unsafe { next_record.0.segment().add(next_record.0.cap - 1).as_ref() }
        } else {
            unsafe { self.segment.add(self.len - 1).as_ref() }
        }
    }
}

unsafe impl<'gc> Trace for StackRecord<'gc> {
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            self.next.visit_children(visitor);
            visitor(self.block.as_opaque());
            for i in 0..self.len {
                self.segment.add(i).as_ref().visit_children(visitor);
            }
        }
    }

    /// Never called: a stack record is a root, and not in the heap.
    unsafe fn finalize(&mut self) {}
}

impl<'gc> Drop for StackRecord<'gc> {
    fn drop(&mut self) {
        for i in 0..self.len {
            unsafe {
                let _ = self.segment.add(i).replace(Value::undefined());
            }
        }
    }
}

#[cfg(all(test, not(feature = "async")))]
pub(crate) mod test {
    use std::sync::atomic::AtomicUsize;

    use super::*;
    use crate::{
        gc::{collect_garbage, heap, init_gc},
        records::Embeddable,
    };

    /// Counts how many times it is finalized.
    #[derive(Embeddable)]
    #[scheme(name = "canary", sealed = true, opaque = true)]
    struct Canary(&'static AtomicUsize);

    unsafe impl Trace for Canary {
        unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

        unsafe fn finalize(&mut self) {
            self.0.fetch_add(1, Ordering::Relaxed);
        }
    }

    pub(crate) fn canary<'gc>(scope: &GcScope<'gc>, freed: &'static AtomicUsize) -> Value<'gc> {
        Value::new(scope, Canary(freed))
    }

    /// Two pauses in which only `roots` keeps values.
    ///
    /// # Safety
    ///
    /// As for `GcScope::outside`.
    pub(crate) unsafe fn collect(scope: &GcScope<'_>, roots: &dyn Trace) {
        unsafe {
            scope.outside(roots, |_| {
                collect_garbage();
                collect_garbage();
            })
        }
    }

    #[test]
    fn a_sealed_value_is_freed_once_and_not_before_its_block() {
        static FREED: [AtomicUsize; 4] = [const { AtomicUsize::new(0) }; 4];
        let freed = || FREED.each_ref().map(|n| n.load(Ordering::Relaxed));
        _ = init_gc();
        heap().mutator().enter(|scope| unsafe {
            let mut stack = StackRecord::alloc(scope, None);
            stack.push(scope, canary(scope, &FREED[0]));
            stack.seal(scope);
            collect(scope, &stack);

            // The block is old now. The last value stays alive after it.
            let kept = canary(scope, &FREED[2]);
            let handle = kept.root(scope);
            stack.push(scope, canary(scope, &FREED[1]));
            stack.push(scope, kept);
            stack.seal(scope);
            stack.push(scope, canary(scope, &FREED[3]));
            collect(scope, &stack);
            assert_eq!(freed(), [0, 0, 0, 0]);

            drop(stack);
            collect(scope, &());
            assert_eq!(freed(), [1, 1, 0, 1]);
            drop(handle);
            collect(scope, &());
            assert_eq!(freed(), [1, 1, 1, 1]);
        });
    }

    #[test]
    fn the_objects_of_a_stack_are_not_finalized() {
        heap().mutator().enter(|scope| {
            let mut stack = StackRecord::alloc(scope, None);
            stack.push(scope, Value::new(scope, 1e300));
            let sealed = stack.seal(scope);
            let flags = unsafe { [stack.block.as_opaque(), sealed.0.as_opaque()] }
                .map(|object| unsafe { object.needs_finalize() });
            assert_eq!(flags, [false, false]);
        });
    }
}

#[cfg(all(test, feature = "async"))]
mod async_test {
    use super::*;
    use crate::gc::heap;

    #[test]
    fn suspend_and_resume_reuse_stack_block_once() {
        heap().mutator().enter(|scope| {
            let mut stack = StackRecord::alloc(scope, None);
            let orig_block = stack.block;
            stack.push(scope, Value::immediate_from(1));
            stack.push(scope, Value::immediate_from(2));

            let suspended = stack.suspend(scope);
            let mut resumed = StackRecord::resume(scope, &suspended);
            assert!(Gc::ptr_eq(&resumed.block, &orig_block));
            assert_eq!(i64::try_from(resumed.pop(scope)).unwrap(), 2);
            assert_eq!(i64::try_from(resumed.pop(scope)).unwrap(), 1);

            let second = StackRecord::resume(scope, &suspended);
            assert!(!Gc::ptr_eq(&second.block, &orig_block));
        });
    }
}
