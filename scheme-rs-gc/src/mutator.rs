//! Mutators and GC scopes.
//!
//! A `Mutator` is a thread's (or async task's) handle for working with an
//! arena. Each mutator owns a private bump-allocation cursor and registers
//! itself with the arena's collector. Outside of a _scope_, a mutator holds no
//! GC-managed references, so it can safely move between threads (for example,
//! across async suspension points).
//!
//! # Scopes
//!
//! To allocate, read, or write heap objects, a mutator enters a scope via
//! `Mutator::enter`, which passes a `&GcScope<'gc>` to a closure. The lifetime
//! `'gc` is unique to that single `enter` call and invariant, acting as a
//! compile-time brand on every heap reference created or loaded inside it.
//!
//! This gives two guarantees without runtime overhead:
//! - **No escaping references:** Rust's borrow checker rejects returning a
//!   `'gc`-branded value from `enter` or mixing values from two different
//!   scopes. Anything that must outlive a scope has to be explicitly rooted
//!   (for example in a `RootTable` or a reachable heap object).
//! - **Unrooted local work:** While a mutator is inside a scope, the collector
//!   will not run a pause, so local heap values can be copied and passed around
//!   freely without per-reference rooting or reference-count traffic.
//!
//! ```ignore
//! let mut mutator = arena.mutator();
//!
//! // Plain Rust values can be returned out of a scope, while heap values
//! // branded with `'gc` (such as `arr`) cannot escape the closure.
//! let sum = mutator.enter(|scope| {
//!     let arr = HeapArray::from_iter(scope, [1usize, 2, 3]).unwrap();
//!     arr.iter().sum::<usize>()
//! });
//! assert_eq!(sum, 6);
//!
//! // Long-running scopes can periodically yield to the collector at a
//! // safepoint, passing any live roots that must survive the pause.
//! mutator.enter(|scope| {
//!     let arr = HeapArray::from_iter(scope, [10usize, 20]).unwrap();
//!     // SAFETY: `arr` is the only live heap value and is passed as a root.
//!     unsafe { scope.park(&arr) };
//!     assert_eq!(arr[0] + arr[1], 30);
//! });
//! ```
//!
//! # Interaction with the collector
//!
//! The collector tracks every live mutator, but only waits for mutators that
//! are currently inside a scope:
//! - **Entering a scope (`enter`):** If a stop-the-world pause is in progress
//!   (or requested), `enter` blocks until the pause finishes before running
//!   the closure.
//! - **Leaving a scope:** Once the closure returns (or unwinds), the mutator is
//!   marked inactive so future pauses do not wait for it. Because no `'gc`
//!   values can survive past the closure, the collector does not need to scan
//!   the mutator's stack between scopes.
//! - **Safepoints (`park`, `outside`):** A mutator running a long loop or
//!   blocking on I/O or a lock inside a scope can call `GcScope::park` (to
//!   yield only if a stop is requested) or `GcScope::outside` (to leave the
//!   scope while running arbitrary non-GC code), supplying the roots that must
//!   stay live across any pause that happens in the meantime.
//! - **Write-barrier logs:** Each mutator also carries a private write-barrier
//!   log where mutations to old heap slots are recorded during an epoch and
//!   drained by the collector during stop-the-world pauses.
//!
//! This concept was inspired (...taken directly...) from the great gc-arena crate.

use std::{
    alloc::Layout,
    cell::UnsafeCell,
    marker::PhantomData,
    mem::DropGuard,
    ptr::{self, NonNull},
};

use crate::{
    AllocError, Arena, Cursor, Header, Trace,
    barrier_log::BarrierLog,
    safepoint::{MutatorState, Registration, assert_can_wait, current_mutator, should_park},
};

/// Per-thread (or per-async-task) handle for accessing a GC arena.
pub struct Mutator {
    cursor: UnsafeCell<Cursor<'static, Header>>,
    registration: Registration,
}

impl Mutator {
    pub(crate) fn new(arena: &'static Arena<Header>) -> Self {
        Mutator {
            cursor: UnsafeCell::new(Cursor::new(arena)),
            registration: Registration::new(arena),
        }
    }

    /// Runs `f` inside a new GC scope, waiting first if a pause is active or
    /// pending.
    ///
    /// GC pauses are _cooperative_ and wait for active scopes to finish, so
    /// blocking inside `f` delays collection and any already-paused mutators.
    ///
    /// # Panics
    ///
    /// Panics if this thread is already in a scope, holding a `Stopped` guard,
    /// or running in a finalizer on the collector thread.
    pub fn enter<R>(&mut self, f: impl for<'gc> FnOnce(&GcScope<'gc>) -> R) -> R {
        unsafe { Self::enter_at(NonNull::from(self), f) }
    }

    /// Yields to an active or pending stop between scopes.
    ///
    /// # Panics
    ///
    /// Panics if this thread is already in a scope or holding a `Stopped` guard.
    pub fn park(&mut self) {
        assert_can_wait();

        if should_park() {
            self.enter(|_| ());
        }
    }

    /// # Safety
    ///
    /// `this` must remain valid and exclusively accessed by this scope for the
    /// duration of `f`.
    pub(crate) unsafe fn enter_at<R>(
        this: NonNull<Self>,
        f: impl for<'gc> FnOnce(&GcScope<'gc>) -> R,
    ) -> R {
        let scope = GcScope::new(this);
        scope.state().start_running(this);
        let _leave = DropGuard::new((), |()| scope.state().stop_running());

        f(&scope)
    }

    pub fn id(&self) -> u64 {
        self.registration.id
    }

    pub(crate) fn state(&self) -> &MutatorState {
        &self.registration.state
    }
}

pub type Brand<'gc> = PhantomData<fn(&'gc ()) -> &'gc ()>;

/// Active GC scope allowing heap allocation, reads, and writes.
///
/// Invariant in `'gc` and `!Send`/`!Sync`, tying heap values to this thread
/// and this `enter` call.
#[derive(Clone)]
pub struct GcScope<'gc> {
    /// Raw pointer rather than `&mut` so `outside` can lend `&mut Mutator` while the scope lives.
    mutator: NonNull<Mutator>,
    brand: Brand<'gc>,
}

impl<'gc> GcScope<'gc> {
    /// Caller must ensure `mutator` is running and outlives the scope.
    pub(crate) fn new(mutator: NonNull<Mutator>) -> Self {
        GcScope {
            mutator,
            brand: PhantomData,
        }
    }

    #[inline(always)]
    fn mutator(&self) -> &Mutator {
        unsafe { self.mutator.as_ref() }
    }

    fn state(&self) -> &MutatorState {
        self.mutator().state()
    }

    pub fn arena(&self) -> &'static Arena<Header> {
        self.state().arena
    }

    /// Cooperative safepoint: yields if a stop is requested, keeping `roots` alive.
    ///
    /// # Safety
    ///
    /// Same requirements as [`outside`](Self::outside).
    #[inline]
    pub unsafe fn park(&self, roots: &dyn Trace) {
        if should_park() {
            unsafe { self.outside(roots, |_| ()) }
        }
    }

    /// Registers `roots` with this mutator for any pauses occurring during `f`.
    ///
    /// # Safety
    ///
    /// `roots` must not be mutated during pauses while `f` runs.
    pub unsafe fn with_roots<R>(&self, roots: &dyn Trace, f: impl FnOnce() -> R) -> R {
        // Clone the `Arc` rather than borrowing `self` because `f` may swap or drop the mutator.
        let state = self.mutator().registration.state.clone();
        unsafe { state.waiting.add(&roots) };
        let _waiting = DropGuard::new((), |()| state.waiting.remove(&roots));

        f()
    }

    /// Cooperative yield: temporarily leaves the scope while `f` runs so pauses
    /// do not wait for it, then re-enters before returning.
    ///
    /// # Safety
    ///
    /// - Any heap value used after `outside` returns must be reachable from
    ///   `roots` (or otherwise rooted), and `roots` must not be mutated during `f`.
    /// - `f` must not use this `GcScope` (or clones of it).
    /// - If `f` returns while holding a `Stopped` guard, this scope must not be used again.
    ///
    /// # Panics
    ///
    /// Panics if `f` replaces the mutator with one from a different arena, or
    /// leaves this thread holding a `Stopped` guard.
    pub unsafe fn outside<R>(&self, roots: &dyn Trace, f: impl FnOnce(&mut Mutator) -> R) -> R {
        let arena = self.arena();
        let call = || {
            self.state().stop_running();
            let _return = DropGuard::new((), |()| {
                // Mutator can have changed here.
                self.state().start_running(self.mutator);
                assert!(
                    ptr::eq(self.arena(), arena),
                    "mutator belongs to a different arena"
                );
            });

            f(unsafe { &mut *self.mutator.as_ptr() })
        };

        unsafe { self.with_roots(roots, call) }
    }

    pub(crate) fn log(&self) -> &BarrierLog {
        &self.state().log
    }

    /// # Safety
    ///
    /// See `Cursor::alloc`.
    #[inline]
    pub(crate) unsafe fn alloc(&self, layout: Layout) -> Result<NonNull<u8>, AllocError> {
        unsafe { (&mut *self.mutator().cursor.get()).alloc(layout) }
    }
}

/// Returns the active scope on this thread, if any.
///
/// # Safety
///
/// `'gc` must match the active scope's lifetime so no branded values escape it.
#[doc(hidden)]
pub unsafe fn current_scope<'gc>() -> Option<GcScope<'gc>> {
    current_mutator().map(GcScope::new)
}
