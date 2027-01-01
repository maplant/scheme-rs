use std::{
    cell::Cell,
    collections::BTreeMap,
    marker::PhantomData,
    ptr::{self, NonNull},
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    time::{Duration, Instant},
};

use parking_lot::{Condvar, Mutex};

use crate::{
    Arena, Header, HeapObject, Mutator, ObjectHeader, Trace, barrier_log::BarrierLog,
    collector::on_collector_thread,
};

/// The part of a `Mutator` that the collector sees.
pub(crate) struct MutatorState {
    pub(crate) arena: &'static Arena<Header>,
    running: AtomicBool,
    pub(crate) log: BarrierLog,
    pub(crate) waiting: WaitingRoots,
}

/// The roots of the calls of one mutator in which a pause can occur. An entry
/// is the address of the variable in which its call has them, so it is unique.
pub(crate) struct WaitingRoots(Mutex<Vec<NonNull<&'static dyn Trace>>>);

// SAFETY: the collector reads the roots only while the world is stopped, and
// `GcScope::with_roots` requires that nothing changes them in that time.
unsafe impl Send for WaitingRoots {}
unsafe impl Sync for WaitingRoots {}

impl WaitingRoots {
    /// # Safety
    ///
    /// `roots` is removed before it ends.
    pub(crate) unsafe fn add(&self, roots: &&dyn Trace) {
        self.0.lock().push(NonNull::from(roots).cast());
    }

    pub(crate) fn remove(&self, roots: &&dyn Trace) {
        self.0.lock().retain(|r| *r != NonNull::from(roots).cast());
    }

    /// # Safety
    ///
    /// The world is stopped.
    pub(crate) unsafe fn visit(&self, visitor: &mut dyn FnMut(HeapObject)) {
        for roots in self.0.lock().iter() {
            unsafe { roots.as_ref().visit_children(visitor) }
        }
    }

    fn is_empty(&self) -> bool {
        self.0.lock().is_empty()
    }
}

struct Registry {
    next_id: u64,
    mutators: BTreeMap<u64, Arc<MutatorState>>,
    /// Dropped mutators with log entries that no pause has read yet, or with a call
    /// that still waits.
    departed: Vec<Arc<MutatorState>>,
    /// A stop is requested and no mutator runs: none can start before it ends.
    stopped: bool,
    /// When the stop that is requested or reached now was requested.
    requested: Option<Instant>,
}

impl Registry {
    fn any_running(&self) -> bool {
        self.mutators.values().any(|m| m.is_running())
    }
}

// `STOP`, `stopped`, `requested` and every `running` flag change only under this
// lock. So a mutator that starts either comes before `stopped`, and the stop waits
// for it, or sees `stopped` and waits itself.
static REGISTRY: Mutex<Registry> = Mutex::new(Registry {
    next_id: 0,
    mutators: BTreeMap::new(),
    departed: Vec::new(),
    stopped: false,
    requested: None,
});
static STOP: AtomicBool = AtomicBool::new(false);
static CHANGED: Condvar = Condvar::new();

// While a stop is requested but not reached, mutators that enter a scope yield
// for the request's age clamped to this range. Bounding the wait like this
// avoids deadlocking when entering a scope while holding a lock (or vice versa)
const MIN_STOP_YIELD: Duration = Duration::from_millis(1);
const MAX_STOP_YIELD: Duration = Duration::from_millis(100);

thread_local! {
    static THREAD_GC_STATE: Cell<ThreadGcState> = const { Cell::new(ThreadGcState::Idle) };
}

/// Tracks this thread's current GC role so re-entrant scope entry or
/// `stop_the_world` calls panic instead of self-deadlocking.
#[derive(Clone, Copy)]
enum ThreadGcState {
    Idle,
    InScope(NonNull<Mutator>),
    HoldingStop,
}

/// Panics if this thread is already inside a GC scope or holding a `Stopped`
/// guard, since waiting for a stop or entering another scope would deadlock.
#[doc(hidden)]
pub fn assert_can_wait() {
    match THREAD_GC_STATE.get() {
        ThreadGcState::Idle => {}
        ThreadGcState::InScope(_) => panic!("this thread is already in a GC scope"),
        ThreadGcState::HoldingStop => panic!("this thread has stopped the world"),
    }
}

/// The mutator whose scope this thread is currently in, if any.
pub(crate) fn current_mutator() -> Option<NonNull<Mutator>> {
    match THREAD_GC_STATE.get() {
        ThreadGcState::InScope(mutator) => Some(mutator),
        ThreadGcState::Idle | ThreadGcState::HoldingStop => None,
    }
}

// For JIT
pub fn safepoint_flag() -> *const AtomicBool {
    &STOP
}

#[inline(always)]
pub fn should_park() -> bool {
    STOP.load(Ordering::Relaxed)
}

impl MutatorState {
    /// # Safety
    ///
    /// The mutator is not in a scope, and the caller holds the registry lock.
    unsafe fn is_done(&self) -> bool {
        unsafe { self.log.is_empty() && self.waiting.is_empty() }
    }

    pub(crate) fn is_running(&self) -> bool {
        self.running.load(Ordering::Relaxed)
    }

    /// Waits while the world is stopped, and for at most `MAX_STOP_YIELD` while a stop
    /// is only requested. Panics if the thread is in a scope or holds a `Stopped`, and in
    /// a finalizer. `mutator` is the one with this state.
    pub(crate) fn start_running(&self, mutator: NonNull<Mutator>) {
        assert!(!on_collector_thread(), "GC access in a finalizer");
        assert_can_wait();

        let mut registry = REGISTRY.lock();
        if let Some(requested) = registry.requested {
            let age = requested.elapsed();
            let deadline = Instant::now() + age.clamp(MIN_STOP_YIELD, MAX_STOP_YIELD);

            while should_park() && (registry.stopped || Instant::now() < deadline) {
                if registry.stopped {
                    CHANGED.wait(&mut registry);
                } else {
                    CHANGED.wait_until(&mut registry, deadline);
                }
            }
        }

        self.running.store(true, Ordering::Relaxed);
        THREAD_GC_STATE.set(ThreadGcState::InScope(mutator));
    }

    pub(crate) fn stop_running(&self) {
        let mut registry = REGISTRY.lock();
        self.running.store(false, Ordering::Relaxed);
        THREAD_GC_STATE.set(ThreadGcState::Idle);

        if should_park() {
            registry.stopped = !registry.any_running();
            CHANGED.notify_all();
        }
    }
}

/// Keeps a mutator in the registry.
pub(crate) struct Registration {
    pub(crate) id: u64,
    pub(crate) state: Arc<MutatorState>,
}

impl Registration {
    pub(crate) fn new(arena: &'static Arena<Header>) -> Self {
        let state = Arc::new(MutatorState {
            arena,
            running: AtomicBool::new(false),
            log: BarrierLog::new(),
            waiting: WaitingRoots(Mutex::new(Vec::new())),
        });

        let mut registry = REGISTRY.lock();
        let id = registry.next_id;
        registry.next_id += 1;
        registry.mutators.insert(id, state.clone());

        Registration { id, state }
    }
}

impl Drop for Registration {
    fn drop(&mut self) {
        let mut registry = REGISTRY.lock();
        registry.mutators.remove(&self.id);
        // SAFETY: a borrowed mutator cannot drop, so this one is in no scope.
        if !unsafe { self.state.is_done() } {
            registry.departed.push(self.state.clone());
        }
    }
}

/// While it exists, no mutator is in a scope, and none can enter one. It stays
/// on the thread that stopped the world.
pub struct Stopped(PhantomData<*mut ()>);

impl Drop for Stopped {
    fn drop(&mut self) {
        let mut registry = REGISTRY.lock();
        registry.stopped = false;
        registry.requested = None;
        STOP.store(false, Ordering::Relaxed);
        THREAD_GC_STATE.set(ThreadGcState::Idle);
        CHANGED.notify_all();
    }
}

/// Waits until no mutator is in a scope. Stops do not overlap: a second one
/// waits for the first to end.
///
/// Do not call this with a lock that a thread waits for in a scope: the stop waits
/// for that scope.
///
/// # Panics
///
/// If the thread is in a scope or holds a `Stopped`.
pub fn stop_the_world() -> Stopped {
    assert_can_wait();

    let mut registry = REGISTRY.lock();
    while should_park() {
        CHANGED.wait(&mut registry);
    }

    STOP.store(true, Ordering::Relaxed);
    registry.requested = Some(Instant::now());
    registry.stopped = !registry.any_running();
    while !registry.stopped {
        CHANGED.wait(&mut registry);
    }

    THREAD_GC_STATE.set(ThreadGcState::HoldingStop);

    Stopped(PhantomData)
}

/// Visits the mutators of `arena`, and those dropped since the last pause.
pub(crate) fn for_each_mutator<H: ObjectHeader>(
    _stopped: &Stopped,
    arena: &Arena<H>,
    f: impl FnMut(&MutatorState),
) {
    let mut registry = REGISTRY.lock();
    registry
        .mutators
        .values()
        .chain(&registry.departed)
        .map(Arc::as_ref)
        .filter(|m| ptr::addr_eq(m.arena, arena))
        .for_each(f);
    // SAFETY: the mutators are gone, and the lock is held.
    registry.departed.retain(|m| !unsafe { m.is_done() });
}

#[cfg(test)]
mod registry_tests {
    use super::{REGISTRY, Registration};
    use crate::{Arena, Header, PAGE_SIZE};

    #[test]
    fn a_mutator_is_registered_while_it_exists() {
        let arena = Box::leak(Box::new(Arena::<Header>::new(PAGE_SIZE).unwrap()));
        let registration = Registration::new(arena);
        let id = registration.id;
        assert!(REGISTRY.lock().mutators.contains_key(&id));
        drop(registration);
        assert!(!REGISTRY.lock().mutators.contains_key(&id));
    }
}
