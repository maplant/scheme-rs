use allocator_api2::alloc::Allocator;
use std::{
    cell::Cell,
    mem::take,
    sync::atomic::Ordering,
    thread::{JoinHandle, spawn},
};

use crate::{Arena, LxrCollector, ObjectHeader, VTable, safepoint::assert_can_wait};

pub(crate) static INVALID_VTABLE: VTable = VTable {
    needs_finalize: || unreachable!(),
    visit_children: |_, _| unreachable!(),
    finalize: |_| unreachable!(),
};

thread_local! {
    pub(crate) static ON_COLLECTOR_THREAD: Cell<bool> = const { Cell::new(false) };
}

/// A collector algorithm. `start_collector` constructs it on the collector
/// thread and calls it from there only.
///
/// In theory this allows us to ship multiple collectors, but right now there's only LXR.
pub trait Collector: Sized {
    type Header: ObjectHeader + 'static;
    /// Called once, on the collector thread, before the first epoch.
    fn new(arena: &'static Arena<Self::Header>) -> Self;
    /// Runs one epoch. Must not wait on the arena's collection signal. To run
    /// another epoch right after this one, set `requested`.
    fn collect(&mut self);
    /// Runs a full collection epoch (for example, a backup trace that reclaims
    /// cycles and repairs saturated counts). Defaults to [`collect`](Self::collect).
    fn collect_full(&mut self) {
        self.collect();
    }
    /// Called once, on the collector thread, after the last epoch. Cleans up
    /// collector state; the thread is joined when the `CollectorHandle` drops.
    fn shutdown(&mut self);
    /// Bytes to allocate after an epoch before the next one is requested.
    fn trigger_distance(arena: &Arena<Self::Header>) -> usize {
        arena.budget() / 20
    }
}

pub type DefaultCollector = LxrCollector;

#[derive(Debug)]
pub struct CollectorAlreadyRunning;

/// Owns an arena's collector thread. Dropping it stops the collector and waits
/// for it to exit. Pending requests run first, so threads that keep
/// requesting collections delay the drop.
pub struct CollectorHandle<H: ObjectHeader + 'static> {
    arena: &'static Arena<H>,
    thread: Option<JoinHandle<()>>,
}

impl<H: ObjectHeader + 'static> Drop for CollectorHandle<H> {
    fn drop(&mut self) {
        self.arena.signal.status.lock().shutdown = true;
        self.arena.signal.start.notify_all();
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
        self.arena.signal.status.lock().shutdown = false;
    }
}

/// Starts a collector thread for `arena`.
///
/// There is one collector per arena: fails if a collector is already running.
pub fn start_collector<C: Collector>(
    arena: &'static Arena<C::Header>,
) -> Result<CollectorHandle<C::Header>, CollectorAlreadyRunning> {
    let mut status = arena.signal.status.lock();
    if status.alive {
        return Err(CollectorAlreadyRunning);
    }
    status.alive = true;
    // Before the spawn: a mutator that allocates right after this call must
    // already see the trigger.
    let trigger = arena.set_trigger(C::trigger_distance(arena));
    if arena.alloc_bytes.load(Ordering::SeqCst) >= trigger {
        status.requested = true;
    }
    drop(status);
    let thread = spawn(move || run::<C>(arena));
    Ok(CollectorHandle {
        arena,
        thread: Some(thread),
    })
}

// So that panics shut the collector off.
struct ClearAlive<H: ObjectHeader + 'static>(&'static Arena<H>);

impl<H: ObjectHeader + 'static> Drop for ClearAlive<H> {
    fn drop(&mut self) {
        self.0.signal.status.lock().alive = false;
        self.0.signal.done.notify_all();
    }
}

fn run<C: Collector>(arena: &'static Arena<C::Header>) {
    ON_COLLECTOR_THREAD.set(true);
    let _alive = ClearAlive(arena);
    let mut collector = C::new(arena);

    loop {
        let mut status = arena.signal.status.lock();

        arena
            .signal
            .start
            .wait_while(&mut status, |s| !s.requested && !s.shutdown);

        if status.shutdown && !status.requested {
            break;
        }

        status.running = true;
        status.requested = false;
        let full = take(&mut status.full_trace);
        drop(status);

        if full {
            collector.collect_full();
        } else {
            collector.collect();
        }

        let mut status = arena.signal.status.lock();
        status.epoch += 1;
        let trigger = arena.set_trigger(C::trigger_distance(arena));

        if arena.alloc_bytes.load(Ordering::SeqCst) >= trigger
            // ignore collecting if we're shutting down
            && !status.shutdown
        {
            status.requested = true;
        }

        status.running = false;
        arena.signal.done.notify_all();
    }

    collector.shutdown();
}

pub fn on_collector_thread() -> bool {
    ON_COLLECTOR_THREAD.get()
}

/// Force a garbage collection pause.
///
/// Do not call this with a lock that a thread waits for in a scope: the pause waits
/// for that scope.
///
/// # Panics
///
/// On the collector thread, and if the thread is in a scope or holds a
/// `Stopped`: the pause would wait for it.
pub fn collect_garbage_in<H: ObjectHeader, A: Allocator>(arena: &Arena<H, A>) {
    assert!(!on_collector_thread(), "Collect garbage in gc thread.");
    assert_can_wait();
    arena.wait_for_epochs(1);
}

/// Force a full garbage collection (backup trace) pause.
///
/// Do not call this with a lock that a thread waits for in a scope: the pause waits
/// for that scope.
///
/// # Panics
///
/// On the collector thread, and if the thread is in a scope or holds a
/// `Stopped`: the pause would wait for it.
pub fn collect_cycles_in<H: ObjectHeader, A: Allocator>(arena: &Arena<H, A>) {
    assert!(!on_collector_thread(), "Collect cycles in gc thread.");
    assert_can_wait();
    arena.wait_for_full_epoch();
}
