mod common;

use std::{
    alloc::Layout,
    sync::{
        Mutex, OnceLock,
        atomic::{AtomicUsize, Ordering},
        mpsc::{Receiver, Sender, channel},
    },
    thread::{sleep, spawn, yield_now},
    time::{Duration, Instant},
};

use common::TestHeader;
use scheme_rs_gc::{
    Arena, Collector, PAGE_SIZE, collect_cycles_in, collect_garbage_in, start_collector,
};

struct IdleCollector;

impl Collector for IdleCollector {
    type Header = TestHeader;
    fn new(_heap: &'static Arena<TestHeader>) -> Self {
        IdleCollector
    }
    fn collect(&mut self) {}
    fn shutdown(&mut self) {}
}

#[test]
fn one_collector_per_heap() {
    let heap = Box::leak(Box::new(Arena::<TestHeader>::new(PAGE_SIZE).unwrap()));

    let gc = start_collector::<IdleCollector>(heap).unwrap();
    assert!(start_collector::<IdleCollector>(heap).is_err());

    drop(gc);

    let _gc = start_collector::<IdleCollector>(heap).unwrap();
    assert!(start_collector::<IdleCollector>(heap).is_err());
}

#[test]
fn collect_cycles_runs_collect_full_even_while_normal_epoch_runs() {
    static FULL_EPOCHS: AtomicUsize = AtomicUsize::new(0);
    static IN_COLLECT: OnceLock<Sender<()>> = OnceLock::new();
    static RELEASE: OnceLock<Mutex<Receiver<()>>> = OnceLock::new();

    struct BlockingCollector;

    impl Collector for BlockingCollector {
        type Header = TestHeader;
        fn new(_heap: &'static Arena<TestHeader>) -> Self {
            BlockingCollector
        }
        fn collect(&mut self) {
            if let Some(tx) = IN_COLLECT.get() {
                let _ = tx.send(());
            }
            if let Some(rx) = RELEASE.get() {
                let _ = rx.lock().unwrap().recv();
            }
        }
        fn collect_full(&mut self) {
            FULL_EPOCHS.fetch_add(1, Ordering::Relaxed);
        }
        fn shutdown(&mut self) {}
    }

    let (entered_tx, entered_rx) = channel();
    let (release_tx, release_rx) = channel();
    IN_COLLECT.set(entered_tx).unwrap();
    RELEASE.set(Mutex::new(release_rx)).unwrap();

    let heap: &'static Arena<TestHeader> = Box::leak(Box::new(Arena::new(PAGE_SIZE).unwrap()));
    let _gc = start_collector::<BlockingCollector>(heap).unwrap();

    heap.request_collection();
    entered_rx.recv_timeout(Duration::from_secs(2)).unwrap();

    let waiter = spawn(move || collect_cycles_in(heap));
    sleep(Duration::from_millis(20));
    release_tx.send(()).unwrap();
    waiter.join().unwrap();

    assert_eq!(FULL_EPOCHS.load(Ordering::Relaxed), 1);
}

fn wait_for(predicate: impl Fn() -> bool, msg: &str) {
    let deadline = Instant::now() + Duration::from_millis(200);
    while !predicate() {
        assert!(Instant::now() < deadline, "{msg}");
        yield_now();
    }
}

#[test]
fn oom_and_trigger_notify_collector_without_busy_spin() {
    static EPOCHS: AtomicUsize = AtomicUsize::new(0);
    static FULL_EPOCHS: AtomicUsize = AtomicUsize::new(0);

    struct CountingCollector;

    impl Collector for CountingCollector {
        type Header = TestHeader;
        fn new(_heap: &'static Arena<TestHeader>) -> Self {
            CountingCollector
        }
        fn collect(&mut self) {
            EPOCHS.fetch_add(1, Ordering::Relaxed);
        }
        fn collect_full(&mut self) {
            FULL_EPOCHS.fetch_add(1, Ordering::Relaxed);
        }
        fn shutdown(&mut self) {}
    }

    let heap: &'static Arena<TestHeader> = Box::leak(Box::new(Arena::new(8 * PAGE_SIZE).unwrap()));
    let _gc = start_collector::<CountingCollector>(heap).unwrap();
    let mut cursor = heap.cursor();
    let layout = Layout::from_size_align(1024, 8).unwrap();

    // High occupancy that settles after a sweep does not busy-spin the collector.
    while heap.stats().budget_used < 7 * PAGE_SIZE {
        unsafe { cursor.alloc(layout) }.unwrap();
    }
    collect_garbage_in(heap);
    let before_epochs = EPOCHS.load(Ordering::Relaxed);
    sleep(Duration::from_millis(50));
    assert_eq!(EPOCHS.load(Ordering::Relaxed), before_epochs);

    // Crossing the trigger wakes a normal epoch.
    while heap.stats().budget_used < 8 * PAGE_SIZE {
        unsafe { cursor.alloc(layout) }.unwrap();
    }
    wait_for(
        || EPOCHS.load(Ordering::Relaxed) > before_epochs,
        "collector was not notified on trigger",
    );

    // Large and small OOM both request a full collection.
    let too_large = Layout::from_size_align(9 * PAGE_SIZE, 16).unwrap();
    assert!(unsafe { cursor.alloc(too_large) }.is_err());
    wait_for(
        || FULL_EPOCHS.load(Ordering::Relaxed) >= 1,
        "large OOM did not request full collection",
    );

    let before_full = FULL_EPOCHS.load(Ordering::Relaxed);
    while unsafe { cursor.alloc(layout) }.is_ok() {}
    wait_for(
        || FULL_EPOCHS.load(Ordering::Relaxed) > before_full,
        "small OOM did not request full collection",
    );
}
