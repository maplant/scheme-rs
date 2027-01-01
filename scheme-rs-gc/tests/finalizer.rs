// Alone in its binary: if it fails, the world stays stopped.

use std::{
    panic::catch_unwind,
    sync::{
        LazyLock,
        atomic::{AtomicBool, Ordering},
        mpsc::channel,
    },
    thread::spawn,
    time::Duration,
};

use scheme_rs_gc::{
    Arena, DefaultCollector, Header, HeapArray, HeapObject, PAGE_SIZE, Trace, collect_garbage_in,
    start_collector,
};

static HEAP: LazyLock<Arena<Header>> = LazyLock::new(|| Arena::new(4 * PAGE_SIZE).unwrap());
static REFUSED: AtomicBool = AtomicBool::new(false);

struct EntersInFinalizer;

unsafe impl Trace for EntersInFinalizer {
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {
        let r = catch_unwind(|| HEAP.mutator().enter(|_| ()));
        REFUSED.store(r.is_err(), Ordering::Relaxed);
    }
}

#[test]
fn entering_a_scope_in_a_finalizer_panics() {
    HEAP.mutator().enter(|scope| {
        HeapArray::from_iter(scope, [EntersInFinalizer]).unwrap();
    });
    // On its own thread, so that a finalizer that waits fails the test.
    let (done_tx, done) = channel();
    spawn(move || {
        let _gc = start_collector::<DefaultCollector>(&HEAP).unwrap();
        collect_garbage_in(&HEAP);
        done_tx.send(()).unwrap();
    });
    done.recv_timeout(Duration::from_secs(5))
        .expect("the finalizer waits for its own pause");
    assert!(REFUSED.load(Ordering::Relaxed));
}
