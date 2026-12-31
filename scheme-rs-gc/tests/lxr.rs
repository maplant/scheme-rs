use std::{
    alloc::Layout,
    cell::Cell,
    iter::{Repeat, repeat},
    mem::{DropGuard, replace, transmute},
    panic::{AssertUnwindSafe, catch_unwind},
    ptr::NonNull,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicUsize, Ordering},
        mpsc::channel,
    },
    thread::{scope as threads, sleep, spawn, yield_now},
    time::{Duration, Instant},
};

use parking_lot::Mutex;
use scheme_rs_gc::{
    Arena, DefaultCollector, GcScope, HEADER_SIZE, Header, HeapArray, HeapObject, HeapSlot,
    LINE_SIZE, LOS_MAX_SIZE, Mutator, PAGE_SIZE, RootTable, Roots, SlotValue, Trace,
    USABLE_LINES_PER_PAGE, VTable, collect_cycles_in, collect_garbage_in, needs_barrier,
    should_park, start_collector, stop_the_world,
};

const _: () = assert!(HEADER_SIZE == 16);

#[derive(Clone, Copy)]
struct Link(Option<HeapObject>);

unsafe impl SlotValue<'_> for Link {
    fn to_raw(self) -> *mut () {
        self.0
            .map_or(std::ptr::null_mut(), |obj| obj.as_raw().as_ptr().cast())
    }

    unsafe fn from_raw(raw: *mut ()) -> Self {
        Self(NonNull::new(raw.cast()).map(|ptr| unsafe { HeapObject::from_raw(ptr) }))
    }

    fn object_of_raw(raw: *mut ()) -> Option<HeapObject> {
        NonNull::new(raw.cast()).map(|ptr| unsafe { HeapObject::from_raw(ptr) })
    }
}

struct Node {
    next: HeapSlot<Link>,
    finalized: &'static AtomicUsize,
}

const NODE_VTABLE: &VTable = &VTable {
    needs_finalize: || true,
    visit_children: |data, visitor| unsafe {
        if let Some(next) = (*(data as *const Node)).next.get().0 {
            visitor(next);
        }
    },
    finalize: |data| unsafe {
        let node = data as *mut Node;
        (*node).finalized.fetch_add(1, Ordering::Relaxed);
        data.cast::<Node>().drop_in_place();
    },
};

const PANIC_VTABLE: &VTable = &VTable {
    needs_finalize: || false,
    visit_children: |_, _| panic!("visit_children called on dead new leaf object"),
    finalize: |_| panic!("finalize called on dead new leaf object"),
};

fn alloc_node(
    scope: &GcScope<'_>,
    layout: Layout,
    next: Option<HeapObject>,
    finalized: &'static AtomicUsize,
) -> HeapObject {
    unsafe {
        HeapObject::alloc_init(scope, layout, NODE_VTABLE, |data| {
            assert_eq!(data.addr().get() % layout.align(), 0);
            data.cast::<Node>().write(Node {
                next: HeapSlot::new(Link(next)),
                finalized,
            });
        })
        .ok()
        .unwrap()
    }
}

fn new_node(
    scope: &GcScope<'_>,
    next: Option<HeapObject>,
    finalized: &'static AtomicUsize,
) -> HeapObject {
    alloc_node(scope, Layout::new::<Node>(), next, finalized)
}

fn alloc_plain(scope: &GcScope<'_>, layout: Layout) -> HeapObject {
    unsafe {
        HeapObject::alloc_init(scope, layout, PANIC_VTABLE, |data| {
            assert_eq!(data.addr().get() % layout.align(), 0);
        })
        .ok()
        .unwrap()
    }
}

fn next(obj: HeapObject) -> &'static HeapSlot<Link> {
    unsafe { &(*(obj.data() as *const Node)).next }
}

struct TestRoots(Mutex<Vec<HeapObject>>);

unsafe impl Send for TestRoots {}
unsafe impl Sync for TestRoots {}

unsafe impl Roots for TestRoots {
    fn visit_roots(&self, visitor: &mut dyn FnMut(HeapObject)) {
        self.0.lock().iter().copied().for_each(visitor);
    }
}

fn setup_pages(pages: usize) -> (&'static Arena<Header>, &'static TestRoots) {
    let heap = Box::leak(Box::new(Arena::<Header>::new(pages * PAGE_SIZE).unwrap()));
    let roots = Box::leak(Box::new(TestRoots(Mutex::new(Vec::new()))));
    heap.register_roots(roots);
    (heap, roots)
}

fn setup() -> (&'static Arena<Header>, &'static TestRoots) {
    setup_pages(4)
}

fn counter() -> &'static AtomicUsize {
    Box::leak(Box::new(AtomicUsize::new(0)))
}

struct Counted(&'static AtomicUsize);

unsafe impl Trace for Counted {
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {
        self.0.fetch_add(1, Ordering::Relaxed);
    }
}

struct Waits(Vec<HeapObject>);

unsafe impl Trace for Waits {
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        self.0.iter().copied().for_each(visitor);
    }

    unsafe fn finalize(&mut self) {}
}

struct Tagged {
    next: HeapSlot<Link>,
    extra: HeapSlot<Link>,
    tag: usize,
}

static TAGGED_ORDER: Mutex<Vec<usize>> = Mutex::new(Vec::new());

const TAGGED_VTABLE: &VTable = &VTable {
    needs_finalize: || true,
    visit_children: |data, visitor| unsafe {
        let tagged = &*(data as *const Tagged);
        if let Some(next) = tagged.next.get().0 {
            visitor(next);
        }
        if let Some(extra) = tagged.extra.get().0 {
            visitor(extra);
        }
    },
    finalize: |data| unsafe {
        let tagged = &mut *(data as *mut Tagged);
        TAGGED_ORDER.lock().push(tagged.tag);
    },
};

fn new_tagged(scope: &GcScope<'_>, tag: usize, child: Option<HeapObject>) -> HeapObject {
    unsafe {
        HeapObject::alloc_init(scope, Layout::new::<Tagged>(), TAGGED_VTABLE, |data| {
            data.cast::<Tagged>().write(Tagged {
                next: HeapSlot::new(Link(child)),
                extra: HeapSlot::new(Link(None)),
                tag,
            });
        })
        .ok()
        .unwrap()
    }
}

fn tagged_extra(obj: HeapObject) -> &'static HeapSlot<Link> {
    unsafe { &(*(obj.data() as *const Tagged)).extra }
}

#[test]
fn deferred_rc_reclaims_young_chains_and_overwritten_edges() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let mut m = heap.mutator();

    let dead = counter();
    m.enter(|scope| {
        new_node(scope, None, dead);
    });
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 1);

    let (kept, dropped) = (counter(), counter());
    let a = m.enter(|scope| {
        let c = new_node(scope, None, dropped);
        let b = new_node(scope, Some(c), dropped);
        let a = new_node(scope, Some(b), kept);
        roots.0.lock().push(a);
        a
    });
    collect_garbage_in(heap);
    collect_garbage_in(heap);
    assert_eq!(dropped.load(Ordering::Relaxed), 0);

    m.enter(|scope| next(a).set(scope, a, Link(None)));
    collect_garbage_in(heap);
    assert_eq!(dropped.load(Ordering::Relaxed), 2);
    assert_eq!(kept.load(Ordering::Relaxed), 0);

    roots.0.lock().clear();
    collect_garbage_in(heap);
    assert_eq!(kept.load(Ordering::Relaxed), 1);
}

#[test]
fn write_barrier_tracks_old_edges_and_skips_immediates() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let mut m = heap.mutator();
    let dead = counter();
    let a = m.enter(|scope| {
        let a = new_node(scope, None, dead);
        roots.0.lock().push(a);
        a
    });
    collect_garbage_in(heap);

    m.enter(|scope| {
        let slot = next(a);
        let unlogged = || unsafe { needs_barrier(a, NonNull::from(slot).cast()) };
        slot.set(scope, a, Link(None));
        assert!(unlogged());

        let b = new_node(scope, None, dead);
        // Two writes in one epoch: only the first logs, the pause reads the last.
        slot.set(scope, a, Link(Some(b)));
        assert!(!unlogged());
        slot.set(scope, a, Link(Some(b)));
    });
    collect_garbage_in(heap);
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 0);
}

#[test]
fn mutator_lifecycle_preserves_logs_and_heap_isolation() {
    let (heap, roots) = setup();
    let (other, _) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let (kept, dropped, young, isolated) = (counter(), counter(), counter(), counter());

    let a = heap.mutator().enter(|scope| {
        let b = new_node(scope, None, dropped);
        let a = new_node(scope, Some(b), kept);
        roots.0.lock().push(a);
        a
    });
    collect_garbage_in(heap);

    // Dropped mutator leaves its young objects and log to the next pause.
    heap.mutator().enter(|scope| {
        new_node(scope, None, young);
        let c = new_node(scope, None, kept);
        next(a).set(scope, a, Link(Some(c)));
    });
    collect_garbage_in(heap);
    collect_garbage_in(heap);
    assert_eq!(young.load(Ordering::Relaxed), 1);
    assert_eq!(dropped.load(Ordering::Relaxed), 1);
    assert_eq!(kept.load(Ordering::Relaxed), 0);

    // A moved mutator keeps its log.
    let mut m = heap.mutator();
    let (moved_kept, moved_dead) = (counter(), counter());
    let root = m.enter(|scope| {
        new_node(scope, None, moved_dead);
        let child = new_node(scope, None, moved_kept);
        let root = new_node(scope, Some(child), moved_kept);
        roots.0.lock().push(root);
        root
    });
    let mut m = spawn(move || {
        m.enter(|scope| {
            let new_child = new_node(scope, None, moved_kept);
            next(root).set(scope, root, Link(Some(new_child)));
        });
        m
    })
    .join()
    .unwrap();
    collect_garbage_in(heap);
    assert_eq!(moved_dead.load(Ordering::Relaxed), 1);
    m.enter(|scope| next(root).set(scope, root, Link(None)));
    collect_garbage_in(heap);
    assert_eq!(moved_kept.load(Ordering::Relaxed), 2);

    // A pause leaves mutators of other heaps alone.
    let mut live = other.mutator();
    live.enter(|scope| new_node(scope, None, isolated));
    other
        .mutator()
        .enter(|scope| new_node(scope, None, isolated));
    collect_garbage_in(heap);
    assert_eq!(isolated.load(Ordering::Relaxed), 0);

    let _other_gc = start_collector::<DefaultCollector>(other).unwrap();
    collect_garbage_in(other);
    assert_eq!(isolated.load(Ordering::Relaxed), 2);
}

#[test]
fn root_table_keeps_values_alive_until_all_clones_drop() {
    let (heap, _) = setup();
    let roots: &'static RootTable<Link> = Box::leak(Box::new(RootTable::new()));
    heap.register_roots(roots);
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let mut m = heap.mutator();
    let dead = counter();

    let root = m.enter(|scope| roots.root(scope, Link(Some(new_node(scope, None, dead)))));
    let clone = root.clone();
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 0);
    assert!(m.enter(|scope| root.read(scope).0.is_some()));

    drop(root);
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 0);

    drop(clone);
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 1);
}

/// Reports 1 item, then 64.
struct Grows {
    items: Repeat<usize>,
    asked: Cell<bool>,
}

impl Iterator for Grows {
    type Item = usize;

    fn next(&mut self) -> Option<usize> {
        self.items.next()
    }
}

impl ExactSizeIterator for Grows {
    fn len(&self) -> usize {
        if self.asked.replace(true) { 64 } else { 1 }
    }
}

#[test]
fn heap_array_lifecycle_and_panic_cleanup() {
    let (heap, _) = setup();
    let dead = counter();
    let mut m = heap.mutator();

    m.enter(|scope| {
        assert_eq!(HeapArray::<usize>::from_iter(scope, []).unwrap().len(), 0);
        let items = Grows {
            items: repeat(1),
            asked: Cell::new(false),
        };
        assert_eq!(HeapArray::from_iter(scope, items).unwrap().len(), 1);

        let panicked = catch_unwind(AssertUnwindSafe(|| {
            let items = (0..3).map(|i| {
                assert!(i < 2);
                Counted(dead)
            });
            HeapArray::from_iter(scope, items).unwrap();
        }));
        assert!(panicked.is_err());
    });

    // On its own thread so a deadlocked collector fails the test.
    let (done_tx, done) = channel();
    spawn(move || {
        let _gc = start_collector::<DefaultCollector>(heap).unwrap();
        collect_garbage_in(heap);

        let array_dead = counter();
        heap.mutator().enter(|scope| {
            let arr = HeapArray::from_iter(scope, (0..5).map(|_| Counted(array_dead))).unwrap();
            unsafe {
                scope.outside(&arr, |_| {
                    for _ in 0..3 {
                        collect_garbage_in(heap);
                    }
                });
            }
            assert_eq!(array_dead.load(Ordering::Relaxed), 0);
            unsafe {
                scope.outside(&(), |_| {
                    for _ in 0..3 {
                        collect_garbage_in(heap);
                    }
                });
            }
            assert_eq!(array_dead.load(Ordering::Relaxed), 5);
        });
        done_tx.send(()).unwrap();
    });
    done.recv_timeout(Duration::from_secs(5))
        .expect("the collector stopped");
    assert_eq!(dead.load(Ordering::Relaxed), 2);
}

#[test]
fn outside_with_roots_and_park_keep_nested_roots() {
    let (heap, _) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();

    let (kept, dead) = (counter(), counter());
    heap.mutator().enter(|scope| {
        let child = new_node(scope, None, kept);
        let roots = Waits(vec![new_node(scope, Some(child), kept)]);
        new_node(scope, None, dead);
        unsafe {
            scope.outside(&roots, |_| {
                collect_garbage_in(heap);
                collect_garbage_in(heap);
            });
        }
        assert_eq!(kept.load(Ordering::Relaxed), 0);
        assert_eq!(dead.load(Ordering::Relaxed), 1);
        unsafe { scope.outside(&(), |_| collect_garbage_in(heap)) };
        assert_eq!(kept.load(Ordering::Relaxed), 2);
    });

    let (outer, inner) = (counter(), counter());
    let freed = || [outer, inner].map(|n| n.load(Ordering::Relaxed));
    heap.mutator().enter(|scope| {
        let roots = Waits(vec![new_node(scope, None, outer)]);
        unsafe {
            scope.outside(&roots, |m| {
                m.enter(|scope| {
                    let roots = Waits(vec![new_node(scope, None, inner)]);
                    scope.outside(&roots, |_| collect_garbage_in(heap));
                });
                assert_eq!(freed(), [0, 0]);
                collect_garbage_in(heap);
                assert_eq!(freed(), [0, 1]);
            });
        }
    });
    collect_garbage_in(heap);
    assert_eq!(freed(), [1, 1]);

    let (outer, inner) = (counter(), counter());
    let freed = || [outer, inner].map(|n| n.load(Ordering::Relaxed));
    heap.mutator().enter(|scope| {
        let roots = Waits(vec![new_node(scope, None, outer)]);
        unsafe {
            scope.with_roots(&roots, || {
                let roots = Waits(vec![new_node(scope, None, inner)]);
                scope.outside(&roots, |_| collect_garbage_in(heap));
                assert_eq!(freed(), [0, 0]);
                scope.outside(&(), |_| collect_garbage_in(heap));
                assert_eq!(freed(), [0, 1]);
            });
            scope.outside(&(), |_| collect_garbage_in(heap));
        }
        assert_eq!(freed(), [1, 1]);
    });

    let (kept, dead) = (counter(), counter());
    let collector = heap.mutator().enter(|scope| {
        let roots = Waits(vec![new_node(scope, None, kept)]);
        new_node(scope, None, dead);
        let collector = spawn(|| collect_garbage_in(heap));
        while dead.load(Ordering::Relaxed) == 0 {
            unsafe { scope.park(&roots) };
        }
        assert_eq!(kept.load(Ordering::Relaxed), 0);
        collector
    });
    collector.join().unwrap();
}

#[test]
fn panics_in_outside_and_with_roots_remove_roots() {
    let (heap, _) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();

    for use_with_roots in [false, true] {
        let dead = counter();
        heap.mutator().enter(|scope| {
            let roots = Waits(vec![new_node(scope, None, dead)]);
            let panicked = catch_unwind(AssertUnwindSafe(|| unsafe {
                if use_with_roots {
                    scope.with_roots(&roots, || {
                        scope.outside(&(), |_| collect_garbage_in(heap));
                        panic!("expected by the test");
                    })
                } else {
                    scope.outside(&roots, |_| {
                        collect_garbage_in(heap);
                        panic!("expected by the test");
                    })
                }
            }));
            assert!(panicked.is_err());
            assert_eq!(dead.load(Ordering::Relaxed), 0);
        });
        collect_garbage_in(heap);
        assert_eq!(dead.load(Ordering::Relaxed), 1);
    }

    let dead = counter();
    let mut stopped = None;
    let panicked = catch_unwind(AssertUnwindSafe(|| {
        heap.mutator().enter(|scope| {
            let roots = Waits(vec![new_node(scope, None, dead)]);
            unsafe { scope.outside(&roots, |_| stopped = Some(stop_the_world())) }
        })
    }));
    assert!(panicked.is_err());
    drop(stopped);
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 1);
}

#[test]
fn a_call_keeps_its_roots_when_its_mutator_is_replaced() {
    let (heap, _) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let replacements: [fn(&mut Mutator, Mutator) -> Option<Mutator>; 2] = [
        |m, other| {
            *m = other;
            None
        },
        |m, other| Some(replace(m, other)),
    ];
    for put in replacements {
        let dead = counter();
        heap.mutator().enter(|scope| {
            let roots = Waits(vec![new_node(scope, None, dead)]);
            let first = unsafe {
                scope.outside(&roots, |m| {
                    let first = put(m, heap.mutator());
                    collect_garbage_in(heap);
                    collect_garbage_in(heap);
                    first
                })
            };
            assert_eq!(dead.load(Ordering::Relaxed), 0);
            drop(first);
        });
        collect_garbage_in(heap);
        assert_eq!(dead.load(Ordering::Relaxed), 1);
    }
}

#[test]
fn threads_do_not_fill_the_heap_while_a_pause_waits_for_a_long_scope() {
    let heap: &'static Arena<Header> = Box::leak(Box::new(Arena::new(4 << 20).unwrap()));
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let done = AtomicBool::new(false);
    let allocate = || {
        let mut m = heap.mutator();
        let dead = counter();
        while !done.load(Ordering::Relaxed) {
            m.enter(|scope| (0..500).for_each(|_| _ = new_node(scope, None, dead)));
        }
    };
    let full = threads(|s| {
        let allocating = heap.mutator().enter(|_| {
            heap.request_collection();
            while !should_park() {
                yield_now();
            }
            let allocating = [(); 4].map(|()| s.spawn(allocate));
            sleep(Duration::from_millis(150));
            done.store(true, Ordering::Relaxed);
            allocating
        });
        allocating.map(|t| t.join().is_err())
    });
    assert_eq!(full, [false; 4], "threads found the heap full");
}

#[test]
fn dead_new_leaf_never_read_and_step4_deaths_finalized_once() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let mut m = heap.mutator();

    m.enter(|scope| {
        alloc_plain(scope, Layout::new::<u64>());
    });
    collect_garbage_in(heap);

    let (parent_dead, small_dead, large_dead) = (counter(), counter(), counter());
    let large_layout = Layout::from_size_align(LOS_MAX_SIZE + 64, 16).unwrap();
    let (parent1, parent2) = m.enter(|scope| {
        let p1 = new_node(scope, None, parent_dead);
        let p2 = new_node(scope, None, parent_dead);
        roots.0.lock().extend([p1, p2]);
        (p1, p2)
    });
    collect_garbage_in(heap);
    let before = heap.stats().budget_used;
    m.enter(|scope| {
        let small = new_node(scope, None, small_dead);
        let large = alloc_node(scope, large_layout, None, large_dead);
        next(parent1).set(scope, parent1, Link(Some(small)));
        next(parent2).set(scope, parent2, Link(Some(large)));
    });
    assert_eq!(heap.stats().large_objects, 1);
    roots.0.lock().clear();
    collect_garbage_in(heap);
    assert_eq!(parent_dead.load(Ordering::Relaxed), 2);
    assert_eq!(small_dead.load(Ordering::Relaxed), 1);
    assert_eq!(large_dead.load(Ordering::Relaxed), 1);
    assert_eq!(heap.stats().large_objects, 0);
    assert_eq!(heap.stats().budget_used, before);
}

#[test]
fn a_multi_line_object_keeps_and_returns_all_of_its_lines() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let mut m = heap.mutator();
    let (wide_dead, neighbor_dead) = (counter(), counter());
    let total_free = heap.stats().free_pages;

    let (wide, neighbor) = m.enter(|scope| {
        let wide = alloc_node(
            scope,
            Layout::from_size_align(600, 16).unwrap(),
            None,
            wide_dead,
        );
        // Allocated right after `wide`, so it shares `wide`'s last line (line 2).
        let neighbor = new_node(scope, None, neighbor_dead);
        roots.0.lock().extend([wide, neighbor]);
        (wide, neighbor)
    });
    drop(m);
    collect_garbage_in(heap);
    assert_eq!(heap.stats().free_pages, total_free - 1);
    assert_eq!(heap.stats().recycled_pages, 1);

    let header_addr = |obj: HeapObject| unsafe { obj.data().addr() - HEADER_SIZE };
    let block_base = header_addr(wide);
    let line_layout = Layout::from_size_align(LINE_SIZE - HEADER_SIZE, 16).unwrap();
    let probe = heap
        .mutator()
        .enter(|scope| alloc_plain(scope, line_layout));
    assert_eq!(header_addr(probe), block_base + 3 * LINE_SIZE);

    roots.0.lock().retain(|&o| o != wide);
    collect_garbage_in(heap);
    assert_eq!(wide_dead.load(Ordering::Relaxed), 1);
    assert_eq!(neighbor_dead.load(Ordering::Relaxed), 0);
    assert_eq!(heap.stats().recycled_pages, 1);

    let (reused0, reused1) = heap.mutator().enter(|scope| {
        (
            alloc_plain(scope, line_layout),
            alloc_plain(scope, line_layout),
        )
    });
    assert_eq!(header_addr(reused0), block_base);
    assert_eq!(header_addr(reused1), block_base + LINE_SIZE);

    roots.0.lock().retain(|&o| o != neighbor);
    collect_garbage_in(heap);
    assert_eq!(neighbor_dead.load(Ordering::Relaxed), 1);
    assert_eq!(heap.stats().free_pages, total_free);
    assert_eq!(heap.stats().recycled_pages, 0);
}

#[test]
fn a_freed_line_is_reused_after_one_pause_without_logging_new_writes() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let total_free = heap.stats().free_pages;
    let dead = counter();
    let payload = Layout::from_size_align(LINE_SIZE - HEADER_SIZE, 16).unwrap();
    const LINE_VTABLE: &VTable = &VTable {
        needs_finalize: || true,
        visit_children: |data, visitor| unsafe {
            if let Some(next) = (*data.cast::<Node>()).next.get().0 {
                visitor(next);
            }
        },
        finalize: |data| unsafe {
            (*data.cast::<Node>())
                .finalized
                .fetch_add(1, Ordering::Relaxed);
        },
    };
    let alloc_line = |scope: &GcScope<'_>| unsafe {
        HeapObject::alloc_init(scope, payload, LINE_VTABLE, |data| {
            data.cast::<Node>().write(Node {
                next: HeapSlot::new(Link(None)),
                finalized: dead,
            });
        })
        .ok()
        .unwrap()
    };

    let mut m = heap.mutator();
    let objs = m.enter(|scope| {
        let objs: Vec<_> = (0..USABLE_LINES_PER_PAGE)
            .map(|_| alloc_line(scope))
            .collect();
        roots.0.lock().extend_from_slice(&objs);
        objs
    });
    drop(m);
    collect_garbage_in(heap);
    assert_eq!(heap.stats().free_pages, total_free - 1);

    let freed = objs[0];
    roots.0.lock().remove(0);
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 1);
    assert_eq!(heap.stats().recycled_pages, 1);

    let reused = heap.mutator().enter(|scope| {
        let reused = alloc_line(scope);
        unsafe {
            assert_eq!(reused, freed);
            let slot = next(reused);
            assert!(!needs_barrier(reused, NonNull::from(slot).cast()));
            slot.set(scope, reused, Link(Some(objs[1])));
            assert!(!needs_barrier(reused, NonNull::from(slot).cast()));
        }
        reused
    });
    roots.0.lock().push(reused);
    collect_garbage_in(heap);
    unsafe {
        assert!(needs_barrier(reused, NonNull::from(next(reused)).cast()));
    }
}

#[test]
fn over_aligned_small_objects_are_aligned_and_reclaimed() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let total_free = heap.stats().free_pages;
    let dead = counter();

    for (align, flush_data_size) in [(32, 224), (64, 192)] {
        let mut m = heap.mutator();
        let (obj, obj_base, dead_at_256_hdr, pin) = m.enter(|scope| {
            let layout = Layout::from_size_align(flush_data_size, align).unwrap();
            let obj = alloc_node(scope, layout, None, dead);
            assert!(unsafe { !needs_barrier(obj, NonNull::from(next(obj)).cast()) });

            let pad = align - HEADER_SIZE;
            let obj_base = unsafe { obj.data() }.addr() - HEADER_SIZE - pad;
            let dead_at_256 = new_node(scope, None, dead);
            let dead_at_256_hdr = NonNull::new(
                unsafe { dead_at_256.data().byte_sub(HEADER_SIZE) }
                    .cast::<u8>()
                    .cast_mut(),
            )
            .unwrap();
            assert_eq!(dead_at_256_hdr.addr().get() - obj_base, LINE_SIZE);

            let pin = new_node(scope, None, dead);
            assert!(unsafe { pin.data() }.addr() - HEADER_SIZE - obj_base < 2 * LINE_SIZE);

            roots.0.lock().extend([obj, pin]);
            (obj, obj_base, dead_at_256_hdr, pin)
        });
        drop(m);

        collect_garbage_in(heap);
        assert!(unsafe { needs_barrier(obj, NonNull::from(next(obj)).cast()) });
        assert!(unsafe { needs_barrier(pin, NonNull::from(next(pin)).cast()) });
        assert_eq!(dead.load(Ordering::Relaxed), 1);
        assert!(unsafe { !needs_barrier(obj, dead_at_256_hdr) });

        roots.0.lock().retain(|&o| o != pin);
        collect_garbage_in(heap);
        assert_eq!(dead.load(Ordering::Relaxed), 2);
        assert_eq!(heap.stats().recycled_pages, 1);

        let (reused, wide) = heap.mutator().enter(|scope| {
            let reused = new_node(scope, None, dead);
            assert_eq!(
                unsafe { reused.data() }.addr() - HEADER_SIZE - obj_base,
                LINE_SIZE
            );
            assert!(unsafe { !needs_barrier(reused, NonNull::from(next(reused)).cast()) });
            let wide = alloc_node(scope, Layout::from_size_align(320, 64).unwrap(), None, dead);
            assert!(unsafe { !needs_barrier(wide, NonNull::from(next(wide)).cast()) });
            roots.0.lock().extend([reused, wide]);
            (reused, wide)
        });
        collect_garbage_in(heap);
        assert!(unsafe { needs_barrier(wide, NonNull::from(next(wide)).cast()) });
        let _ = (reused, wide);

        roots.0.lock().clear();
        dead.store(0, Ordering::Relaxed);
        collect_garbage_in(heap);
        assert_eq!(dead.load(Ordering::Relaxed), 3);
        dead.store(0, Ordering::Relaxed);
        assert_eq!(heap.stats().free_pages, total_free);
        assert_eq!(heap.stats().recycled_pages, 0);
    }
}

#[test]
fn over_aligned_large_objects_are_aligned_and_reclaimed() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let dead = counter();
    let before = heap.stats().budget_used;
    const PAGE: usize = 4096;
    let sizes = [
        (LOS_MAX_SIZE + 64, None),
        (LOS_MAX_SIZE + PAGE - HEADER_SIZE, Some(4 * PAGE)),
    ];

    for (large_size, expected_bytes_each) in sizes {
        for align in [32, 64] {
            let (live, _child) = heap.mutator().enter(|scope| {
                let layout = Layout::from_size_align(large_size, align).unwrap();
                let child = new_node(scope, None, dead);
                let live = alloc_node(scope, layout, Some(child), dead);
                assert!(unsafe { !needs_barrier(live, NonNull::from(next(live)).cast()) });
                roots.0.lock().push(live);

                alloc_plain(scope, layout);
                alloc_node(scope, layout, None, dead);
                // Panicked init keeps INVALID_VTABLE; finalizer must not run.
                let panicked = catch_unwind(AssertUnwindSafe(|| unsafe {
                    let _ = HeapObject::alloc_init(scope, layout, NODE_VTABLE, |_| {
                        panic!("init failed");
                    });
                }));
                assert!(panicked.is_err());

                assert_eq!(heap.stats().large_objects, 4);
                if let Some(bytes_each) = expected_bytes_each {
                    assert_eq!(heap.stats().large_bytes, 4 * bytes_each);
                }
                (live, child)
            });

            collect_garbage_in(heap);
            assert_eq!(dead.load(Ordering::Relaxed), 1);
            assert_eq!(heap.stats().large_objects, 1);
            if let Some(bytes_each) = expected_bytes_each {
                assert_eq!(heap.stats().large_bytes, bytes_each);
            }
            assert!(unsafe { needs_barrier(live, NonNull::from(next(live)).cast()) });

            roots.0.lock().clear();
            collect_garbage_in(heap);
            assert_eq!(dead.load(Ordering::Relaxed), 3);
            assert_eq!(heap.stats().large_objects, 0);
            assert_eq!(heap.stats().large_bytes, 0);
            assert_eq!(heap.stats().budget_used, before);
            dead.store(0, Ordering::Relaxed);
        }
    }
}

#[test]
fn recycled_pages_trigger_collection() {
    let (heap, roots) = setup_pages(8);
    let pinned_dead = counter();
    for _ in 0..6 {
        let mut m = heap.mutator();
        m.enter(|scope| {
            roots.0.lock().push(new_node(scope, None, pinned_dead));
        });
    }
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    collect_garbage_in(heap);
    assert_eq!(heap.stats().recycled_pages, 6);
    assert_eq!(heap.stats().free_pages, 2);

    let dead = counter();
    for _ in 0..3 {
        heap.mutator().enter(|scope| {
            new_node(scope, None, dead);
        });
    }
    assert_eq!(heap.stats().free_pages, 2);

    let deadline = Instant::now() + Duration::from_millis(200);
    while dead.load(Ordering::Relaxed) == 0 {
        assert!(
            Instant::now() < deadline,
            "collector did not run from recycled allocations"
        );
        yield_now();
    }

    roots.0.lock().clear();
    collect_garbage_in(heap);
}

#[test]
fn cycle_collection_reclaims_cycles_and_unsticks_saturated_counts() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let total_free = heap.stats().free_pages;

    // 2-node and 3-node dead cycles leak under plain RC, then die under backup trace.
    let dead = counter();
    let (a, b) = heap.mutator().enter(|scope| {
        let a = new_node(scope, None, dead);
        let b = new_node(scope, Some(a), dead);
        next(a).set(scope, a, Link(Some(b)));

        let x = new_node(scope, None, dead);
        let y = new_node(scope, Some(x), dead);
        let z = new_node(scope, Some(y), dead);
        next(x).set(scope, x, Link(Some(z)));

        roots.0.lock().extend([a, x]);
        (a, b)
    });
    let _ = (a, b);
    collect_garbage_in(heap);
    roots.0.lock().clear();
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 0);
    collect_cycles_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 5);
    assert_eq!(heap.stats().free_pages, total_free);

    // Live cycle survives trace with rebuilt counts and later dies by plain RC.
    let dead = counter();
    let (a, b) = heap.mutator().enter(|scope| {
        let a = new_node(scope, None, dead);
        let b = new_node(scope, Some(a), dead);
        next(a).set(scope, a, Link(Some(b)));
        roots.0.lock().push(a);
        (a, b)
    });
    collect_garbage_in(heap);
    collect_cycles_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 0);
    heap.mutator()
        .enter(|scope| next(b).set(scope, b, Link(None)));
    let _ = a;
    roots.0.lock().clear();
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 2);

    // Count saturated at 7 sticks under plain RC, then backup trace repairs it.
    let dead = counter();
    let obj = heap.mutator().enter(|scope| new_node(scope, None, dead));
    roots.0.lock().extend([obj; 8]);
    collect_garbage_in(heap);
    roots.0.lock().truncate(1);
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 0);
    collect_cycles_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 0);
    roots.0.lock().clear();
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 1);

    // New object stored into dead old cycle right before trace is finalized once.
    let (dead_old, dead_new) = (counter(), counter());
    let a = heap.mutator().enter(|scope| {
        let a = new_node(scope, None, dead_old);
        let b = new_node(scope, Some(a), dead_old);
        next(a).set(scope, a, Link(Some(b)));
        roots.0.lock().push(a);
        a
    });
    collect_garbage_in(heap);
    roots.0.lock().clear();
    heap.mutator().enter(|scope| {
        let fresh = new_node(scope, None, dead_new);
        next(a).set(scope, a, Link(Some(fresh)));
    });
    collect_cycles_in(heap);
    assert_eq!(dead_old.load(Ordering::Relaxed), 2);
    assert_eq!(dead_new.load(Ordering::Relaxed), 1);
    assert_eq!(heap.stats().free_pages, total_free);
    assert_eq!(heap.stats().recycled_pages, 0);
}

#[test]
fn multi_line_and_large_cycles_reclaim_across_trace() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let total_free = heap.stats().free_pages;
    let before = heap.stats().budget_used;
    let dead = counter();

    let live = heap.mutator().enter(|scope| {
        let live = alloc_node(scope, Layout::from_size_align(600, 64).unwrap(), None, dead);
        let a = alloc_node(scope, Layout::from_size_align(600, 32).unwrap(), None, dead);
        let b = alloc_node(
            scope,
            Layout::from_size_align(600, 64).unwrap(),
            Some(a),
            dead,
        );
        next(a).set(scope, a, Link(Some(b)));
        roots.0.lock().extend([live, a]);
        live
    });
    collect_garbage_in(heap);
    roots.0.lock().retain(|&o| o == live);
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 0);
    collect_cycles_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 2);
    roots.0.lock().clear();
    collect_garbage_in(heap);
    assert_eq!(dead.load(Ordering::Relaxed), 3);
    assert_eq!(heap.stats().free_pages, total_free);
    assert_eq!(heap.stats().recycled_pages, 0);

    for align in [16, 32, 64] {
        dead.store(0, Ordering::Relaxed);
        let layout = Layout::from_size_align(LOS_MAX_SIZE + 128, align).unwrap();
        let live = heap.mutator().enter(|scope| {
            let live = alloc_node(scope, layout, None, dead);
            let a = alloc_node(scope, layout, None, dead);
            let b = alloc_node(scope, layout, Some(a), dead);
            next(a).set(scope, a, Link(Some(b)));
            roots.0.lock().extend([live, a]);
            live
        });
        collect_garbage_in(heap);
        roots.0.lock().retain(|&o| o == live);
        collect_garbage_in(heap);
        assert_eq!(dead.load(Ordering::Relaxed), 0);
        assert_eq!(heap.stats().large_objects, 3);
        collect_cycles_in(heap);
        assert_eq!(dead.load(Ordering::Relaxed), 2);
        assert_eq!(heap.stats().large_objects, 1);
        roots.0.lock().clear();
        collect_garbage_in(heap);
        assert_eq!(dead.load(Ordering::Relaxed), 3);
        assert_eq!(heap.stats().large_objects, 0);
        assert_eq!(heap.stats().budget_used, before);
    }
}

#[test]
fn dead_cycle_in_mutator_owned_block_is_freed_and_reclaimed_on_retire() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let total_free = heap.stats().free_pages;
    let dead = counter();

    let (a, _b) = heap.mutator().enter(|scope| {
        let a = new_node(scope, None, dead);
        let b = new_node(scope, Some(a), dead);
        next(a).set(scope, a, Link(Some(b)));
        roots.0.lock().push(a);
        (a, b)
    });
    let _ = a;
    collect_garbage_in(heap);
    assert_eq!(heap.stats().recycled_pages, 1);

    let mut holder = heap.mutator();
    holder.enter(|scope| {
        new_node(scope, None, dead);
        roots.0.lock().clear();
    });
    collect_cycles_in(heap);
    assert!(dead.load(Ordering::Relaxed) >= 2);

    drop(holder);
    collect_garbage_in(heap);
    assert_eq!(heap.stats().free_pages, total_free);
    assert_eq!(heap.stats().recycled_pages, 0);
}

#[test]
fn automatic_backup_trace_reclaims_cycles_before_oom() {
    let (heap, roots) = setup_pages(16);
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let dead = counter();

    let mut m = heap.mutator();
    let layout = Layout::from_size_align(2048, 16).unwrap();
    for _ in 0..400 {
        loop {
            let made = m.enter(|scope| {
                let try_node = || unsafe {
                    HeapObject::alloc_init(scope, layout, NODE_VTABLE, |data| {
                        data.cast::<Node>().write(Node {
                            next: HeapSlot::new(Link(None)),
                            finalized: dead,
                        });
                    })
                    .ok()
                };
                let a = try_node()?;
                let b = try_node()?;
                next(a).set(scope, a, Link(Some(b)));
                next(b).set(scope, b, Link(Some(a)));
                roots.0.lock().push(a);
                Some(())
            });
            if made.is_some() {
                break;
            }
            sleep(Duration::from_millis(1));
        }
        if roots.0.lock().len() > 2 {
            roots.0.lock().remove(0);
        }
        yield_now();
    }
    drop(m);
    assert!(dead.load(Ordering::Relaxed) > 0);
    roots.0.lock().clear();
    collect_cycles_in(heap);
}

#[test]
fn parent_finalizes_before_child_in_dead_new_and_backup_trace() {
    // 8 pages so acquiring one page per mutator cannot wake the collector mid-setup.
    let (heap, roots) = setup_pages(8);
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let pos = |order: &[usize], t: usize| order.iter().position(|&x| x == t).unwrap();

    // Single mutator dead-new ordering.
    TAGGED_ORDER.lock().clear();
    heap.mutator().enter(|scope| {
        let child = new_tagged(scope, 10, None);
        new_tagged(scope, 20, Some(child));
    });
    collect_garbage_in(heap);
    assert_eq!(*TAGGED_ORDER.lock(), vec![20, 10]);

    // Cross-mutator dead-new ordering in both registration directions.
    TAGGED_ORDER.lock().clear();
    let mut m1 = heap.mutator();
    let mut m2 = heap.mutator();
    let child1 = m1.enter(|scope| new_tagged(scope, 10, None));
    m2.enter(|scope| {
        new_tagged(scope, 20, Some(child1));
    });
    let child2 = m2.enter(|scope| new_tagged(scope, 30, None));
    m1.enter(|scope| {
        new_tagged(scope, 40, Some(child2));
    });
    collect_garbage_in(heap);
    let order = TAGGED_ORDER.lock().clone();
    assert_eq!(order.len(), 4, "unexpected finalization order: {order:?}");
    assert!(
        pos(&order, 20) < pos(&order, 10) && pos(&order, 40) < pos(&order, 30),
        "dead-new parent finalized after child: {order:?}"
    );

    // Dead cycle A(1) <-> B(2) with A(1) -> acyclic dead child C(3) allocated first.
    TAGGED_ORDER.lock().clear();
    heap.mutator().enter(|scope| {
        let c = new_tagged(scope, 3, None);
        let a = new_tagged(scope, 1, Some(c));
        let b = new_tagged(scope, 2, Some(a));
        tagged_extra(a).set(scope, a, Link(Some(b)));
        roots.0.lock().push(a);
    });
    collect_garbage_in(heap);
    roots.0.lock().clear();
    collect_cycles_in(heap);
    let order = TAGGED_ORDER.lock().clone();
    assert_eq!(order.len(), 3, "unexpected finalization order: {order:?}");
    assert!(
        pos(&order, 1) < pos(&order, 3),
        "parent A finalized after child C: {order:?}"
    );
}

#[test]
fn concurrent_writes_to_shared_old_slot_preserve_liveness_and_reclaim() {
    const WRITERS: usize = 4;
    const ITERS: usize = 4_000;

    let (heap, roots) = setup_pages(64);
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let (shared_finalized, short_finalized) = (counter(), counter());

    let shared = heap.mutator().enter(|scope| {
        let obj = new_node(scope, None, shared_finalized);
        roots.0.lock().push(obj);
        obj
    });
    collect_garbage_in(heap);
    assert!(unsafe { needs_barrier(shared, NonNull::from(next(shared)).cast()) });

    let done = Arc::new(AtomicBool::new(false));
    let mut expected_short = 0usize;
    threads(|s| {
        let done_c = Arc::clone(&done);
        let collector = s.spawn(move || {
            let mut n = 0usize;
            while !done_c.load(Ordering::Relaxed) {
                if n.is_multiple_of(4) {
                    collect_cycles_in(heap);
                } else {
                    collect_garbage_in(heap);
                }
                n += 1;
            }
        });
        let stop_collector = DropGuard::new((), |()| done.store(true, Ordering::Relaxed));

        let handles: Vec<_> = (0..WRITERS)
            .map(|t| {
                s.spawn(move || {
                    let mut m = heap.mutator();
                    m.enter(|scope| {
                        let slot = next(shared);
                        for i in 0..ITERS {
                            let candidate = new_node(scope, None, short_finalized);
                            match (t + i) % 4 {
                                0 => slot.set(scope, shared, Link(Some(candidate))),
                                1 => _ = slot.replace(scope, shared, Link(Some(candidate))),
                                2 => {
                                    let cur = slot.get();
                                    _ = slot.compare_exchange(
                                        scope,
                                        shared,
                                        cur,
                                        Link(Some(candidate)),
                                    );
                                }
                                _ => slot.set(scope, shared, Link(None)),
                            }
                            if i % 64 == 0 {
                                unsafe { scope.park(&()) };
                            }
                        }
                    });
                    ITERS
                })
            })
            .collect();
        for h in handles {
            expected_short += h.join().unwrap();
        }
        drop(stop_collector);
        collector.join().unwrap();
    });

    heap.mutator()
        .enter(|scope| next(shared).set(scope, shared, Link(None)));
    roots.0.lock().clear();
    collect_cycles_in(heap);
    collect_garbage_in(heap);
    assert_eq!(shared_finalized.load(Ordering::Relaxed), 1);
    assert_eq!(short_finalized.load(Ordering::Relaxed), expected_short);
}

#[test]
fn write_barrier_tracks_slot_past_first_page_of_large_array() {
    let (heap, roots) = setup();
    let _gc = start_collector::<DefaultCollector>(heap).unwrap();
    let (old_dead, new_dead) = (counter(), counter());
    const LEN: usize = 10_000;
    const FAR_IDX: usize = 9_000;

    let (arr, arr_obj, _old_child) = heap.mutator().enter(|scope| {
        let old_child = new_node(scope, None, old_dead);
        let arr = HeapArray::from_iter(
            scope,
            (0..LEN).map(|i| unsafe {
                HeapSlot::new(if i == FAR_IDX {
                    Link(Some(old_child))
                } else {
                    Link(None)
                })
            }),
        )
        .unwrap();
        let arr_obj = arr.object();
        roots.0.lock().push(arr_obj);
        (
            unsafe {
                transmute::<HeapArray<'_, HeapSlot<Link>>, HeapArray<'static, HeapSlot<Link>>>(arr)
            },
            arr_obj,
            old_child,
        )
    });

    collect_garbage_in(heap);
    assert_eq!(old_dead.load(Ordering::Relaxed), 0);
    assert!(unsafe { needs_barrier(arr_obj, NonNull::from(&arr[FAR_IDX]).cast()) });

    heap.mutator().enter(|scope| {
        let new_child = new_node(scope, None, new_dead);
        arr[FAR_IDX].set(scope, arr_obj, Link(Some(new_child)));
    });
    collect_garbage_in(heap);
    collect_garbage_in(heap);
    assert_eq!(old_dead.load(Ordering::Relaxed), 1);
    assert_eq!(new_dead.load(Ordering::Relaxed), 0);

    roots.0.lock().clear();
    collect_garbage_in(heap);
    assert_eq!(new_dead.load(Ordering::Relaxed), 1);
}
