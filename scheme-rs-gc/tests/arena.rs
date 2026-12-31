mod common;

use std::{alloc::Layout, sync::atomic::Ordering};

use common::*;
use scheme_rs_gc::{HeapObject, LINE_SIZE, LOS_MAX_SIZE, PAGE_SIZE, Roots, USABLE_LINES_PER_PAGE};

#[test]
fn allocations_are_aligned_disjoint_and_inside_a_block() {
    assert_eq!(TestArena::new(1).unwrap().budget(), PAGE_SIZE);
    assert_eq!(
        TestArena::new(PAGE_SIZE + 1).unwrap().budget(),
        2 * PAGE_SIZE
    );

    let arena = test_arena();
    let mut m = arena.cursor();
    let mut ranges = Vec::new();
    for i in 0..5000 {
        let size = 16 + (i * 37) % 2000;
        let align = [8, 16, 32, 64][i % 4];
        let p = init_obj(&mut m, size, align).addr().get();
        assert_eq!(p % align, 0);
        assert!(p % PAGE_SIZE + size <= PAGE_SIZE);
        ranges.push((p, p + size));
    }
    ranges.sort();
    for pair in ranges.windows(2) {
        assert!(pair[0].1 <= pair[1].0, "overlap: {pair:?}");
    }
}

#[test]
fn pages_allocate_on_demand_cache_and_drop() {
    let counting = Counting::default();
    {
        let arena = TestArena::new_in(&counting, 4usize << 30).unwrap();
        assert_eq!(counting.allocs(), 0);
        assert_eq!(arena.budget(), 4usize << 30);

        let mut c = arena.cursor();
        let small = init_obj(&mut c, 32, 16);
        let first_block = block_of(small);
        assert_eq!(block_of(init_obj(&mut c, 32, 16)), first_block);
        assert_eq!(counting.allocs(), 1);

        let large = init_obj(&mut c, LOS_MAX_SIZE + 16, 16);
        let over_aligned = init_obj(&mut c, 32, 128);
        assert_eq!(counting.allocs(), 3);
        assert_eq!(arena.stats().large_objects, 2);

        drop(c);
        unsafe {
            arena.free(small);
            arena.free(large);
            arena.free(over_aligned);
        }
        arena.sweep();
        assert_eq!(arena.stats().large_objects, 0);
        assert_eq!(counting.deallocs(), 2);

        let mut c = arena.cursor();
        init_obj(&mut c, 32, 16);
        assert_eq!(counting.allocs(), 3);
        drop(c);
        for _ in 0..3 {
            full_block(&arena);
        }
    }
    assert!(counting.allocs() >= 4);
    assert_eq!(counting.allocs(), counting.deallocs());
}

#[test]
fn allocator_failure_is_reported_and_recoverable() {
    let counting = Counting::default();
    let arena = TestArena::new_in(&counting, HEAP_BYTES).unwrap();
    counting.fail.store(true, Ordering::Relaxed);
    assert!(
        unsafe {
            arena
                .cursor()
                .alloc(Layout::from_size_align(32, 16).unwrap())
        }
        .is_err()
    );
    assert_eq!(arena.stats().budget_used, 0);
    counting.fail.store(false, Ordering::Relaxed);
    init_obj(&mut arena.cursor(), 32, 16);
}

#[test]
#[should_panic(expected = "Pointer is not in this arena")]
fn freeing_a_pointer_from_another_arena_panics() {
    let a = test_arena();
    let b = test_arena();
    let p = init_obj(&mut a.cursor(), 32, 16);
    unsafe { b.free(p) };
}

#[test]
fn sweeper_batches_small_and_large_frees() {
    let counting = Counting::default();
    let arena = TestArena::new_in(&counting, HEAP_BYTES).unwrap();
    let mut c = arena.cursor();
    let small = init_obj(&mut c, 64, 16);
    let large = init_obj(&mut c, LOS_MAX_SIZE + 64, 16);
    assert_eq!(counting.allocs(), 2);
    assert_eq!(arena.stats().large_objects, 1);
    drop(c);
    let mut sweeper = arena.sweeper();
    unsafe {
        sweeper.free(small);
        sweeper.free(large);
    }
    sweeper.sweep();
    assert_eq!(arena.stats().large_objects, 0);
    assert_eq!(arena.stats().budget_used, 0);
    assert_eq!(counting.deallocs(), 1);
}

#[test]
fn small_and_large_allocations_share_and_return_budget() {
    let heap = TestArena::new(4 * PAGE_SIZE).unwrap();
    let mut m = heap.cursor();
    let large = Layout::from_size_align(3 * PAGE_SIZE, 16).unwrap();
    let p = stamp(unsafe { m.alloc(large) }.unwrap(), large);
    for _ in 0..USABLE_LINES_PER_PAGE {
        init_obj(&mut m, LINE_SIZE, 16);
    }
    assert!(unsafe { m.alloc(Layout::from_size_align(LINE_SIZE, 16).unwrap()) }.is_err());

    unsafe { heap.free(p) };
    heap.sweep();
    assert!(unsafe { m.alloc(large) }.is_ok());

    let tight = TestArena::new(2 * PAGE_SIZE).unwrap();
    let mut m = tight.cursor();
    for _ in 0..2 * USABLE_LINES_PER_PAGE {
        init_obj(&mut m, LINE_SIZE, 16);
    }
    let over = Layout::from_size_align(LOS_MAX_SIZE + 16, 16).unwrap();
    assert!(unsafe { m.alloc(over) }.is_err());
}

#[test]
fn large_object_alignment_bounds() {
    let heap = test_arena();
    let mut m = heap.cursor();
    let p = init_obj(&mut m, 64, 128);
    assert_eq!(p.addr().get() % 128, 0);
    let q = init_obj(&mut m, 2 * LOS_MAX_SIZE, 8192);
    assert_eq!(q.addr().get() % 8192, 0);

    let before = heap.stats().budget_used;
    let layout = Layout::from_size_align(16, PAGE_SIZE).unwrap();
    assert!(unsafe { m.alloc(layout) }.is_err());
    assert_eq!(heap.stats().budget_used, before);
}

struct TestRoots(Vec<HeapObject>);

unsafe impl Roots for TestRoots {
    fn visit_roots(&self, visitor: &mut dyn FnMut(HeapObject)) {
        for root in self.0.iter() {
            visitor(*root);
        }
    }
}

#[test]
fn visit_roots() {
    let arena = test_arena();
    let mut objs = Vec::new();
    for _ in 0..100 {
        let p = init_obj(&mut arena.cursor(), 32, 16);
        objs.push(unsafe { HeapObject::from_data(p) });
    }
    let roots: &'static TestRoots = Box::leak(Box::new(TestRoots(objs)));
    arena.register_roots(roots);
    let mut seen = 0;
    unsafe { arena.for_each_root(&mut |_| seen += 1) }
    assert_eq!(seen, 100);
}
