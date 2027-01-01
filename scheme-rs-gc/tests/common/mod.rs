#![allow(dead_code)]

use core::{alloc::Layout, mem::transmute, ptr::NonNull};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

use scheme_rs_gc::{
    AllocError, Allocator, Arena, Cursor, Global, HeapArray, LINE_SIZE, ObjectHeader, PAGE_SIZE,
    USABLE_LINES_PER_PAGE,
};

/// Test objects keep their layout in their first 16 bytes
pub struct TestHeader {
    layout: Layout,
}

unsafe impl ObjectHeader for TestHeader {
    fn layout(&self) -> Layout {
        self.layout
    }
}

pub type TestArena<A = Global> = Arena<TestHeader, A>;

pub const LINES_PER_PAGE: usize = USABLE_LINES_PER_PAGE;

pub const HEAP_BYTES: usize = 16 << 20;

pub fn test_arena() -> TestArena {
    TestArena::new(HEAP_BYTES).unwrap()
}

pub fn total_blocks<A: Allocator>(arena: &TestArena<A>) -> usize {
    arena.budget() / PAGE_SIZE
}

pub fn stamp(obj: NonNull<u8>, layout: Layout) -> NonNull<u8> {
    unsafe { obj.cast::<Layout>().write(layout) };
    obj
}

pub fn init_obj<A: Allocator>(
    m: &mut Cursor<'_, TestHeader, A>,
    size: usize,
    align: usize,
) -> NonNull<u8> {
    assert!(size >= size_of::<Layout>() && align >= align_of::<Layout>());
    let layout = Layout::from_size_align(size, align).unwrap();
    stamp(unsafe { m.alloc(layout) }.unwrap(), layout)
}

pub fn block_of(obj: NonNull<u8>) -> usize {
    obj.addr().get() & !(PAGE_SIZE - 1)
}

/// Fills one fresh block with one-line objects and retires it.
pub fn full_block<A: Allocator>(arena: &TestArena<A>) -> Vec<NonNull<u8>> {
    let mut m = arena.cursor();
    let objs: Vec<_> = (0..LINES_PER_PAGE)
        .map(|_| init_obj(&mut m, LINE_SIZE, 16))
        .collect();
    assert!(objs.iter().all(|&o| block_of(o) == block_of(objs[0])));
    objs
}

/// Forwards to `Global`, counting calls. Can be told to fail.
#[derive(Default)]
pub struct Counting {
    allocs: AtomicUsize,
    deallocs: AtomicUsize,
    pub fail: AtomicBool,
}

impl Counting {
    pub fn allocs(&self) -> usize {
        self.allocs.load(Ordering::Relaxed)
    }

    pub fn deallocs(&self) -> usize {
        self.deallocs.load(Ordering::Relaxed)
    }
}

unsafe impl Allocator for &Counting {
    fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
        if self.fail.load(Ordering::Relaxed) {
            return Err(AllocError);
        }
        self.allocs.fetch_add(1, Ordering::Relaxed);
        Global.allocate(layout)
    }

    fn allocate_zeroed(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
        if self.fail.load(Ordering::Relaxed) {
            return Err(AllocError);
        }
        self.allocs.fetch_add(1, Ordering::Relaxed);
        Global.allocate_zeroed(layout)
    }

    unsafe fn deallocate(&self, ptr: NonNull<u8>, layout: Layout) {
        self.deallocs.fetch_add(1, Ordering::Relaxed);
        unsafe { Global.deallocate(ptr, layout) }
    }
}

/// Takes a value out of its scope, as the main crate's handles will.
///
/// # Safety
///
/// The array is a root until it is used in a scope of its own heap.
pub unsafe fn erase<T>(array: HeapArray<'_, T>) -> HeapArray<'static, T> {
    unsafe { transmute(array) }
}
