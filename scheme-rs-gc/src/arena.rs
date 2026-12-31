//! A page-based Immix arena.
//!
//! An `Arena` brings together three concepts:
//! - **Pages**, sections of memory allocated on demand from an underlying
//!   allocator up to a byte budget.
//! - **Cursors**, which maintain a position inside a page so a mutator can bump
//!   allocate without locking. Each active page is owned exclusively by one
//!   mutator at a time.
//! - **Sweeping**, which reclaims freed space in batches after a collector
//!   frees dead objects.
//!
//! # Small pages
//!
//! Small objects are bump allocated into 32 KiB pages divided into 256-byte
//! lines. When a mutator fills a page (or drops its cursor), it hands the page
//! back to the arena. On the next sweep, the arena inspects which lines are
//! empty:
//! - Completely empty pages are cached as free pages to be reused before asking
//!   the underlying allocator for more memory.
//! - Partially empty pages are recycled so a future mutator can bump allocate
//!   into the remaining free holes.
//! - Completely full pages are held aside until a later sweep frees something
//!   in them.
//!
//! # Large pages
//!
//! Objects too large or too strictly aligned for a small page receive their own
//! dedicated large page. When such an object is freed, the next sweep returns
//! its page directly to the underlying allocator and credits its space back to
//! the arena's budget.
//!
//! # Collection triggers
//!
//! The arena does not implement a garbage collection algorithm, keeping it
//! independent of any concrete collector. Instead, it tracks allocation against
//! its budget and signals an attached collector whenever allocation crosses a
//! threshold or runs out of space.

use core::{alloc::Layout, marker::PhantomData, mem::take, ptr::NonNull};
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};

use allocator_api2::alloc::{AllocError, Allocator, Global};
use parking_lot::{Condvar, Mutex, MutexGuard};

use crate::{
    Cursor, Header, HeapObject, Mutator,
    page::{
        ALL_USABLE_LINES_BITMAP, ALLOC_GRANULE, LINE_SIZE, LargePagePtr, PAGE_SIZE, PageKind,
        SmallPagePtr, State, page_header_ptr,
    },
    roots::Roots,
};

/// Tells the heap how to read an object it allocated.
///
/// # Safety
///
/// Every object allocated in an `Arena<Self, _>` starts with an initialized
/// `Self` until it is freed, and `layout` returns the exact layout the
/// object was allocated with. `layout` may be called from any thread while
/// other threads use the object.
pub unsafe trait ObjectHeader {
    fn layout(&self) -> Layout;
    /// Padding bytes placed before this header to align the data that follows.
    fn header_pad(&self) -> usize {
        0
    }
}

/// Lives here as the arena has to be able to mutate it for requesting, see below.
/// Unintuitive, but keeps the collector out.
/// The alternative is that Arena gets another type parameter.
pub(crate) struct CollectionStatus {
    pub(crate) running: bool,
    pub(crate) shutdown: bool,
    pub(crate) alive: bool,
    pub(crate) requested: bool,
    pub(crate) full_trace: bool,
    pub(crate) epoch: usize,
}

/// The arena's way of telling any listening collector that it requests collection.
/// Needed here, as the arena 1. can't depend on collectors and
/// 2. it knows when to collect.
pub(crate) struct CollectionSignal {
    pub(crate) status: Mutex<CollectionStatus>,
    pub(crate) start: Condvar,
    pub(crate) done: Condvar,
}

fn push_indexed<P: Copy>(
    pages: &mut Vec<P>,
    page: P,
    get_idx: impl Fn(P) -> Option<u32>,
    set_idx: impl Fn(P, Option<u32>),
) {
    debug_assert_eq!(get_idx(page), None);

    set_idx(page, Some(pages.len() as u32));
    pages.push(page);
}

fn remove_indexed<P: Copy + PartialEq + core::fmt::Debug>(
    pages: &mut Vec<P>,
    page: P,
    get_idx: impl Fn(P) -> Option<u32>,
    set_idx: impl Fn(P, Option<u32>),
) -> Option<P> {
    let idx = get_idx(page)? as usize;

    let removed = pages.swap_remove(idx);
    debug_assert_eq!(removed, page);
    set_idx(removed, None);
    if let Some(&moved) = pages.get(idx) {
        set_idx(moved, Some(idx as u32));
    }

    Some(removed)
}

/// Sweep bookkeeping protected by `Arena::sweep_state`.
struct SweepState {
    dirty: Vec<SmallPagePtr>,
    full: Vec<SmallPagePtr>,
    freed_large: Vec<LargePagePtr>,
}

impl SweepState {
    fn new() -> Self {
        Self {
            dirty: Vec::new(),
            full: Vec::new(),
            freed_large: Vec::new(),
        }
    }

    fn push_full(&mut self, page: SmallPagePtr) {
        push_indexed(
            &mut self.full,
            page,
            |p| p.full_idx(),
            |p, i| p.set_full_idx(i),
        );
    }

    fn take_full(&mut self, page: SmallPagePtr) -> Option<SmallPagePtr> {
        remove_indexed(
            &mut self.full,
            page,
            |p| p.full_idx(),
            |p, i| p.set_full_idx(i),
        )
    }
}

static NEXT_ARENA_ID: AtomicU64 = AtomicU64::new(1);

/// A page-based Immix arena backed by any `Allocator`.
///
/// Small objects up to `LOS_MAX_SIZE` bytes (and `MAX_ALIGN` alignment) are bump
/// allocated into 32 KiB `SmallPage`s allocated on demand and cached in `free`
/// when completely empty. Larger or over-aligned objects receive their own
/// `LargePage` allocated on demand and returned to `A` on sweep.
///
/// Dropping the arena returns all cached, occupied, and large pages to `A`
/// without finalizing the objects in them.
pub struct Arena<H: ObjectHeader, A: Allocator = Global> {
    alloc: A,
    id: u64,
    /// Completely empty small pages cached for reuse before allocating new ones.
    free: Mutex<Vec<SmallPagePtr>>,
    /// Partially live small pages paired with the free-line bitmap to bump into.
    recycled: Mutex<Vec<(SmallPagePtr, u128)>>,
    /// Small pages handed back from mutator cursors awaiting the next sweep.
    retired: Mutex<Vec<SmallPagePtr>>,
    /// Every non-`free` small page (`MutatorOwned`, `Recycled`, and `Full`), walked during backup trace sweeps.
    occupied_small: Mutex<Vec<SmallPagePtr>>,
    /// Every live `LargePage`, walked during backup trace sweeps.
    large_pages: Mutex<Vec<LargePagePtr>>,
    /// Sweep queues (`dirty`, `full`, `freed_large`) serialized under one lock for batched `Sweeper` calls.
    sweep_state: Mutex<SweepState>,
    pub(crate) roots: Mutex<Vec<&'static dyn Roots>>,
    pub(crate) bytes_allocated: AtomicUsize,
    pub(crate) overflow_bytes: AtomicUsize,
    pub(crate) large_objects: AtomicUsize,
    pub(crate) large_bytes: AtomicUsize,
    pub(crate) next_trigger: AtomicU64,
    pub(crate) alloc_bytes: AtomicU64,
    pub(crate) signal: CollectionSignal,
    pub(crate) budget: usize,
    pub(crate) used: AtomicUsize,
    _model: PhantomData<fn() -> H>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ArenaStats {
    pub free_pages: usize,
    pub recycled_pages: usize,
    /// Bytes allocated into small pages. Mutators publish when they retire a page.
    pub bytes_allocated: usize,
    /// The part of `bytes_allocated` that went to overflow pages.
    pub overflow_bytes: usize,
    pub large_objects: usize,
    pub large_bytes: usize,
    pub budget_used: usize,
}

/// Guard holding an [`Arena`]'s sweep lock for batched `free` and `sweep` calls.
pub struct Sweeper<'a, H: ObjectHeader, A: Allocator = Global> {
    arena: &'a Arena<H, A>,
    state: MutexGuard<'a, SweepState>,
}

impl<H: ObjectHeader, A: Allocator> Sweeper<'_, H, A> {
    /// Frees a dead object. Its lines or large page are reusable after one sweep.
    ///
    /// # Safety
    ///
    /// `obj` was allocated by this arena, is dead, is freed at most once, and
    /// its `H` header is still intact.
    ///
    /// # Panics
    ///
    /// If `obj` is not in this arena.
    pub unsafe fn free(&mut self, obj: NonNull<u8>) {
        let header = unsafe { page_header_ptr(obj) };
        let (arena_id, kind) = unsafe {
            (
                (&raw const (*header.as_ptr()).arena_id).read(),
                (&raw const (*header.as_ptr()).kind).read(),
            )
        };
        assert_eq!(arena_id, self.arena.id, "Pointer is not in this arena");

        let obj_header = unsafe { obj.cast::<H>().as_ref() };
        let layout = obj_header.layout();
        let pad = obj_header.header_pad();

        match kind {
            PageKind::Large => {
                let page = unsafe { LargePagePtr::from_header(header) };
                let mut large = self.arena.large_pages.lock();
                remove_indexed(
                    &mut large,
                    page,
                    |p| p.large_idx(),
                    |p, i| p.set_large_idx(i),
                )
                .expect("double free of large object");
                drop(large);

                self.state.freed_large.push(page);
                self.arena.large_objects.fetch_sub(1, Ordering::Relaxed);
            }
            PageKind::Small => {
                let page = unsafe { SmallPagePtr::from_header(header) };
                unsafe {
                    page.clear_continuation_lines(obj, (layout.size() - pad).max(ALLOC_GRANULE));
                }

                if !page.is_dirty() {
                    page.set_dirty(true);
                    self.state.dirty.push(page);
                }
            }
        }
    }

    /// Reclaims free lines from retired/dirty small pages and returns freed
    /// large pages to the allocator.
    pub fn sweep(&mut self) {
        let arena = self.arena;
        let state = &mut *self.state;

        for page in state.freed_large.drain(..) {
            let bytes = page.budget_bytes();
            unsafe { page.dealloc_with(&arena.alloc) };
            arena.return_space(bytes);
            arena.large_bytes.fetch_sub(bytes, Ordering::Relaxed);
        }

        // Recycled pages that had objects freed have stale hole bitmaps; take them back.
        let reclaimed: Vec<_> = arena
            .recycled
            .lock()
            .extract_if(.., |(page, _)| page.is_dirty())
            .map(|(page, _)| page)
            .collect();
        let retired = take(&mut *arena.retired.lock());
        let mut candidates = take(&mut state.dirty);

        for page in retired {
            if !page.is_dirty() {
                candidates.push(page);
            }
            state.push_full(page);
        }
        for &page in &candidates {
            page.set_dirty(false);
        }

        for page in candidates {
            if let Some(page) = state.take_full(page) {
                arena.reclaim_or_hold(state, page, State::Full);
            }
        }
        for page in reclaimed {
            arena.reclaim_or_hold(state, page, State::Recycled);
        }
    }
}

impl<H: ObjectHeader> Arena<H, Global> {
    /// An arena with room for at least `bytes` of pages.
    pub fn new(bytes: usize) -> Result<Self, AllocError> {
        Self::new_in(Global, bytes)
    }
}

impl Arena<Header> {
    pub fn mutator(&'static self) -> Mutator {
        Mutator::new(self)
    }
}

impl<H: ObjectHeader, A: Allocator> Arena<H, A> {
    /// An arena with a budget rounded up to `PAGE_SIZE`, allocating pages on
    /// demand from `alloc`.
    pub fn new_in(alloc: A, bytes: usize) -> Result<Self, AllocError> {
        let pages = bytes.div_ceil(PAGE_SIZE).max(1);
        let budget = pages.checked_mul(PAGE_SIZE).ok_or(AllocError)?;

        Ok(Self {
            alloc,
            id: NEXT_ARENA_ID.fetch_add(1, Ordering::Relaxed),
            free: Mutex::new(Vec::new()),
            recycled: Mutex::new(Vec::new()),
            retired: Mutex::new(Vec::new()),
            occupied_small: Mutex::new(Vec::new()),
            large_pages: Mutex::new(Vec::new()),
            sweep_state: Mutex::new(SweepState::new()),
            roots: Mutex::new(Vec::new()),
            bytes_allocated: AtomicUsize::new(0),
            overflow_bytes: AtomicUsize::new(0),
            large_objects: AtomicUsize::new(0),
            large_bytes: AtomicUsize::new(0),
            next_trigger: AtomicU64::new(u64::MAX),
            alloc_bytes: AtomicU64::new(0),
            signal: CollectionSignal {
                status: Mutex::new(CollectionStatus {
                    running: false,
                    shutdown: false,
                    alive: false,
                    requested: false,
                    full_trace: false,
                    epoch: 0,
                }),
                start: Condvar::new(),
                done: Condvar::new(),
            },
            budget,
            used: AtomicUsize::new(0),
            _model: PhantomData,
        })
    }

    pub fn budget(&self) -> usize {
        self.budget
    }

    pub fn cursor(&self) -> Cursor<'_, H, A> {
        Cursor::new(self)
    }

    pub fn stats(&self) -> ArenaStats {
        let used = self.used.load(Ordering::Relaxed);

        ArenaStats {
            free_pages: self.budget.saturating_sub(used) / PAGE_SIZE,
            recycled_pages: self.recycled.lock().len(),
            bytes_allocated: self.bytes_allocated.load(Ordering::Relaxed),
            overflow_bytes: self.overflow_bytes.load(Ordering::Relaxed),
            large_objects: self.large_objects.load(Ordering::Relaxed),
            large_bytes: self.large_bytes.load(Ordering::Relaxed),
            budget_used: used,
        }
    }

    /// A small page to bump into and its free lines. Recycled pages first.
    pub(crate) fn acquire(&self) -> Result<(SmallPagePtr, u128), AllocError> {
        if let Some((page, holes)) = self.recycled.lock().pop() {
            page.moved(&[State::Recycled], State::MutatorOwned);
            self.record_alloc((holes.count_ones() as usize) * LINE_SIZE);
            return Ok((page, holes));
        }

        Ok((self.acquire_clean()?, ALL_USABLE_LINES_BITMAP))
    }

    /// A small page with every usable line free.
    pub(crate) fn acquire_clean(&self) -> Result<SmallPagePtr, AllocError> {
        if self.claim_space(PAGE_SIZE).is_err() {
            self.request_full_collection();
            return Err(AllocError);
        }

        let page = match self.free.lock().pop() {
            Some(page) => page,
            None => match SmallPagePtr::alloc_with(&self.alloc, self.id) {
                Ok(page) => page,
                Err(err) => {
                    self.return_space(PAGE_SIZE);
                    return Err(err);
                }
            },
        };

        page.moved(&[State::Free], State::MutatorOwned);
        let mut occupied = self.occupied_small.lock();
        push_indexed(
            &mut occupied,
            page,
            |p| p.occupied_idx(),
            |p, i| p.set_occupied_idx(i),
        );
        drop(occupied);

        self.record_alloc(PAGE_SIZE);

        Ok(page)
    }

    fn remove_occupied_small(&self, page: SmallPagePtr) {
        let mut occupied = self.occupied_small.lock();

        remove_indexed(
            &mut occupied,
            page,
            |p| p.occupied_idx(),
            |p, i| p.set_occupied_idx(i),
        )
        .expect("occupied small page missing index");
    }

    pub(crate) fn for_each_occupied_small(&self, mut f: impl FnMut(SmallPagePtr)) {
        let occupied = self.occupied_small.lock();
        for &page in occupied.iter() {
            f(page);
        }
    }

    pub(crate) fn for_each_large_page(&self, mut f: impl FnMut(LargePagePtr)) {
        let large = self.large_pages.lock();
        for &page in large.iter() {
            f(page);
        }
    }

    fn record_alloc(&self, bytes: usize) {
        let bytes = bytes as u64;
        let prev = self.alloc_bytes.fetch_add(bytes, Ordering::SeqCst);
        let trigger = self.next_trigger.load(Ordering::SeqCst);

        if prev < trigger && prev.saturating_add(bytes) >= trigger {
            self.request_collection();
        }
    }

    /// Hands a small page back from a cursor to await the next sweep.
    pub(crate) fn retire(&self, page: SmallPagePtr) {
        page.moved(&[State::MutatorOwned], State::Full);
        self.retired.lock().push(page);
    }

    /// Acquires the sweep lock once for batched `free` and `sweep` calls.
    pub fn sweeper(&self) -> Sweeper<'_, H, A> {
        Sweeper {
            arena: self,
            state: self.sweep_state.lock(),
        }
    }

    /// Frees a dead object. Its lines or large page are reusable after one sweep.
    ///
    /// # Safety
    ///
    /// `obj` was allocated by this arena, is dead, is freed at most once, and
    /// its `H` header is still intact.
    ///
    /// # Panics
    ///
    /// If `obj` is not in this arena.
    pub unsafe fn free(&self, obj: NonNull<u8>) {
        unsafe { self.sweeper().free(obj) };
    }

    /// Reclaims free lines from retired/dirty small pages and returns freed
    /// large pages to the allocator.
    pub fn sweep(&self) {
        self.sweeper().sweep();
    }

    fn reclaim_or_hold(&self, state: &mut SweepState, page: SmallPagePtr, from: State) {
        let holes = page.free_lines();
        if holes == 0 {
            debug_assert_eq!(from, State::Full, "reclaimed page without holes");
            state.push_full(page);
            return;
        }

        #[cfg(debug_assertions)]
        page.poison_lines(holes);

        if holes == ALL_USABLE_LINES_BITMAP {
            page.moved(&[from], State::Free);
            self.remove_occupied_small(page);
            self.free.lock().push(page);
            self.return_space(PAGE_SIZE);
        } else {
            page.moved(&[from], State::Recycled);
            self.recycled.lock().push((page, holes));
        }
    }

    pub(crate) fn claim_space(&self, bytes: usize) -> Result<(), AllocError> {
        #[allow(deprecated)]
        self.used
            .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |used| {
                used.checked_add(bytes).filter(|&next| next <= self.budget)
            })
            .map(|_| ())
            .map_err(|_| AllocError)
    }

    pub(crate) fn return_space(&self, bytes: usize) {
        self.used.fetch_sub(bytes, Ordering::Relaxed);
    }

    /// Wakes the collector of this arena, if one runs.
    pub fn request_collection(&self) {
        self.request_collection_inner(false);
    }

    /// Wakes the collector of this arena for a full collection (backup trace),
    /// if one runs.
    pub fn request_full_collection(&self) {
        self.request_collection_inner(true);
    }

    fn request_collection_inner(&self, full: bool) {
        {
            let mut status = self.signal.status.lock();
            status.requested = true;
            if full {
                status.full_trace = true;
            }
        }

        self.signal.start.notify_one();
    }

    /// Requests collections and waits until `epochs` epochs that started
    /// after this call have finished, or until the collector exits.
    pub fn wait_for_epochs(&self, epochs: usize) {
        self.wait_for_epochs_inner(epochs, false);
    }

    /// Requests a full collection (backup trace) and waits until one that
    /// started after this call finishes, or until the collector exits.
    pub fn wait_for_full_epoch(&self) {
        self.wait_for_epochs_inner(1, true);
    }

    fn wait_for_epochs_inner(&self, epochs: usize, full: bool) {
        for _ in 0..epochs {
            let mut status = self.signal.status.lock();
            let target = if status.running {
                status.epoch + 2
            } else {
                status.epoch + 1
            };

            status.requested = true;
            if full {
                status.full_trace = true;
            }
            self.signal.start.notify_one();

            self.signal
                .done
                .wait_while(&mut status, |s| s.epoch < target && s.alive);
        }
    }

    pub(crate) fn set_trigger(&self, trigger_distance: usize) -> u64 {
        let headroom = self
            .budget
            .saturating_sub(self.used.load(Ordering::Relaxed));
        let distance = trigger_distance.min(headroom / 2).max(PAGE_SIZE) as u64;
        let now = self.alloc_bytes.load(Ordering::SeqCst);
        let trigger = now.saturating_add(distance);

        self.next_trigger.store(trigger, Ordering::SeqCst);

        trigger
    }

    pub fn register_roots(&self, roots: &'static dyn Roots) {
        self.roots.lock().push(roots);
    }

    /// # Safety
    /// Only safe to call in garbage collector pauses.
    /// Useful for debugging and testing.
    /// Use at your own risk.
    pub unsafe fn for_each_root(&self, visitor: &mut dyn FnMut(HeapObject)) {
        let roots = self.roots.lock().clone();

        for r in roots {
            r.visit_roots(visitor);
        }
    }

    #[cold]
    #[inline(never)]
    pub(crate) fn alloc_large(&self, layout: Layout) -> Result<NonNull<u8>, AllocError> {
        let budget_bytes = LargePagePtr::budget_bytes_for(layout)?;
        let _ = LargePagePtr::compute_layout(layout)?;

        if self.claim_space(budget_bytes).is_err() {
            self.request_full_collection();
            return Err(AllocError);
        }

        let (page, obj) = match LargePagePtr::alloc_with(&self.alloc, self.id, layout) {
            Ok(pair) => pair,
            Err(err) => {
                self.return_space(budget_bytes);
                self.request_full_collection();
                return Err(err);
            }
        };

        let mut large = self.large_pages.lock();
        push_indexed(
            &mut large,
            page,
            |p| p.large_idx(),
            |p, i| p.set_large_idx(i),
        );
        drop(large);

        self.large_objects.fetch_add(1, Ordering::Relaxed);
        self.large_bytes.fetch_add(budget_bytes, Ordering::Relaxed);
        self.record_alloc(budget_bytes);

        Ok(obj)
    }
}

impl<H: ObjectHeader, A: Allocator> Drop for Arena<H, A> {
    fn drop(&mut self) {
        let sweep = self.sweep_state.get_mut();
        let mut deallocated_small = 0usize;

        for page in self.free.get_mut().drain(..) {
            unsafe { page.dealloc_with(&self.alloc) };
        }
        let occupied = self
            .recycled
            .get_mut()
            .drain(..)
            .map(|(page, _)| page)
            .chain(self.retired.get_mut().drain(..))
            .chain(sweep.full.drain(..));
        for page in occupied {
            deallocated_small += 1;
            unsafe { page.dealloc_with(&self.alloc) };
        }
        debug_assert_eq!(deallocated_small, self.occupied_small.get_mut().len());

        let large = self
            .large_pages
            .get_mut()
            .drain(..)
            .chain(sweep.freed_large.drain(..));
        for page in large {
            unsafe { page.dealloc_with(&self.alloc) };
        }
    }
}
