//! The process-wide heap and collector that `Gc` allocates in.

use std::{
    alloc::{Layout, handle_alloc_error},
    collections::HashMap,
    env,
    mem::MaybeUninit,
    ptr::{self, NonNull},
    sync::{
        OnceLock,
        atomic::{AtomicUsize, Ordering},
    },
};

use parking_lot::Mutex;
use scheme_rs_gc::{
    Arena, CollectorAlreadyRunning, CollectorHandle, DefaultCollector, GcScope, Header, HeapArray,
    HeapObject, HeapSlot, RootedStatic, Trace, VTable, assert_can_wait, collect_cycles_in,
    collect_garbage_in, on_collector_thread, start_collector,
};

use super::{ROOTS, ValueSlot};
use crate::{keywords::INTERNED, records::NONGENERATIVE, symbols::Symbol, value::Value};

const DEFAULT_HEAP_SIZE: usize = 512 * 1024 * 1024;

static HEAP: OnceLock<Arena<Header>> = OnceLock::new();
static HEAP_SIZE: AtomicUsize = AtomicUsize::new(0);
static COLLECTOR: Mutex<Option<CollectorHandle<Header>>> = Mutex::new(None);

#[derive(Debug)]
pub struct HeapAlreadyCreated;

/// Sets the heap size in bytes. Must be called before the first `Gc`
/// allocation.
pub fn set_heap_size(bytes: usize) -> Result<(), HeapAlreadyCreated> {
    if HEAP.get().is_some() {
        return Err(HeapAlreadyCreated);
    }
    HEAP_SIZE.store(bytes, Ordering::Relaxed);
    Ok(())
}

pub(crate) fn heap() -> &'static Arena<Header> {
    HEAP.get_or_init(|| {
        let bytes = match HEAP_SIZE.load(Ordering::Relaxed) {
            0 => env::var("SCHEME_RS_HEAP_SIZE")
                .ok()
                .map(|v| {
                    v.parse()
                        .expect("SCHEME_RS_HEAP_SIZE must be a number of bytes")
                })
                .unwrap_or(DEFAULT_HEAP_SIZE),
            bytes => bytes,
        };
        let heap = Arena::new(bytes).expect("could not reserve the GC heap");
        heap.register_roots(&*ROOTS);
        heap.register_roots(&INTERNED);
        heap.register_roots(&NONGENERATIVE);
        heap
    })
}

/// A scope of another heap does not hold off a pause of this one.
pub(crate) fn assert_heap(scope: &GcScope<'_>) {
    assert!(
        ptr::eq(scope.arena(), heap()),
        "the scope is of another heap"
    );
}

/// A type for a `static` that is a root.
///
/// # Safety
///
/// `Scoped<'gc>` is `Self` with `'gc` in place of `'static`.
pub(crate) unsafe trait StaticRoot: 'static {
    type Scoped<'gc>;
}

unsafe impl StaticRoot for Value<'static> {
    type Scoped<'gc> = Value<'gc>;
}

unsafe impl<T: StaticRoot> StaticRoot for HashMap<Symbol, T> {
    type Scoped<'gc> = HashMap<Symbol, T::Scoped<'gc>>;
}

/// The form of a root that a scope sees. To read or write through it is sound
/// only if the collector visits `root`: then its values are live in each scope,
/// and a value written to it can outlive its scope.
pub(crate) fn branded<'gc, T: StaticRoot>(
    _: &GcScope<'gc>,
    root: NonNull<T>,
) -> NonNull<T::Scoped<'gc>> {
    root.cast()
}

/// Runs `f` on a table of roots. The scope holds off a pause while the thread
/// holds the lock, so a pause never waits for the lock and `f` can allocate.
pub(crate) fn with_rooted<'gc, T: Trace + Send + StaticRoot, R>(
    scope: &GcScope<'gc>,
    table: &'static RootedStatic<T>,
    f: impl FnOnce(&mut T::Scoped<'gc>) -> R,
) -> R {
    assert_heap(scope);
    let mut table = table.lock(scope);
    f(unsafe { branded(scope, NonNull::from(&mut *table)).as_mut() })
}

/// Bytes of space in the heap
pub fn budget() -> usize {
    heap().budget()
}

/// Starts the collector thread for the global heap. Calling this function is
/// typically not required as creating a scheme-rs `Runtime` automatically
/// calls it.
///
/// There is one collector per heap: fails if a collector is already running.
pub fn init_gc() -> Result<(), CollectorAlreadyRunning> {
    let mut collector = COLLECTOR.lock();
    if collector.is_some() {
        return Err(CollectorAlreadyRunning);
    }
    *collector = Some(start_collector::<DefaultCollector>(heap())?);
    Ok(())
}

/// Stops the global heap's collector thread and waits for it to exit. Only
/// for tests: Miri requires every thread to be joined before `main` returns.
/// Objects still alive are not collected again until `init_gc` starts a new
/// collector.
///
/// Pending requests run first, so threads that keep requesting collections
/// delay the return.
///
/// # Panics
///
/// If the thread is in a scope, or is the collector: the exit would wait for it.
pub fn shutdown_gc() {
    assert!(!on_collector_thread(), "shutdown on the collector thread");
    assert_can_wait();
    COLLECTOR.lock().take();
}

/// Allocates an object of `layout`, initializes its payload via `init`, then
/// publishes it with `vtable`.
///
/// # Safety
///
/// `vtable` must match the data written by `init`, and `init` must leave the
/// payload fully initialized if it returns normally.
#[inline]
pub(crate) unsafe fn alloc_init(
    scope: &GcScope<'_>,
    layout: Layout,
    vtable: &'static VTable,
    init: impl FnOnce(NonNull<u8>),
) -> NonNull<u8> {
    let obj = unsafe { HeapObject::alloc_init(scope, layout, vtable, init) }
        .unwrap_or_else(|_| handle_alloc_error(layout));

    unsafe { NonNull::new_unchecked(obj.data_mut().cast()) }
}

pub(crate) fn heap_array<'gc, T: Trace, I>(scope: &GcScope<'gc>, items: I) -> HeapArray<'gc, T>
where
    I: IntoIterator<Item = T>,
    I::IntoIter: ExactSizeIterator,
{
    let items = items.into_iter();
    heap_array_with_len(scope, items.len(), items)
}

pub(crate) fn heap_array_with_len<'gc, T: Trace, I>(
    scope: &GcScope<'gc>,
    len: usize,
    items: I,
) -> HeapArray<'gc, T>
where
    I: Iterator<Item = T>,
{
    HeapArray::from_iter_with_len(scope, items, len).unwrap_or_else(|_| {
        handle_alloc_error(Layout::array::<T>(len).unwrap_or(Layout::new::<()>()))
    })
}

/// An array of slots that hold `values`.
pub(crate) fn value_slots<'gc, I>(scope: &GcScope<'gc>, values: I) -> HeapArray<'gc, ValueSlot<'gc>>
where
    I: IntoIterator<Item = Value<'gc>>,
    I::IntoIter: ExactSizeIterator,
{
    heap_array(
        scope,
        values.into_iter().map(|v| unsafe { HeapSlot::new(v) }),
    )
}

/// Copies `bytes` into a GC-managed [`HeapArray`].
pub(crate) fn heap_bytes<'gc>(scope: &GcScope<'gc>, bytes: &[u8]) -> HeapArray<'gc, u8> {
    HeapArray::from_slice(scope, bytes).unwrap_or_else(|_| {
        handle_alloc_error(Layout::array::<u8>(bytes.len()).unwrap_or(Layout::new::<()>()))
    })
}

/// Allocates a GC-managed [`HeapArray`] of `len` bytes and fills it in place.
///
/// # Safety
/// `fill` must initialize every byte in the provided slice before returning normally.
pub(crate) unsafe fn heap_bytes_with<'gc>(
    scope: &GcScope<'gc>,
    len: usize,
    fill: impl FnOnce(&mut [MaybeUninit<u8>]),
) -> HeapArray<'gc, u8> {
    unsafe { HeapArray::from_uninitialized(scope, len, fill) }.unwrap_or_else(|_| {
        handle_alloc_error(Layout::array::<u8>(len).unwrap_or(Layout::new::<()>()))
    })
}

pub(crate) fn collect_cycles_sync() {
    assert!(
        COLLECTOR.lock().is_some(),
        "Collect cycles called without running gc."
    );
    collect_cycles_in(heap());
}

pub(crate) fn collect_garbage_sync() {
    assert!(
        COLLECTOR.lock().is_some(),
        "Collect garbage called without running gc."
    );
    collect_garbage_in(heap());
}
