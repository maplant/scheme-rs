//! Garbage collected smart pointers.
//!
//! `Gc<T>` is a pointer into the process-wide Immix/LXR heap managed by
//! `scheme-rs-gc`. Roots and edges are tracked via scopes and write barriers;
//! unreachable objects and cycles are reclaimed by deferred reference counting
//! with a stop-the-world backup trace.

#[cfg(all(doctest, not(feature = "async")))]
mod compile_fail;
mod heap;
#[cfg(doctest)]
mod invariant;

pub use heap::{HeapAlreadyCreated, budget, init_gc, set_heap_size, shutdown_gc};
pub use scheme_rs_gc::{GcScope, HeapObject, Mutator, Trace};
pub use scheme_rs_macros::Trace;

use std::{
    alloc::Layout, any::Any, fmt, hash::Hash, marker::PhantomData, ops::Deref, ptr::NonNull,
    sync::LazyLock,
};

pub(crate) use heap::{
    StaticRoot, alloc_init, assert_heap, branded, heap, heap_array, heap_array_with_len,
    heap_bytes, heap_bytes_with, value_slots, with_rooted,
};
use heap::{collect_cycles_sync, collect_garbage_sync};
#[cfg(test)]
use scheme_rs_gc::stop_the_world;
use scheme_rs_gc::{
    Brand, GcOrTrace, HEADER_SIZE, HeapSlot, Root, RootTable, Roots, SlotValue, VTable,
    current_scope,
};
#[cfg(test)]
use std::cell::Cell;
#[cfg(feature = "async")]
use tokio::task::spawn_blocking;

use crate::{
    Either,
    exceptions::Exception,
    registry::define,
    runtime::Runtime,
    value::{IntoValue, Value},
};

/// A mutable [`Value`] slot stored inside a heap object.
///
/// Immutable `Value` fields in a heap object (including an
/// [`Embeddable`](crate::records::Embeddable)) are traced directly through
/// [`Trace`] when the object is allocated and freed. Any `Value` that can
/// change after publication must live in a `ValueSlot` (or
/// [`Cell`](crate::value::Cell)) so writes go through the LXR barrier; `Trace`
/// enforces this by refusing interior-mutability wrappers like `Mutex` or
/// `RefCell`.
///
/// Write with [`set`](HeapSlot::set) or [`replace`](HeapSlot::replace), and
/// read with [`get`](HeapSlot::get). Create with [`new`](HeapSlot::new), which
/// is `unsafe` because the slot must live inside an unpublished heap object
/// before its first write and stay there.
pub type ValueSlot<'gc> = HeapSlot<Value<'gc>>;

/// Runs `f` in the scope of this thread, or in a new one. Only for `Debug` and
/// `Display`, which cannot take a scope. A new scope waits for a stop as
/// [`Mutator::enter`] does.
///
/// # Safety
///
/// The caller has values of `'gc` that are live, or `f` lets no value out.
///
/// The scope is of the main heap, and `'gc` must be too.
///
/// # Panics
///
/// If the thread is in a scope of another heap.
pub(crate) unsafe fn with_any_scope<'gc, R>(f: impl FnOnce(&GcScope<'gc>) -> R) -> R {
    let scope = || unsafe { current_scope() };
    match scope() {
        Some(scope) => {
            assert_heap(&scope);
            f(&scope)
        }
        // The runtime, because `f` can use it, and it cannot start in a scope.
        None => Runtime::handle().mutator().enter(|_| f(&scope().unwrap())),
    }
}

/// The value of a handle. Only [`RootedValue`] reads it.
#[derive(Copy, Clone)]
pub(crate) struct Unbranded(Value<'static>);

unsafe impl SlotValue<'static> for Unbranded {
    #[inline]
    fn to_raw(self) -> *mut () {
        self.0.to_raw()
    }

    #[inline]
    unsafe fn from_raw(raw: *mut ()) -> Self {
        Self(unsafe { Value::from_raw(raw) })
    }

    #[inline]
    fn object_of_raw(raw: *mut ()) -> Option<HeapObject> {
        Value::object_of_raw(raw)
    }
}

pub(crate) static ROOTS: LazyLock<RootTable<Unbranded>> = LazyLock::new(RootTable::new);

/// A [`Value`] held from Rust outside the heap, kept alive as a root. Made by
/// [`Value::root`].
#[derive(Clone, Trace)]
pub struct RootedValue(Root<'static, Unbranded>);

impl RootedValue {
    pub(crate) fn new<'gc>(scope: &GcScope<'gc>, value: Value<'gc>) -> Self {
        assert_heap(scope);
        #[cfg(test)]
        ROOTS_MADE.set(ROOTS_MADE.get() + 1);
        let value = unsafe { Value::from_raw(Value::into_raw(value)) };
        Self(ROOTS.root(scope, Unbranded(value)))
    }

    /// # Panics
    ///
    /// If the scope is of another heap: such a scope does not hold off a pause of
    /// the heap of the value.
    pub fn read<'gc>(&self, scope: &GcScope<'gc>) -> Value<'gc> {
        assert_heap(scope);
        unsafe { Value::from_raw(Value::into_raw(self.0.read(scope).0)) }
    }
}

impl PartialEq for RootedValue {
    fn eq(&self, other: &Self) -> bool {
        unsafe { with_any_scope(|scope| self.read(scope) == other.read(scope)) }
    }
}

impl fmt::Debug for RootedValue {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        unsafe { with_any_scope(|scope| self.read(scope).fmt(f)) }
    }
}

/// A type whose values a [`Rooted`] can hold.
///
/// ```
/// # use scheme_rs::{gc::{RootedType, Rooted}, strings::SchemeString};
/// struct Text;
///
/// impl RootedType for Text {
///     type Scoped<'gc> = SchemeString<'gc>;
/// }
///
/// type RootedText = Rooted<Text>;
/// ```
pub trait RootedType: 'static {
    type Scoped<'gc>: TryFrom<Value<'gc>, Error = Exception> + Into<Value<'gc>>;
}

/// A [`RootedValue`] whose value has the type that `T` names, for example
/// [`RootedProcedure`](crate::proc::RootedProcedure).
pub struct Rooted<T>(RootedValue, PhantomData<fn() -> T>);

impl<T: RootedType> Rooted<T> {
    pub fn new<'gc>(scope: &GcScope<'gc>, value: T::Scoped<'gc>) -> Self {
        Self(value.into().root(scope), PhantomData)
    }

    pub fn read<'gc>(&self, scope: &GcScope<'gc>) -> T::Scoped<'gc> {
        self.0.read(scope).try_into().unwrap()
    }
}

impl<T: RootedType> TryFrom<RootedValue> for Rooted<T> {
    type Error = Exception;

    fn try_from(handle: RootedValue) -> Result<Self, Exception> {
        let unwrapped: Option<Self> = unsafe {
            with_any_scope(|scope| -> Result<_, Exception> {
                let raw = handle.read(scope);
                let typed = T::Scoped::try_from(raw)?;

                if raw.tag() == crate::value::Tag::Cell {
                    Ok(Some(Self::new(scope, typed)))
                } else {
                    Ok(None)
                }
            })
        }?;

        Ok(unwrapped.unwrap_or(Self(handle, PhantomData)))
    }
}

impl<T> Clone for Rooted<T> {
    fn clone(&self) -> Self {
        Self(self.0.clone(), PhantomData)
    }
}

impl<T> fmt::Debug for Rooted<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl<'gc> IntoValue<'gc> for RootedValue {
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        self.read(scope)
    }
}

impl<'gc, T: RootedType> IntoValue<'gc> for Rooted<T> {
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        self.0.read(scope)
    }
}

/// A type that a bridge with a `&mut Mutator` can have as an argument: a handle,
/// or a plain Rust type.
pub trait Unscoped: Sized {
    fn from_value<'gc>(scope: &GcScope<'gc>, value: Value<'gc>) -> Result<Self, Exception>;
}

impl Unscoped for RootedValue {
    fn from_value<'gc>(scope: &GcScope<'gc>, value: Value<'gc>) -> Result<Self, Exception> {
        Ok(value.root(scope))
    }
}

impl<T: RootedType> Unscoped for Rooted<T> {
    fn from_value<'gc>(scope: &GcScope<'gc>, value: Value<'gc>) -> Result<Self, Exception> {
        Ok(Self::new(scope, value.try_into()?))
    }
}

impl<T> Unscoped for T
where
    T: for<'gc> TryFrom<Value<'gc>, Error: Into<Exception>>,
{
    fn from_value<'gc>(_: &GcScope<'gc>, value: Value<'gc>) -> Result<Self, Exception> {
        value.try_into().map_err(Into::into)
    }
}

pub(crate) fn root_values<'gc>(scope: &GcScope<'gc>, values: Vec<Value<'gc>>) -> Vec<RootedValue> {
    values.into_iter().map(|value| value.root(scope)).collect()
}

/// A heap allocated garbage collected smart pointer. Gc requires that `T`
/// implements the [`Trace`] trait to properly track references.
#[repr(transparent)]
pub struct Gc<'gc, T: ?Sized> {
    pub(crate) ptr: NonNull<T>,
    brand: Brand<'gc>,
}

#[allow(private_bounds)]
impl<'gc, T: Send + GcOrTrace> Gc<'gc, T> {
    /// Allocate a new object on the heap and track it.
    #[inline]
    pub fn new(scope: &GcScope<'gc>, data: T) -> Gc<'gc, T> {
        let ptr = unsafe {
            alloc_init(scope, Layout::new::<T>(), Self::VTABLE, |raw| {
                raw.cast::<T>().write(data);
            })
            .cast::<T>()
        };
        Self::from_ptr(ptr, PhantomData)
    }

    /// Allocate a new, zeroed `T` in place.
    ///
    /// # Safety
    ///
    /// `T` must be valid with a zeroed bit pattern
    #[inline]
    pub(crate) unsafe fn new_zeroed(scope: &GcScope<'gc>) -> Gc<'gc, T> {
        let ptr = unsafe {
            alloc_init(scope, Layout::new::<T>(), Self::VTABLE, |raw| {
                raw.cast::<T>().write_bytes(0, 1);
            })
            .cast::<T>()
        };
        Self::from_ptr(ptr, PhantomData)
    }
}

#[allow(private_bounds)]
impl<'gc, T: GcOrTrace + Send + Sync + 'static> Gc<'gc, T> {
    /// Convert a `Gc<T>` into a `Gc<dyn Any>`. This is a separate function
    /// since [`CoerceUnsized`](std::ops::CoerceUnsized) is unstable.
    pub fn into_any(this: Self) -> Gc<'gc, dyn Any + Send + Sync> {
        let any: NonNull<dyn Any + Send + Sync> = this.ptr;
        Gc {
            ptr: any,
            brand: this.brand,
        }
    }
}

#[allow(private_bounds)]
impl<'gc, T: GcOrTrace> Gc<'gc, T> {
    #[inline]
    pub(crate) fn object(&self) -> HeapObject {
        unsafe { HeapObject::from_data(self.ptr) }
    }
}

impl<'gc, T: ?Sized> Gc<'gc, T> {
    /// # Safety
    ///
    /// This function is not safe and basically useless for anything outside of
    /// the Trace proc macro's generated code.
    #[doc(hidden)]
    pub unsafe fn as_opaque(&self) -> HeapObject {
        unsafe { HeapObject::from_data(self.ptr) }
    }

    /// Determine if two Gc types share the same pointer (i.e. are equivalent).
    pub fn ptr_eq(lhs: &Self, rhs: &Self) -> bool {
        std::ptr::addr_eq(lhs.ptr.as_ptr(), rhs.ptr.as_ptr())
    }

    pub(crate) fn as_ptr(this: &Self) -> *mut T {
        this.ptr.as_ptr()
    }

    #[inline]
    pub(crate) fn into_raw(gc: Self) -> *mut T {
        gc.ptr.as_ptr()
    }

    #[inline]
    pub(crate) unsafe fn from_raw(ptr: *mut T) -> Self {
        debug_assert!(!ptr.is_null());
        let ptr = unsafe { NonNull::new_unchecked(ptr) };
        Self::from_ptr(ptr, PhantomData)
    }

    pub(crate) fn from_ptr(ptr: NonNull<T>, brand: Brand<'gc>) -> Self {
        Self { ptr, brand }
    }
}

impl<'gc> Gc<'gc, dyn Any + Send + Sync> {
    /// Attempt to downcase a `Gc<dyn Any>` into `T`, returning Self on
    /// failure.
    pub fn downcast<T: Any + Send + Sync>(self) -> Result<Gc<'gc, T>, Self> {
        if self.as_ref().is::<T>() {
            let ptr = self.ptr.cast::<T>();
            Ok(Gc {
                ptr,
                brand: self.brand,
            })
        } else {
            Err(self)
        }
    }
}

impl<'gc, T: ?Sized> Deref for Gc<'gc, T> {
    type Target = T;

    fn deref(&self) -> &T {
        unsafe { self.ptr.as_ref() }
    }
}

impl<'gc, T: ?Sized> AsRef<T> for Gc<'gc, T> {
    fn as_ref(&self) -> &T {
        self
    }
}

impl<'gc, T: ?Sized> fmt::Display for Gc<'gc, T>
where
    T: fmt::Display,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // self.fmt(fmt)
        self.as_ref().fmt(f)
    }
}

impl<'gc, T: ?Sized> fmt::Debug for Gc<'gc, T>
where
    T: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.as_ref().fmt(f)
    }
}

impl<'gc, T: ?Sized> Clone for Gc<'gc, T> {
    fn clone(&self) -> Gc<'gc, T> {
        *self
    }
}

impl<'gc, T: ?Sized> Copy for Gc<'gc, T> {}

impl<'gc, T: ?Sized + Hash> Hash for Gc<'gc, T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.as_ref().hash(state);
    }
}

impl<'gc, T: ?Sized + PartialEq> PartialEq for Gc<'gc, T> {
    fn eq(&self, other: &Self) -> bool {
        self.as_ref() == other.as_ref()
    }
}

impl<'gc, T: ?Sized + Eq> Eq for Gc<'gc, T> {}

unsafe impl<'gc, T: ?Sized + Send + Sync> Send for Gc<'gc, T> {}
unsafe impl<'gc, T: ?Sized + Send + Sync> Sync for Gc<'gc, T> {}

impl<T: GcOrTrace> Gc<'_, T> {
    pub(crate) const VTABLE: &'static VTable = &VTable {
        needs_finalize: T::needs_finalize_or_skip,
        visit_children: |this, visitor| unsafe {
            T::visit_or_recurse(&*(this as *const T), visitor);
        },
        finalize: |this| unsafe {
            T::finalize_or_skip(&mut *(this as *mut T));
        },
    };
}

unsafe impl<'gc, T: ?Sized> GcOrTrace for Gc<'gc, T> {
    fn needs_finalize_or_skip() -> bool {
        false
    }

    unsafe fn visit_or_recurse(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe { visitor(self.as_opaque()) }
    }

    unsafe fn finalize_or_skip(&mut self) {}
}

unsafe impl<L, R> Trace for Either<L, R>
where
    L: GcOrTrace,
    R: GcOrTrace,
{
    fn needs_finalize() -> bool {
        L::needs_finalize_or_skip() || R::needs_finalize_or_skip()
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            match self {
                Either::Left(inner) => inner.visit_or_recurse(visitor),
                Either::Right(inner) => inner.visit_or_recurse(visitor),
            }
        }
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            match self {
                Either::Left(inner) => inner.finalize_or_skip(),
                Either::Right(inner) => inner.finalize_or_skip(),
            }
        }
    }
}

#[define(name = "gc-header-size", lib = "(runtime (1))")]
pub fn gc_header_size() -> usize {
    HEADER_SIZE
}

/// Force a garbage collection pause.
///
/// Do not call this with a lock that a thread waits for in a scope: the pause waits
/// for that scope.
///
/// # Panics
///
/// If the thread is in a scope, or if no collector runs: see [`init_gc`].
#[cfg(not(feature = "async"))]
pub fn collect_garbage() {
    collect_garbage_sync();
}

/// Force a garbage collection pause.
///
/// Do not call this with a lock that a thread waits for in a scope: the pause waits
/// for that scope.
///
/// # Panics
///
/// If the thread is in a scope, or if no collector runs: see [`init_gc`].
#[cfg(feature = "async")]
pub async fn collect_garbage() {
    spawn_blocking(collect_garbage_sync).await.unwrap();
}

#[define(name = "collect-garbage", lib = "(runtime (1))")]
pub fn collect_garbage_bridge(_: &mut Mutator) {
    collect_garbage_sync();
}

/// Force a full garbage collection pause that also reclaims cycles and repairs
/// saturated reference counts.
///
/// Do not call this with a lock that a thread waits for in a scope: the pause waits
/// for that scope.
///
/// # Panics
///
/// If the thread is in a scope, or if no collector runs: see [`init_gc`].
#[cfg(not(feature = "async"))]
pub fn collect_cycles() {
    collect_cycles_sync();
}

/// Force a full garbage collection pause that also reclaims cycles and repairs
/// saturated reference counts.
///
/// Do not call this with a lock that a thread waits for in a scope: the pause waits
/// for that scope.
///
/// # Panics
///
/// If the thread is in a scope, or if no collector runs: see [`init_gc`].
#[cfg(feature = "async")]
pub async fn collect_cycles() {
    spawn_blocking(collect_cycles_sync).await.unwrap();
}

#[define(name = "collect-cycles", lib = "(runtime (1))")]
pub fn collect_cycles_bridge(_: &mut Mutator) {
    collect_cycles_sync();
}

/// `roots` are the values that the caller uses after the call.
#[cfg(all(test, not(feature = "async")))]
pub(crate) fn collect_garbage_outside(scope: &GcScope<'_>, roots: &dyn Trace) {
    unsafe { scope.outside(roots, |_| collect_garbage_sync()) }
}

/// `roots` are the values that the caller uses after the call.
#[cfg(all(test, not(feature = "async")))]
pub(crate) fn collect_cycles_outside(scope: &GcScope<'_>, roots: &dyn Trace) {
    unsafe { scope.outside(roots, |_| collect_cycles_sync()) }
}

#[doc(hidden)]
pub fn register_roots(roots: &'static dyn Roots) {
    heap().register_roots(roots);
}

/// The collector drops a skipped field after its borrow ends.
///
/// ```compile_fail
/// #[derive(scheme_rs::gc::Trace)]
/// struct Borrows<'a>(#[trace(skip)] &'a String);
/// ```
///
/// ```
/// #[derive(scheme_rs::gc::Trace)]
/// struct Owns(#[trace(skip)] String);
/// ```
#[cfg(doctest)]
struct SkippedFieldsBorrowNothing;

/// A write through a lock has no barrier, and a pause cannot see through a held
/// lock. So a lock is not `Trace`: a value that changes is in a [`ValueSlot`].
///
/// ```compile_fail,E0277
/// # use {scheme_rs::{gc::Trace, value::Value}, std::sync::Mutex};
/// #[derive(Trace)]
/// struct Locked<'gc>(Mutex<Value<'gc>>);
/// ```
///
/// ```compile_fail
/// # use {scheme_rs::{gc::Trace, value::Value}, std::sync::Mutex};
/// #[derive(Trace)]
/// struct Skipped<'gc>(#[trace(skip)] Mutex<Value<'gc>>);
/// ```
///
/// ```
/// # use {scheme_rs::{gc::{ValueSlot, Trace}}, std::sync::Mutex};
/// #[derive(Trace)]
/// struct Unlocked<'gc>(ValueSlot<'gc>, #[trace(skip)] Mutex<f64>);
/// ```
#[cfg(doctest)]
struct LocksAreNotTraced;

#[cfg(test)]
thread_local! {
    static ROOTS_MADE: Cell<usize> = const { Cell::new(0) };
}

/// How many values this thread has rooted.
#[cfg(all(test, not(feature = "async")))]
pub(crate) fn roots_made() -> usize {
    ROOTS_MADE.get()
}

/// Asserts that a pause finds `value` through a root. A pause can free the other
/// values of the caller.
#[cfg(test)]
pub(crate) fn assert_rooted<'gc>(scope: &GcScope<'gc>, name: &str, value: impl Into<Value<'gc>>) {
    let value = value.into();
    let object = value.object().unwrap();
    let mut rooted = false;
    unsafe {
        scope.outside(&value, |_| {
            let _stopped = stop_the_world();
            heap().for_each_root(&mut |root| rooted |= root == object);
        });
    }
    assert!(rooted, "{name} is not a root");
}

#[cfg(test)]
mod test {
    use crate::gc::*;
    use parking_lot::Mutex;
    use scheme_rs_gc::{Arena, RootedStatic};
    use std::{
        iter::{Repeat, repeat},
        sync::mpsc::channel,
        thread::{sleep, spawn},
        time::Duration,
    };

    #[test]
    #[should_panic(expected = "another heap")]
    fn a_handle_is_not_read_in_a_scope_of_another_heap() {
        let handle = heap()
            .mutator()
            .enter(|scope| Value::immediate_from(1).root(scope));
        let other = Box::leak(Box::new(Arena::new(1 << 20).unwrap()));
        other.mutator().enter(|scope| {
            handle.read(scope);
        });
    }

    #[test]
    #[should_panic(expected = "already in a GC scope")]
    fn a_shutdown_in_a_scope_panics() {
        _ = init_gc();
        heap().mutator().enter(|_| shutdown_gc());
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
    fn heap_array_reads_the_length_of_its_iterator_once() {
        let items = Grows {
            items: repeat(1),
            asked: Cell::new(false),
        };
        heap()
            .mutator()
            .enter(|scope| assert_eq!(heap_array(scope, items).len(), 1));
    }

    unsafe impl StaticRoot for Vec<Gc<'static, i32>> {
        type Scoped<'gc> = Vec<Gc<'gc, i32>>;
    }

    #[test]
    fn a_table_of_roots_is_locked_in_a_scope() {
        static TABLE: RootedStatic<Vec<Gc<'static, i32>>> =
            RootedStatic::new(|| Mutex::new(Vec::new()));
        heap()
            .mutator()
            .enter(|scope| with_rooted(scope, &TABLE, Vec::clear));

        let stopped = stop_the_world();
        let user = spawn(|| {
            heap()
                .mutator()
                .enter(|scope| with_rooted(scope, &TABLE, Vec::clear))
        });
        sleep(Duration::from_millis(50));
        let (done_tx, done) = channel();
        spawn(move || {
            TABLE.visit_roots(&mut |_| ());
            done_tx.send(()).unwrap();
        });
        let visited = done.recv_timeout(Duration::from_secs(5));
        drop(stopped);
        user.join().unwrap();
        assert!(visited.is_ok(), "a pause waits for the lock of a table");
    }
}

#[cfg(test)]
mod needs_finalize_tests {
    use super::*;
    #[cfg(not(feature = "async"))]
    use crate::{ast::ImportPolicy, env::TopLevelEnvironment};
    use crate::{
        lists::Pair,
        num::{FloatObject, IntegerObject, SharedObject},
        proc::RustContinuation,
        strings::SchemeString,
        value::Cell as SchemeCell,
    };
    use std::sync::Arc;

    fn flag<T: GcOrTrace>() -> bool {
        (Gc::<T>::VTABLE.needs_finalize)()
    }

    #[derive(Trace)]
    struct Edges<'gc> {
        _next: Option<Gc<'gc, Edges<'gc>>>,
        _value: ValueSlot<'gc>,
        _record: SchemeString<'gc>,
        _other: Gc<'gc, String>,
    }

    #[derive(Trace)]
    enum EdgeKinds<'gc> {
        _Unnamed(Gc<'gc, String>),
        _Named { _edge: Gc<'gc, String> },
        _Unit,
    }

    #[derive(Trace)]
    struct SkipsPlain<'gc>(Gc<'gc, String>, #[trace(skip)] NonNull<()>);

    #[derive(Trace)]
    enum SkipsPlainKinds<'gc> {
        _Edge(Gc<'gc, String>),
        _Plain(#[trace(skip)] NonNull<()>),
    }

    #[derive(Trace)]
    struct SkipsDrop<'gc>(#[trace(skip)] Arc<()>, Gc<'gc, String>);

    #[derive(Trace)]
    enum SkipsDropKinds<'gc> {
        _Owned {
            #[trace(skip)]
            _owned: Arc<()>,
        },
        _Edge(Gc<'gc, String>),
    }

    #[derive(Trace)]
    struct Unit;

    #[derive(Trace)]
    struct UnitWithDrop;

    impl Drop for UnitWithDrop {
        fn drop(&mut self) {}
    }

    #[derive(Trace)]
    struct Generic<T>(T);

    #[derive(Trace)]
    enum GenericKinds<T> {
        _Some(T),
    }

    /// Says nothing about its finalizer.
    struct Silent;

    unsafe impl Trace for Silent {
        unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}
        unsafe fn finalize(&mut self) {}
    }

    #[test]
    fn a_derived_type_with_only_edges_and_plain_data_is_not_finalized() {
        assert!(!flag::<Edges>());
        assert!(!flag::<EdgeKinds>());
        assert!(!flag::<SkipsPlain>());
        assert!(!flag::<SkipsPlainKinds>());
        assert!(!flag::<Unit>());
        assert!(!flag::<Generic<usize>>());
        assert!(!flag::<GenericKinds<usize>>());
        assert!(!flag::<Gc<String>>());
        assert!(!flag::<Option<Gc<String>>>());
        assert!(!flag::<Either<Gc<String>, usize>>());
        assert!(!flag::<RustContinuation>());
        assert!(!flag::<Pair>());
        assert!(!flag::<IntegerObject>());
        assert!(!flag::<FloatObject>());
    }

    #[test]
    fn a_derived_type_is_finalized_if_a_field_is() {
        assert!(flag::<SkipsDrop>());
        assert!(flag::<SkipsDropKinds>());
        assert!(flag::<UnitWithDrop>());
        assert!(flag::<Generic<String>>());
        assert!(flag::<GenericKinds<String>>());
        assert!(flag::<Generic<Silent>>());
        assert!(flag::<Vec<Gc<String>>>());
        assert!(flag::<Either<String, usize>>() && flag::<Either<usize, String>>());
        assert!(flag::<RootedValue>());
        assert!(flag::<SharedObject>());
    }

    #[test]
    fn a_new_cell_is_not_finalized() {
        heap().mutator().enter(|scope| {
            let cell = SchemeCell::new(scope, Value::null());
            let object = cell.into_value().object().unwrap();
            assert!(!unsafe { object.needs_finalize() });
        });
    }

    /// The flags of the objects that `code` gives.
    #[cfg(not(feature = "async"))]
    fn flags(code: &str) -> Vec<bool> {
        let m = &mut Runtime::handle().mutator();
        let values = TopLevelEnvironment::new_repl()
            .eval(m, ImportPolicy::Allow, code)
            .unwrap();
        m.enter(|scope| {
            values
                .iter()
                .map(|value| unsafe { value.read(scope).object().unwrap().needs_finalize() })
                .collect()
        })
    }

    #[cfg(not(feature = "async"))]
    #[test]
    fn scheme_objects_that_hold_only_values_are_not_finalized() {
        let code = "(import (rnrs))
                    (define-record-type point (fields x (mutable y)))
                    (define-record-type point3 (parent point) (fields z))
                    (define-record-type empty)
                    (define (adder n) (lambda (m) (+ n m)))
                    (values (cons 1 2) '(1) (adder 1) car (vector 1 \"a\") (vector)
                            (make-point 1 2) (make-point3 1 2 \"a\") (make-empty)
                            (expt 2 100) (- (expt 2 100000)) (greatest-fixnum) 1e300
                            (string #\\a))";
        assert_eq!(flags(code), [false; 14]);
    }

    #[cfg(not(feature = "async"))]
    #[test]
    fn scheme_objects_that_own_memory_are_finalized() {
        let code = "(import (rnrs))
                    (define-record-type point)
                    (values (make-bytevector 1 0) (make-eq-hashtable)
                            (current-output-port) 1/3 1+2i
                            (record-type-descriptor point))";
        assert_eq!(flags(code), [true; 6]);
    }
}

#[cfg(all(test, feature = "barrier_count", not(feature = "async")))]
mod barrier_tests {
    use crate::{ast::ImportPolicy, env::TopLevelEnvironment, runtime::Runtime};
    use scheme_rs_gc::barrier_count;

    /// Runs `setup`, then counts the barriers while `code` runs.
    fn barriers_during(setup: &str, code: &str) -> usize {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.eval(m, ImportPolicy::Allow, "(import (rnrs))").unwrap();
        env.eval(m, ImportPolicy::Allow, setup).unwrap();
        let before = barrier_count();
        env.eval(m, ImportPolicy::Allow, code).unwrap();
        barrier_count() - before
    }

    const N: usize = 100;
    const LOOP: &str = "(do ((i 0 (+ i 1))) ((= i 100)) (step!))";

    #[test]
    fn set_on_a_global_reaches_the_barrier() {
        let setup = "(define g 0) (define (step!) (set! g (+ g 1)))";
        assert!(barriers_during(setup, LOOP) >= N);
    }

    #[test]
    fn set_on_a_captured_variable_reaches_the_barrier() {
        let setup = "(define step!
                       (let ((n 0))
                         (lambda () (set! n (+ n 1)))))";
        assert!(barriers_during(setup, LOOP) >= N);
    }

    #[test]
    fn a_record_mutator_reaches_the_barrier() {
        let setup = "(define-record-type counter (fields (mutable n)))
                     (define c (make-counter 0))
                     (define (step!) (counter-n-set! c (+ (counter-n c) 1)))";
        assert!(barriers_during(setup, LOOP) >= N);
    }
}
