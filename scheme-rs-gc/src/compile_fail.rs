//! Tests that scoped references and non-`Send` arrays are rejected at compile time.

/// ```compile_fail,E0277
/// use std::{cell::Cell, thread};
///
/// use scheme_rs_gc::HeapArray;
///
/// fn send(array: HeapArray<Cell<usize>>) {
///     thread::spawn(move || drop(array));
/// }
///
/// fn main() {}
/// ```
struct ArrayOfCellsSent;

/// ```compile_fail,E0277
/// use std::thread;
///
/// use scheme_rs_gc::{GcScope, Mutator};
///
/// fn use_scope(_: &GcScope<'_>) {}
///
/// fn share(m: &mut Mutator) {
///     m.enter(|scope| {
///         thread::scope(|s| {
///             s.spawn(|| use_scope(scope));
///         })
///     });
/// }
///
/// fn main() {}
/// ```
struct ScopeInScopedThread;

/// ```compile_fail,E0521
/// use scheme_rs_gc::{GcScope, HeapArray, HeapSlot, Mutator};
///
/// fn array<'gc>(scope: &GcScope<'gc>) -> HeapArray<'gc, usize> {
///     HeapArray::from_iter(scope, [1]).unwrap()
/// }
///
/// fn mix(a: &mut Mutator, b: &mut Mutator) {
///     a.enter(|a| {
///         let slot = unsafe { HeapSlot::new(array(a)) };
///         let parent = HeapArray::from_iter(a, [slot]).unwrap();
///         b.enter(|b| parent[0].set(b, parent.object(), array(a)));
///     });
/// }
///
/// fn main() {}
/// ```
struct SlotSetInAnotherScope;

/// ```compile_fail,E0521
/// use std::marker::PhantomData;
///
/// use scheme_rs_gc::{GcScope, Mutator};
///
/// struct Value<'gc>(PhantomData<fn(&'gc ()) -> &'gc ()>);
///
/// fn value<'gc>(_: &GcScope<'gc>) -> Value<'gc> {
///     Value(PhantomData)
/// }
///
/// fn mix(a: &mut Mutator, b: &mut Mutator) {
///     a.enter(|a| {
///         b.enter(|b| {
///             let _ = vec![value(a), value(b)];
///         })
///     });
/// }
///
/// fn main() {}
/// ```
struct TwoScopesInOneVec;

/// ```compile_fail
/// use std::marker::PhantomData;
///
/// use scheme_rs_gc::{GcScope, Mutator};
///
/// struct Value<'gc>(PhantomData<fn(&'gc ()) -> &'gc ()>);
///
/// fn value<'gc>(_: &GcScope<'gc>) -> Value<'gc> {
///     Value(PhantomData)
/// }
///
/// fn escape(m: &mut Mutator) {
///     m.enter(|scope| value(scope));
/// }
///
/// fn main() {}
/// ```
struct ValueOutOfEnter;
