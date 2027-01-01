use crate::{
    gc::{GcScope, Trace, ValueSlot},
    records::{Embeddable, Embedded},
    registry::define,
    value::Value,
};

#[derive(Debug, Embeddable, Trace)]
#[scheme(name = "%atomic-box", opaque = true, sealed = true)]
pub struct AtomicBox<'gc> {
    inner: ValueSlot<'gc>,
}

#[define(name = "atomic-box?", lib = "(srfi :230)")]
pub fn atomic_box_p(obj: Value) -> bool {
    obj.cast::<Embedded<AtomicBox>>().is_some()
}

#[define(name = "make-atomic-box", lib = "(srfi :230)")]
pub fn make_atomic_box<'gc>(
    scope: &GcScope<'gc>,
    val: Value<'gc>,
) -> Embedded<'gc, AtomicBox<'static>> {
    Embedded::new(
        scope,
        AtomicBox {
            inner: unsafe { ValueSlot::new(val) },
        },
    )
}

#[define(name = "atomic-box-ref", lib = "(srfi :230)")]
pub fn atomic_box_ref<'gc>(ab: Embedded<'gc, AtomicBox<'static>>) -> Value<'gc> {
    ab.inner.get()
}

#[define(name = "atomic-box-set!", lib = "(srfi :230)")]
pub fn atomic_box_set<'gc>(
    scope: &GcScope<'gc>,
    ab: Embedded<'gc, AtomicBox<'static>>,
    new_val: Value<'gc>,
) {
    ab.inner.set(scope, ab.object(), new_val);
}

#[define(name = "atomic-box-swap!", lib = "(srfi :230)")]
pub fn atomic_box_swap<'gc>(
    scope: &GcScope<'gc>,
    ab: Embedded<'gc, AtomicBox<'static>>,
    new_val: Value<'gc>,
) -> Value<'gc> {
    ab.inner.replace(scope, ab.object(), new_val)
}

#[define(name = "atomic-box-compare-and-swap!", lib = "(srfi :230)")]
pub fn atomic_box_compare_and_swap<'gc>(
    scope: &GcScope<'gc>,
    ab: Embedded<'gc, AtomicBox<'static>>,
    expected: Value<'gc>,
    desired: Value<'gc>,
) -> Value<'gc> {
    ab.inner
        .compare_exchange(scope, ab.object(), expected, desired)
}
