use arc_swap::ArcSwapAny;

use crate::{
    gc::{Gc, HeapObject, Trace},
    records::{Embeddable, Embedded},
    registry::define,
    value::{UnpackedValue, Value},
};
use std::ptr;

#[derive(Debug, Embeddable)]
#[scheme(name = "%atomic-box", opaque = true, sealed = true)]
pub struct AtomicBox {
    inner: ArcSwapAny<Gc<Value>>,
}

unsafe impl Trace for AtomicBox {
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {
        // Same reasoning as Arc (gc/mod.rs:722): we cannot visit children
        // for a Gc managed by ArcSwap, as it may lead to situations where
        // we incorrectly decrement a child twice.
    }

    unsafe fn finalize(&mut self) {
        unsafe {
            ptr::drop_in_place(self as *mut Self);
        }
    }
}

#[define(name = "atomic-box?", lib = "(srfi :230)")]
pub fn atomic_box_p(obj: Value) -> bool {
    obj.cast::<Embedded<AtomicBox>>().is_some()
}

#[define(name = "make-atomic-box", lib = "(srfi :230)")]
pub fn make_atomic_box(val: Value) -> AtomicBox {
    AtomicBox {
        inner: ArcSwapAny::new(Gc::new(val.clone())),
    }
}

#[define(name = "atomic-box-ref", lib = "(srfi :230)")]
pub fn atomic_box_ref(ab: Embedded<AtomicBox>) -> Value {
    let guard = ab.inner.load();
    Value::clone(&guard)
}

#[define(name = "atomic-box-set!", lib = "(srfi :230)")]
pub fn atomic_box_set(ab: Embedded<AtomicBox>, new_val: Value) {
    ab.inner.store(Gc::new(new_val));
}

#[define(name = "atomic-box-swap!", lib = "(srfi :230)")]
pub fn atomic_box_swap(ab: Embedded<AtomicBox>, new_val: Value) -> Value {
    let old = ab.inner.swap(Gc::new(new_val));
    Value::clone(&old)
}

#[define(name = "atomic-box-compare-and-swap!", lib = "(srfi :230)")]
pub fn atomic_box_compare_and_swap(
    ab: Embedded<AtomicBox>,
    expected: Value,
    desired: Value,
) -> Value {
    // Two objects can hold the same number.
    let expected_bits = Value::as_raw(&expected);
    let desired_gc = Gc::new(desired);
    let prev = ab.inner.rcu(|current| {
        let matches = match (&*current.unpacked_ref(), &*expected.unpacked_ref()) {
            (UnpackedValue::Number(cur), UnpackedValue::Number(expected)) => cur.eq(expected),
            _ => Value::as_raw(current) == expected_bits,
        };
        if matches {
            desired_gc.clone()
        } else {
            current.clone()
        }
    });
    Value::clone(&prev)
}
