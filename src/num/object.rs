//! The heap objects of the numbers that do not fit in a
//! [`Value`](crate::value::Value).
// This entire module is temporary and sloppy,
// and it is hopefully temporary until malachite exposes an API to allow us
// using our memory arena with malachite limb ops.

use std::{alloc::Layout, cmp::Ordering, marker::PhantomData, slice, sync::Arc};

use malachite::{Integer, Natural, platform::Limb};

use super::{Number, NumberInner, NumberRepr, SimpleNumber};
use crate::gc::{Gc, GcScope, Trace, alloc_init};

#[derive(Copy, Clone)]
enum Kind {
    Integer,
    Float,
    Shared,
}

/// The start of an object of each kind.
#[repr(C, align(16))]
pub(crate) struct NumberObject {
    kind: Kind,
}

/// An integer. Its digits follow, the least significant first.
#[derive(Trace)]
#[repr(C, align(16))]
pub(crate) struct IntegerObject {
    #[trace(skip)]
    kind: Kind,
    non_negative: bool,
    len: usize,
    #[trace(skip)]
    digits: [Limb; 0],
}

#[derive(Trace)]
#[repr(C, align(16))]
pub(crate) struct FloatObject {
    #[trace(skip)]
    kind: Kind,
    value: f64,
}

/// A fraction or a complex number.
#[derive(Trace)]
#[repr(C, align(16))]
pub(crate) struct SharedObject {
    #[trace(skip)]
    kind: Kind,
    #[trace(skip)]
    number: Arc<NumberInner>,
}

impl IntegerObject {
    fn new<'gc>(scope: &GcScope<'gc>, integer: &Integer) -> Gc<'gc, Self> {
        let digits = integer.unsigned_abs_ref().as_limbs_asc();
        let (layout, _) = Layout::new::<Self>()
            .extend(Layout::for_value(digits))
            .unwrap();
        let non_negative = *integer >= 0;

        unsafe {
            let object = alloc_init(scope, layout.pad_to_align(), Gc::<Self>::VTABLE, |raw| {
                let object = raw.cast::<Self>();
                object.write(Self {
                    kind: Kind::Integer,
                    non_negative,
                    len: digits.len(),
                    digits: [],
                });
                (&raw mut (*object.as_ptr()).digits)
                    .cast::<Limb>()
                    .copy_from_nonoverlapping(digits.as_ptr(), digits.len());
            })
            .cast::<Self>();

            Gc::from_ptr(object, PhantomData)
        }
    }
}

impl NumberObject {
    /// The caller owns the reference count of the object.
    pub(crate) fn alloc(scope: &GcScope<'_>, number: Number) -> *mut Self {
        let integer = |integer| Gc::into_raw(IntegerObject::new(scope, integer)).cast();
        match number.0 {
            NumberRepr::Fixnum(fixnum) => integer(&Integer::from(fixnum)),
            NumberRepr::Flonum(value) => {
                let kind = Kind::Float;
                Gc::into_raw(Gc::new(scope, FloatObject { kind, value })).cast()
            }
            NumberRepr::Heap(number) => match &*number {
                NumberInner::Simple(SimpleNumber::BigInteger(big)) => integer(big),
                _ => {
                    let kind = Kind::Shared;
                    Gc::into_raw(Gc::new(scope, SharedObject { kind, number })).cast()
                }
            },
        }
    }

    /// # Safety
    ///
    /// `this` is from `alloc`, and the object is live for `'a`.
    #[inline]
    pub(crate) unsafe fn read<'a>(this: *const Self) -> NumberRef<'a> {
        unsafe {
            match (*this).kind {
                Kind::Integer => {
                    let this = this.cast::<IntegerObject>();
                    let digits = (&raw const (*this).digits).cast();
                    NumberRef::Integer(IntegerRef {
                        non_negative: (*this).non_negative,
                        digits: slice::from_raw_parts(digits, (*this).len),
                    })
                }
                Kind::Float => NumberRef::Float((*this.cast::<FloatObject>()).value),
                Kind::Shared => NumberRef::Shared(&(*this.cast::<SharedObject>()).number),
            }
        }
    }
}

/// A number object, read in place.
pub(crate) enum NumberRef<'a> {
    // This complex-ness is due to malachite not being able to operate on our
    // memory. Hopefully we can get that merged upstream, and we can simplify
    // the operations and representation significantly.
    Integer(IntegerRef<'a>),
    Float(f64),
    Shared(&'a Arc<NumberInner>),
}

#[derive(PartialEq, Eq)]
pub(crate) struct IntegerRef<'a> {
    non_negative: bool,
    /// The last one is not 0.
    digits: &'a [Limb],
}

impl From<NumberRef<'_>> for Number {
    fn from(number: NumberRef<'_>) -> Self {
        match number {
            NumberRef::Integer(IntegerRef {
                non_negative,
                digits,
            }) => Self::from(Integer::from_sign_and_abs(
                non_negative,
                Natural::from_limbs_asc(digits),
            )),
            NumberRef::Float(value) => Self(NumberRepr::Flonum(value)),
            NumberRef::Shared(number) => Self(NumberRepr::Heap(number.clone())),
        }
    }
}

impl Ord for IntegerRef<'_> {
    fn cmp(&self, rhs: &Self) -> Ordering {
        let cmp_digits = |lhs: &[Limb], rhs: &[Limb]| {
            (lhs.len().cmp(&rhs.len())).then_with(|| lhs.iter().rev().cmp(rhs.iter().rev()))
        };
        match (self.non_negative, rhs.non_negative) {
            (true, true) => cmp_digits(self.digits, rhs.digits),
            (false, false) => cmp_digits(rhs.digits, self.digits),
            (lhs, rhs) => lhs.cmp(&rhs),
        }
    }
}

impl PartialOrd for IntegerRef<'_> {
    fn partial_cmp(&self, rhs: &Self) -> Option<Ordering> {
        Some(self.cmp(rhs))
    }
}

#[cfg(test)]
mod tests {
    use std::array;

    use malachite::{base::num::arithmetic::traits::Pow, rational::Rational};
    use rand::{Rng, SeedableRng, rngs::StdRng};

    use super::*;
    use crate::{
        exceptions::Exception,
        num::{
            add_prim, div_prim, equal_prim, greater_equal_prim, greater_prim, lesser_equal_prim,
            lesser_prim, mul_prim, sub_prim,
        },
        runtime::Runtime,
        value::Value,
    };

    /// Checks the operations on `lhs` and `rhs`, through values, against `malachite`.
    fn check(scope: &GcScope<'_>, lhs: &Integer, rhs: &Integer) {
        let [l, r] = [lhs, rhs].map(|integer| Value::new(scope, integer.clone()));
        let args = || [l, r];
        let assert_is = |result: Result<Number, Exception>, expected: Integer| {
            let result = Value::new(scope, result.unwrap());
            let fits = i64::try_from(&expected).is_ok_and(|n| (-1 << 61..1 << 61).contains(&n));
            assert_eq!(result.number_ref().is_none(), fits);
            assert!(result.eqv(&Value::new(scope, expected.clone())));
            assert!(Integer::try_from(&result).unwrap() == expected);
        };
        assert_is(add_prim(args()), lhs + rhs);
        assert_is(sub_prim(&l, [r]), lhs - rhs);
        assert_is(sub_prim(&l, []), -lhs);
        assert_is(mul_prim(args()), lhs * rhs);
        assert_is(add_prim([l]), lhs.clone());
        // Back to what was there.
        let sum = Value::new(scope, add_prim(args()).unwrap());
        assert_is(sub_prim(&sum, [l]), rhs.clone());
        if *rhs != 0 {
            let product = Value::new(scope, mul_prim(args()).unwrap());
            assert_is(div_prim(&product, [r]), lhs.clone());
            let ratio = Value::new(scope, div_prim(&l, [r]).unwrap());
            let expected = SimpleNumber::from(Rational::from_integers_ref(lhs, rhs));
            assert!(ratio.eqv(&Value::new(scope, expected)));
        }

        let order = lhs.cmp(rhs);
        assert_eq!(l.eqv(&r), order.is_eq());
        assert_eq!(equal_prim(args()).unwrap(), order.is_eq());
        assert_eq!(lesser_prim(args()).unwrap(), order.is_lt());
        assert_eq!(greater_prim(args()).unwrap(), order.is_gt());
        assert_eq!(lesser_equal_prim(args()).unwrap(), order.is_le());
        assert_eq!(greater_equal_prim(args()).unwrap(), order.is_ge());
    }

    fn random_integer(rng: &mut StdRng, len: usize) -> Integer {
        // Digits of only zeros or only ones make long carries.
        let digits = (0..len).map(|_| match rng.random_range(0..4) {
            0 => 0,
            1 => Limb::MAX,
            _ => rng.random(),
        });
        let abs = Natural::from_owned_limbs_asc(digits.collect());
        Integer::from_sign_and_abs(rng.random(), abs)
    }

    #[test]
    fn arithmetic_agrees_with_malachite() {
        let mut rng = StdRng::seed_from_u64(1);
        Runtime::handle().mutator().enter(|scope| {
            for (max_len, count) in [(3, 1000), (40, 200), (3000, 10)] {
                for _ in 0..count {
                    let [lhs, rhs] = array::from_fn(|_| {
                        let len = rng.random_range(1..=max_len);
                        random_integer(&mut rng, len)
                    });
                    let near = &lhs + Integer::from(rng.random_range(-2..=2));
                    for rhs in [&rhs, &near, &-&lhs] {
                        check(scope, &lhs, rhs);
                    }
                }
            }
        });
    }

    #[test]
    fn a_carry_goes_through_each_digit() {
        Runtime::handle().mutator().enter(|scope| {
            for len in [1, 2, 63, 1023, 1024, 3000] {
                let power = Integer::from(2).pow(64 * len);
                let ones = &power - Integer::from(1);
                for (lhs, rhs) in [(&ones, 1), (&power, -1), (&-&ones, -1), (&-&power, 1)] {
                    check(scope, lhs, &Integer::from(rhs));
                }
                check(scope, &ones, &ones);
                check(scope, &ones, &-&power);
            }
        });
    }
}
