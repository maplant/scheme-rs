//! Scheme numerical tower.
//!
//! For more detailed information about the scheme numerical tower from the
//! language perspective, please [refer to the language reference](www.scheme.rs/Language Reference/#numeric-tower).
//!
//! The core numeric value for scheme-rs is [`Number`], which is a reference
//! counted numeric value that can be any of the following types:
//!
//! - **Fixnum**: [a signed 64-bit integer](std::i64),
//! - **Big num**: an [arbitrary-precision integer](malachite::Integer),
//! - **Rational**: an
//!   [arbitrary-precision rational](malachite::rational::Rational),
//! - **Flonum**: an [64-bit IEEE float point number](std::f64) (aka a Real), or
//! - **Complex**: a pair of two of any of the previous value types.
//!
//! `Number` implements all of the expected Rust operators, including [`Neg`],
//! [`Add`], [`Mul`], [`Sub`], [`Div`], [`Rem`], [`PartialEq`], and
//! [`PartialOrd`], while also inheriting all of the issues of IEEE floating
//! point numbers such as [NaN not being equal to itself](https://en.wikipedia.org/wiki/NaN#Comparison_with_NaN)
//! and therefore being unable to implement [`Eq`]. To get around these issues
//! in cases where it is desirable to have strict equivalent for `Number` types,
//! such as when `Number` is a key in a hash table, the [`eqv`](Number::eqv)
//! method is provided, for which NaNs are treated as equivalent.

mod object;

use crate::{
    Either,
    exceptions::Exception,
    gc::{GcScope, Trace},
    lists::iter,
    ports::{Session, poll_immediate, with_text},
    registry::define,
    strings::SchemeString,
    syntax::{
        Span,
        lex::{Lexer, Number as LexNumber},
    },
    value::{IntoValue, Value, ValueType},
};
use malachite::{
    Integer,
    base::{
        num::{
            arithmetic::traits::{FloorSqrt, Mod, Parity, Pow},
            conversion::traits::{ConvertibleFrom, RoundingFrom, WrappingFrom},
            logic::traits::SignificantBits,
        },
        rounding_modes::RoundingMode,
    },
    rational::Rational,
};
use num::ToPrimitive;
use scheme_rs_macros::{maybe_async, maybe_await};
use std::{
    borrow::Cow,
    cmp::Ordering,
    fmt,
    hash::{Hash, Hasher},
    ops::{Add, Div, Mul, Neg, Rem, Sub},
    sync::Arc,
};

#[cfg(test)]
pub(crate) use object::{FloatObject, IntegerObject, SharedObject};
pub(crate) use object::{IntegerRef, NumberObject, NumberRef};

#[derive(Clone)]
pub enum NumberInner {
    Simple(SimpleNumber),
    Complex(ComplexNumber),
}

#[derive(Clone)]
pub(crate) enum NumberRepr {
    Fixnum(i64),
    Flonum(f64),
    /// A complex number, a fraction, or an integer that does not fit in an `i64`
    Heap(Arc<NumberInner>),
}

/// Scheme numeric type.
#[derive(Clone, Trace)]
pub struct Number(#[trace(skip)] pub(crate) NumberRepr);

macro_rules! number_dispatch_method {
    ( $func:ident ) => {
        pub fn $func(&self) -> Self {
            match &*self.as_inner_ref() {
                NumberInner::Simple(simple) => Number::from(simple.$func()),
                NumberInner::Complex(complex) => Number::from(complex.$func()),
            }
        }
    };
}

impl Number {
    pub fn as_inner_ref(&self) -> Cow<'_, NumberInner> {
        match &self.0 {
            NumberRepr::Fixnum(fixed) => {
                Cow::Owned(NumberInner::Simple(SimpleNumber::Fixnum(*fixed)))
            }
            NumberRepr::Flonum(flo) => Cow::Owned(NumberInner::Simple(SimpleNumber::Flonum(*flo))),
            NumberRepr::Heap(inner) => Cow::Borrowed(inner.as_ref()),
        }
    }

    pub fn as_simple(&self) -> Option<Cow<'_, SimpleNumber>> {
        match &self.0 {
            NumberRepr::Fixnum(fixed) => Some(Cow::Owned(SimpleNumber::Fixnum(*fixed))),
            NumberRepr::Flonum(flo) => Some(Cow::Owned(SimpleNumber::Flonum(*flo))),
            NumberRepr::Heap(inner) if let NumberInner::Simple(simple) = inner.as_ref() => {
                Some(Cow::Borrowed(simple))
            }
            NumberRepr::Heap(_) => None,
        }
    }

    pub fn as_complex(&self) -> Option<Cow<'_, ComplexNumber>> {
        match &self.0 {
            NumberRepr::Heap(inner) if let NumberInner::Complex(complex) = inner.as_ref() => {
                Some(Cow::Borrowed(complex))
            }
            _ => None,
        }
    }

    pub fn is_zero(&self) -> bool {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => simple.is_zero(),
            NumberInner::Complex(complex) => complex.re.is_zero() && complex.im.is_zero(),
        }
    }

    pub fn is_integer(&self) -> bool {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => simple.is_integer(),
            NumberInner::Complex(complex) => {
                complex.im.is_exact() && complex.im.is_zero() && complex.re.is_integer()
            }
        }
    }

    pub fn is_rational(&self) -> bool {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => simple.is_rational(),
            NumberInner::Complex(complex) => {
                complex.im.is_exact() && complex.im.is_zero() && complex.re.is_rational()
            }
        }
    }

    pub fn is_real(&self) -> bool {
        match &*self.as_inner_ref() {
            NumberInner::Simple(_) => true,
            NumberInner::Complex(complex) => complex.im.is_exact() && complex.im.is_zero(),
        }
    }

    pub fn is_integer_valued(&self) -> bool {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => simple.is_integer(),
            NumberInner::Complex(complex) => complex.im.is_zero() && complex.re.is_integer(),
        }
    }

    pub fn is_rational_valued(&self) -> bool {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => simple.is_rational(),
            NumberInner::Complex(complex) => complex.im.is_zero() && complex.re.is_rational(),
        }
    }

    pub fn is_real_valued(&self) -> bool {
        match &*self.as_inner_ref() {
            NumberInner::Simple(_) => true,
            NumberInner::Complex(complex) => complex.im.is_zero(),
        }
    }

    /// All numbers are complex!
    pub fn is_complex(&self) -> bool {
        true
    }

    pub fn is_exact(&self) -> bool {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => simple.is_exact(),
            NumberInner::Complex(complex) => complex.im.is_exact() && complex.re.is_exact(),
        }
    }

    pub fn is_inexact(&self) -> bool {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => !simple.is_exact(),
            NumberInner::Complex(complex) => !complex.im.is_exact() || !complex.re.is_exact(),
        }
    }

    pub fn inexact(self) -> Number {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => Number::from(simple.inexact()),
            NumberInner::Complex(complex) => Number::from(complex.inexact()),
        }
    }

    pub fn exact(self) -> Number {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => Number::from(simple.exact()),
            NumberInner::Complex(complex) => Number::from(complex.exact()),
        }
    }

    pub fn pow(&self, rhs: &Number) -> Result<Number, Exception> {
        match (&*self.as_inner_ref(), &*rhs.as_inner_ref()) {
            (NumberInner::Simple(base), NumberInner::Simple(exp)) => {
                Ok(Number::from(base.pow(exp)?))
            }
            (NumberInner::Simple(base), NumberInner::Complex(exp)) => Ok(Number::from(
                ComplexNumber::new(base.clone(), SimpleNumber::zero()).powc(exp),
            )),
            (NumberInner::Complex(base), NumberInner::Simple(exp)) => Ok(Number::from(
                base.powc(&ComplexNumber::new(exp.clone(), SimpleNumber::zero())),
            )),
            (NumberInner::Complex(base), NumberInner::Complex(exp)) => {
                Ok(Number::from(base.powc(exp)))
            }
        }
    }

    number_dispatch_method!(exp);
    number_dispatch_method!(ln);
    number_dispatch_method!(sqrt);
    number_dispatch_method!(sin);
    number_dispatch_method!(cos);
    number_dispatch_method!(tan);
    // number_dispatch_method!(sinh);
    // number_dispatch_method!(cosh);
    // number_dispatch_method!(tanh);
    number_dispatch_method!(asin);
    number_dispatch_method!(acos);
    number_dispatch_method!(atan);

    /// Whether both are the same Rust number. For eq?, see [`Value::eq`].
    #[allow(clippy::should_implement_trait)]
    pub fn eq(&self, rhs: &Number) -> bool {
        match (&self.0, &rhs.0) {
            (NumberRepr::Fixnum(lhs), NumberRepr::Fixnum(rhs)) => *lhs == *rhs,
            (NumberRepr::Flonum(lhs), NumberRepr::Flonum(rhs)) => lhs.to_bits() == rhs.to_bits(),
            (NumberRepr::Heap(lhs), NumberRepr::Heap(rhs)) => Arc::ptr_eq(lhs, rhs),
            _ => false,
        }
    }

    pub fn eq_hash<H: Hasher>(&self, state: &mut H) {
        self.hash(state);
    }

    pub fn eqv(&self, rhs: &Self) -> bool {
        match (&*self.as_inner_ref(), &*rhs.as_inner_ref()) {
            (NumberInner::Simple(lhs), NumberInner::Simple(rhs)) => lhs.eqv(rhs),
            (NumberInner::Complex(lhs), NumberInner::Complex(rhs)) => {
                lhs.re.eqv(&rhs.re) && lhs.im.eqv(&rhs.im)
            }
            _ => false,
        }
    }

    pub fn eqv_hash<H: Hasher>(&self, state: &mut H) {
        self.hash(state)
    }
}

impl From<NumberInner> for Number {
    fn from(value: NumberInner) -> Self {
        match value {
            NumberInner::Simple(simple) => Self::from(simple),
            NumberInner::Complex(complex) => Self::from(complex),
        }
    }
}

impl<T> From<T> for Number
where
    SimpleNumber: From<T>,
{
    fn from(simple_number: T) -> Self {
        match SimpleNumber::from(simple_number) {
            SimpleNumber::Fixnum(fix) => Self(NumberRepr::Fixnum(fix)),
            SimpleNumber::Flonum(flo) => Self(NumberRepr::Flonum(flo)),
            SimpleNumber::BigInteger(big) if let Ok(fix) = i64::try_from(&big) => {
                Self(NumberRepr::Fixnum(fix))
            }
            SimpleNumber::Rational(ratio) if *ratio.denominator_ref() == 1u32 => Self::from(
                Integer::from_sign_and_abs(ratio >= 0u32, ratio.into_numerator()),
            ),
            simple_number => Self(NumberRepr::Heap(Arc::new(NumberInner::Simple(
                simple_number,
            )))),
        }
    }
}

macro_rules! impl_simple_number_int_conversion_for_num {
    ($ty:ty) => {
        impl TryFrom<&Number> for $ty {
            type Error = Exception;

            fn try_from(num: &Number) -> Result<$ty, Self::Error> {
                match &*num.as_inner_ref() {
                    NumberInner::Simple(simple) => simple.try_into(),
                    NumberInner::Complex(complex)
                        if complex.im.is_exact() && complex.im.is_zero() =>
                    {
                        <$ty as TryFrom<&SimpleNumber>>::try_from(&complex.re)
                    }
                    _ => Err(Exception::conversion_error(stringify!($ty), "complex")),
                }
            }
        }

        impl TryFrom<Number> for $ty {
            type Error = Exception;

            fn try_from(num: Number) -> Result<$ty, Self::Error> {
                <$ty as TryFrom<&Number>>::try_from(&num)
            }
        }

        impl From<&Number> for Option<$ty> {
            fn from(num: &Number) -> Option<$ty> {
                match &*num.as_inner_ref() {
                    NumberInner::Simple(simple) => simple.into(),
                    NumberInner::Complex(complex)
                        if complex.im.is_exact() && complex.im.is_zero() =>
                    {
                        <Option<$ty> as From<&SimpleNumber>>::from(&complex.re)
                    }
                    _ => None,
                }
            }
        }

        impl From<Number> for Option<$ty> {
            fn from(num: Number) -> Option<$ty> {
                Self::from(&num)
            }
        }
    };
}

impl_simple_number_int_conversion_for_num!(u8);
impl_simple_number_int_conversion_for_num!(u16);
impl_simple_number_int_conversion_for_num!(u32);
impl_simple_number_int_conversion_for_num!(u64);
impl_simple_number_int_conversion_for_num!(u128);
impl_simple_number_int_conversion_for_num!(usize);
impl_simple_number_int_conversion_for_num!(i8);
impl_simple_number_int_conversion_for_num!(i16);
impl_simple_number_int_conversion_for_num!(i32);
impl_simple_number_int_conversion_for_num!(i64);
impl_simple_number_int_conversion_for_num!(i128);
impl_simple_number_int_conversion_for_num!(isize);
impl_simple_number_int_conversion_for_num!(Integer);

/// Scheme simple numeric type (i.e. numbers that satisfy `real?`)
#[derive(Clone)]
#[repr(align(16))]
pub enum SimpleNumber {
    Fixnum(i64),
    BigInteger(Integer),
    Rational(Rational),
    Flonum(f64),
}

impl SimpleNumber {
    pub fn zero() -> Self {
        Self::Fixnum(0)
    }

    pub fn one() -> Self {
        Self::Fixnum(1)
    }

    pub fn infinity() -> Self {
        Self::Flonum(f64::INFINITY)
    }

    pub fn neg_infinity() -> Self {
        Self::Flonum(f64::NEG_INFINITY)
    }

    pub fn is_zero(&self) -> bool {
        match self {
            SimpleNumber::Fixnum(i) => *i == 0,
            SimpleNumber::BigInteger(i) => *i == 0,
            SimpleNumber::Rational(r) => *r == 0,
            SimpleNumber::Flonum(r) => *r == 0.0,
        }
    }

    pub fn is_one(&self) -> bool {
        match self {
            SimpleNumber::Fixnum(i) => *i == 1,
            SimpleNumber::BigInteger(i) => *i == 1,
            SimpleNumber::Rational(r) => *r == 1,
            SimpleNumber::Flonum(r) => *r == 1.0,
        }
    }

    pub fn is_neg_one(&self) -> bool {
        match self {
            SimpleNumber::Fixnum(i) => *i == -1,
            SimpleNumber::BigInteger(i) => *i == -1,
            SimpleNumber::Rational(r) => *r == -1,
            SimpleNumber::Flonum(r) => *r == -1.0,
        }
    }

    pub fn is_exact(&self) -> bool {
        matches!(
            self,
            Self::Fixnum(_) | Self::BigInteger(_) | Self::Rational(_)
        )
    }

    pub fn to_string(&self, radix: u32, precision: Option<usize>) -> Option<String> {
        match radix {
            2 => match self {
                SimpleNumber::Fixnum(i) => Some(format!("{:b}", Integer::from(*i))),
                SimpleNumber::BigInteger(i) => Some(format!("{i:b}")),
                SimpleNumber::Rational(r) => {
                    let (n, d) = r.numerator_and_denominator_ref();
                    if *r < 0 {
                        Some(format!("-{n:b}/{d:b}"))
                    } else {
                        Some(format!("{n:b}/{d:b}"))
                    }
                }
                SimpleNumber::Flonum(_) => None,
            },
            8 => match self {
                SimpleNumber::Fixnum(i) => Some(format!("{:o}", Integer::from(*i))),
                SimpleNumber::BigInteger(i) => Some(format!("{i:o}")),
                SimpleNumber::Rational(r) => {
                    let (n, d) = r.numerator_and_denominator_ref();
                    if *r < 0 {
                        Some(format!("-{n:o}/{d:o}"))
                    } else {
                        Some(format!("{n:o}/{d:o}"))
                    }
                }
                SimpleNumber::Flonum(_) => None,
            },
            10 => match self {
                SimpleNumber::Fixnum(i) => Some(format!("{i}")),
                SimpleNumber::BigInteger(i) => Some(format!("{i}")),
                SimpleNumber::Rational(r) => Some(format!("{r}")),
                SimpleNumber::Flonum(r) => {
                    if let Some(precision) = precision {
                        Some(format!("{r:.precision$}"))
                    } else {
                        Some(format!("{r}"))
                    }
                }
            },
            16 => match self {
                SimpleNumber::Fixnum(i) => Some(format!("{:X}", Integer::from(*i))),
                SimpleNumber::BigInteger(i) => Some(format!("{i:X}")),
                SimpleNumber::Rational(r) => {
                    let (n, d) = r.numerator_and_denominator_ref();
                    if *r < 0 {
                        Some(format!("-{n:X}/{d:X}"))
                    } else {
                        Some(format!("{n:X}/{d:X}"))
                    }
                }
                SimpleNumber::Flonum(_) => None,
            },
            _ => None,
        }
    }

    pub fn is_nan(&self) -> bool {
        if let Self::Flonum(real) = self {
            real.is_nan()
        } else {
            false
        }
    }

    pub fn is_finite(&self) -> bool {
        matches!(self, Self::Flonum(r) if r.is_finite())
    }

    pub fn is_infinite(&self) -> bool {
        if let Self::Flonum(real) = self {
            real.is_infinite()
        } else {
            false
        }
    }

    pub fn is_negative(&self) -> bool {
        match self {
            SimpleNumber::Fixnum(i) => i.is_negative(),
            SimpleNumber::BigInteger(i) => *i < 0i32,
            SimpleNumber::Rational(r) => *r < 0i32,
            SimpleNumber::Flonum(r) => r.is_sign_negative(),
        }
    }

    pub fn is_positive(&self) -> bool {
        match self {
            SimpleNumber::Fixnum(i) => *i >= 0,
            SimpleNumber::BigInteger(i) => *i >= 0i32,
            SimpleNumber::Rational(r) => *r >= 0i32,
            SimpleNumber::Flonum(r) => r.is_sign_positive(),
        }
    }

    pub fn is_integer(&self) -> bool {
        match self {
            SimpleNumber::Fixnum(_) | SimpleNumber::BigInteger(_) => true,
            SimpleNumber::Rational(r) => *r.denominator_ref() == 1u32,
            SimpleNumber::Flonum(r) => r.fract() == 0.0,
        }
    }

    pub fn is_rational(&self) -> bool {
        match self {
            SimpleNumber::Fixnum(_) | SimpleNumber::BigInteger(_) | SimpleNumber::Rational(_) => {
                true
            }
            SimpleNumber::Flonum(r) => !r.is_infinite() && !r.is_nan(),
        }
    }

    pub fn to_integer(&self, rounding_mode: RoundingMode) -> Self {
        match self {
            Self::Fixnum(i) => Self::Fixnum(*i),
            Self::BigInteger(i) => Self::BigInteger(i.clone()),
            Self::Rational(r) => Self::BigInteger(Integer::rounding_from(r, rounding_mode).0),
            Self::Flonum(r) if r.is_nan() || r.is_infinite() => Self::Flonum(*r),
            Self::Flonum(r) => Self::BigInteger(Integer::rounding_from(*r, rounding_mode).0),
        }
    }

    pub fn inexact(&self) -> Self {
        match self {
            Self::Fixnum(i) => Self::Flonum(*i as f64),
            Self::BigInteger(i) => Self::Flonum(f64::rounding_from(i, RoundingMode::Nearest).0),
            Self::Rational(r) => Self::Flonum(f64::rounding_from(r, RoundingMode::Nearest).0),
            Self::Flonum(r) => Self::Flonum(*r),
        }
    }

    pub fn exact(&self) -> Self {
        match self {
            // We can do better than this, but it'll do for now
            Self::Flonum(r) if !r.is_nan() && !r.is_infinite() && r.fract() == 0.0 => {
                Self::BigInteger(Integer::rounding_from(*r, RoundingMode::Nearest).0)
            }
            Self::Flonum(r) => match Rational::try_from_float_simplest(*r) {
                Ok(r) => Self::Rational(r),
                _ => self.clone(),
            },
            num => num.clone(),
        }
    }

    pub fn abs(&self) -> Self {
        if *self < SimpleNumber::zero() {
            -self
        } else {
            self.clone()
        }
    }

    pub fn powi(&self, p: i32) -> Self {
        match self {
            SimpleNumber::Fixnum(i) => i.checked_pow(p as u32).map_or_else(
                || SimpleNumber::BigInteger(Integer::from(*i).pow(p as u64)),
                SimpleNumber::Fixnum,
            ),
            SimpleNumber::BigInteger(i) => SimpleNumber::BigInteger(i.pow(p as u64)),
            SimpleNumber::Rational(r) => SimpleNumber::Rational(r.pow(p as u64)),
            SimpleNumber::Flonum(r) => SimpleNumber::Flonum(r.powi(p)),
        }
    }

    pub fn div_euclid(&self, rhs: &Self) -> Self {
        if rhs.is_positive() {
            (self / rhs).to_integer(RoundingMode::Floor)
        } else {
            (self / rhs).to_integer(RoundingMode::Ceiling)
        }
    }

    pub fn pow(&self, p: &SimpleNumber) -> Result<Self, Exception> {
        // Lower bound on each integer component's size in bits; since max_bits >= 2,
        // worst case is <= 16 MiB per integer component (up to 32 MiB for a rational).
        const MAX_EXPT_BITS: u64 = 1 << 26;

        if self.is_zero() {
            return Ok(if p.is_nan() {
                Self::from(f64::NAN)
            } else if p.is_zero() {
                if self.is_exact() && p.is_exact() {
                    Self::from(1)
                } else {
                    Self::from(1.0)
                }
            } else if p.is_positive() {
                if self.is_exact() && p.is_exact() {
                    Self::from(0)
                } else {
                    Self::from(0.0)
                }
            } else {
                Self::infinity()
            });
        }
        if self.is_exact() && matches!(p, SimpleNumber::Fixnum(_) | SimpleNumber::BigInteger(_)) {
            let (neg_exp, exp_even, abs_exp) = match p {
                SimpleNumber::Fixnum(0) => return Ok(Self::from(1)),
                SimpleNumber::Fixnum(r) => (*r < 0, *r & 1 == 0, Some(r.unsigned_abs())),
                SimpleNumber::BigInteger(i) if *i == 0 => return Ok(Self::from(1)),
                SimpleNumber::BigInteger(i) if *i < 0 => {
                    (true, i.even(), u64::try_from(&(-i)).ok())
                }
                SimpleNumber::BigInteger(i) => (false, i.even(), u64::try_from(i).ok()),
                _ => unreachable!(),
            };
            if self.is_one() {
                return Ok(Self::from(1));
            }
            if self.is_neg_one() {
                return Ok(Self::from(if exp_even { 1 } else { -1 }));
            }
            let max_bits = match self {
                SimpleNumber::Fixnum(l) => u64::from(u64::BITS - l.unsigned_abs().leading_zeros()),
                SimpleNumber::BigInteger(l) => l.unsigned_abs_ref().significant_bits(),
                SimpleNumber::Rational(r) => {
                    let (n, d) = r.numerator_and_denominator_ref();
                    n.significant_bits().max(d.significant_bits())
                }
                SimpleNumber::Flonum(_) => unreachable!(),
            };
            let exp = abs_exp
                .filter(|exp| exp.saturating_mul(max_bits - 1) <= MAX_EXPT_BITS)
                .ok_or_else(|| Exception::implementation_restriction("expt result too large"))?;
            return Ok(match (self, neg_exp) {
                (SimpleNumber::Fixnum(l), false) => SimpleNumber::from(Integer::from(*l).pow(exp)),
                (SimpleNumber::Fixnum(l), true) => SimpleNumber::from(Rational::from_integers(
                    Integer::from(1),
                    Integer::from(*l).pow(exp),
                )),
                (SimpleNumber::BigInteger(l), false) => SimpleNumber::from(l.pow(exp)),
                (SimpleNumber::BigInteger(l), true) => {
                    SimpleNumber::from(Rational::from_integers(Integer::from(1), l.pow(exp)))
                }
                (SimpleNumber::Rational(r), false) => SimpleNumber::from(r.pow(exp)),
                (SimpleNumber::Rational(r), true) => {
                    SimpleNumber::from((Rational::from(1) / r).pow(exp))
                }
                (SimpleNumber::Flonum(_), _) => unreachable!(),
            });
        }
        let l = self.to_f64();
        let r = p.to_f64();
        Ok(SimpleNumber::from(l.powf(r)))
    }

    pub fn sqrt(&self) -> Self {
        match self {
            SimpleNumber::Fixnum(i) => SimpleNumber::Flonum((*i as f64).sqrt()),
            SimpleNumber::BigInteger(i) => {
                SimpleNumber::Flonum(f64::rounding_from(i, RoundingMode::Nearest).0.sqrt())
            }
            SimpleNumber::Rational(r) => {
                SimpleNumber::Flonum(f64::rounding_from(r, RoundingMode::Nearest).0.sqrt())
            }
            SimpleNumber::Flonum(r) => SimpleNumber::Flonum(r.sqrt()),
        }
    }

    // Numbers are only equivalent if they're the same exactness
    // Two NaNs are also treated as equivalent
    pub fn eqv(&self, rhs: &Self) -> bool {
        match (self, rhs) {
            (Self::Flonum(l), Self::Flonum(r)) => {
                (l.is_nan() && r.is_nan()) || l.to_bits() == r.to_bits()
            }
            (Self::Flonum(_), _) | (_, Self::Flonum(_)) => false,
            _ => self == rhs,
        }
    }

    pub fn to_f64(&self) -> f64 {
        match self {
            Self::Fixnum(i) => *i as f64,
            Self::BigInteger(i) => f64::rounding_from(i, RoundingMode::Nearest).0,
            Self::Rational(r) => f64::rounding_from(r, RoundingMode::Nearest).0,
            Self::Flonum(r) => *r,
        }
    }

    pub fn exp(&self) -> Self {
        Self::Flonum(self.to_f64().exp())
    }

    pub fn ln(&self) -> Self {
        Self::Flonum(self.to_f64().ln())
    }

    pub fn sin(&self) -> Self {
        Self::Flonum(self.to_f64().sin())
    }

    pub fn cos(&self) -> Self {
        Self::Flonum(self.to_f64().cos())
    }

    pub fn tan(&self) -> Self {
        Self::Flonum(self.to_f64().tan())
    }

    pub fn sinh(&self) -> Self {
        Self::Flonum(self.to_f64().sinh())
    }

    pub fn cosh(&self) -> Self {
        Self::Flonum(self.to_f64().cosh())
    }

    pub fn tanh(&self) -> Self {
        Self::Flonum(self.to_f64().tanh())
    }

    pub fn asin(&self) -> Self {
        Self::Flonum(self.to_f64().asin())
    }

    pub fn acos(&self) -> Self {
        Self::Flonum(self.to_f64().acos())
    }

    pub fn atan(&self) -> Self {
        Self::Flonum(self.to_f64().atan())
    }

    pub fn atan2(&self, num2: &Self) -> Self {
        Self::Flonum(self.to_f64().atan2(num2.to_f64()))
    }
}

impl From<&Number> for Option<SimpleNumber> {
    fn from(value: &Number) -> Self {
        match &*value.as_inner_ref() {
            NumberInner::Simple(simple) => Some(simple.clone()),
            NumberInner::Complex(complex) if complex.im.is_exact() && complex.im.is_zero() => {
                Some(complex.re.clone())
            }
            _ => None,
        }
    }
}

impl From<Number> for Option<SimpleNumber> {
    fn from(value: Number) -> Self {
        Self::from(&value)
    }
}

impl TryFrom<&Number> for SimpleNumber {
    type Error = Exception;

    fn try_from(value: &Number) -> Result<Self, Self::Error> {
        <Option<SimpleNumber> as From<&Number>>::from(value)
            .ok_or_else(|| Exception::type_error("real?", "complex?"))
    }
}

impl TryFrom<Number> for SimpleNumber {
    type Error = Exception;

    fn try_from(value: Number) -> Result<Self, Self::Error> {
        <Option<SimpleNumber> as From<Number>>::from(value)
            .ok_or_else(|| Exception::type_error("real?", "complex?"))
    }
}

macro_rules! impl_from_int {
    ($ty:ty) => {
        impl From<$ty> for SimpleNumber {
            fn from(i: $ty) -> Self {
                SimpleNumber::Fixnum(i as i64)
            }
        }
    };
}

impl_from_int!(i8);
impl_from_int!(i16);
impl_from_int!(i32);
impl_from_int!(i64);
impl_from_int!(u8);
impl_from_int!(u16);
impl_from_int!(u32);

macro_rules! impl_from_large_int {
    ($ty:ty) => {
        impl From<$ty> for SimpleNumber {
            fn from(u: $ty) -> Self {
                match u.try_into() {
                    Ok(i) => SimpleNumber::Fixnum(i),
                    Err(_) => SimpleNumber::BigInteger(Integer::from(u)),
                }
            }
        }
    };
}

impl_from_large_int!(u64);
impl_from_large_int!(i128);
impl_from_large_int!(isize);
impl_from_large_int!(u128);
impl_from_large_int!(usize);

impl From<Integer> for SimpleNumber {
    fn from(i: Integer) -> Self {
        Self::BigInteger(i)
    }
}

impl From<Rational> for SimpleNumber {
    fn from(r: Rational) -> Self {
        Self::Rational(r)
    }
}

impl From<f64> for SimpleNumber {
    fn from(r: f64) -> Self {
        Self::Flonum(r)
    }
}

impl From<ComplexNumber> for Number {
    fn from(complex: ComplexNumber) -> Self {
        if complex.im.is_exact() && complex.im.is_zero() {
            Self::from(complex.re)
        } else {
            Self(NumberRepr::Heap(Arc::new(NumberInner::Complex(complex))))
        }
    }
}

macro_rules! number_try_into_impl_integer {
    ($ty:tt) => {
        impl TryFrom<&SimpleNumber> for $ty {
            type Error = Exception;

            fn try_from(num: &SimpleNumber) -> Result<$ty, Self::Error> {
                match num {
                    SimpleNumber::Fixnum(i) => $ty::try_from(*i).map_err(|_| {
                        Exception::not_representable(&format!("{i}"), stringify!($ty))
                    }),
                    SimpleNumber::BigInteger(bigint) => $ty::convertible_from(bigint)
                        .then(|| $ty::wrapping_from(bigint))
                        .ok_or_else(|| {
                            Exception::not_representable(&format!("{bigint}"), stringify!($ty))
                        }),
                    SimpleNumber::Rational(_) => {
                        Err(Exception::conversion_error(stringify!($ty), "rational"))
                    }
                    SimpleNumber::Flonum(_) => {
                        Err(Exception::conversion_error(stringify!($ty), "real"))
                    }
                }
            }
        }

        impl TryFrom<SimpleNumber> for $ty {
            type Error = Exception;

            fn try_from(num: SimpleNumber) -> Result<$ty, Self::Error> {
                $ty::try_from(&num)
            }
        }

        impl From<&SimpleNumber> for Option<$ty> {
            fn from(num: &SimpleNumber) -> Option<$ty> {
                match num {
                    SimpleNumber::Fixnum(i) => {
                        $ty::convertible_from(*i).then(|| $ty::wrapping_from(*i))
                    }
                    SimpleNumber::BigInteger(bigint) => {
                        $ty::convertible_from(bigint).then(|| $ty::wrapping_from(bigint))
                    }
                    _ => None,
                }
            }
        }

        impl From<SimpleNumber> for Option<$ty> {
            fn from(num: SimpleNumber) -> Option<$ty> {
                Self::from(&num)
            }
        }
    };
}

number_try_into_impl_integer!(u8);
number_try_into_impl_integer!(u16);
number_try_into_impl_integer!(u32);
number_try_into_impl_integer!(u64);
number_try_into_impl_integer!(u128);
number_try_into_impl_integer!(usize);
number_try_into_impl_integer!(i8);
number_try_into_impl_integer!(i16);
number_try_into_impl_integer!(i32);
number_try_into_impl_integer!(i64);
number_try_into_impl_integer!(i128);
number_try_into_impl_integer!(isize);

impl TryFrom<&SimpleNumber> for Integer {
    type Error = Exception;

    fn try_from(num: &SimpleNumber) -> Result<Integer, Self::Error> {
        match num {
            SimpleNumber::Fixnum(i) => Ok(Integer::from(*i)),
            SimpleNumber::BigInteger(i) => Ok(i.clone()),
            SimpleNumber::Rational(r) if *r.denominator_ref() == 1u32 => {
                Ok(Integer::from(r.to_numerator()))
            }
            SimpleNumber::Rational(_) => Err(Exception::conversion_error("integer", "rational")),
            SimpleNumber::Flonum(r) if !r.is_nan() && !r.is_infinite() && r.fract() == 0.0 => {
                Ok(Integer::rounding_from(*r, RoundingMode::Nearest).0)
            }
            SimpleNumber::Flonum(_) => Err(Exception::conversion_error("integer", "real")),
        }
    }
}

impl TryFrom<SimpleNumber> for Integer {
    type Error = Exception;

    fn try_from(num: SimpleNumber) -> Result<Integer, Self::Error> {
        Integer::try_from(&num)
    }
}

impl From<&SimpleNumber> for Option<Integer> {
    fn from(num: &SimpleNumber) -> Option<Integer> {
        match num {
            SimpleNumber::Fixnum(i) => Some(Integer::from(*i)),
            SimpleNumber::BigInteger(i) => Some(i.clone()),
            SimpleNumber::Rational(r) if *r.denominator_ref() == 1u32 => {
                Some(Integer::from(r.to_numerator()))
            }
            SimpleNumber::Rational(_) => None,
            SimpleNumber::Flonum(r) if !r.is_nan() && !r.is_infinite() && r.fract() == 0.0 => {
                Some(Integer::rounding_from(*r, RoundingMode::Nearest).0)
            }
            SimpleNumber::Flonum(_) => None,
        }
    }
}

impl From<SimpleNumber> for Option<Integer> {
    fn from(num: SimpleNumber) -> Option<Integer> {
        Self::from(&num)
    }
}

impl TryFrom<&SimpleNumber> for f64 {
    type Error = Exception;

    fn try_from(num: &SimpleNumber) -> Result<f64, Self::Error> {
        match num {
            SimpleNumber::Fixnum(i) => Ok(*i as f64),
            SimpleNumber::Flonum(r) => Ok(*r),
            SimpleNumber::Rational(r) => Ok(f64::rounding_from(r, RoundingMode::Nearest).0),
            SimpleNumber::BigInteger(_) => Err(Exception::conversion_error("f64", "integer")),
        }
    }
}

impl TryFrom<SimpleNumber> for f64 {
    type Error = Exception;

    fn try_from(num: SimpleNumber) -> Result<f64, Self::Error> {
        f64::try_from(&num)
    }
}

impl From<&SimpleNumber> for Option<f64> {
    fn from(num: &SimpleNumber) -> Option<f64> {
        match num {
            SimpleNumber::Fixnum(i) => Some(*i as f64),
            SimpleNumber::Flonum(r) => Some(*r),
            SimpleNumber::Rational(r) => Some(f64::rounding_from(r, RoundingMode::Nearest).0),
            SimpleNumber::BigInteger(_) => None,
        }
    }
}

impl From<SimpleNumber> for Option<f64> {
    fn from(num: SimpleNumber) -> Option<f64> {
        Self::from(&num)
    }
}

impl TryFrom<&Number> for f64 {
    type Error = Exception;

    fn try_from(num: &Number) -> Result<f64, Self::Error> {
        match &*num.as_inner_ref() {
            NumberInner::Simple(simple) => f64::try_from(simple),
            NumberInner::Complex(complex) if !complex.im.is_exact() && complex.im.is_zero() => {
                f64::try_from(&complex.re)
            }
            _ => Err(Exception::conversion_error("f64", "complex")),
        }
    }
}

impl TryFrom<Number> for f64 {
    type Error = Exception;

    fn try_from(num: Number) -> Result<f64, Self::Error> {
        f64::try_from(&num)
    }
}

impl From<&Number> for Option<f64> {
    fn from(num: &Number) -> Option<f64> {
        match &*num.as_inner_ref() {
            NumberInner::Simple(simple) => Self::from(simple),
            NumberInner::Complex(complex) if !complex.im.is_exact() && complex.im.is_zero() => {
                Self::from(&complex.re)
            }
            _ => None,
        }
    }
}

impl From<Number> for Option<f64> {
    fn from(num: Number) -> Option<f64> {
        Self::from(&num)
    }
}

impl fmt::Display for SimpleNumber {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::Fixnum(i) => write!(f, "{i}"),
            Self::BigInteger(i) => write!(f, "{i}"),
            Self::Rational(r) => write!(f, "{r}"),
            Self::Flonum(r) if r.is_nan() => write!(f, "+nan.0"),
            Self::Flonum(r) if r.is_infinite() && r.is_sign_positive() => write!(f, "+inf.0"),
            Self::Flonum(r) if r.is_infinite() && r.is_sign_negative() => write!(f, "-inf.0"),
            Self::Flonum(r) => write!(f, "{r:?}"),
        }
    }
}

impl fmt::Debug for SimpleNumber {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::Fixnum(i) => write!(f, "{i}"),
            Self::BigInteger(i) => write!(f, "{i}"),
            Self::Rational(r) => write!(f, "{r}"),
            Self::Flonum(r) if r.is_nan() => write!(f, "+nan.0"),
            Self::Flonum(r) if r.is_infinite() && r.is_sign_positive() => write!(f, "+inf.0"),
            Self::Flonum(r) if r.is_infinite() && r.is_sign_negative() => write!(f, "-inf.0"),
            Self::Flonum(r) => write!(f, "{r:?}"),
        }
    }
}

/// Hash implementation for SimpleNumber is the eqv-hash procedure from r6rs.
impl Hash for SimpleNumber {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        match self {
            SimpleNumber::Fixnum(i) => {
                0u8.hash(state);
                i.hash(state);
            }
            SimpleNumber::BigInteger(i) => {
                if i64::convertible_from(i) {
                    0u8.hash(state);
                    i64::wrapping_from(i).hash(state)
                } else {
                    1u8.hash(state);
                    i.hash(state)
                }
            }
            SimpleNumber::Rational(r) => {
                if *r.denominator_ref() == 1u32 {
                    let i = if *r < 0 {
                        -Integer::from(r.numerator_ref())
                    } else {
                        Integer::from(r.numerator_ref())
                    };
                    if i64::convertible_from(&i) {
                        0u8.hash(state);
                        i64::wrapping_from(&i).hash(state)
                    } else {
                        1u8.hash(state);
                        i.hash(state)
                    }
                } else {
                    2u8.hash(state);
                    r.hash(state)
                }
            }
            SimpleNumber::Flonum(r) => {
                3u8.hash(state);
                if r.is_nan() {
                    // Use the same bit pattern for all NaNs to mirror eqv
                    f64::NAN.to_bits().hash(state);
                } else {
                    r.to_bits().hash(state);
                }
            }
        }
    }
}

impl PartialEq for SimpleNumber {
    fn eq(&self, rhs: &Self) -> bool {
        match (self, rhs) {
            (Self::Fixnum(l), Self::Fixnum(r)) => l == r,
            (Self::BigInteger(l), Self::BigInteger(r)) => l == r,
            (Self::Rational(l), Self::Rational(r)) => l == r,
            (Self::Flonum(l), Self::Flonum(r)) => l == r,

            (Self::BigInteger(big_int), Self::Fixnum(fixed_int))
            | (Self::Fixnum(fixed_int), Self::BigInteger(big_int)) => fixed_int == big_int,

            (Self::Rational(rational), Self::Fixnum(fixed_int))
            | (Self::Fixnum(fixed_int), Self::Rational(rational)) => fixed_int == rational,

            (Self::BigInteger(big_int), Self::Rational(rational))
            | (Self::Rational(rational), Self::BigInteger(big_int)) => big_int == rational,

            (Self::BigInteger(big_int), Self::Flonum(float))
            | (Self::Flonum(float), Self::BigInteger(big_int)) => float == big_int,

            (Self::Rational(rational), Self::Flonum(float))
            | (Self::Flonum(float), Self::Rational(rational)) => float == rational,

            (Self::Fixnum(_), Self::Flonum(float)) | (Self::Flonum(float), Self::Fixnum(_))
                if float.fract() != 0.0 =>
            {
                false
            }
            (Self::Fixnum(fixed_int), Self::Flonum(float))
            | (Self::Flonum(float), Self::Fixnum(fixed_int)) => float.to_i64() == Some(*fixed_int),
        }
    }
}

impl PartialOrd for SimpleNumber {
    fn partial_cmp(&self, rhs: &Self) -> Option<Ordering> {
        match (self, rhs) {
            (Self::Fixnum(l), Self::Fixnum(r)) => l.partial_cmp(r),
            (Self::Fixnum(l), Self::BigInteger(r)) => l.partial_cmp(r),
            (Self::Fixnum(l), Self::Rational(r)) => l.partial_cmp(r),
            (Self::BigInteger(l), Self::Fixnum(r)) => l.partial_cmp(r),
            (Self::BigInteger(l), Self::BigInteger(r)) => l.partial_cmp(r),
            (Self::BigInteger(l), Self::Rational(r)) => l.partial_cmp(r),
            (Self::BigInteger(l), Self::Flonum(r)) => l.partial_cmp(r),
            (Self::Rational(l), Self::Fixnum(r)) => l.partial_cmp(r),
            (Self::Rational(l), Self::BigInteger(r)) => l.partial_cmp(r),
            (Self::Rational(l), Self::Rational(r)) => l.partial_cmp(r),
            (Self::Rational(l), Self::Flonum(r)) => l.partial_cmp(r),
            (Self::Flonum(l), Self::BigInteger(r)) => l.partial_cmp(r),
            (Self::Flonum(l), Self::Rational(r)) => l.partial_cmp(r),
            (Self::Flonum(l), Self::Flonum(r)) => l.partial_cmp(r),
            // I genuinely do not know how to properly implement these without
            // the use of big nums. This will work for now.
            (Self::Fixnum(l), Self::Flonum(r)) => Integer::from(*l).partial_cmp(r),
            (Self::Flonum(l), Self::Fixnum(r)) => l.partial_cmp(&Integer::from(*r)),
        }
    }
}

impl Neg for SimpleNumber {
    type Output = SimpleNumber;

    fn neg(self) -> Self {
        match self {
            Self::Fixnum(_) => -&self,
            Self::BigInteger(i) => Self::BigInteger(-i),
            Self::Rational(r) => Self::Rational(-r),
            Self::Flonum(r) => Self::Flonum(-r),
        }
    }
}

impl Neg for &'_ SimpleNumber {
    type Output = SimpleNumber;

    fn neg(self) -> SimpleNumber {
        match self {
            SimpleNumber::Fixnum(i) => i.checked_neg().map_or_else(
                || SimpleNumber::BigInteger(-Integer::from(*i)),
                SimpleNumber::Fixnum,
            ),
            SimpleNumber::BigInteger(i) => SimpleNumber::BigInteger(-i),
            SimpleNumber::Rational(r) => SimpleNumber::Rational(-r),
            SimpleNumber::Flonum(r) => SimpleNumber::Flonum(-r),
        }
    }
}

macro_rules! impl_op_for_simple_numbers {
    ($trait:ident, $op:ident, $checked:ident) => {
        impl $trait for &SimpleNumber {
            type Output = SimpleNumber;

            fn $op(self, rhs: &SimpleNumber) -> SimpleNumber {
                match (self, rhs) {
                    (SimpleNumber::Fixnum(l), SimpleNumber::Fixnum(r)) => {
                        l.$checked(*r).map(SimpleNumber::Fixnum).unwrap_or_else(|| {
                            SimpleNumber::BigInteger(Integer::from(*l).$op(Integer::from(*r)))
                        })
                    }
                    (SimpleNumber::BigInteger(l), SimpleNumber::BigInteger(r)) => {
                        SimpleNumber::BigInteger(l.$op(r))
                    }
                    (SimpleNumber::Rational(l), SimpleNumber::Rational(r)) => {
                        SimpleNumber::Rational(l.$op(r))
                    }
                    (SimpleNumber::Flonum(l), SimpleNumber::Flonum(r)) => {
                        SimpleNumber::Flonum(l.$op(r))
                    }
                    (SimpleNumber::BigInteger(l), SimpleNumber::Fixnum(r)) => {
                        i64::convertible_from(l)
                            .then(|| i64::wrapping_from(l).$checked(*r))
                            .flatten()
                            .map(SimpleNumber::Fixnum)
                            .unwrap_or_else(|| SimpleNumber::BigInteger(l.$op(Integer::from(*r))))
                    }
                    (SimpleNumber::Fixnum(l), SimpleNumber::BigInteger(r)) => {
                        i64::convertible_from(r)
                            .then(|| l.$checked(i64::wrapping_from(r)))
                            .flatten()
                            .map(SimpleNumber::Fixnum)
                            .unwrap_or_else(|| SimpleNumber::BigInteger(Integer::from(*l).$op(r)))
                    }
                    (SimpleNumber::Rational(l), SimpleNumber::Fixnum(r)) => {
                        SimpleNumber::Rational(l.$op(Rational::from(*r)))
                    }
                    (SimpleNumber::Fixnum(l), SimpleNumber::Rational(r)) => {
                        SimpleNumber::Rational(Rational::from(*l).$op(r))
                    }

                    (SimpleNumber::Rational(l), SimpleNumber::BigInteger(r)) => {
                        SimpleNumber::Rational(l.$op(Rational::from(r)))
                    }
                    (SimpleNumber::BigInteger(l), SimpleNumber::Rational(r)) => {
                        SimpleNumber::Rational(Rational::from(l).$op(r))
                    }

                    (SimpleNumber::BigInteger(l), SimpleNumber::Flonum(r)) => {
                        SimpleNumber::Flonum(f64::rounding_from(l, RoundingMode::Nearest).0.$op(*r))
                    }
                    (SimpleNumber::Flonum(l), SimpleNumber::BigInteger(r)) => {
                        SimpleNumber::Flonum(l.$op(f64::rounding_from(r, RoundingMode::Nearest).0))
                    }

                    (SimpleNumber::Rational(l), SimpleNumber::Flonum(r)) => {
                        SimpleNumber::Flonum(f64::rounding_from(l, RoundingMode::Nearest).0.$op(r))
                    }
                    (SimpleNumber::Flonum(l), SimpleNumber::Rational(r)) => {
                        SimpleNumber::Flonum(l.$op(f64::rounding_from(r, RoundingMode::Nearest).0))
                    }

                    (SimpleNumber::Fixnum(l), SimpleNumber::Flonum(r)) => {
                        SimpleNumber::Flonum((*l as f64).$op(r))
                    }

                    (SimpleNumber::Flonum(l), SimpleNumber::Fixnum(r)) => {
                        SimpleNumber::Flonum(l.$op(*r as f64))
                    }
                }
            }
        }

        impl $trait for SimpleNumber {
            type Output = SimpleNumber;

            fn $op(self, rhs: SimpleNumber) -> SimpleNumber {
                (&self).$op(&rhs)
            }
        }
    };
}

impl_op_for_simple_numbers!(Add, add, checked_add);
impl_op_for_simple_numbers!(Sub, sub, checked_sub);
impl_op_for_simple_numbers!(Mul, mul, checked_mul);
// impl_op_for_simple_and_complex_numbers!(Div, div, checked_div);

impl Div for &SimpleNumber {
    type Output = SimpleNumber;

    fn div(self, rhs: &SimpleNumber) -> SimpleNumber {
        match (self, rhs) {
            (SimpleNumber::Fixnum(l), SimpleNumber::Fixnum(r)) => {
                SimpleNumber::Rational(Rational::from(*l) / Rational::from(*r))
            }
            (SimpleNumber::BigInteger(l), SimpleNumber::BigInteger(r)) => {
                SimpleNumber::Rational(Rational::from_integers_ref(l, r))
            }
            (SimpleNumber::Rational(l), SimpleNumber::Rational(r)) => SimpleNumber::Rational(l / r),
            (SimpleNumber::Flonum(l), SimpleNumber::Flonum(r)) => SimpleNumber::Flonum(l / r),

            (SimpleNumber::BigInteger(l), SimpleNumber::Fixnum(r)) => {
                SimpleNumber::Rational(Rational::from(l) / Rational::from(*r))
            }
            (SimpleNumber::Fixnum(l), SimpleNumber::BigInteger(r)) => {
                SimpleNumber::Rational(Rational::from(*l) / Rational::from(r))
            }

            (SimpleNumber::Rational(l), SimpleNumber::Fixnum(r)) => {
                SimpleNumber::Rational(l / Rational::from(*r))
            }
            (SimpleNumber::Fixnum(l), SimpleNumber::Rational(r)) => {
                SimpleNumber::Rational(Rational::from(*l) / r)
            }

            (SimpleNumber::BigInteger(l), SimpleNumber::Rational(r)) => {
                SimpleNumber::Rational(Rational::from(l) / r)
            }
            (SimpleNumber::Rational(l), SimpleNumber::BigInteger(r)) => {
                SimpleNumber::Rational(l / Rational::from(r))
            }

            (SimpleNumber::BigInteger(l), SimpleNumber::Flonum(r)) => {
                SimpleNumber::Flonum(f64::rounding_from(l, RoundingMode::Nearest).0 / *r)
            }
            (SimpleNumber::Flonum(l), SimpleNumber::BigInteger(r)) => {
                SimpleNumber::Flonum(*l / f64::rounding_from(r, RoundingMode::Nearest).0)
            }

            (SimpleNumber::Rational(l), SimpleNumber::Flonum(r)) => {
                SimpleNumber::Flonum(f64::rounding_from(l, RoundingMode::Nearest).0 / *r)
            }
            (SimpleNumber::Flonum(l), SimpleNumber::Rational(r)) => {
                SimpleNumber::Flonum(*l / f64::rounding_from(r, RoundingMode::Nearest).0)
            }

            (SimpleNumber::Fixnum(l), SimpleNumber::Flonum(r)) => {
                SimpleNumber::Flonum(*l as f64 / r)
            }
            (SimpleNumber::Flonum(l), SimpleNumber::Fixnum(r)) => {
                SimpleNumber::Flonum(l / *r as f64)
            }
        }
    }
}

impl Div for SimpleNumber {
    type Output = SimpleNumber;

    fn div(self, rhs: SimpleNumber) -> SimpleNumber {
        &self / &rhs
    }
}

impl Rem for &'_ SimpleNumber {
    type Output = SimpleNumber;

    fn rem(self, rhs: &SimpleNumber) -> SimpleNumber {
        match (self, rhs) {
            (SimpleNumber::Fixnum(l), SimpleNumber::Fixnum(r)) => l
                .checked_rem(*r)
                .map(SimpleNumber::Fixnum)
                .unwrap_or_else(|| {
                    SimpleNumber::BigInteger(Integer::from(*l) % (Integer::from(*r)))
                }),
            (SimpleNumber::BigInteger(l), SimpleNumber::BigInteger(r)) => {
                SimpleNumber::BigInteger(l % r)
            }
            (SimpleNumber::Rational(l), SimpleNumber::Rational(r)) => {
                SimpleNumber::Rational(mod_rationals(l, r))
            }
            (SimpleNumber::Flonum(l), SimpleNumber::Flonum(r)) => SimpleNumber::Flonum(l % r),
            (SimpleNumber::BigInteger(l), SimpleNumber::Fixnum(r)) => i64::convertible_from(l)
                .then(|| i64::wrapping_from(l).checked_rem(*r))
                .flatten()
                .map(SimpleNumber::Fixnum)
                .unwrap_or_else(|| SimpleNumber::BigInteger(l % Integer::from(*r))),
            (SimpleNumber::Fixnum(l), SimpleNumber::BigInteger(r)) => i64::convertible_from(r)
                .then(|| l.checked_rem(i64::wrapping_from(r)))
                .flatten()
                .map(SimpleNumber::Fixnum)
                .unwrap_or_else(|| SimpleNumber::BigInteger(Integer::from(*l) % r)),
            (SimpleNumber::Rational(l), SimpleNumber::Fixnum(r)) => {
                SimpleNumber::Rational(mod_rationals(l, &Rational::from(*r)))
            }
            (SimpleNumber::Fixnum(l), SimpleNumber::Rational(r)) => {
                SimpleNumber::Rational(mod_rationals(&Rational::from(*l), r))
            }

            (SimpleNumber::Rational(l), SimpleNumber::BigInteger(r)) => {
                SimpleNumber::Rational(mod_rationals(l, &Rational::from(r)))
            }
            (SimpleNumber::BigInteger(l), SimpleNumber::Rational(r)) => {
                SimpleNumber::Rational(mod_rationals(&Rational::from(l), r))
            }

            (SimpleNumber::BigInteger(l), SimpleNumber::Flonum(r)) => {
                SimpleNumber::Flonum(f64::rounding_from(l, RoundingMode::Nearest).0 % *r)
            }
            (SimpleNumber::Flonum(l), SimpleNumber::BigInteger(r)) => {
                SimpleNumber::Flonum(l % f64::rounding_from(r, RoundingMode::Nearest).0)
            }

            (SimpleNumber::Rational(l), SimpleNumber::Flonum(r)) => {
                SimpleNumber::Flonum(f64::rounding_from(l, RoundingMode::Nearest).0 % r)
            }
            (SimpleNumber::Flonum(l), SimpleNumber::Rational(r)) => {
                SimpleNumber::Flonum(l % f64::rounding_from(r, RoundingMode::Nearest).0)
            }

            (SimpleNumber::Fixnum(l), SimpleNumber::Flonum(r)) => {
                SimpleNumber::Flonum((*l as f64) % r)
            }

            (SimpleNumber::Flonum(l), SimpleNumber::Fixnum(r)) => {
                SimpleNumber::Flonum(l % *r as f64)
            }
        }
    }
}

fn mod_rationals(lhs: &Rational, rhs: &Rational) -> Rational {
    (lhs - rhs) * Rational::from(Integer::rounding_from(lhs / rhs, RoundingMode::Floor).0)
}

impl Rem for SimpleNumber {
    type Output = SimpleNumber;

    fn rem(self, rhs: SimpleNumber) -> SimpleNumber {
        (&self) % &rhs
    }
}

/// Scheme complex numeric type.
#[derive(Clone)]
pub struct ComplexNumber {
    re: SimpleNumber,
    im: SimpleNumber,
}

impl ComplexNumber {
    pub fn new(re: SimpleNumber, im: SimpleNumber) -> Self {
        Self { re, im }
    }

    pub fn is_zero(&self) -> bool {
        self.re.is_zero() && self.im.is_zero()
    }

    pub fn one() -> Self {
        Self {
            re: SimpleNumber::one(),
            im: SimpleNumber::zero(),
        }
    }

    pub fn i() -> Self {
        Self {
            re: SimpleNumber::zero(),
            im: SimpleNumber::one(),
        }
    }

    pub fn inexact(&self) -> Self {
        Self {
            re: self.re.inexact(),
            im: self.im.inexact(),
        }
    }

    pub fn exact(&self) -> Self {
        Self {
            re: self.re.exact(),
            im: self.im.exact(),
        }
    }

    pub fn to_string(&self, radix: u32, precision: Option<usize>) -> Option<String> {
        let mut output = self.re.to_string(radix, precision)?;
        if self.im.is_exact() && self.im.is_zero() {
            return Some(output);
        }
        if self.im.is_positive() && !self.im.is_nan() && !self.im.is_infinite() {
            output.push('+');
        }
        output.push_str(&self.im.to_string(radix, precision)?);
        output.push('i');
        Some(output)
    }

    pub fn from_polar(r: SimpleNumber, theta: SimpleNumber) -> Self {
        Self::new(&r * &theta.cos(), &r * &theta.sin())
    }

    pub fn to_polar(&self) -> (SimpleNumber, SimpleNumber) {
        (self.magnitude(), self.arg())
    }

    pub fn magnitude(&self) -> SimpleNumber {
        self.magnitude2().sqrt()
    }

    pub fn magnitude2(&self) -> SimpleNumber {
        self.re.powi(2) + self.im.powi(2)
    }

    pub fn sqrt(&self) -> Self {
        if self.im.is_zero() {
            if self.re.is_positive() {
                Self::new(self.re.sqrt(), self.im.clone())
            } else if self.im.is_positive() {
                Self::new(SimpleNumber::zero(), (-&self.re).sqrt())
            } else {
                Self::new(SimpleNumber::zero(), -(-&self.re).sqrt())
            }
        } else if self.re.is_zero() {
            let x = (self.im.abs() / SimpleNumber::from(2)).sqrt();
            if self.im.is_positive() {
                Self::new(x.clone(), x)
            } else {
                Self::new(x.clone(), -x)
            }
        } else {
            let (r, theta) = self.to_polar();
            Self::from_polar(r.sqrt(), theta / SimpleNumber::from(2))
        }
    }

    pub fn arg(&self) -> SimpleNumber {
        self.im.atan2(&self.re)
    }

    pub fn exp(&self) -> Self {
        Self::from_polar(self.re.exp(), self.im.clone())
    }

    pub fn ln(&self) -> Self {
        let (r, theta) = self.to_polar();
        Self::new(r.ln(), theta)
    }

    pub fn powc(&self, exp: &Self) -> Self {
        if exp.is_zero() {
            return Self::one();
        }
        (exp * &self.ln()).exp()
    }

    pub fn sin(&self) -> Self {
        Self::new(
            self.re.sin() * self.im.cosh(),
            self.re.cos() * self.im.sinh(),
        )
    }

    pub fn cos(&self) -> Self {
        Self::new(
            self.re.cos() * self.im.cosh(),
            -self.re.sin() * self.im.sinh(),
        )
    }

    pub fn tan(&self) -> Self {
        let scale = (&self.re + &self.re).cos() + (&self.im + &self.im).cosh();
        let re = &(&self.re + &self.re).sin() / &scale;
        let im = &(&self.im + &self.im).sinh() / &scale;
        Self::new(re, im)
    }

    pub fn asin(&self) -> Self {
        -Self::i() * ((Self::one() - self * self).sqrt() + &Self::i() * self).ln()
    }

    pub fn acos(&self) -> Self {
        -Self::i() * (&(Self::i() * (Self::one() - self * self).sqrt()) + self).ln()
    }

    pub fn atan(&self) -> Self {
        if self.re.is_zero() && self.im.is_one() {
            Self::new(SimpleNumber::zero(), SimpleNumber::infinity())
        } else if self.re.is_zero() && self.im.is_neg_one() {
            Self::new(SimpleNumber::zero(), SimpleNumber::neg_infinity())
        } else {
            ((&(Self::one() + Self::i()) * self).ln() - (Self::one() - &Self::i() * self).ln())
                / ((Self::one() + Self::one()) * Self::i())
        }
    }
}

// Any Number can be converted into a ComplexNumber

impl From<&Number> for Option<ComplexNumber> {
    fn from(value: &Number) -> Self {
        match &*value.as_inner_ref() {
            NumberInner::Simple(simple) => {
                Some(ComplexNumber::new(simple.clone(), SimpleNumber::zero()))
            }
            NumberInner::Complex(complex) => Some(complex.clone()),
        }
    }
}

impl From<Number> for Option<ComplexNumber> {
    fn from(value: Number) -> Self {
        (&value).into()
    }
}

impl TryFrom<&Number> for ComplexNumber {
    type Error = Exception;

    fn try_from(value: &Number) -> Result<Self, Self::Error> {
        match &*value.as_inner_ref() {
            NumberInner::Simple(simple) => {
                Ok(ComplexNumber::new(simple.clone(), SimpleNumber::zero()))
            }
            NumberInner::Complex(complex) => Ok(complex.clone()),
        }
    }
}

impl TryFrom<Number> for ComplexNumber {
    type Error = Exception;

    fn try_from(value: Number) -> Result<Self, Self::Error> {
        (&value).try_into()
    }
}

impl From<SimpleNumber> for ComplexNumber {
    fn from(value: SimpleNumber) -> Self {
        Self {
            re: value,
            im: SimpleNumber::Fixnum(0),
        }
    }
}

impl PartialEq for ComplexNumber {
    fn eq(&self, rhs: &ComplexNumber) -> bool {
        self.re == rhs.re && self.im == rhs.im
    }
}

impl Neg for ComplexNumber {
    type Output = ComplexNumber;

    fn neg(self) -> ComplexNumber {
        Self {
            re: -self.re,
            im: -self.im,
        }
    }
}

impl Neg for &ComplexNumber {
    type Output = ComplexNumber;

    fn neg(self) -> ComplexNumber {
        ComplexNumber {
            re: -(&self.re),
            im: -(&self.im),
        }
    }
}

impl Add<&ComplexNumber> for &ComplexNumber {
    type Output = ComplexNumber;

    fn add(self, rhs: &ComplexNumber) -> ComplexNumber {
        ComplexNumber {
            re: (&self.re).add(&rhs.re),
            im: (&self.im).add(&rhs.im),
        }
    }
}

impl Add<ComplexNumber> for ComplexNumber {
    type Output = ComplexNumber;

    fn add(self, rhs: ComplexNumber) -> ComplexNumber {
        ComplexNumber {
            re: self.re.add(rhs.re),
            im: self.im.add(rhs.im),
        }
    }
}

impl Sub<&ComplexNumber> for &ComplexNumber {
    type Output = ComplexNumber;

    fn sub(self, rhs: &ComplexNumber) -> ComplexNumber {
        ComplexNumber {
            re: (&self.re).sub(&rhs.re),
            im: (&self.im).sub(&rhs.im),
        }
    }
}

impl Sub<ComplexNumber> for ComplexNumber {
    type Output = ComplexNumber;

    fn sub(self, rhs: ComplexNumber) -> ComplexNumber {
        ComplexNumber {
            re: self.re.sub(rhs.re),
            im: self.im.sub(rhs.im),
        }
    }
}

impl Mul<&ComplexNumber> for &ComplexNumber {
    type Output = ComplexNumber;

    fn mul(self, rhs: &ComplexNumber) -> ComplexNumber {
        let re = &self.re * &rhs.re - &self.im * &rhs.im;
        let im = &self.re * &rhs.im + &self.im * &rhs.re;
        ComplexNumber::new(re, im)
    }
}

impl Mul<ComplexNumber> for ComplexNumber {
    type Output = ComplexNumber;

    fn mul(self, rhs: ComplexNumber) -> ComplexNumber {
        (&self).mul(&rhs)
    }
}

impl Div for &ComplexNumber {
    type Output = ComplexNumber;

    fn div(self, rhs: &ComplexNumber) -> ComplexNumber {
        let norm_sqr = rhs.re.powi(2) + rhs.im.powi(2);
        let re = self.re.clone() * rhs.re.clone() + self.im.clone() * rhs.im.clone();
        let im = self.im.clone() * rhs.re.clone() - self.re.clone() * rhs.im.clone();
        ComplexNumber {
            re: re / norm_sqr.clone(),
            im: im / norm_sqr,
        }
    }
}

impl Div for ComplexNumber {
    type Output = ComplexNumber;

    fn div(self, rhs: ComplexNumber) -> ComplexNumber {
        &self / &rhs
    }
}

impl fmt::Display for ComplexNumber {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.re)?;
        if self.im.is_positive() && !self.im.is_nan() && !self.im.is_infinite() {
            write!(f, "+")?;
        }
        write!(f, "{}i", self.im)
    }
}

impl fmt::Debug for ComplexNumber {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{:?}", self.re)?;
        if self.im.is_positive() && !self.im.is_nan() && !self.im.is_infinite() {
            write!(f, "+")?;
        }
        write!(f, "{:?}i", self.im)
    }
}

impl fmt::Display for Number {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => write!(f, "{simple}"),
            NumberInner::Complex(complex) => write!(f, "{complex}"),
        }
    }
}

impl fmt::Debug for Number {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match &*self.as_inner_ref() {
            NumberInner::Simple(simple) => write!(f, "{simple:?}"),
            NumberInner::Complex(complex) => write!(f, "{complex:?}"),
        }
    }
}

impl Hash for Number {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        let inner = self.as_inner_ref();
        std::mem::discriminant(inner.as_ref()).hash(state);
        match &*inner {
            NumberInner::Simple(simple) => simple.hash(state),
            NumberInner::Complex(complex) => {
                complex.re.hash(state);
                complex.im.hash(state);
            }
        }
    }
}

impl PartialEq for Number {
    fn eq(&self, rhs: &Self) -> bool {
        match (&*self.as_inner_ref(), &*rhs.as_inner_ref()) {
            (NumberInner::Simple(lhs), NumberInner::Simple(rhs)) => lhs.eq(rhs),
            (NumberInner::Complex(lhs), NumberInner::Simple(rhs)) if lhs.im.is_zero() => {
                lhs.re.eq(rhs)
            }
            (NumberInner::Simple(lhs), NumberInner::Complex(rhs)) if rhs.im.is_zero() => {
                lhs.eq(&rhs.re)
            }
            (NumberInner::Complex(lhs), NumberInner::Complex(rhs)) => lhs == rhs,
            _ => false,
        }
    }
}

impl PartialOrd for Number {
    fn partial_cmp(&self, rhs: &Self) -> Option<Ordering> {
        match (&*self.as_inner_ref(), &*rhs.as_inner_ref()) {
            (NumberInner::Simple(lhs), NumberInner::Simple(rhs)) => lhs.partial_cmp(rhs),
            (NumberInner::Complex(lhs), NumberInner::Simple(rhs)) if lhs.im.is_zero() => {
                lhs.re.partial_cmp(rhs)
            }
            (NumberInner::Simple(lhs), NumberInner::Complex(rhs)) if rhs.im.is_zero() => {
                lhs.partial_cmp(&rhs.re)
            }
            (NumberInner::Complex(lhs), NumberInner::Complex(rhs))
                if lhs.im.is_zero() && rhs.im.is_zero() =>
            {
                lhs.re.partial_cmp(&rhs.re)
            }
            _ => None,
        }
    }
}

impl Neg for Number {
    type Output = Number;

    fn neg(self) -> Self {
        match &*self.as_inner_ref() {
            NumberInner::Simple(this) => Number::from(-this),
            NumberInner::Complex(this) => Number::from(-this),
        }
    }
}

impl Neg for &'_ Number {
    type Output = Number;

    fn neg(self) -> Number {
        match &*self.as_inner_ref() {
            NumberInner::Simple(this) => Number::from(-this),
            NumberInner::Complex(this) => Number::from(-this),
        }
    }
}

macro_rules! impl_op_for_number {
    ($trait:ident, $op:ident) => {
        impl $trait for &Number {
            type Output = Number;

            fn $op(self, rhs: &Number) -> Self::Output {
                match (&*self.as_inner_ref(), &*rhs.as_inner_ref()) {
                    (NumberInner::Simple(lhs), NumberInner::Simple(rhs)) => {
                        Number::from(lhs.$op(rhs))
                    }
                    (NumberInner::Simple(lhs), NumberInner::Complex(rhs)) => {
                        Number::from((&ComplexNumber::from(lhs.clone())).$op(rhs))
                    }
                    (NumberInner::Complex(lhs), NumberInner::Simple(rhs)) => {
                        Number::from(lhs.$op(&ComplexNumber::from(rhs.clone())))
                    }
                    (NumberInner::Complex(lhs), NumberInner::Complex(rhs)) => {
                        Number::from(lhs.$op(rhs))
                    }
                }
            }
        }

        impl $trait for Number {
            type Output = Number;

            fn $op(self, rhs: Number) -> Self::Output {
                (&self).$op(&rhs)
            }
        }
    };
}

impl_op_for_number!(Add, add);
impl_op_for_number!(Sub, sub);
impl_op_for_number!(Mul, mul);
impl_op_for_number!(Div, div);

////////////////////////////////////////////////////////////////////////////////
// Numerical built-ins:

#[define(name = "number?", lib = "(rnrs base builtins (6))")]
pub fn is_number(arg: Value) -> bool {
    arg.type_of() == ValueType::Number
}

#[define(name = "complex?", lib = "(rnrs base builtins (6))")]
pub fn is_complex(arg: Value) -> bool {
    arg.cast::<Number>()
        .as_ref()
        .is_some_and(Number::is_complex)
}

#[define(name = "real?", lib = "(rnrs base builtins (6))")]
pub fn is_real(arg: Value) -> bool {
    arg.cast::<Number>().as_ref().is_some_and(Number::is_real)
}

#[define(name = "rational?", lib = "(rnrs base builtins (6))")]
pub fn is_rational(arg: Value) -> bool {
    arg.cast::<Number>()
        .as_ref()
        .is_some_and(Number::is_rational)
}

#[define(name = "integer?", lib = "(rnrs base builtins (6))")]
pub fn is_integer(arg: Value) -> bool {
    arg.cast::<Number>()
        .as_ref()
        .is_some_and(Number::is_integer)
}

#[define(name = "real-valued?", lib = "(rnrs base builtins (6))")]
pub fn real_valued_pred(arg: Value) -> bool {
    arg.cast::<Number>()
        .as_ref()
        .is_some_and(Number::is_real_valued)
}

#[define(name = "rational-valued?", lib = "(rnrs base builtins (6))")]
pub fn rational_valued_pred(arg: Value) -> bool {
    arg.cast::<Number>()
        .as_ref()
        .is_some_and(Number::is_rational_valued)
}

#[define(name = "integer-valued?", lib = "(rnrs base builtins (6))")]
pub fn integer_valued_pred(arg: Value) -> bool {
    arg.cast::<Number>()
        .as_ref()
        .is_some_and(Number::is_integer_valued)
}

#[define(name = "exact?", lib = "(rnrs base builtins (6))")]
pub fn exact_pred(z: Number) -> bool {
    z.is_exact()
}

#[define(name = "inexact?", lib = "(rnrs base builtins (6))")]
pub fn inexact_pred(z: Number) -> bool {
    z.is_inexact()
}

#[define(name = "inexact", lib = "(rnrs base builtins (6))")]
pub fn inexact(z: Number) -> Number {
    z.inexact()
}

#[define(name = "exact", lib = "(rnrs base builtins (6))")]
pub fn exact(z: Number) -> Number {
    z.exact()
}

#[define(name = "=", lib = "(rnrs base builtins (6))")]
pub fn equal(#[rest_args] args: Value) -> Result<bool, Exception> {
    equal_prim(iter(&args))
}

pub(crate) fn equal_prim<'gc>(
    vals: impl IntoIterator<Item = Value<'gc>>,
) -> Result<bool, Exception> {
    let mut vals = vals.into_iter();
    if let Some(first) = vals.next() {
        if first.number_ref().is_none() {
            first.try_to::<Number>()?;
        }
        for next in vals {
            let is_equal = match integers(&first, &next) {
                Some((first, next)) => first == next,
                None => first.try_to::<Number>()? == next.try_to()?,
            };
            if !is_equal {
                return Ok(false);
            }
        }
    }
    Ok(true)
}

/// Both values, if they are big integers.
fn integers<'a>(lhs: &'a Value, rhs: &'a Value) -> Option<(IntegerRef<'a>, IntegerRef<'a>)> {
    match (lhs.number_ref()?, rhs.number_ref()?) {
        (NumberRef::Integer(lhs), NumberRef::Integer(rhs)) => Some((lhs, rhs)),
        _ => None,
    }
}

fn compare(prev: &Value, next: &Value) -> Result<Option<Ordering>, Exception> {
    if let Some((prev, next)) = integers(prev, next) {
        return Ok(Some(prev.cmp(&next)));
    }
    let prev_num: Number = prev.try_to()?;
    let next_num: Number = next.try_to()?;
    if !prev_num.is_real() || !next_num.is_real() {
        return Err(Exception::type_error("real", "complex"));
    }
    Ok(prev_num.partial_cmp(&next_num))
}

#[define(name = "<", lib = "(rnrs base builtins (6))")]
pub fn lesser(#[rest_args] args: Value) -> Result<bool, Exception> {
    lesser_prim(iter(&args))
}

pub(crate) fn lesser_prim<'gc>(
    vals: impl IntoIterator<Item = Value<'gc>>,
) -> Result<bool, Exception> {
    let mut vals = vals.into_iter();
    if let Some(head) = vals.next() {
        let mut prev = head;
        for next in vals {
            if !matches!(compare(&prev, &next)?, Some(Ordering::Less)) {
                return Ok(false);
            }
            prev = next;
        }
    }
    Ok(true)
}

#[define(name = ">", lib = "(rnrs base builtins (6))")]
pub fn greater(#[rest_args] args: Value) -> Result<bool, Exception> {
    greater_prim(iter(&args))
}

pub(crate) fn greater_prim<'gc>(
    vals: impl IntoIterator<Item = Value<'gc>>,
) -> Result<bool, Exception> {
    let mut vals = vals.into_iter();
    if let Some(head) = vals.next() {
        let mut prev = head;
        for next in vals {
            if !matches!(compare(&prev, &next)?, Some(Ordering::Greater)) {
                return Ok(false);
            }
            prev = next;
        }
    }
    Ok(true)
}

#[define(name = "<=", lib = "(rnrs base builtins (6))")]
pub fn lesser_equal(#[rest_args] args: Value) -> Result<bool, Exception> {
    lesser_equal_prim(iter(&args))
}

pub(crate) fn lesser_equal_prim<'gc>(
    vals: impl IntoIterator<Item = Value<'gc>>,
) -> Result<bool, Exception> {
    let mut vals = vals.into_iter();
    if let Some(head) = vals.next() {
        let mut prev = head;
        for next in vals {
            if !matches!(
                compare(&prev, &next)?,
                Some(Ordering::Equal | Ordering::Less)
            ) {
                return Ok(false);
            }
            prev = next;
        }
    }
    Ok(true)
}

#[define(name = ">=", lib = "(rnrs base builtins (6))")]
pub fn greater_equal(#[rest_args] args: Value) -> Result<bool, Exception> {
    greater_equal_prim(iter(&args))
}

pub(crate) fn greater_equal_prim<'gc>(
    vals: impl IntoIterator<Item = Value<'gc>>,
) -> Result<bool, Exception> {
    let mut vals = vals.into_iter();
    if let Some(head) = vals.next() {
        let mut prev = head;
        for next in vals {
            if !matches!(
                compare(&prev, &next)?,
                Some(Ordering::Equal | Ordering::Greater)
            ) {
                return Ok(false);
            }
            prev = next;
        }
    }
    Ok(true)
}

#[define(name = "zero?", lib = "(rnrs base builtins (6))")]
pub fn zero(num: Number) -> bool {
    num.is_zero()
}

#[define(name = "odd?", lib = "(rnrs base builtins (6))")]
pub fn odd(int: Integer) -> bool {
    int.odd()
}

#[define(name = "even?", lib = "(rnrs base builtins (6))")]
pub fn even(int: Integer) -> bool {
    int.even()
}

#[define(name = "finite?", lib = "(rnrs base builtins (6))")]
pub fn is_finite(num: SimpleNumber) -> bool {
    num.is_finite()
}

#[define(name = "infinite?", lib = "(rnrs base builtins (6))")]
pub fn is_infinite(num: SimpleNumber) -> bool {
    num.is_infinite()
}

#[define(name = "nan?", lib = "(rnrs base builtins (6))")]
pub fn is_nan(num: SimpleNumber) -> bool {
    num.is_nan()
}

#[define(name = "+", lib = "(rnrs base builtins (6))")]
pub fn add(#[rest_args] args: Value) -> Result<Number, Exception> {
    add_prim(iter(&args))
}

pub(crate) fn add_prim<'gc>(
    vals: impl IntoIterator<Item = Value<'gc>>,
) -> Result<Number, Exception> {
    let mut vals = vals.into_iter();
    let Some(first) = vals.next() else {
        return Ok(Number::from(0));
    };
    let mut result: Number = first.try_to()?;
    for val in vals {
        let num: Number = val.try_to()?;
        result = result + num;
    }
    Ok(result)
}

#[define(name = "*", lib = "(rnrs base builtins (6))")]
pub fn mul(#[rest_args] args: Value) -> Result<Number, Exception> {
    mul_prim(iter(&args))
}

pub(crate) fn mul_prim<'gc>(
    vals: impl IntoIterator<Item = Value<'gc>>,
) -> Result<Number, Exception> {
    let mut vals = vals.into_iter();
    let Some(first) = vals.next() else {
        return Ok(Number::from(1));
    };
    let mut result: Number = first.try_to()?;
    for val in vals {
        let num: Number = val.try_to()?;
        result = result * num;
    }
    Ok(result)
}

#[define(name = "-", lib = "(rnrs base builtins (6))")]
pub fn sub<'gc>(arg1: Value<'gc>, #[rest_args] args: Value<'gc>) -> Result<Number, Exception> {
    sub_prim(&arg1, iter(&args))
}

pub(crate) fn sub_prim<'gc>(
    val1: &Value<'gc>,
    vals: impl IntoIterator<Item = Value<'gc>>,
) -> Result<Number, Exception> {
    let mut val1: Number = val1.try_to()?;
    let mut vals = vals.into_iter().peekable();
    if vals.peek().is_none() {
        Ok(-val1)
    } else {
        for val in vals {
            let num: Number = val.try_to()?;
            val1 = val1 - num;
        }
        Ok(val1)
    }
}

#[define(name = "/", lib = "(rnrs base builtins (6))")]
pub fn div<'gc>(arg1: Value<'gc>, #[rest_args] args: Value<'gc>) -> Result<Number, Exception> {
    div_prim(&arg1, iter(&args))
}

pub(crate) fn div_prim<'gc>(
    val1: &Value<'gc>,
    vals: impl IntoIterator<Item = Value<'gc>>,
) -> Result<Number, Exception> {
    let val1: Number = val1.try_to()?;
    let mut vals = vals.into_iter().peekable();
    if vals.peek().is_none() {
        if val1.is_zero() && val1.is_exact() {
            return Err(Exception::error("division by zero"));
        }
        return Ok(Number::from(1) / val1);
    }
    let mut result = val1.clone();
    for val in vals {
        let num: Number = val.try_to()?;
        if num.is_zero() && num.is_exact() {
            return Err(Exception::error("division by zero"));
        }
        result = result / num;
    }
    Ok(result)
}

#[define(name = "div-and-mod", lib = "(rnrs base builtins (6))")]
pub fn div_mod(
    x1: SimpleNumber,
    x2: SimpleNumber,
) -> Result<(SimpleNumber, SimpleNumber), Exception> {
    if x2.is_zero() {
        return Err(Exception::error("division by zero"));
    }
    let nd = x1.div_euclid(&x2);
    let nd_x2 = &x2 * &nd;
    let modulo = if nd_x2 < x1 { x1 - nd_x2 } else { nd_x2 - x1 };
    Ok((nd, modulo))
}

#[define(name = "div", lib = "(rnrs base builtins (6))")]
pub fn integer_division(x1: SimpleNumber, x2: SimpleNumber) -> Result<SimpleNumber, Exception> {
    if x2.is_zero() {
        Err(Exception::error("division by zero"))
    } else {
        Ok(x1.div_euclid(&x2))
    }
}

#[define(name = "mod", lib = "(rnrs base builtins (6))")]
pub fn modulo(x1: SimpleNumber, x2: SimpleNumber) -> Result<SimpleNumber, Exception> {
    if x2.is_zero() {
        return Err(Exception::error("modulo by zero"));
    }
    let nd = x1.div_euclid(&x2);
    let nd_x2 = &x2 * &nd;
    if nd_x2 < x1 {
        Ok(x1 - nd_x2)
    } else {
        Ok(nd_x2 - x1)
    }
}

#[define(name = "numerator", lib = "(rnrs base builtins (6))")]
pub fn numerator<'gc>(scope: &GcScope<'gc>, num: SimpleNumber) -> Value<'gc> {
    match num {
        SimpleNumber::Rational(r) => Value::new(
            scope,
            Integer::from_sign_and_abs(r >= 0i64, r.into_numerator()),
        ),
        _ => Value::new(scope, num),
    }
}

#[define(name = "denominator", lib = "(rnrs base builtins (6))")]
pub fn denominator<'gc>(scope: &GcScope<'gc>, num: SimpleNumber) -> Result<Value<'gc>, Exception> {
    match num {
        SimpleNumber::Rational(r) => Ok(Value::new(scope, Integer::from(r.into_denominator()))),
        SimpleNumber::Flonum(r) => Ok(Value::new(
            scope,
            f64::rounding_from(
                &Rational::try_from_float_simplest(r)
                    .map_err(|_| Exception::error("not a rational"))?
                    .into_denominator(),
                RoundingMode::Nearest,
            )
            .0,
        )),
        _ => Ok(Value::new(scope, 1)),
    }
}

#[define(name = "floor", lib = "(rnrs base builtins (6))")]
pub fn floor<'gc>(scope: &GcScope<'gc>, num: SimpleNumber) -> Value<'gc> {
    match num {
        SimpleNumber::Rational(r) => {
            Value::new(scope, Integer::rounding_from(r, RoundingMode::Floor).0)
        }
        SimpleNumber::Flonum(r) => Value::new(scope, r.floor()),
        _ => Value::new(scope, num),
    }
}

#[define(name = "ceiling", lib = "(rnrs base builtins (6))")]
pub fn ceiling<'gc>(scope: &GcScope<'gc>, num: SimpleNumber) -> Value<'gc> {
    match num {
        SimpleNumber::Rational(r) => {
            Value::new(scope, Integer::rounding_from(r, RoundingMode::Ceiling).0)
        }
        SimpleNumber::Flonum(r) => Value::new(scope, r.ceil()),
        _ => Value::new(scope, num),
    }
}

#[define(name = "truncate", lib = "(rnrs base builtins (6))")]
pub fn truncate<'gc>(scope: &GcScope<'gc>, num: SimpleNumber) -> Value<'gc> {
    match num {
        SimpleNumber::Rational(r) => {
            Value::new(scope, Integer::rounding_from(r, RoundingMode::Down).0)
        }
        SimpleNumber::Flonum(r) => Value::new(scope, r.trunc()),
        _ => Value::new(scope, num),
    }
}

#[define(name = "round", lib = "(rnrs base builtins (6))")]
pub fn round<'gc>(scope: &GcScope<'gc>, num: SimpleNumber) -> Value<'gc> {
    match num {
        SimpleNumber::Rational(r) => {
            Value::new(scope, Integer::rounding_from(r, RoundingMode::Nearest).0)
        }
        SimpleNumber::Flonum(r) => Value::new(scope, r.round_ties_even()),
        _ => Value::new(scope, num),
    }
}

#[define(name = "exp", lib = "(rnrs base builtins (6))")]
pub fn exp(z: Number) -> Number {
    z.exp()
}

#[define(name = "log", lib = "(rnrs base builtins (6))")]
pub fn log(z: Value, base: Option<f64>) -> Result<f64, Exception> {
    let num = match z.try_to::<SimpleNumber>()? {
        SimpleNumber::Fixnum(i) => i as f64,
        SimpleNumber::BigInteger(i) => f64::rounding_from(&i, RoundingMode::Nearest).0,
        SimpleNumber::Rational(r) => f64::rounding_from(&r, RoundingMode::Nearest).0,
        SimpleNumber::Flonum(r) => r,
    };
    if let Some(base) = base {
        Ok(num.log(base))
    } else {
        Ok(num.ln())
    }
}

#[define(name = "sin", lib = "(rnrs base builtins (6))")]
pub fn sin(z: Number) -> Number {
    z.sin()
}

#[define(name = "cos", lib = "(rnrs base builtins (6))")]
pub fn cos(z: Number) -> Number {
    z.cos()
}

#[define(name = "tan", lib = "(rnrs base builtins (6))")]
pub fn tan(z: Number) -> Number {
    z.tan()
}

#[define(name = "asin", lib = "(rnrs base builtins (6))")]
pub fn asin(z: Number) -> Number {
    z.asin()
}

#[define(name = "acos", lib = "(rnrs base builtins (6))")]
pub fn acos(z: Number) -> Number {
    z.acos()
}

#[define(name = "atan", lib = "(rnrs base builtins (6))")]
pub fn atan(z: Number) -> Number {
    z.atan()
}

#[define(name = "sqrt", lib = "(rnrs base builtins (6))")]
pub fn sqrt(z: Number) -> Number {
    z.sqrt()
}

#[define(name = "exact-integer-sqrt", lib = "(rnrs base builtins (6))")]
pub fn exact_integer_sqrt(arg: Integer) -> Result<(Integer, Integer), Exception> {
    if arg < 0 {
        return Err(Exception::error(
            "exact-integer-sqrt requires a non-negative integer",
        ));
    }
    let s = (&arg).floor_sqrt();
    let r = arg - &s * &s;
    Ok((s, r))
}

#[define(name = "expt", lib = "(rnrs base builtins (6))")]
pub fn expt(z1: Number, z2: Number) -> Result<Number, Exception> {
    z1.pow(&z2)
}

#[define(name = "make-rectangular", lib = "(rnrs base builtins (6))")]
pub fn make_rectangular(x1: SimpleNumber, x2: SimpleNumber) -> ComplexNumber {
    ComplexNumber::new(x1, x2)
}

#[define(name = "make-polar", lib = "(rnrs base builtins (6))")]
pub fn make_polar(x1: SimpleNumber, x2: SimpleNumber) -> ComplexNumber {
    ComplexNumber::from_polar(x1, x2)
}

#[define(name = "real-part", lib = "(rnrs base builtins (6))")]
pub fn real_part<'gc>(scope: &GcScope<'gc>, num: Number) -> Value<'gc> {
    if let Some(complex) = num.as_complex() {
        Value::new(scope, complex.re.clone())
    } else {
        Value::new(scope, num)
    }
}

#[define(name = "imag-part", lib = "(rnrs base builtins (6))")]
pub fn imag_part(num: Number) -> SimpleNumber {
    if let Some(complex) = num.as_complex() {
        complex.im.clone()
    } else {
        SimpleNumber::zero()
    }
}

#[define(name = "magnitude", lib = "(rnrs base builtins (6))")]
pub fn magnitude<'gc>(scope: &GcScope<'gc>, num: Number) -> Value<'gc> {
    match &*num.as_inner_ref() {
        NumberInner::Complex(complex) => Value::new(scope, complex.magnitude()),
        NumberInner::Simple(SimpleNumber::Flonum(r)) => Value::new(scope, r.abs()),
        NumberInner::Simple(simple) => Value::new(scope, simple.abs()),
    }
}

#[define(name = "angle", lib = "(rnrs base builtins (6))")]
pub fn angle(z: ComplexNumber) -> SimpleNumber {
    let (_, angle) = z.to_polar();
    angle
}

#[define(name = "number->string", lib = "(rnrs base builtins (6))")]
pub fn number_to_string(
    z: ComplexNumber,
    radix: Option<u32>,
    precision: Option<usize>,
) -> Result<String, Exception> {
    let radix = radix.unwrap_or(10);
    if !matches!(radix, 2 | 8 | 10 | 16) {
        return Err(Exception::error(format!(
            "invalid radix ({radix}) must be 2, 8, 10 or 16"
        )));
    }
    z.to_string(radix, precision).ok_or_else(|| {
        Exception::implementation_restriction(format!("could not format {z} with radix {radix}"))
    })
}

#[define(name = "string->number", lib = "(rnrs base builtins (6))")]
pub fn string_to_number<'gc>(
    s: SchemeString<'gc>,
    radix: Option<u32>,
    scope: &GcScope<'gc>,
) -> Result<Value<'gc>, Exception> {
    let radix = match radix {
        None => 10,
        Some(radix) => match radix {
            radix @ (2 | 8 | 10 | 16) => radix,
            radix => {
                return Err(Exception::error(format!(
                    "invalid radix ({radix}) must be 2, 8, 10 or 16"
                )));
            }
        },
    };

    // TODO: This is not ideal
    let number = with_text(scope, s.as_bytes().to_vec(), |session| {
        poll_immediate(lex_number(session, radix))
    });

    Ok(number
        .and_then(|number| Number::try_from(number).ok())
        .into_value(scope))
}

#[maybe_async]
fn lex_number(session: Session<'_>, radix: u32) -> Option<LexNumber> {
    let mut lexer = Lexer::new(session, Span::default());
    let number = maybe_await!(lexer.number(radix)).ok()??;
    let rest = maybe_await!(lexer.take()).ok().flatten();
    rest.is_none().then_some(number)
}

/// R6RS Fixnums
pub struct Fixnum(pub i64);

impl<'gc> From<&Value<'gc>> for Option<Fixnum> {
    fn from(value: &Value<'gc>) -> Option<Fixnum> {
        if let Some(num) = value.cast::<Number>()
            && let NumberInner::Simple(simple) = &*num.as_inner_ref()
            && let SimpleNumber::Fixnum(fixnum) = simple
        {
            Some(Fixnum(*fixnum))
        } else {
            None
        }
    }
}

impl<'gc> TryFrom<&Value<'gc>> for Fixnum {
    type Error = Exception;

    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        if let Some(num) = value.cast::<Number>()
            && let NumberInner::Simple(simple) = &*num.as_inner_ref()
            && let SimpleNumber::Fixnum(fixnum) = simple
        {
            Ok(Fixnum(*fixnum))
        } else {
            Err(Exception::error("value is not a fixnum"))
        }
    }
}

#[define(name = "fixnum?", lib = "(rnrs arithmetic fixnums (6))")]
pub fn fixnum_pred(obj: Value) -> bool {
    obj.cast::<Fixnum>().is_some()
}

#[define(name = "fixnum-width", lib = "(rnrs arithmetic fixnums (6))")]
pub fn fixnum_width() -> i64 {
    64
}

#[define(name = "least-fixnum", lib = "(rnrs arithmetic fixnums (6))")]
pub fn least_fixnum() -> i64 {
    i64::MIN
}

#[define(name = "greatest-fixnum", lib = "(rnrs arithmetic fixnums (6))")]
pub fn greatest_fixnum() -> i64 {
    i64::MAX
}

/// R6RS Flonums
pub struct Flonum(pub f64);

impl<'gc> From<&Value<'gc>> for Option<Flonum> {
    fn from(value: &Value<'gc>) -> Option<Flonum> {
        if let Some(num) = value.cast::<Number>()
            && let NumberInner::Simple(simple) = &*num.as_inner_ref()
            && let SimpleNumber::Flonum(flonum) = simple
        {
            Some(Flonum(*flonum))
        } else {
            None
        }
    }
}

impl<'gc> TryFrom<&Value<'gc>> for Flonum {
    type Error = Exception;

    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        if let Some(num) = value.cast::<Number>()
            && let NumberInner::Simple(simple) = &*num.as_inner_ref()
            && let SimpleNumber::Flonum(flonum) = simple
        {
            Ok(Flonum(*flonum))
        } else {
            Err(Exception::error("value is not a flonum"))
        }
    }
}

#[define(name = "flonum?", lib = "(rnrs arithmetic flonums (6))")]
pub fn flonum_pred(obj: Value) -> bool {
    obj.cast::<Flonum>().is_some()
}

enum IntegerRatio {
    Fixnum(i64, i64),
    Exact(Integer, Integer),
    Inexact(f64, f64),
}

impl IntegerRatio {
    fn new(n: &SimpleNumber, d: &SimpleNumber) -> Result<Self, Exception> {
        fn exact(num: &SimpleNumber) -> Option<Either<i64, Integer>> {
            match num {
                SimpleNumber::Fixnum(fixnum) => Some(Either::Left(*fixnum)),
                SimpleNumber::BigInteger(bignum) => Some(Either::Right(bignum.clone())),
                SimpleNumber::Rational(rat) => Some(Either::Right(Integer::from_sign_and_abs(
                    *rat >= 0i64,
                    rat.to_numerator(),
                ))),
                _ => None,
            }
        }

        if !n.is_integer() {
            return Err(Exception::type_error("integer", "non-integer"));
        }

        if !d.is_integer() {
            return Err(Exception::type_error("integer", "non-integer"));
        }

        if d.is_zero() {
            return Err(Exception::error("division by zero"));
        }

        Ok(match (exact(n), exact(d)) {
            (Some(Either::Left(n)), Some(Either::Left(d))) => Self::Fixnum(n, d),
            (Some(Either::Right(n)), Some(Either::Left(d))) => Self::Exact(n, Integer::from(d)),
            (Some(Either::Left(n)), Some(Either::Right(d))) => Self::Exact(Integer::from(n), d),
            (Some(Either::Right(n)), Some(Either::Right(d))) => Self::Exact(n, d),
            (None, _) | (_, None) => Self::Inexact(n.to_f64(), d.to_f64()),
        })
    }
}

#[define(lib = "(rnrs base builtins (6))")]
pub fn quotient(n: SimpleNumber, d: SimpleNumber) -> Result<SimpleNumber, Exception> {
    match IntegerRatio::new(&n, &d)? {
        IntegerRatio::Fixnum(n, d) => Ok(n.checked_div(d).map_or_else(
            || SimpleNumber::from(Integer::from(1u64 << 63)),
            SimpleNumber::from,
        )),
        IntegerRatio::Exact(n, d) => Ok(SimpleNumber::from(n / d)),
        IntegerRatio::Inexact(n, d) => Ok(SimpleNumber::from((n / d).trunc())),
    }
}

#[define(lib = "(rnrs base builtins (6))")]
pub fn remainder(n: SimpleNumber, d: SimpleNumber) -> Result<SimpleNumber, Exception> {
    match IntegerRatio::new(&n, &d)? {
        IntegerRatio::Fixnum(n, d) => Ok(SimpleNumber::from(n.wrapping_rem(d))),
        IntegerRatio::Exact(n, d) => Ok(SimpleNumber::from(n % d)),
        IntegerRatio::Inexact(n, d) => Ok(SimpleNumber::from(n % d)),
    }
}

#[define(name = "modulo", lib = "(rnrs base builtins (6))")]
pub fn floor_modulo(n: SimpleNumber, d: SimpleNumber) -> Result<SimpleNumber, Exception> {
    match IntegerRatio::new(&n, &d)? {
        IntegerRatio::Fixnum(n, d) => {
            let r = n.wrapping_rem(d);
            let r = if r != 0 && (r < 0) != (d < 0) {
                r + d
            } else {
                r
            };
            Ok(SimpleNumber::from(r))
        }
        IntegerRatio::Exact(n, d) => Ok(SimpleNumber::from(n.mod_op(d))),
        IntegerRatio::Inexact(n, d) => {
            let r = n % d;
            let r = if r != 0.0 && (r < 0.0) != (d < 0.0) {
                r + d
            } else {
                r
            };
            Ok(SimpleNumber::from(r))
        }
    }
}

#[cfg(all(test, not(feature = "async")))]
mod tests {
    use std::hash::DefaultHasher;

    use super::*;
    use crate::{env::TopLevelEnvironment, gc::Mutator, runtime::Runtime};

    const EDGES: [i64; 8] = [0, 1, -1, -32, -256, i64::MIN, i64::MIN + 1, i64::MAX];

    fn eval(m: &mut Mutator, env: &TopLevelEnvironment, code: &str) -> String {
        let values = env.eval(m, true, code).unwrap();
        m.enter(|scope| values[0].read(scope).to_string())
    }

    /// `check` gets the code of each edge as a literal and as a computed number.
    fn for_each_edge(check: impl Fn(&mut Mutator, &TopLevelEnvironment, i64, &str)) {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.eval(m, true, "(import (rnrs)) (define big (expt 10 30))")
            .unwrap();
        for n in EDGES {
            check(m, &env, n, &n.to_string());
            check(m, &env, n, &format!("(- (+ big {n}) big)"));
        }
    }

    #[test]
    fn an_integer_is_printed_with_its_sign_in_each_radix() {
        for_each_edge(|m, env, n, code| {
            let (sign, abs) = (if n < 0 { "-" } else { "" }, n.unsigned_abs());
            for (radix, digits) in [
                (2, format!("{abs:b}")),
                (8, format!("{abs:o}")),
                (10, format!("{abs}")),
                (16, format!("{abs:X}")),
            ] {
                let printed = eval(m, env, &format!("(number->string {code} {radix})"));
                assert_eq!(printed, format!("{sign}{digits}"), "{code}");
            }
        });
    }

    #[test]
    fn a_conversion_checks_the_range() {
        for_each_edge(|m, env, n, code| {
            let value = env.eval(m, true, code).unwrap().remove(0);
            m.enter(|scope| {
                let value = value.read(scope);
                macro_rules! check {
                    ($($ty:ident),*) => {
                        $(
                            let expected = $ty::try_from(n).ok();
                            assert_eq!(value.cast::<$ty>(), expected, "{code}");
                            assert_eq!(value.try_to::<$ty>().ok(), expected, "{code}");
                        )*
                    };
                }
                check!(
                    u8, u16, u32, u64, u128, usize, i8, i16, i32, i64, i128, isize
                );
            });
        });
        for_each_edge(|m, env, n, code| {
            if n < 0 {
                let Err(error) = env.eval(m, true, &format!("(make-vector {code} 0)")) else {
                    panic!("a vector of {n} elements");
                };
                let expected = format!("cannot represent '{n}' as usize");
                let error = format!("{error:?}");
                assert!(error.contains(&expected), "{error}");
            }
        });
    }

    #[test]
    fn a_large_unsigned_integer_keeps_its_value() {
        for n in [0, i64::MAX as u64, 1 << 63, u64::MAX] {
            let number = SimpleNumber::from(n);
            assert_eq!(number.to_string(10, None), Some(format!("{n}")));
            assert_eq!(u64::try_from(number).unwrap(), n);
        }
    }

    #[test]
    fn an_exponent_can_be_each_integer() {
        for_each_edge(|m, env, n, code| {
            assert_eq!(eval(m, env, &format!("(expt 1 {code})")), "1");
            let expected = if n % 2 == 0 { "1" } else { "-1" };
            assert_eq!(eval(m, env, &format!("(expt -1 {code})")), expected);
        });
        for_each_edge(|m, env, n, code| {
            if (-256..0).contains(&n) {
                let is_right = format!("(= (* (expt 2 {code}) (expt 2 {})) 1)", -n);
                assert_eq!(eval(m, env, &is_right), "#t");
            }
        });
    }

    #[test]
    fn a_zero_is_the_imaginary_part_with_a_plus() {
        for_each_edge(|m, env, n, code| {
            let sign = if n < 0 { "" } else { "+" };
            let printed = eval(m, env, &format!("(make-rectangular 2 {code})"));
            if n == 0 {
                assert_eq!(printed, "2");
                assert_eq!(
                    format!("{}", ComplexNumber::new(2.into(), 0.into())),
                    "2+0i"
                );
                assert_eq!(
                    format!("{}", ComplexNumber::new((-4).into(), 0.into()).sqrt()),
                    "0+2.0i"
                );
                assert_eq!(eval(m, env, "(make-rectangular 2 0.0)"), "2+0.0i");
                assert_eq!(eval(m, env, "(sqrt (make-rectangular -4 0.0))"), "0+2.0i");
            } else {
                assert_eq!(printed, format!("2{sign}{n}i"));
            }
        });
    }

    #[test]
    fn each_negation_of_the_least_fixnum_is_right() {
        let expected = Integer::from(1u64 << 63);
        for negated in [
            -SimpleNumber::from(i64::MIN),
            -&SimpleNumber::from(i64::MIN),
        ] {
            assert!(Integer::try_from(negated).unwrap() == expected);
        }
    }

    #[test]
    fn a_big_integer_is_compared_with_each_kind_of_number() {
        let big = || SimpleNumber::from(Integer::from(10).pow(30));
        let half = SimpleNumber::from(Rational::from_unsigneds(1u32, 2));
        let simple = |number: SimpleNumber| Number::from(number);
        let complex = |re, im| Number::from(ComplexNumber::new(re, im));
        let cases = [
            (simple(1.into()), Some(Ordering::Greater)),
            (simple(1e29.into()), Some(Ordering::Greater)),
            (simple(1e300.into()), Some(Ordering::Less)),
            // The float next to 10^30 is not 10^30.
            (
                simple(1e30.into()),
                10i128.pow(30).partial_cmp(&(1e30 as i128)),
            ),
            (simple(f64::INFINITY.into()), Some(Ordering::Less)),
            (simple(f64::NEG_INFINITY.into()), Some(Ordering::Greater)),
            (simple(f64::NAN.into()), None),
            (simple(&big() + &half), Some(Ordering::Less)),
            (simple(&big() - &half), Some(Ordering::Greater)),
            (complex(big(), 0.into()), Some(Ordering::Equal)),
        ];
        Runtime::handle().mutator().enter(|scope| {
            let value = Value::new(scope, big());
            for (other, order) in cases {
                let name = other.to_string();
                let other = Value::new(scope, other);
                for (args, order) in [
                    ([value, other], order),
                    ([other, value], order.map(Ordering::reverse)),
                ] {
                    let is = |expected: fn(Ordering) -> bool| order.is_some_and(expected);
                    let args = || args;
                    assert_eq!(equal_prim(args()).unwrap(), is(Ordering::is_eq), "{name}");
                    assert_eq!(lesser_prim(args()).unwrap(), is(Ordering::is_lt), "{name}");
                    assert_eq!(greater_prim(args()).unwrap(), is(Ordering::is_gt), "{name}");
                    assert_eq!(
                        lesser_equal_prim(args()).unwrap(),
                        is(Ordering::is_le),
                        "{name}"
                    );
                    assert_eq!(
                        greater_equal_prim(args()).unwrap(),
                        is(Ordering::is_ge),
                        "{name}"
                    );
                }
            }
            let complex_zero = Value::new(scope, complex(big(), 0.0.into()));
            for args in [[value, complex_zero], [complex_zero, value]] {
                assert!(equal_prim(args).unwrap());
                assert!(lesser_prim(args).is_err() && greater_equal_prim(args).is_err());
            }
            let complex = Value::new(scope, complex(big(), 1.into()));
            for args in [[value, complex], [complex, value]] {
                assert!(!equal_prim(args).unwrap());
                assert!(lesser_prim(args).is_err() && greater_equal_prim(args).is_err());
            }
            let null = Value::null();
            assert!(equal_prim([value]).unwrap());
            assert!(equal_prim([null]).is_err());
            assert!(equal_prim([value, null]).is_err());
            assert!(equal_prim([null, value]).is_err());
        });
    }

    #[test]
    fn eqv_compares_float_bits_with_equal_nans_and_rejects_mixed_exactness() {
        let eqv_hash = |n: &Number| {
            let mut hasher = DefaultHasher::new();
            n.eqv_hash(&mut hasher);
            hasher.finish()
        };

        let pos_zero = Number::from(0.0);
        let neg_zero = Number::from(-0.0);
        assert!(!pos_zero.eqv(&neg_zero));
        assert!(pos_zero.eqv(&pos_zero));
        assert!(neg_zero.eqv(&neg_zero));

        let nan_a = Number::from(f64::from_bits(0x7ff8_0000_0000_0001));
        let nan_b = Number::from(f64::from_bits(0xfff8_0000_0000_0002));
        assert!(nan_a.eqv(&nan_b));
        assert_eq!(eqv_hash(&nan_a), eqv_hash(&nan_b));

        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.eval(m, true, "(import (rnrs))").unwrap();
        for (expr, expected) in [
            ("(eqv? 0.0 -0.0)", "#f"),
            ("(eqv? 0.0 0.0)", "#t"),
            ("(eqv? -0.0 -0.0)", "#t"),
            ("(eqv? +nan.0 (- +nan.0))", "#t"),
            ("(eqv? 0 0.0)", "#f"),
            ("(eqv? 1 1.0)", "#f"),
            ("(eqv? 1/2 0.5)", "#f"),
            ("(eqv? (expt 2 100) (inexact (expt 2 100)))", "#f"),
        ] {
            assert_eq!(eval(m, &env, expr), expected, "{expr}");
        }
    }

    #[test]
    fn complex_with_exact_zero_imag_collapses_to_real() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.eval(
            m,
            true,
            "(import (rnrs))
             (define (eqv-matches? a b)
               (let ((t (make-eqv-hashtable)))
                 (hashtable-set! t a #t)
                 (hashtable-ref t b #f)))",
        )
        .unwrap();
        for expr in [
            "(real? (make-rectangular 3 0))",
            "(eqv? (make-rectangular 3 0) 3)",
            "(eqv-matches? (make-rectangular 3 0) 3)",
            "(real? (make-rectangular 3.0 0))",
            "(eqv? (make-rectangular 3.0 0) 3.0)",
            "(eqv-matches? (make-rectangular 3.0 0) 3.0)",
            "(real? (make-rectangular +nan.0 0))",
            "(eqv? (make-rectangular +nan.0 0) +nan.0)",
            "(real? 3+0i)",
            "(eqv? 3+0i 3)",
            "(real? 3.0+0i)",
            "(eqv? 3.0+0i 3.0)",
            "(real? (+ 1+1i 1-1i))",
            "(eqv? (+ 1+1i 1-1i) 2)",
        ] {
            assert_eq!(eval(m, &env, expr), "#t", "{expr}");
        }
        for expr in [
            "(real? (make-rectangular 3.0 0.0))",
            "(eqv? (make-rectangular 3.0 0.0) 3.0)",
            "(real? 3.0+0.0i)",
            "(eqv? 3.0+0.0i 3.0)",
            "(real? (make-rectangular 3 0.0))",
            "(eqv? (make-rectangular 3 0.0) 3)",
            "(eqv? 3.0+0.0i 3.0-0.0i)",
        ] {
            assert_eq!(eval(m, &env, expr), "#f", "{expr}");
        }
    }

    #[test]
    fn exact_expt_bounds_large_results_and_handles_unit_bases() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.eval(m, true, "(import (rnrs))").unwrap();
        for expr in [
            "(expt 1/2 (expt 2 60))",
            "(expt 1/2 (- (expt 2 60)))",
            "(expt 1/2 (expt 2 100))",
            "(expt 1/2 (- (expt 2 100)))",
            "(expt 2 (expt 2 60))",
            "(expt 2 (- (expt 2 60)))",
            "(expt 2 (expt 2 100))",
            "(expt 2 (- (expt 2 100)))",
            "(expt -2 (expt 2 60))",
            "(expt -2 (- (expt 2 60)))",
            "(expt -2 (expt 2 100))",
            "(expt -2 (- (expt 2 100)))",
            "(expt (expt 2 100) (expt 2 20))",
            "(expt (expt 2 100) (- (expt 2 20)))",
            "(expt (expt 2 100) (expt 2 100))",
            "(expt (expt 2 100) (- (expt 2 100)))",
        ] {
            assert!(env.eval(m, true, expr).is_err(), "{expr}");
        }
        for (expr, expected) in [
            ("(expt 1 (expt 2 100))", "1"),
            ("(expt 1 (- (expt 2 100)))", "1"),
            ("(expt -1 (expt 2 100))", "1"),
            ("(expt -1 (+ 1 (expt 2 100)))", "-1"),
            ("(expt -1 (- (expt 2 100)))", "1"),
            ("(expt -1 (- (+ 1 (expt 2 100))))", "-1"),
            ("(expt 1/2 10)", "1/1024"),
            ("(expt 1/2 -10)", "1024"),
        ] {
            assert_eq!(eval(m, &env, expr), expected, "{expr}");
        }
    }

    #[test]
    fn exact_integer_sqrt_rejects_negative_integers() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.eval(m, true, "(import (rnrs))").unwrap();
        assert!(env.eval(m, true, "(exact-integer-sqrt -1)").is_err());
        assert!(
            env.eval(m, true, "(exact-integer-sqrt (- (expt 2 100)))")
                .is_err()
        );
        assert_eq!(
            eval(
                m,
                &env,
                "(call-with-values (lambda () (exact-integer-sqrt 0)) list)"
            ),
            "(0 0)"
        );
        assert_eq!(
            eval(
                m,
                &env,
                "(call-with-values (lambda () (exact-integer-sqrt 11)) list)"
            ),
            "(3 2)"
        );
    }

    #[test]
    fn imag_part_magnitude_and_zero_pow_nan_match_r6rs() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.eval(m, true, "(import (rnrs))").unwrap();
        for (expr, expected) in [
            ("(imag-part 3)", "0"),
            ("(imag-part 3.0)", "0"),
            ("(imag-part 3+0i)", "0"),
            ("(imag-part (make-rectangular 3 0))", "0"),
            ("(exact? (imag-part 3.0))", "#t"),
            ("(exact? (imag-part 3+0i))", "#t"),
            ("(magnitude -3)", "3"),
            ("(magnitude -3+0i)", "3"),
            ("(magnitude (make-rectangular -3 0))", "3"),
            ("(magnitude -3.0)", "3.0"),
            ("(eqv? (magnitude -0.0) 0.0)", "#t"),
            ("(nan? (expt 0 +nan.0))", "#t"),
            ("(nan? (expt 0 (- +nan.0)))", "#t"),
            ("(nan? (expt 0.0 +nan.0))", "#t"),
        ] {
            assert_eq!(eval(m, &env, expr), expected, "{expr}");
        }
    }
}
