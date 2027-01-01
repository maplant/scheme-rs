//! Scheme values.
//!
//! Scheme values are dynamic and can contain essentially any value, similar to
//! an [`Arc<dyn Any>`](std::any::Any). Any type that has a valid scheme
//! representation (see [scheme types](#scheme-types) for more information) can
//! be converted easily to a Scheme `Value`. Converting a Rust primitive or
//! standard library type is done with [`Value::new`], in the scope that the value
//! is for:
//!
//! ```
//! # use scheme_rs::{runtime::Runtime, value::Value};
//! # Runtime::handle().mutator().enter(|scope| {
//! let value = Value::new(scope, 3.1415926f64);
//! # });
//! ```
//!
//! [`Value::immediate_from`] converts a type that never needs a heap object, such
//! as a `bool`, without a scope. `From` only changes the type of an object that
//! is already in the heap, such as a [`Procedure`].
//!
//! Converting a Value back to a concrete rust type can be done via the
//! [`TryFrom`] trait or by obtaining an enum through the
//! [`unpack`](Value::unpack) or [`unpacked_ref`](Value::unpacked_ref)
//! functions:
//!
//! ```
//! # use scheme_rs::{runtime::Runtime, value::{Value, UnpackedValue}};
//! # Runtime::handle().mutator().enter(|scope| {
//! # let value = Value::new(scope, 3.1415926f64);
//! let float: f64 = value.clone().try_into().unwrap();
//! let float: f64 = match value.unpack() {
//!     UnpackedValue::Number(num) => num.try_into().unwrap(),
//!     _ => unreachable!(),
//! };
//! # });
//! ```
//!
//! It is generally preferrable to use `try_into` as opposed to `unpack` since
//! `UnpackedValue` is an enumeration that is subject to change.
//!
//! Alternatively, the [`cast`](Value::cast)
//! method can be used to obtain an Option from a reference for more ergonomic
//! casting. There is also the [`try_to`](Value::try_to)
//! function that is similarly more ergonomic:
//!
//! ```
//! # use scheme_rs::{runtime::Runtime, value::Value};
//! # Runtime::handle().mutator().enter(|scope| {
//! let value = Value::new(scope, 3);
//! let float = value.cast::<f64>().unwrap();
//! let int = value.cast::<i64>().unwrap();
//! # });
//! ```
//!
//! ## Converting to and from arbitrary Rust types
//!
//! Besides primitives and standard library types, scheme-rs supports converting
//! arbitrary Rust types (such as structs and enums) to `Values` by embedding
//! them inside [`Records`](Record). To do this, the type must implement the
//! [`Embeddable`](records::Embeddable) trait (see [`records`](scheme_rs::records)
//! for more information).
//!
//! These conversions are:
//! - [`Value::new`]`(scope, t)`: embed an [`Embeddable`](records::Embeddable) value into a
//!   record, and then convert it to a `Value`.
//! - [`try_to`](Value::try_to)`::<Embedded<T>>()`: attempt to convert the value
//!   to an [`Embedded<T>`](records::Embedded), providing a detailed error on
//!   failure.
//! - [`cast`](Value::cast)`::<Embedded<T>>()`: attempt to convert the
//!   value to an [`Embedded<T>`](records::Embedded), returning `None` on
//!   failure.
//!
//! ## Scheme types
//!
//! Scheme values can inhabit at most one of any of the following types:
//! - **Undefined**: Variables with this value throw an error upon being read.
//! - **Null**: Can only be one possible value which is itself. Conceptually the
//!   same as the [`()`](https://doc.rust-lang.org/std/primitive.unit.html) type.
//! - **Pair**: A [collection of two Values](Pair). Conceptually similar to a
//!   Rust [two-tuple](https://doc.rust-lang.org/std/primitive.tuple.html).
//! - **Boolean**: Can either be `true` or `false`.
//! - **Character**: A unicode code point. Same thing as a [`char`](std::char).
//! - **Number**: A numerical value on the numerical tower. Represented by a
//!   [`Number`](crate::num::Number).
//! - **Symbol**: A [`Symbol`].
//! - **Procedure**: A [`Procedure`].
//! - **Record**: A [`Record`], which can possibly embed an
//!   [`Embeddable`](records::Embeddable) Rust value.
//! - **Record Type Descriptor**: A [descriptor of a record's type](RecordTypeDescriptor).
//! - **Cell**: A mutable reference to another Value. This type is completely
//!   transparent and impossible to observe.
//!
//! Any type that is not one of these can be stored in a Value, but they are
//! considered to be [`Records`](records::Record).

use indexmap::IndexSet;
use malachite::Integer;
use scheme_rs_gc::{Brand, SlotValue};

use crate::{
    exceptions::Exception,
    gc::{Gc, GcScope, HeapObject, RootedValue, Trace, ValueSlot},
    hashtables::HashTable,
    lists::{self, List, Pair, PairInner, PairRef},
    num::{ComplexNumber, Number, NumberObject, NumberRef, NumberRepr, SimpleNumber},
    ports::Port,
    proc::{Execution, Procedure, ProcedureInner, ReturnAddress},
    records::{Embeddable, Embedded, Record, RecordInner, RecordTypeDescriptor},
    registry::define,
    symbols::Symbol,
    syntax::{Syntax, SyntaxKind},
    vectors::{ByteVector, VecInner, Vector},
};
use std::{
    collections::HashMap,
    convert::Infallible,
    hash::{Hash, Hasher},
    marker::PhantomData,
    mem::ManuallyDrop,
    ops::Deref,
    ptr::{NonNull, null},
    sync::Arc,
};

const ALIGNMENT: usize = 16;
pub(crate) const TAG_BITS: usize = ALIGNMENT.ilog2() as usize;
pub(crate) const TAG: usize = 0b1111;
pub(crate) const FALSE_VALUE: usize = 0x110000 << TAG_BITS | Tag::SmallValue as usize;
pub(crate) const TRUE_VALUE: usize = 0x110001 << TAG_BITS | Tag::SmallValue as usize;
pub(crate) const SYMBOL_CHAR: u32 = 0x110002;
pub(crate) const NULL_VALUE: usize = Tag::Pair as usize;
pub(crate) const UNDEFINED_VALUE: usize = Tag::Record as usize;

pub(crate) const FIXNUM_SHIFT: u64 = 2;
pub(crate) const FIXNUM_MIN: i64 = -(1 << 61);
pub(crate) const FIXNUM_MAX: i64 = (1 << 61) - 1;

#[inline(always)]
pub(crate) fn is_imm_fixnum(fix: i64) -> bool {
    (FIXNUM_MIN..=FIXNUM_MAX).contains(&fix)
}

#[inline(always)]
const fn encode_fixnum(fix: i64) -> usize {
    (fix << FIXNUM_SHIFT) as usize
}

#[inline(always)]
const fn decode_fixnum(raw: usize) -> i64 {
    raw as i64 >> FIXNUM_SHIFT
}

// Taken from CRuby:

/// 1.72723e-77
pub const FLONUM_SACRIFICED_BITS: usize = 0x30_00_00_00_00_00_00_00;
pub const FLONUM_ZERO: usize = 0x80_00_00_00_00_00_00_03;

#[inline(always)]
pub(crate) fn is_imm_flonum(flo: f64) -> bool {
    let bits = flo.to_bits();
    let top_bits = (bits >> 60) & 0b111;
    bits == 0 || top_bits.wrapping_sub(3) < 2 && bits as usize != FLONUM_SACRIFICED_BITS
}

/// Encode a f64 into 62 bits. Taken from CRuby's numeric.h rb_float_new_inline
/// Assumes that the value can be encoded, produces a junk value otherwise
#[inline(always)]
const fn encode_flonum(flo: f64) -> usize {
    let bits = flo.to_bits();
    if bits == 0 {
        FLONUM_ZERO
    } else {
        // let top_bits = (bits >> 60) & 0b111;
        ((bits.rotate_left(3) & !0b11) | 0b11) as usize
    }
}

/// Decode a raw 64 bit flonum into an f64. Taken from CRuby's numeric.h
/// rb_float_flonum_value
#[inline(always)]
pub(crate) const fn decode_flonum(raw: usize) -> f64 {
    if raw == FLONUM_ZERO {
        0.0
    } else {
        let raw = raw as u64;
        let low = 2 - (raw >> 63);
        f64::from_bits(((raw & !0b11) | low).rotate_right(3))
    }
}

#[inline(always)]
fn is_eq_special(addr: usize) -> bool {
    (addr & 1) == 0 && (addr & TAG) >= Tag::Record as usize
}

/// A Scheme value. See [the module documentation](scheme_rs::value) for more
/// information.
#[repr(transparent)]
pub struct Value<'gc>(*const (), Brand<'gc>);

impl<'gc> Value<'gc> {
    /// The Scheme value of `x`. This can allocate.
    #[inline]
    pub fn new(scope: &GcScope<'gc>, x: impl IntoValue<'gc>) -> Self {
        x.into_value(scope)
    }

    /// The Scheme value of an `x` that never needs a heap object. Panics if an
    /// implementation of [`Immediate`] gives a number that does.
    #[inline]
    pub fn immediate_from(x: impl Immediate) -> Self {
        x.into_immediate()
    }

    /// #f is false, everything else is true
    #[inline]
    pub fn is_true(&self) -> bool {
        self.0.addr() != FALSE_VALUE
    }

    #[inline]
    pub fn is_null(&self) -> bool {
        self.0.addr() == NULL_VALUE
    }

    #[inline]
    pub fn is_undefined(&self) -> bool {
        let addr = self.0.addr();
        if addr == UNDEFINED_VALUE {
            true
        } else if (addr & TAG) == Tag::Cell as usize {
            self.read().is_undefined()
        } else {
            false
        }
    }

    /// Creates a new Value from a raw u64.
    ///
    /// # Safety
    /// Calling this function is undefined behavior if the raw u64 was not obtained
    /// via [into_raw](Value::into_raw)
    pub unsafe fn from_raw(raw: *const ()) -> Self {
        Self(raw, PhantomData)
    }

    /// Creates a raw pointer from a Value.
    pub fn into_raw(val: Self) -> *const () {
        val.0
    }

    /// Creates a raw u64 from the Value. Does not decrement the reference count.
    pub fn as_raw(this: &Self) -> *const () {
        this.0
    }

    pub(crate) fn tag(&self) -> Tag {
        Tag::from(self.0 as usize & TAG)
    }

    fn from_ptr_and_tag<T: Send + Sync>(ptr: *const T, tag: Tag) -> Self {
        Self(
            ptr.map_addr(|raw| raw | tag as usize) as *const (),
            PhantomData,
        )
    }

    pub(crate) fn from_mut_ptr_and_tag<T: Send + Sync>(ptr: *mut T, tag: Tag) -> Self {
        Self(
            ptr.map_addr(|raw| raw | tag as usize) as *const (),
            PhantomData,
        )
    }

    pub fn undefined() -> Self {
        Self(
            null::<()>().map_addr(|raw| raw | UNDEFINED_VALUE),
            PhantomData,
        )
    }

    pub fn null() -> Self {
        Self(null::<()>().map_addr(|raw| raw | NULL_VALUE), PhantomData)
    }

    /// Convert a [`Syntax`] into its corresponding datum representation.
    pub fn datum_from_syntax(scope: &GcScope<'gc>, syntax: &Syntax<'gc>) -> Self {
        match syntax.kind() {
            SyntaxKind::Wrapped { value, .. } => *value,
            SyntaxKind::List { list, .. } => {
                let (last, rest) = list.split_last().unwrap();
                let mut curr = Self::datum_from_syntax(scope, last);
                for item in rest.iter().rev() {
                    curr = Self::from(Pair::immutable(
                        scope,
                        Self::datum_from_syntax(scope, item),
                        curr,
                    ));
                }
                curr
            }
            SyntaxKind::Vector { vector, .. } => Self::new(
                scope,
                vector
                    .iter()
                    .map(|item| Self::datum_from_syntax(scope, item))
                    .collect::<Vec<_>>(),
            ),
            SyntaxKind::Identifier { ident, .. } => Self::immediate_from(ident.sym),
        }
    }

    #[inline]
    pub fn type_of(&self) -> ValueType {
        let addr = self.0.addr();
        match Tag::from(addr & TAG) {
            Tag::Fixnum | Tag::Flonum | Tag::Number => ValueType::Number,
            Tag::Procedure | Tag::ReturnAddress => ValueType::Procedure,
            Tag::IPair => ValueType::Pair,
            Tag::Pair => {
                if addr == NULL_VALUE {
                    ValueType::Null
                } else {
                    ValueType::Pair
                }
            }
            Tag::Record => {
                if addr == UNDEFINED_VALUE {
                    ValueType::Undefined
                } else {
                    ValueType::Record
                }
            }
            Tag::SmallValue => {
                if addr == TRUE_VALUE || addr == FALSE_VALUE {
                    ValueType::Boolean
                } else if ((addr as u32) >> TAG_BITS) == SYMBOL_CHAR {
                    ValueType::Symbol
                } else {
                    ValueType::Character
                }
            }
            Tag::Cell => self.read().type_of(),
        }
    }

    pub fn type_name(&self) -> Arc<str> {
        self.unpacked_ref().type_name()
    }

    /// Attempt to cast the value.
    pub fn cast<T>(&self) -> Option<T>
    where
        for<'a> &'a Self: Into<Option<T>>,
    {
        self.into()
    }

    pub fn is_a<T>(&self) -> bool
    where
        for<'a> &'a Self: Into<Option<T>>,
    {
        // TODO: this needs to be improved dramatically.
        self.into().is_some()
    }

    #[inline]
    pub fn is_embedded<T: Embeddable>(&self) -> bool {
        let tag = Tag::from(self.0 as usize & TAG);
        if tag == Tag::Record
            && let untagged = self.0.map_addr(|raw| raw & !TAG)
            && !untagged.is_null()
        {
            let rec = ManuallyDrop::new(unsafe { Gc::from_raw(untagged as *mut RecordInner) });
            rec.is_embedded::<T>()
        } else {
            false
        }
    }

    /// Attempt to cast the value and return a descriptive error on failure.
    pub fn try_to<T>(&self) -> Result<T, Exception>
    where
        T: for<'a> TryFrom<&'a Self, Error = Exception>,
    {
        self.try_into()
    }

    /// The number in the heap object of this value, if it has one.
    #[inline(always)]
    pub(crate) fn number_ref(&self) -> Option<NumberRef<'_>> {
        let untagged = self.0.map_addr(|raw| raw & !TAG);
        (self.tag() == Tag::Number).then(|| unsafe { NumberObject::read(untagged.cast()) })
    }

    /// Unpack the value into an enum representation. Copies the digits of a big
    /// integer.
    #[inline(always)]
    pub fn unpack(self) -> UnpackedValue<'gc> {
        if let Some(number) = self.number_ref() {
            return UnpackedValue::Number(number.into());
        }
        unsafe { Self::unpack_uncounted(ManuallyDrop::new(self).0) }
    }

    /// # Safety
    ///
    /// `raw` is a live value. The result has no count of its own, but it owns a number.
    #[inline(always)]
    unsafe fn unpack_uncounted(raw: *const ()) -> UnpackedValue<'gc> {
        // Check for booleans:
        if raw as usize == TRUE_VALUE {
            return UnpackedValue::Boolean(true);
        } else if raw as usize == FALSE_VALUE {
            return UnpackedValue::Boolean(false);
        }

        let tag = Tag::from(raw as usize & TAG);
        let untagged = raw.map_addr(|raw| raw & !TAG);
        match tag {
            Tag::SmallValue => {
                let untagged_char = (untagged as usize as u32) >> TAG_BITS;
                if untagged_char == SYMBOL_CHAR {
                    // Upper 32 bits used for symbols
                    UnpackedValue::Symbol(Symbol((untagged as usize >> 32) as u32))
                } else {
                    // Lower 32 bits used for character
                    UnpackedValue::Character(char::from_u32(untagged_char).unwrap())
                }
            }
            Tag::Number => {
                UnpackedValue::Number(unsafe { NumberObject::read(untagged.cast()) }.into())
            }
            Tag::Procedure => {
                let clos = unsafe { Gc::from_raw(untagged as *mut ProcedureInner) };
                UnpackedValue::Procedure(Procedure(clos))
            }
            Tag::Record if untagged.is_null() => UnpackedValue::Undefined,
            Tag::Record => {
                let rec = unsafe { Gc::from_raw(untagged as *mut RecordInner) };
                UnpackedValue::Record(Record(rec))
            }
            Tag::Pair if untagged.is_null() => UnpackedValue::Null,
            Tag::Pair => UnpackedValue::Pair(Pair {
                inner: unsafe {
                    NonNull::new_unchecked(untagged.map_addr(|addr| addr | 1) as *mut PairInner)
                },
            }),
            Tag::IPair => UnpackedValue::Pair(Pair {
                inner: unsafe { NonNull::new_unchecked(untagged as *mut PairInner) },
            }),
            Tag::Cell => {
                let cell = unsafe { Gc::from_raw(untagged as *mut CellInner) };
                UnpackedValue::Cell(Cell(cell))
            }
            Tag::Fixnum => {
                UnpackedValue::Number(Number(NumberRepr::Fixnum(decode_fixnum(raw as usize))))
            }
            Tag::Flonum => {
                UnpackedValue::Number(Number(NumberRepr::Flonum(decode_flonum(raw as usize))))
            }
            Tag::ReturnAddress => UnpackedValue::ReturnAddress(ReturnAddress(
                NonNull::new(untagged as *mut u8).unwrap(),
            )),
        }
    }

    /// Makes a handle that keeps the value after its scope ends.
    pub fn root(self, scope: &GcScope<'gc>) -> RootedValue {
        RootedValue::new(scope, self)
    }

    /// Construct a mutable cons cell from two values.
    #[inline]
    pub fn cons(
        scope: &GcScope<'gc>,
        car: impl IntoValue<'gc>,
        cdr: impl IntoValue<'gc>,
    ) -> Value<'gc> {
        Value::from(Pair::mutable(
            scope,
            Value::new(scope, car),
            Value::new(scope, cdr),
        ))
    }

    #[inline]
    pub fn borrow_pair(&self) -> Option<PairRef<'gc, '_>> {
        let untagged = self.0 as usize & TAG;

        let mutable = if untagged == Tag::Pair as usize {
            true
        } else if untagged == Tag::IPair as usize {
            false
        } else {
            return None;
        };

        let untagged = self.0.map_addr(|raw| raw & !TAG);

        if untagged.is_null() {
            return None;
        }

        Some(PairRef {
            inner: ManuallyDrop::new(Pair {
                inner: unsafe {
                    NonNull::new_unchecked(
                        untagged.map_addr(|addr| addr | mutable as usize) as *mut PairInner
                    )
                },
            }),
            phantom: PhantomData,
        })
    }

    pub fn unpacked_ref(&self) -> UnpackedValueRef<'gc, '_> {
        UnpackedValueRef {
            unpacked: ManuallyDrop::new(unsafe { Self::unpack_uncounted(self.0) }),
            marker: PhantomData,
        }
    }

    /// The eq? predicate as defined by the R6RS specification. Compares objects: a
    /// number that does not fit in a `Value` is a new object each time that it is
    /// converted to one.
    #[allow(clippy::should_implement_trait)]
    #[inline]
    pub fn eq(&self, rhs: &Self) -> bool {
        if !is_eq_special(self.0.addr()) && !is_eq_special(rhs.0.addr()) {
            return self.0 == rhs.0;
        }
        self.eq_slow(rhs)
    }

    #[cold]
    fn eq_slow(&self, rhs: &Self) -> bool {
        match (self.tag(), rhs.tag()) {
            (Tag::Cell, _) => self.read().eq(rhs),
            (_, Tag::Cell) => self.eq(&rhs.read()),
            (Tag::Record, Tag::Record) => {
                if self.0.addr() == UNDEFINED_VALUE || rhs.0.addr() == UNDEFINED_VALUE {
                    return false;
                }
                let lhs_ptr = self.0.map_addr(|raw| raw & !TAG) as *mut RecordInner<'gc>;
                let rhs_ptr = rhs.0.map_addr(|raw| raw & !TAG) as *mut RecordInner<'gc>;
                let lhs_rec = ManuallyDrop::new(Record(unsafe { Gc::from_raw(lhs_ptr) }));
                let rhs_rec = ManuallyDrop::new(Record(unsafe { Gc::from_raw(rhs_ptr) }));
                lhs_rec.eq(&rhs_rec)
            }
            _ => false,
        }
    }

    /// The eqv? predicate as defined by the R6RS specification.
    pub fn eqv(&self, rhs: &Self) -> bool {
        if let (Some(NumberRef::Integer(lhs)), Some(NumberRef::Integer(rhs))) =
            (self.number_ref(), rhs.number_ref())
        {
            return lhs == rhs;
        }
        let obj1 = self.unpacked_ref();
        let obj2 = rhs.unpacked_ref();
        obj1.eqv(&obj2)
    }

    /// The equal? predicate as defined by the R6RS specification.
    pub fn equal(&self, rhs: &Self) -> bool {
        equal(self, rhs)
    }

    /// Performs a hash suitable for use with eq? as an equivalance function
    pub fn eq_hash<H: Hasher>(&self, state: &mut H) {
        if self.tag() == Tag::Number {
            return self.0.hash(state);
        }
        let unpacked = self.unpacked_ref();
        std::mem::discriminant(&*unpacked).hash(state);
        match &*unpacked {
            UnpackedValue::Undefined => (),
            UnpackedValue::Null => (),
            UnpackedValue::ReturnAddress(_) => (),
            UnpackedValue::Boolean(b) => b.hash(state),
            UnpackedValue::Character(c) => c.hash(state),
            UnpackedValue::Number(n) => n.eq_hash(state),
            UnpackedValue::Symbol(s) => s.hash(state),
            UnpackedValue::Procedure(c) => Gc::as_ptr(&c.0).hash(state),
            UnpackedValue::Record(r) => r.eq_hash(state),
            UnpackedValue::Pair(p) => p.inner.hash(state),
            UnpackedValue::Cell(c) => c.get().eqv_hash(state),
        }
    }

    /// Performs a hash suitable for use with eqv? as an equivalance function
    pub fn eqv_hash<H: Hasher>(&self, state: &mut H) {
        let unpacked = self.unpacked_ref();
        std::mem::discriminant(&*unpacked).hash(state);
        match &*unpacked {
            UnpackedValue::Undefined => (),
            UnpackedValue::Null => (),
            UnpackedValue::ReturnAddress(_) => (),
            UnpackedValue::Boolean(b) => b.hash(state),
            UnpackedValue::Character(c) => c.hash(state),
            UnpackedValue::Number(n) => n.hash(state),
            UnpackedValue::Symbol(s) => s.hash(state),
            UnpackedValue::Procedure(c) => Gc::as_ptr(&c.0).hash(state),
            UnpackedValue::Record(r) => r.eqv_hash(state),
            UnpackedValue::Pair(p) => p.inner.hash(state),
            UnpackedValue::Cell(c) => c.get().eqv_hash(state),
        }
    }

    /// Performs a hash suitable for use with equal? as an equivalance function
    pub fn equal_hash<H: Hasher>(&self, recursive: &mut IndexSet<Value<'gc>>, state: &mut H) {
        self.equal_hash_inner(recursive, &mut crate::DynHasher(state));
    }

    #[stacksafe::stacksafe]
    pub(crate) fn equal_hash_inner(
        &self,
        recursive: &mut IndexSet<Value<'gc>>,
        state: &mut crate::DynHasher<'_>,
    ) {
        let unpacked = self.unpacked_ref();
        std::mem::discriminant(&*unpacked).hash(state);

        // I think this is fine, because types that would be recursive will
        // write out at least two values here where we're only writing out one.
        if let Some(index) = recursive.get_index_of(self) {
            state.write_usize(index);
            return;
        }

        match &*unpacked {
            UnpackedValue::Undefined => (),
            UnpackedValue::Null => (),
            UnpackedValue::ReturnAddress(_) => (),
            UnpackedValue::Boolean(b) => b.hash(state),
            UnpackedValue::Character(c) => c.hash(state),
            UnpackedValue::Number(n) => n.hash(state),
            UnpackedValue::Symbol(s) => s.hash(state),
            UnpackedValue::Procedure(c) => Gc::as_ptr(&c.0).hash(state),
            UnpackedValue::Record(r) => {
                recursive.insert(*self);
                r.equal_hash_inner(recursive, state);
            }
            UnpackedValue::Pair(p) => {
                recursive.insert(*self);
                let (car, cdr) = p.clone().into();
                car.equal_hash_inner(recursive, state);
                cdr.equal_hash_inner(recursive, state);
            }
            UnpackedValue::Cell(c) => c.get().eqv_hash(state),
        }
    }

    #[inline]
    pub fn read(&self) -> Self {
        if self.tag() == Tag::Cell {
            let ptr = self.0.map_addr(|raw| raw & !TAG) as *const CellInner<'gc>;
            unsafe { (&*ptr).0.get() }
        } else {
            *self
        }
    }

    #[inline]
    fn as_pair(&self) -> Option<Pair<'gc>> {
        let tag = self.0.addr() & TAG;
        let mutable = if tag == Tag::Pair as usize {
            true
        } else if tag == Tag::IPair as usize {
            false
        } else {
            return None;
        };
        let untagged = self.0.map_addr(|raw| raw & !TAG);
        if untagged.is_null() {
            return None;
        }
        Some(Pair {
            inner: unsafe {
                NonNull::new_unchecked(
                    untagged.map_addr(|raw| raw | mutable as usize) as *mut PairInner
                )
            },
        })
    }

    #[inline]
    fn as_record(&self) -> Option<Record<'gc>> {
        let addr = self.0.addr();
        if (addr & TAG) == Tag::Record as usize && addr != UNDEFINED_VALUE {
            let untagged = self.0.map_addr(|raw| raw & !TAG);
            Some(Record(unsafe {
                Gc::from_raw(untagged as *mut RecordInner)
            }))
        } else {
            None
        }
    }

    #[inline]
    fn as_procedure(&self) -> Option<Procedure<'gc>> {
        if (self.0.addr() & TAG) == Tag::Procedure as usize {
            let untagged = self.0.map_addr(|raw| raw & !TAG);
            Some(Procedure(unsafe {
                Gc::from_raw(untagged as *mut ProcedureInner)
            }))
        } else {
            None
        }
    }

    #[inline]
    fn as_symbol(&self) -> Option<Symbol> {
        let addr = self.0.addr();
        if (addr & TAG) == Tag::SmallValue as usize && ((addr as u32) >> TAG_BITS) == SYMBOL_CHAR {
            Some(Symbol((addr >> 32) as u32))
        } else {
            None
        }
    }

    #[inline]
    fn as_char(&self) -> Option<char> {
        let addr = self.0.addr();
        if (addr & TAG) == Tag::SmallValue as usize && addr != TRUE_VALUE && addr != FALSE_VALUE {
            let untagged_char = (addr as u32) >> TAG_BITS;
            if untagged_char != SYMBOL_CHAR {
                return char::from_u32(untagged_char);
            }
        }
        None
    }

    #[inline]
    fn as_return_address(&self) -> Option<ReturnAddress> {
        if (self.0.addr() & TAG) == Tag::ReturnAddress as usize {
            NonNull::new(self.0.map_addr(|raw| raw & !TAG) as *mut u8).map(ReturnAddress)
        } else {
            None
        }
    }

    #[inline]
    fn as_cell(&self) -> Option<Cell<'gc>> {
        if (self.0.addr() & TAG) == Tag::Cell as usize {
            let untagged = self.0.map_addr(|raw| raw & !TAG);
            Some(Cell(unsafe { Gc::from_raw(untagged as *mut CellInner) }))
        } else {
            None
        }
    }
}

impl<'gc> Clone for Value<'gc> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<'gc> Copy for Value<'gc> {}

impl<'gc> Default for Value<'gc> {
    fn default() -> Self {
        Self::undefined()
    }
}

/// Default Hash implementation for Value is [Value::eqv_hash]. This produces
/// reasonable hash maps.
impl<'gc> Hash for Value<'gc> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.eqv_hash(state)
    }
}

/// Default PartialEq implementation for Value is [Value::eqv]. This allows us
/// to implement [Eq].
impl<'gc> PartialEq for Value<'gc> {
    fn eq(&self, rhs: &Value<'gc>) -> bool {
        self.eqv(rhs)
    }
}

/// Eq can be implemented reasonably for Value since (eqv? +nan.0 +nan.0) is
/// true
impl<'gc> Eq for Value<'gc> {}

unsafe impl<'gc> Send for Value<'gc> {}
unsafe impl<'gc> Sync for Value<'gc> {}

unsafe impl<'gc> Trace for Value<'gc> {
    fn needs_finalize() -> bool {
        false
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        if let Some(object) = self.object() {
            visitor(object);
        }
    }

    unsafe fn finalize(&mut self) {}
}

#[derive(Trace)]
#[repr(C, align(16))]
pub(crate) struct CellInner<'gc>(pub(crate) ValueSlot<'gc>);

const _: () = assert!(size_of::<CellInner<'_>>() == 16 && align_of::<CellInner<'_>>() == 16);

/// A Cell is a value that is mutable, essentially a variable.
#[derive(Clone, Trace)]
pub struct Cell<'gc>(pub(crate) Gc<'gc, CellInner<'gc>>);

impl<'gc> Cell<'gc> {
    #[inline]
    pub fn new(scope: &GcScope<'gc>, val: Value<'gc>) -> Self {
        Self(Gc::new(scope, CellInner(unsafe { ValueSlot::new(val) })))
    }

    #[inline]
    pub fn get(&self) -> Value<'gc> {
        self.0.0.get()
    }

    #[inline]
    pub fn set(&self, scope: &GcScope<'gc>, new_val: Value<'gc>) {
        self.0.0.set(scope, self.0.object(), new_val);
    }

    /// Constructs a value from the Cell. The resulting Value contains a
    /// reference to the cell and sees all mutations.
    #[inline]
    pub fn into_value(self) -> Value<'gc> {
        Value::from_mut_ptr_and_tag(Gc::into_raw(self.0), Tag::Cell)
    }
}

/// A cell that Rust code keeps outside of the heap.
#[derive(Clone, Trace)]
pub(crate) struct RootedCell(RootedValue);

impl RootedCell {
    pub(crate) fn new<'gc>(scope: &GcScope<'gc>, cell: Cell<'gc>) -> Self {
        Self(cell.into_value().root(scope))
    }

    pub(crate) fn read<'gc>(&self, scope: &GcScope<'gc>) -> Cell<'gc> {
        Option::from(&self.0.read(scope)).unwrap()
    }
}

impl<'gc> From<&Value<'gc>> for Option<Cell<'gc>> {
    #[inline]
    fn from(val: &Value<'gc>) -> Option<Cell<'gc>> {
        val.as_cell()
    }
}

/// A reference to an [`UnpackedValue`]. Allows for unpacking a `Value` without
/// cloning/modifying the reference count.
pub struct UnpackedValueRef<'gc, 'a> {
    unpacked: ManuallyDrop<UnpackedValue<'gc>>,
    marker: PhantomData<&'a UnpackedValue<'gc>>,
}

impl<'gc> Deref for UnpackedValueRef<'gc, '_> {
    type Target = UnpackedValue<'gc>;

    fn deref(&self) -> &Self::Target {
        &self.unpacked
    }
}

impl Drop for UnpackedValueRef<'_, '_> {
    fn drop(&mut self) {
        if let UnpackedValue::Number(_) = &**self {
            unsafe { ManuallyDrop::drop(&mut self.unpacked) }
        }
    }
}

impl<'gc> AsRef<UnpackedValue<'gc>> for UnpackedValueRef<'gc, '_> {
    fn as_ref(&self) -> &UnpackedValue<'gc> {
        &self.unpacked
    }
}

/// A Rust type that becomes a [`Value`] in a scope, with [`Value::new`].
pub trait IntoValue<'gc> {
    // Unfortunately std::From can't take the scope so we need a separate trait
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc>;
}

/// A Rust type whose [`Value`] never needs a heap object.
pub trait Immediate {
    #[doc(hidden)]
    fn into_unpacked<'gc>(self) -> UnpackedValue<'gc>;

    #[doc(hidden)]
    #[inline]
    fn into_immediate<'gc>(self) -> Value<'gc>
    where
        Self: Sized,
    {
        self.into_unpacked()
            .without_alloc()
            .expect("an immediate needs no heap object")
    }
}

macro_rules! impl_immediate {
    ($($ty:ty => $unpacked:expr, $into_immediate:expr;)*) => {
        $(
            impl Immediate for $ty {
                fn into_unpacked<'gc>(self) -> UnpackedValue<'gc> {
                    ($unpacked)(self)
                }

                #[inline]
                fn into_immediate<'gc>(self) -> Value<'gc> {
                    ($into_immediate)(self)
                }
            }

            impl<'gc> IntoValue<'gc> for $ty {
                #[inline]
                fn into_value(self, _scope: &GcScope<'gc>) -> Value<'gc> {
                    Value::immediate_from(self)
                }
            }
        )*
    };
}

impl_immediate! {
    bool => UnpackedValue::Boolean, |b: bool| {
        Value(null::<()>().with_addr(if b { TRUE_VALUE } else { FALSE_VALUE }), PhantomData)
    };
    char => UnpackedValue::Character, |c: char| {
        Value::from_ptr_and_tag(null::<()>().with_addr((c as usize) << TAG_BITS), Tag::SmallValue)
    };
    Symbol => UnpackedValue::Symbol, |sym: Symbol| {
        Value::from_ptr_and_tag(
            null::<()>().with_addr(((sym.0 as usize) << 32) | ((SYMBOL_CHAR as usize) << TAG_BITS)),
            Tag::SmallValue,
        )
    };
    ReturnAddress => UnpackedValue::ReturnAddress, |ret: ReturnAddress| {
        Value::from_ptr_and_tag(ret.0.as_ptr() as *const u8, Tag::ReturnAddress)
    };
    u8 => |n| UnpackedValue::Number(Number::from(n)), |n: u8| {
        Value::from_ptr_and_tag(null::<()>().with_addr(encode_fixnum(n as i64)), Tag::Fixnum)
    };
    u16 => |n| UnpackedValue::Number(Number::from(n)), |n: u16| {
        Value::from_ptr_and_tag(null::<()>().with_addr(encode_fixnum(n as i64)), Tag::Fixnum)
    };
    i8 => |n| UnpackedValue::Number(Number::from(n)), |n: i8| {
        Value::from_ptr_and_tag(null::<()>().with_addr(encode_fixnum(n as i64)), Tag::Fixnum)
    };
    i16 => |n| UnpackedValue::Number(Number::from(n)), |n: i16| {
        Value::from_ptr_and_tag(null::<()>().with_addr(encode_fixnum(n as i64)), Tag::Fixnum)
    };
    i32 => |n| UnpackedValue::Number(Number::from(n)), |n: i32| {
        Value::from_ptr_and_tag(null::<()>().with_addr(encode_fixnum(n as i64)), Tag::Fixnum)
    };
}

#[cold]
#[inline(never)]
fn alloc_number_value<'gc>(scope: &GcScope<'gc>, num: Number) -> Value<'gc> {
    Value::from_mut_ptr_and_tag(NumberObject::alloc(scope, num), Tag::Number)
}

impl<'gc> IntoValue<'gc> for u32 {
    #[inline]
    fn into_value(self, _scope: &GcScope<'gc>) -> Value<'gc> {
        Value::from_ptr_and_tag(
            null::<()>().with_addr(encode_fixnum(self as i64)),
            Tag::Fixnum,
        )
    }
}

macro_rules! impl_new_signed_fixnum_or_heap {
    ($($ty:ty),*) => {
        $(
            impl<'gc> IntoValue<'gc> for $ty {
                #[inline]
                fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
                    if is_imm_fixnum(self as i64) {
                        Value::from_ptr_and_tag(
                            null::<()>().with_addr(encode_fixnum(self as i64)),
                            Tag::Fixnum,
                        )
                    } else {
                        alloc_number_value(scope, Number::from(self))
                    }
                }
            }
        )*
    };
}

macro_rules! impl_new_unsigned_fixnum_or_heap {
    ($($ty:ty),*) => {
        $(
            impl<'gc> IntoValue<'gc> for $ty {
                #[inline]
                fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
                    if (self as u64) <= FIXNUM_MAX as u64 {
                        Value::from_ptr_and_tag(
                            null::<()>().with_addr(encode_fixnum(self as i64)),
                            Tag::Fixnum,
                        )
                    } else {
                        alloc_number_value(scope, Number::from(self))
                    }
                }
            }
        )*
    };
}

impl_new_signed_fixnum_or_heap!(i64, isize);
impl_new_unsigned_fixnum_or_heap!(u64, usize);

impl<'gc> IntoValue<'gc> for f64 {
    #[inline]
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        if is_imm_flonum(self) {
            Value::from_ptr_and_tag(null::<()>().with_addr(encode_flonum(self)), Tag::Flonum)
        } else {
            alloc_number_value(scope, Number::from(self))
        }
    }
}

macro_rules! impl_new_number {
    ($($ty:ty),*) => {
        $(
            impl<'gc> IntoValue<'gc> for $ty {
                #[inline]
                fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
                    UnpackedValue::Number(Number::from(self)).into_value(scope)
                }
            }
        )*
    };
}

impl_new_number!(u128, i128, Integer, SimpleNumber, ComplexNumber, Number);

macro_rules! impl_into_value_of_object {
    ($($ty:ty),*) => {
        $(
            impl<'gc> IntoValue<'gc> for $ty {
                #[inline]
                fn into_value(self, _scope: &GcScope<'gc>) -> Value<'gc> {
                    Value::from(self)
                }
            }
        )*
    };
}

impl_into_value_of_object!(
    Value<'gc>,
    Procedure<'gc>,
    Pair<'gc>,
    List<'gc>,
    Vector<'gc>,
    ByteVector<'gc>,
    HashTable<'gc>,
    Port<'gc>,
    Record<'gc>,
    RecordTypeDescriptor<'gc>
);

impl<'gc> IntoValue<'gc> for Vec<Value<'gc>> {
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        Value::from(Vector::immutable(scope, self))
    }
}

impl<'gc> IntoValue<'gc> for Vec<u8> {
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        Value::from(ByteVector::immutable(scope, self))
    }
}

/// `None` is `#f`.
impl<'gc, T: IntoValue<'gc>> IntoValue<'gc> for Option<T> {
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        self.map_or(Value::immediate_from(false), |t| t.into_value(scope))
    }
}

impl<'gc> IntoValue<'gc> for Exception {
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        self.value(scope)
    }
}

impl<'gc> IntoValue<'gc> for Infallible {
    fn into_value(self, _scope: &GcScope<'gc>) -> Value<'gc> {
        match self {}
    }
}

unsafe impl<'gc> SlotValue<'gc> for Value<'gc> {
    #[inline]
    fn to_raw(self) -> *mut () {
        self.0.cast_mut()
    }

    #[inline]
    unsafe fn from_raw(raw: *mut ()) -> Self {
        Self(raw.cast_const(), PhantomData)
    }

    #[inline]
    fn object_of_raw(raw: *mut ()) -> Option<HeapObject> {
        let data = NonNull::new(raw.map_addr(|a| a & !TAG))?; // '() and undefined are null
        match Tag::from(raw.addr() & TAG) {
            // Non-immediates GC
            Tag::Pair | Tag::IPair | Tag::Number | Tag::Procedure | Tag::Record | Tag::Cell => {
                Some(unsafe { HeapObject::from_data(data) })
            }
            // Immediates
            Tag::Fixnum | Tag::Flonum | Tag::SmallValue | Tag::ReturnAddress => None,
        }
    }
}

#[repr(u64)]
#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Tag {
    Fixnum = 1,
    Flonum = 3,
    Pair = 0 << 1,
    IPair = 1 << 1,
    SmallValue = 2 << 1,
    Number = 3 << 1,
    Procedure = 4 << 1,
    Record = 5 << 1,
    Cell = 6 << 1,
    ReturnAddress = 7 << 1,
}

// TODO: Make TryFrom with error
impl From<usize> for Tag {
    #[inline(always)]
    fn from(tag: usize) -> Self {
        if tag & 1 == 1 {
            if tag & 2 == 0 {
                Self::Fixnum
            } else {
                Self::Flonum
            }
        } else if tag == Self::Pair as usize {
            Self::Pair
        } else if tag == Self::IPair as usize {
            Self::IPair
        } else if tag == Self::SmallValue as usize {
            Self::SmallValue
        } else if tag == Self::Number as usize {
            Self::Number
        } else if tag == Self::Procedure as usize {
            Self::Procedure
        } else if tag == Self::Record as usize {
            Self::Record
        } else if tag == Self::Cell as usize {
            Self::Cell
        } else if tag == Self::ReturnAddress as usize {
            Self::ReturnAddress
        } else {
            panic!("Invalid tag: {tag}")
        }
    }
}

/// Different possible types that a Value can inhabit.
#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
pub enum ValueType {
    Undefined,
    Null,
    Boolean,
    Pair,
    Character,
    Number,
    Symbol,
    Procedure,
    Record,
}

/// The external, unpacked, enumeration representation of a scheme value.
///
/// Values that are not potentially cyclical, such as syntax objects and byte
/// vectors use Arcs as they are much less expensive than Gc types.
#[non_exhaustive]
#[derive(Trace, Clone)]
pub enum UnpackedValue<'gc> {
    Undefined,
    Null,
    Boolean(bool),
    Character(char),
    Number(Number),
    Symbol(Symbol),
    Procedure(Procedure<'gc>),
    Record(Record<'gc>),
    Pair(Pair<'gc>),
    Cell(Cell<'gc>),
    ReturnAddress(#[trace(skip)] ReturnAddress),
}

impl<'gc> UnpackedValue<'gc> {
    /// The Scheme value. A number that does not fit in it gets a new object.
    #[inline]
    pub fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        self.without_alloc().unwrap_or_else(|number| {
            Value::from_mut_ptr_and_tag(NumberObject::alloc(scope, number), Tag::Number)
        })
    }

    /// The Scheme value, or the number that needs a new object.
    #[inline]
    fn without_alloc(self) -> Result<Value<'gc>, Number> {
        let value = match self {
            Self::Undefined => Value::undefined(),
            Self::Null => Value::null(),
            Self::Boolean(false) => Value(FALSE_VALUE as *const (), PhantomData),
            Self::Boolean(true) => Value(TRUE_VALUE as *const (), PhantomData),
            Self::Character(c) => {
                Value::from_ptr_and_tag(((c as usize) << TAG_BITS) as *const (), Tag::SmallValue)
            }
            Self::Number(Number(NumberRepr::Fixnum(fix))) if is_imm_fixnum(fix) => {
                Value::from_ptr_and_tag(encode_fixnum(fix) as *const (), Tag::Fixnum)
            }
            Self::Number(Number(NumberRepr::Flonum(flo))) if is_imm_flonum(flo) => {
                Value::from_ptr_and_tag(encode_flonum(flo) as *const (), Tag::Flonum)
            }
            Self::Number(num) => return Err(num),
            Self::Symbol(sym) => Value::from_ptr_and_tag(
                (((sym.0 as usize) << 32) | (SYMBOL_CHAR as usize) << TAG_BITS) as *const (),
                Tag::SmallValue,
            ),
            Self::Procedure(clos) => {
                let untagged = Gc::into_raw(clos.0);
                Value::from_mut_ptr_and_tag(untagged, Tag::Procedure)
            }
            Self::Record(rec) => {
                let untagged = Gc::into_raw(rec.0);
                Value::from_mut_ptr_and_tag(untagged, Tag::Record)
            }
            Self::Pair(pair) => {
                let pair = ManuallyDrop::new(pair);
                let mutable = pair.inner.as_ptr() as usize & 1 == 1;
                let untagged = pair.inner.as_ptr().map_addr(|addr| addr & !1);
                Value::from_mut_ptr_and_tag(untagged, if mutable { Tag::Pair } else { Tag::IPair })
            }
            Self::Cell(cell) => cell.into_value(),
            Self::ReturnAddress(ret) => {
                Value::from_ptr_and_tag(ret.0.as_ptr() as *const u8, Tag::ReturnAddress)
            }
        };
        Ok(value)
    }

    #[allow(clippy::should_implement_trait)]
    pub fn eq(&self, rhs: &Self) -> bool {
        match (self, rhs) {
            (Self::Boolean(a), Self::Boolean(b)) => a == b,
            (Self::Symbol(a), Self::Symbol(b)) => a == b,
            (Self::Number(a), Self::Number(b)) => a.eq(b),
            (Self::Character(a), Self::Character(b)) => a == b,
            (Self::Null, Self::Null) => true,
            (Self::Pair(a), Self::Pair(b)) => Pair::ptr_eq(a, b),
            (Self::Procedure(a), Self::Procedure(b)) => Gc::ptr_eq(&a.0, &b.0),
            (Self::Record(a), Self::Record(b)) => a.eq(b),
            (Self::Cell(a), b) => a.get().unpacked_ref().eq(b),
            (a, Self::Cell(b)) => a.eq(&b.get().unpacked_ref()),
            _ => false,
        }
    }

    pub fn eqv(&self, rhs: &Self) -> bool {
        match (self, rhs) {
            // Undefined is equivalent to undefined since it is impossible to
            // read
            (Self::Undefined, Self::Undefined) => true,
            // boolean=?
            (Self::Boolean(a), Self::Boolean(b)) => a == b,
            // symbol=?
            (Self::Symbol(a), Self::Symbol(b)) => a == b,
            (Self::Number(a), Self::Number(b)) => a.eqv(b),
            // char=?
            (Self::Character(a), Self::Character(b)) => a == b,
            // Both obj1 and obj2 are the empty list
            (Self::Null, Self::Null) => true,
            // Everything else is pointer equivalence
            (Self::Pair(a), Self::Pair(b)) => Pair::ptr_eq(a, b),
            (Self::Procedure(a), Self::Procedure(b)) => Gc::ptr_eq(&a.0, &b.0),
            (Self::Record(a), Self::Record(b)) => a.eqv(b),
            (Self::Cell(a), b) => a.get().unpacked_ref().eqv(b),
            (a, Self::Cell(b)) => a.eqv(&b.get().unpacked_ref()),
            _ => false,
        }
    }

    pub fn type_name(&self) -> Arc<str> {
        match self {
            Self::Undefined => Symbol::intern("undefined").to_str(),
            Self::Boolean(_) => Symbol::intern("bool").to_str(),
            Self::Number(_) => Symbol::intern("number").to_str(),
            Self::Character(_) => Symbol::intern("character").to_str(),
            Self::Symbol(_) => Symbol::intern("symbol").to_str(),
            Self::Pair(_) | Self::Null => Symbol::intern("pair").to_str(),
            Self::Procedure(_) => Symbol::intern("procedure").to_str(),
            Self::Record(record) => record.rtd().name.to_str(),
            Self::ReturnAddress(_) => Symbol::intern("%return-address").to_str(),
            Self::Cell(cell) => cell.get().type_name(),
        }
    }

    pub fn type_of(&self) -> ValueType {
        match self {
            Self::Undefined => ValueType::Undefined,
            Self::Null => ValueType::Null,
            Self::Boolean(_) => ValueType::Boolean,
            Self::Number(_) => ValueType::Number,
            Self::Character(_) => ValueType::Character,
            Self::Symbol(_) => ValueType::Symbol,
            Self::Pair(_) => ValueType::Pair,
            Self::Procedure(_) | Self::ReturnAddress(_) => ValueType::Procedure,
            Self::Record(_) => ValueType::Record,
            Self::Cell(cell) => cell.get().type_of(),
        }
    }
}

/// Determine if two objects are equal in an extremely granular sense.
///
/// This implementation is a Rust translation of Efficient Dondestructive
/// Equality Checking for Trees and Graphs by Michael D. Adams and R. Kent
/// Dybvig.
pub fn equal<'gc>(obj1: &Value<'gc>, obj2: &Value<'gc>) -> bool {
    interleave(&mut Union::default(), obj1, obj2, K0)
}

const K0: i64 = 400;
const KB: i64 = -40;

fn interleave<'gc>(ht: &mut Union<'gc>, obj1: &Value<'gc>, obj2: &Value<'gc>, k: i64) -> bool {
    e(ht, obj1, obj2, k).is_some()
}

#[stacksafe::stacksafe]
fn e<'gc>(ht: &mut Union<'gc>, obj1: &Value<'gc>, obj2: &Value<'gc>, k: i64) -> Option<i64> {
    match k {
        KB => fast(ht, obj1, obj2, rand::random_range(0..(K0 * 2))),
        k if k <= 0 => slow(ht, obj1, obj2, k),
        k => fast(ht, obj1, obj2, k),
    }
}

fn fast<'gc>(ht: &mut Union<'gc>, obj1: &Value<'gc>, obj2: &Value<'gc>, k: i64) -> Option<i64> {
    let k = k - 1;
    if obj1.eqv(obj2) {
        return Some(k);
    }
    match (obj1.type_of(), obj2.type_of()) {
        (ValueType::Pair, ValueType::Pair) => pair_eq(ht, obj1, obj2, k),
        (ValueType::Record, ValueType::Record) => record_equal(ht, obj1.cast()?, obj2.cast()?, k),
        _ => None,
    }
}

fn slow<'gc>(ht: &mut Union<'gc>, obj1: &Value<'gc>, obj2: &Value<'gc>, k: i64) -> Option<i64> {
    if obj1.eqv(obj2) {
        return Some(k);
    }
    match (obj1.type_of(), obj2.type_of()) {
        (ValueType::Pair, ValueType::Pair) => {
            if ht.find_or_join(obj1, obj2) {
                return Some(0);
            }
            pair_eq(ht, obj1, obj2, k)
        }
        (ValueType::Record, ValueType::Record) => {
            if ht.find_or_join(obj1, obj2) {
                Some(0)
            } else {
                record_equal(ht, obj1.cast()?, obj2.cast()?, k)
            }
        }
        _ => None,
    }
}

fn pair_eq<'gc>(ht: &mut Union<'gc>, obj1: &Value<'gc>, obj2: &Value<'gc>, k: i64) -> Option<i64> {
    let (car_x, cdr_x) = Pair::try_from(obj1).unwrap().into();
    let (car_y, cdr_y) = Pair::try_from(obj2).unwrap().into();
    e(ht, &car_x, &car_y, k - 1).and_then(|k| e(ht, &cdr_x, &cdr_y, k))
}

fn vector_eq<'gc>(
    ht: &mut Union<'gc>,
    vobj1: Embedded<'gc, VecInner<'static>>,
    vobj2: Embedded<'gc, VecInner<'static>>,
    k: i64,
) -> Option<i64> {
    if vobj1.vec.len() != vobj2.vec.len() {
        return None;
    }
    let mut k = k - 1;
    for (x, y) in vobj1.vec.iter().zip(vobj2.vec.iter()) {
        k = e(ht, &x.get(), &y.get(), k)?;
    }
    Some(k)
}

fn record_equal<'gc>(
    ht: &mut Union<'gc>,
    obj1: Record<'gc>,
    obj2: Record<'gc>,
    k: i64,
) -> Option<i64> {
    if let Some(vobj1) = obj1.cast::<VecInner>() {
        obj2.cast::<VecInner>()
            .and_then(|vobj2| vector_eq(ht, vobj1, vobj2, k))
    } else {
        (obj1.equal(&obj2)).then_some(k)
    }
}

/// The sets of objects that [`equal`] assumes to be equal, with their sizes.
#[derive(Default)]
struct Union<'gc> {
    sets: HashMap<Value<'gc>, usize>,
    nodes: Vec<Node>,
}

#[derive(Copy, Clone)]
enum Node {
    Root { size: usize },
    Child { parent: usize },
}

impl<'gc> Union<'gc> {
    /// Whether the objects are in one set. Joins their sets if not.
    fn find_or_join(&mut self, x: &Value<'gc>, y: &Value<'gc>) -> bool {
        let sx = self.sets.get(x).copied();
        let sy = self.sets.get(y).copied();
        match (sx, sy) {
            (None, None) => {
                let set = self.nodes.len();
                self.nodes.push(Node::Root { size: 1 });
                self.sets.insert(*x, set);
                self.sets.insert(*y, set);
            }
            (None, Some(sy)) => {
                let (ry, _) = self.find(sy);
                self.sets.insert(*x, ry);
            }
            (Some(sx), None) => {
                let (rx, _) = self.find(sx);
                self.sets.insert(*y, rx);
            }
            (Some(sx), Some(sy)) => {
                let (rx, nx) = self.find(sx);
                let (ry, ny) = self.find(sy);
                if rx == ry {
                    return true;
                }
                let (root, child) = if nx > ny { (rx, ry) } else { (ry, rx) };
                self.nodes[child] = Node::Child { parent: root };
                self.nodes[root] = Node::Root { size: nx + ny };
            }
        }
        false
    }

    fn find(&mut self, mut set: usize) -> (usize, usize) {
        loop {
            match self.nodes[set] {
                Node::Root { size } => return (set, size),
                Node::Child { parent } => {
                    if let grandparent @ Node::Child { .. } = self.nodes[parent] {
                        self.nodes[set] = grandparent;
                    }
                    set = parent;
                }
            }
        }
    }
}

macro_rules! impl_try_from_value_for {
    ($ty:ty, $variant:ident, $type_name:literal) => {
        impl<'gc> From<UnpackedValue<'gc>> for Option<$ty> {
            fn from(v: UnpackedValue<'gc>) -> Self {
                match v {
                    UnpackedValue::$variant(v) => Some(v),
                    _ => None,
                }
            }
        }

        impl<'gc> From<Value<'gc>> for Option<$ty> {
            fn from(v: Value<'gc>) -> Self {
                v.unpack().into()
            }
        }

        impl<'gc> From<&'_ Value<'gc>> for Option<$ty> {
            fn from(v: &Value<'gc>) -> Self {
                v.clone().unpack().into()
            }
        }

        impl<'gc> TryFrom<UnpackedValue<'gc>> for $ty {
            type Error = Exception;

            fn try_from(v: UnpackedValue<'gc>) -> Result<Self, Self::Error> {
                match v {
                    UnpackedValue::$variant(v) => Ok(v),
                    UnpackedValue::Cell(cell) => cell.get().clone().try_into(),
                    e => Err(Exception::type_error($type_name, &*e.type_name())),
                }
            }
        }

        impl<'gc> TryFrom<Value<'gc>> for $ty {
            type Error = Exception;

            fn try_from(v: Value<'gc>) -> Result<Self, Self::Error> {
                v.unpack().try_into()
            }
        }

        impl<'gc> TryFrom<&Value<'gc>> for $ty {
            type Error = Exception;

            fn try_from(v: &Value<'gc>) -> Result<Self, Self::Error> {
                v.clone().unpack().try_into()
            }
        }
    };
}

macro_rules! impl_try_from_value_direct {
    ($ty:ty, $variant:ident, $as_fn:ident, $type_name:literal) => {
        impl<'gc> From<UnpackedValue<'gc>> for Option<$ty> {
            fn from(v: UnpackedValue<'gc>) -> Self {
                match v {
                    UnpackedValue::$variant(v) => Some(v),
                    _ => None,
                }
            }
        }

        impl<'gc> From<Value<'gc>> for Option<$ty> {
            #[inline]
            fn from(v: Value<'gc>) -> Self {
                v.$as_fn()
            }
        }

        impl<'gc> From<&'_ Value<'gc>> for Option<$ty> {
            #[inline]
            fn from(v: &Value<'gc>) -> Self {
                v.$as_fn()
            }
        }

        impl<'gc> TryFrom<UnpackedValue<'gc>> for $ty {
            type Error = Exception;

            fn try_from(v: UnpackedValue<'gc>) -> Result<Self, Self::Error> {
                match v {
                    UnpackedValue::$variant(v) => Ok(v),
                    UnpackedValue::Cell(cell) => cell.get().try_into(),
                    e => Err(Exception::type_error($type_name, &*e.type_name())),
                }
            }
        }

        impl<'gc> TryFrom<Value<'gc>> for $ty {
            type Error = Exception;

            #[inline]
            fn try_from(v: Value<'gc>) -> Result<Self, Self::Error> {
                (&v).try_into()
            }
        }

        impl<'gc> TryFrom<&Value<'gc>> for $ty {
            type Error = Exception;

            #[inline]
            fn try_from(v: &Value<'gc>) -> Result<Self, Self::Error> {
                if let Some(x) = v.$as_fn() {
                    return Ok(x);
                }
                if let Some(cell) = v.as_cell() {
                    return cell.get().try_into();
                }
                Err(Exception::type_error($type_name, &*v.type_name()))
            }
        }
    };
}

impl<'gc> TryFrom<&Value<'gc>> for Value<'gc> {
    type Error = Exception;

    #[inline]
    fn try_from(v: &Value<'gc>) -> Result<Self, Self::Error> {
        Ok(*v)
    }
}

impl<'gc> From<Value<'gc>> for Option<Cell<'gc>> {
    #[inline]
    fn from(v: Value<'gc>) -> Self {
        v.as_cell()
    }
}

impl<'gc> TryFrom<UnpackedValue<'gc>> for Cell<'gc> {
    type Error = Exception;

    fn try_from(v: UnpackedValue<'gc>) -> Result<Self, Self::Error> {
        match v {
            UnpackedValue::Cell(cell) => Ok(cell),
            e => Err(Exception::type_error("cell", &e.type_name())),
        }
    }
}

impl<'gc> TryFrom<Value<'gc>> for Cell<'gc> {
    type Error = Exception;

    #[inline]
    fn try_from(v: Value<'gc>) -> Result<Self, Self::Error> {
        (&v).try_into()
    }
}

impl<'gc> TryFrom<&Value<'gc>> for Cell<'gc> {
    type Error = Exception;

    #[inline]
    fn try_from(v: &Value<'gc>) -> Result<Self, Self::Error> {
        v.as_cell()
            .ok_or_else(|| Exception::type_error("cell", &v.type_name()))
    }
}

impl<'gc> From<Value<'gc>> for bool {
    #[inline]
    fn from(value: Value<'gc>) -> Self {
        value.is_true()
    }
}

impl<'gc> From<Procedure<'gc>> for Value<'gc> {
    #[inline]
    fn from(v: Procedure<'gc>) -> Self {
        Value::from_mut_ptr_and_tag(Gc::into_raw(v.0), Tag::Procedure)
    }
}

impl<'gc> From<Record<'gc>> for Value<'gc> {
    #[inline]
    fn from(v: Record<'gc>) -> Self {
        Value::from_mut_ptr_and_tag(Gc::into_raw(v.0), Tag::Record)
    }
}

impl<'gc> From<Pair<'gc>> for Value<'gc> {
    #[inline]
    fn from(v: Pair<'gc>) -> Self {
        let ptr = v.inner.as_ptr();
        let mutable = ptr.addr() & 1 == 1;
        let untagged = ptr.map_addr(|addr| addr & !1);
        Value::from_mut_ptr_and_tag(untagged, if mutable { Tag::Pair } else { Tag::IPair })
    }
}

impl_try_from_value_direct!(char, Character, as_char, "char");
impl_try_from_value_for!(Number, Number, "number");
impl_try_from_value_direct!(Symbol, Symbol, as_symbol, "symbol");
impl_try_from_value_direct!(Procedure<'gc>, Procedure, as_procedure, "procedure");
impl_try_from_value_direct!(Pair<'gc>, Pair, as_pair, "pair");
impl_try_from_value_direct!(Record<'gc>, Record, as_record, "record");
impl_try_from_value_direct!(
    ReturnAddress,
    ReturnAddress,
    as_return_address,
    "%return-address"
);

impl<'gc> From<UnpackedValue<'gc>> for Option<(Value<'gc>, Value<'gc>)> {
    fn from(val: UnpackedValue<'gc>) -> Self {
        match val {
            UnpackedValue::Pair(pair) => Some(pair.into()),
            _ => None,
        }
    }
}

impl<'gc> TryFrom<UnpackedValue<'gc>> for (Value<'gc>, Value<'gc>) {
    type Error = Exception;

    fn try_from(val: UnpackedValue<'gc>) -> Result<Self, Self::Error> {
        match val {
            UnpackedValue::Pair(pair) => Ok(pair.into()),
            e => Err(Exception::type_error("pair", &e.type_name())),
        }
    }
}

macro_rules! impl_num_conversion {
    ($ty:ty) => {
        // TODO: Can we reverse these?
        impl<'gc> TryFrom<&Value<'gc>> for $ty {
            type Error = Exception;

            fn try_from(value: &Value<'gc>) -> Result<$ty, Self::Error> {
                match &*value.unpacked_ref() {
                    UnpackedValue::Number(num) => num.try_into(),
                    e => Err(Exception::type_error("number", &e.type_name())),
                }
            }
        }

        impl<'gc> TryFrom<Value<'gc>> for $ty {
            type Error = Exception;

            fn try_from(value: Value<'gc>) -> Result<$ty, Self::Error> {
                (&value).try_into()
            }
        }

        impl<'gc> From<&Value<'gc>> for Option<$ty> {
            fn from(value: &Value<'gc>) -> Self {
                match &*value.unpacked_ref() {
                    UnpackedValue::Number(num) => num.into(),
                    _ => None,
                }
            }
        }

        impl<'gc> From<Value<'gc>> for Option<$ty> {
            fn from(value: Value<'gc>) -> Self {
                match value.unpack() {
                    UnpackedValue::Number(num) => num.into(),
                    _ => None,
                }
            }
        }
    };
}

macro_rules! impl_int_conversion {
    ($ty:ty) => {
        impl<'gc> TryFrom<&Value<'gc>> for $ty {
            type Error = Exception;

            #[inline]
            fn try_from(value: &Value<'gc>) -> Result<$ty, Self::Error> {
                let addr = value.0.addr();
                if (addr & 0b11) == Tag::Fixnum as usize
                    && let Ok(n) = <$ty>::try_from(decode_fixnum(addr))
                {
                    return Ok(n);
                }
                match &*value.unpacked_ref() {
                    UnpackedValue::Number(num) => num.try_into(),
                    e => Err(Exception::type_error("number", &e.type_name())),
                }
            }
        }

        impl<'gc> TryFrom<Value<'gc>> for $ty {
            type Error = Exception;

            #[inline]
            fn try_from(value: Value<'gc>) -> Result<$ty, Self::Error> {
                (&value).try_into()
            }
        }

        impl<'gc> From<&Value<'gc>> for Option<$ty> {
            #[inline]
            fn from(value: &Value<'gc>) -> Self {
                let addr = value.0.addr();
                if (addr & 0b11) == Tag::Fixnum as usize {
                    return <$ty>::try_from(decode_fixnum(addr)).ok();
                }
                match &*value.unpacked_ref() {
                    UnpackedValue::Number(num) => num.into(),
                    _ => None,
                }
            }
        }

        impl<'gc> From<Value<'gc>> for Option<$ty> {
            #[inline]
            fn from(value: Value<'gc>) -> Self {
                (&value).into()
            }
        }
    };
}

impl_int_conversion!(u8);
impl_int_conversion!(u16);
impl_int_conversion!(u32);
impl_int_conversion!(u64);
impl_int_conversion!(u128);
impl_int_conversion!(usize);
impl_int_conversion!(i8);
impl_int_conversion!(i16);
impl_int_conversion!(i32);
impl_int_conversion!(i64);
impl_int_conversion!(i128);
impl_int_conversion!(isize);

impl<'gc> TryFrom<&Value<'gc>> for f64 {
    type Error = Exception;

    #[inline]
    fn try_from(value: &Value<'gc>) -> Result<f64, Self::Error> {
        let addr = value.0.addr();
        if (addr & 0b11) == Tag::Flonum as usize {
            return Ok(decode_flonum(addr));
        }
        match &*value.unpacked_ref() {
            UnpackedValue::Number(num) => num.try_into(),
            e => Err(Exception::type_error("number", &e.type_name())),
        }
    }
}

impl<'gc> TryFrom<Value<'gc>> for f64 {
    type Error = Exception;

    #[inline]
    fn try_from(value: Value<'gc>) -> Result<f64, Self::Error> {
        (&value).try_into()
    }
}

impl<'gc> From<&Value<'gc>> for Option<f64> {
    #[inline]
    fn from(value: &Value<'gc>) -> Self {
        let addr = value.0.addr();
        if (addr & 0b11) == Tag::Flonum as usize {
            return Some(decode_flonum(addr));
        }
        match &*value.unpacked_ref() {
            UnpackedValue::Number(num) => num.into(),
            _ => None,
        }
    }
}

impl<'gc> From<Value<'gc>> for Option<f64> {
    #[inline]
    fn from(value: Value<'gc>) -> Self {
        (&value).into()
    }
}

impl_num_conversion!(Integer);
impl_num_conversion!(SimpleNumber);
impl_num_conversion!(ComplexNumber);

impl<'gc> From<Value<'gc>> for Option<(Value<'gc>, Value<'gc>)> {
    fn from(value: Value<'gc>) -> Self {
        value.unpack().into()
    }
}

impl<'gc> From<&Value<'gc>> for Option<(Value<'gc>, Value<'gc>)> {
    fn from(value: &Value<'gc>) -> Self {
        (*value).unpack().into()
    }
}

impl<'gc> TryFrom<Value<'gc>> for (Value<'gc>, Value<'gc>) {
    type Error = Exception;

    fn try_from(val: Value<'gc>) -> Result<Self, Self::Error> {
        Self::try_from(val.unpack())
    }
}

impl<'gc> TryFrom<&Value<'gc>> for (Value<'gc>, Value<'gc>) {
    type Error = Exception;

    fn try_from(val: &Value<'gc>) -> Result<Self, Self::Error> {
        Self::try_from((*val).unpack())
    }
}

/// Trait for converting vecs of values into arrays
pub trait ExpectN<T> {
    fn expect_n<const N: usize>(self) -> Result<[T; N], Exception>;
}

impl<'gc, T> ExpectN<T> for Vec<Value<'gc>>
where
    Value<'gc>: TryInto<T>,
    Exception: From<<Value<'gc> as TryInto<T>>::Error>,
{
    fn expect_n<const N: usize>(self) -> Result<[T; N], Exception> {
        if self.len() != N {
            return Err(Exception::error("wrong number of values"));
        }
        // Safety: we've already determined that self is the correct size, so we
        // can safely use unwrap_unchecked
        Ok(unsafe {
            self.into_iter()
                .map(Value::try_into)
                .collect::<Result<Vec<_>, _>>()?
                .try_into()
                .unwrap_unchecked()
        })
    }
}

/// Trait for converting vecs of values into one type
pub trait Expect1<T> {
    fn expect1(self) -> Result<T, Exception>;
}

impl Expect1<RootedValue> for Vec<RootedValue> {
    fn expect1(self) -> Result<RootedValue, Exception> {
        let [val] = self
            .try_into()
            .map_err(|_| Exception::error("wrong number of values"))?;
        Ok(val)
    }
}

#[define(name = "not", lib = "(rnrs base builtins (6))")]
pub fn not<'gc>(a: Value<'gc>, _: &mut Execution<'gc>) -> bool {
    a.0 as usize == FALSE_VALUE
}

#[define(name = "eq?", lib = "(rnrs base builtins (6))")]
pub fn eq<'gc>(a: Value<'gc>, b: Value<'gc>) -> bool {
    a.eq(&b)
}

#[define(name = "eqv?", lib = "(rnrs base builtins (6))")]
pub fn eqv<'gc>(a: Value<'gc>, b: Value<'gc>) -> bool {
    a.eqv(&b)
}

#[define(name = "equal?", lib = "(rnrs base builtins (6))")]
pub fn equal_pred<'gc>(a: Value<'gc>, b: Value<'gc>) -> bool {
    a.equal(&b)
}

#[define(name = "boolean?", lib = "(rnrs base builtins (6))")]
pub fn boolean_pred(arg: Value) -> bool {
    arg.type_of() == ValueType::Boolean
}

#[define(name = "boolean=?", lib = "(rnrs base builtins (6))")]
pub fn boolean_eq_pred<'gc>(a: Value<'gc>, #[rest_args] args: Value<'gc>) -> bool {
    a.type_of() == ValueType::Boolean && lists::iter(&args).all(|arg| arg == a)
}

#[define(name = "symbol?", lib = "(rnrs base builtins (6))")]
pub fn symbol_pred(arg: Value) -> bool {
    arg.type_of() == ValueType::Symbol
}

#[define(name = "char?", lib = "(rnrs base builtins (6))")]
pub fn char_pred(arg: Value) -> bool {
    arg.type_of() == ValueType::Character
}

#[define(name = "null?", lib = "(rnrs base builtins (6))")]
pub fn null_pred<'gc>(arg: Value<'gc>, _: &mut Execution<'gc>) -> bool {
    arg.type_of() == ValueType::Null
}

#[define(name = "pair?", lib = "(rnrs base builtins (6))")]
pub fn pair_pred<'gc>(arg: Value<'gc>, _: &mut Execution<'gc>) -> bool {
    arg.type_of() == ValueType::Pair
}

#[define(name = "procedure?", lib = "(rnrs base builtins (6))")]
pub fn procedure_pred(arg: Value) -> bool {
    arg.type_of() == ValueType::Procedure
}

#[cfg(all(test, not(feature = "async")))]
mod slot_value_tests {
    use super::*;
    use crate::runtime::Runtime;
    use crate::{env::TopLevelEnvironment, gc::Trace};
    use scheme_rs_gc::{HeapObject, SlotValue};

    /// What the trace says this value points to: exactly the objects the
    /// barrier must log. A Value holds at most one heap object directly.
    fn traced(v: &Value) -> Option<HeapObject> {
        let mut found = Vec::new();
        unsafe { v.visit_children(&mut |o| found.push(o)) };
        assert!(found.len() <= 1, "a Value points to at most one object");
        found.pop()
    }

    #[test]
    fn object_agrees_with_the_trace_for_every_tag() {
        // This test enforces what tags get reported by visit_children and object
        // so if it ever changes, you don't forget to change the other place as well.
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.import(m, "(rnrs)").unwrap();
        let evaluated = [
            // heap objects
            ("procedure", "(lambda (x) x)"),
            (
                "record",
                "(define-record-type point (fields x)) (make-point 1)",
            ),
            ("big number", "(expt 2 100)"),
            // not on the GC heap
            ("flonum", "2.5"),
            ("character", "#\\a"),
            ("symbol", "'sym"),
            ("rtd", "(record-type-descriptor point)"),
        ]
        .map(|(name, code)| (name, env.eval(m, false, code).unwrap().remove(0)));
        m.enter(|scope| {
            let made = [
                // heap objects
                ("pair", Value::cons(scope, 1, 2)),
                ("cell", Cell::new(scope, Value::new(scope, 1)).into_value()),
                // not on the GC heap
                ("null", Value::null()),
                ("undefined", Value::undefined()),
                ("fixnum", Value::new(scope, 42)),
                ("boolean", Value::immediate_from(true)),
            ];
            let evaluated = evaluated
                .iter()
                .map(|(name, value)| (*name, value.read(scope)));
            for (name, v) in made.into_iter().chain(evaluated) {
                assert_eq!(v.object(), traced(&v), "{name}");
            }
        })
    }
}

#[cfg(all(test, not(feature = "async")))]
mod number_object_tests {
    use super::*;
    use crate::{
        ast::ImportPolicy,
        env::TopLevelEnvironment,
        gc::{collect_garbage, collect_garbage_outside},
        num::{Fixnum, NumberInner},
        proc::{BridgePtr, Call, RootedProcedure},
        runtime::Runtime,
    };
    use malachite::{base::num::arithmetic::traits::Pow, rational::Rational};
    use std::hash::DefaultHasher;

    /// Some of each kind that does not fit in a `Value`, with what it owns.
    fn numbers() -> Vec<(Number, Option<Arc<NumberInner>>)> {
        let integer = |base, exp| Number::from(Integer::from(base).pow(exp));
        [
            integer(2, 100),
            integer(-3, 101),
            integer(5, 40_000),
            Number::from(i64::MAX),
            Number::from(i64::MIN),
            Number::from(1e300),
            Number::from(-1e-300),
            Number::from(Rational::from_signeds(1, 3)),
            Number::from(ComplexNumber::new(1.into(), 2.into())),
        ]
        .into_iter()
        .map(|number| match &number.0 {
            NumberRepr::Heap(inner) if number.as_complex().is_some() || !number.is_integer() => {
                let inner = inner.clone();
                (number, Some(inner))
            }
            _ => (number, None),
        })
        .collect()
    }

    /// Whether a fraction or a complex number has this many owners. The others have none.
    fn has_owners(inner: &Option<Arc<NumberInner>>, owners: usize) -> bool {
        inner
            .as_ref()
            .is_none_or(|inner| Arc::strong_count(inner) == owners)
    }

    fn collect(scope: &GcScope<'_>, roots: &dyn Trace) {
        for _ in 0..3 {
            collect_garbage_outside(scope, roots);
        }
    }

    /// `hold` gives an object that is all that keeps the number.
    fn check_holder(hold: impl for<'gc> Fn(&GcScope<'gc>, Value<'gc>) -> Value<'gc>) {
        let m = &mut Runtime::handle().mutator();
        for (number, inner) in numbers() {
            let name = number.to_string();
            m.enter(|scope| {
                let expected = -&number;
                let value = Value::new(scope, number);
                let raw = Value::as_raw(&value);
                let holder = hold(scope, value);
                collect(scope, &holder);
                // They use the memory of what was freed.
                for _ in 0..1000 {
                    Value::new(scope, expected.clone());
                }
                let kept = ManuallyDrop::new(unsafe { Value::from_raw(raw) });
                assert_eq!(kept.to_string(), name);
                assert!(has_owners(&inner, 2), "{name} was freed");
                let _ = holder;
                collect(scope, &());
                assert!(has_owners(&inner, 1), "{name} was not freed once");
            });
        }
    }

    #[test]
    fn copies_of_a_value_do_not_count_the_number() {
        Runtime::handle().mutator().enter(|scope| {
            for (number, inner) in numbers() {
                let value = Value::new(scope, number);
                let copies = vec![value; 10];
                assert!(has_owners(&inner, 2));
                drop(copies);
                assert!(has_owners(&inner, 2));
                let borrowed = value.unpacked_ref();
                assert!(has_owners(&inner, 3));
                drop(borrowed);
                assert!(has_owners(&inner, 2));
                let unpacked = value.unpack();
                assert!(has_owners(&inner, 3));
                let packed = unpacked.into_value(scope);
                assert!(value.eqv(&packed) && value.equal(&packed));
                assert!(packed.object().is_some());
            }
        });
    }

    #[test]
    fn eq_compares_the_objects_of_numbers() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        // `+` gives a new object for the same number.
        let code = "(import (rnrs) (srfi :230))
             (define (finds? table x) (hashtable-set! table x #t) (hashtable-ref table (+ x) #f))
             (define (check x)
               (define table (make-eq-hashtable))
               (define box (make-atomic-box x))
               (hashtable-set! table x #t)
               (list (eq? x x) (eq? x (+ x)) (eqv? x (+ x)) (equal? (list x) (list (+ x)))
                     (hashtable-ref table x #f) (hashtable-ref table (+ x) #f)
                     (finds? (make-eqv-hashtable) x)
                     (finds? (make-hashtable equal-hash equal?) x)
                     (eq? x (atomic-box-compare-and-swap! box (+ x) 1)) (eq? x (atomic-box-ref box))
                     (eq? x (atomic-box-compare-and-swap! box x 1)) (atomic-box-ref box)))";
        env.eval(m, ImportPolicy::Allow, code).unwrap();
        let mut check = env.eval(m, ImportPolicy::Allow, "check").unwrap();
        let check = RootedProcedure::try_from(check.pop().unwrap()).unwrap();
        for (number, _) in numbers() {
            let name = number.to_string();
            let number = m.enter(|scope| Value::new(scope, number).root(scope));
            let result = m.call(&check, &[number]).unwrap().pop().unwrap();
            assert_eq!(
                m.enter(|scope| result.read(scope).to_string()),
                "(#t #f #t #t #t #f #t #t #t #t #t 1)",
                "{name}"
            );
        }
    }

    #[test]
    fn eq_sees_the_number_in_a_cell() {
        Runtime::handle().mutator().enter(|scope| {
            let number = || Value::new(scope, 1e300);
            let value = number();
            let cell = Cell::new(scope, value).into_value();
            assert!(cell.eq(&value) && value.eq(&cell) && cell.eq(&cell));
            assert!(!cell.eq(&number()) && !number().eq(&cell));
        });
    }

    #[test]
    fn an_integer_has_one_form() {
        let hash = |value: &Value| {
            let mut state = DefaultHasher::new();
            value.eqv_hash(&mut state);
            value.equal_hash(&mut IndexSet::default(), &mut state);
            state.finish()
        };
        Runtime::handle().mutator().enter(|scope| {
            for limit in [FIXNUM_MIN, FIXNUM_MAX, i64::MIN, i64::MAX, 0] {
                for offset in -2..=2 {
                    let wide = i128::from(limit) + offset;
                    let integer = Integer::from(wide);
                    let forms = [
                        Value::new(scope, wide),
                        Value::new(scope, integer.clone()),
                        Value::new(scope, SimpleNumber::from(Rational::from(&integer))),
                    ];
                    let fixnum = i64::try_from(wide).ok();
                    for form in &forms {
                        assert_eq!(form.to_string(), wide.to_string());
                        assert_eq!(form.object().is_none(), fixnum.is_some_and(is_imm_fixnum));
                        assert_eq!(form.cast::<Fixnum>().map(|fixnum| fixnum.0), fixnum);
                        assert!(form.eqv(&forms[0]) && form.equal(&forms[0]));
                        assert_eq!(hash(form), hash(&forms[0]));
                    }
                }
            }
        });
    }

    #[test]
    fn containers_keep_and_free_numbers() {
        check_holder(|scope, number| {
            let pair = Pair::mutable(scope, Value::null(), Value::null());
            collect(scope, &[Value::from(pair.clone()), number]);
            pair.set_car(scope, number).unwrap();
            Value::from(pair)
        });
        check_holder(|scope, number| Value::new(scope, vec![number]));
        check_holder(|scope, number| {
            Value::from(Procedure::new(scope, [number], null_pred as BridgePtr))
        });

        let m = &mut Runtime::handle().mutator();
        for (number, inner) in numbers() {
            let handle = m.enter(|scope| Value::new(scope, number).root(scope));
            (0..3).for_each(|_| collect_garbage());
            assert!(has_owners(&inner, 2));
            drop(handle);
            (0..3).for_each(|_| collect_garbage());
            assert!(has_owners(&inner, 1));
        }
    }
}

#[cfg(all(test, not(feature = "async")))]
mod fast_path_tests {
    use super::*;
    use crate::{env::TopLevelEnvironment, gc::Mutator, runtime::Runtime, symbols::Symbol};
    use std::ptr::without_provenance;

    #[test]
    fn fast_paths_match_unpacked_ref_across_tags() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.import(m, "(rnrs)").unwrap();

        let eval = |m: &mut Mutator, code: &str| env.eval(m, false, code).unwrap().pop().unwrap();

        let proc_h = eval(m, "(lambda (x) x)");
        let plain_rec_h = eval(
            m,
            "(begin (define-record-type box (fields x)) (make-box 42))",
        );
        let plain_rec2_h = eval(m, "(make-box 42)");
        let str_h = eval(m, "(string #\\a #\\b)");
        let ipair_h = eval(m, "'(1 . 2)");
        let bignum_h = eval(m, "(expt 2 100)");
        let complex_h = eval(m, "1+2i");
        let neg_zero_h = eval(m, "-0.0");

        m.enter(|scope| {
            let sym = Value::immediate_from(Symbol::intern("hello"));
            let mpair = Value::cons(scope, Value::new(scope, 1i64), Value::new(scope, 2i64));
            let mpair2 = Value::cons(scope, Value::new(scope, 1i64), Value::new(scope, 2i64));
            let ipair = ipair_h.read(scope);
            let proc_v = proc_h.read(scope);
            let plain_rec = plain_rec_h.read(scope);
            let rec = plain_rec2_h.read(scope);
            let emb_str = str_h.read(scope);
            let bignum = bignum_h.read(scope);
            let complex = complex_h.read(scope);
            let neg_zero = neg_zero_h.read(scope);
            let pos_zero = Value::new(scope, 0.0f64);
            let flo = Value::new(scope, 1.5f64);
            let undef = Value::undefined();
            let null = Value::null();
            let t = Value::immediate_from(true);
            let f = Value::immediate_from(false);
            let ch = Value::immediate_from('λ');
            let fix = Value::new(scope, 7i64);
            let cell_undef = Cell::new(scope, undef).into_value();
            let cell_sym = Cell::new(scope, sym).into_value();
            let cell_pair = Cell::new(scope, mpair).into_value();
            let ret_addr =
                Value::from_ptr_and_tag(without_provenance::<u8>(0x10), Tag::ReturnAddress);

            let vals = [
                undef, null, t, f, ch, sym, fix, pos_zero, neg_zero, flo, bignum, complex, mpair,
                mpair2, ipair, proc_v, plain_rec, emb_str, rec, cell_undef, cell_sym, cell_pair,
                ret_addr,
            ];

            for v in vals {
                assert_eq!(
                    v.type_of(),
                    v.unpacked_ref().type_of(),
                    "type_of mismatch for tag {:?}",
                    v.tag()
                );
                assert_eq!(
                    v.is_undefined(),
                    v.unpacked_ref().type_of() == ValueType::Undefined,
                    "is_undefined mismatch for tag {:?}",
                    v.tag()
                );
                let expected_read = match &*v.unpacked_ref() {
                    UnpackedValue::Cell(c) => c.get(),
                    _ => v,
                };
                assert_eq!(
                    v.read().0,
                    expected_read.0,
                    "read mismatch for {:?}",
                    v.tag()
                );
            }

            // Explicit semantic edge cases for eq?
            assert!(!undef.eq(&undef));
            assert!(!cell_undef.eq(&undef));
            assert!(!cell_undef.eq(&cell_undef));
            assert!(!pos_zero.eq(&neg_zero));
            assert!(pos_zero.eq(&pos_zero));
            assert!(cell_sym.eq(&sym));
            assert!(sym.eq(&cell_sym));
            assert!(cell_pair.eq(&mpair));
            assert!(!mpair.eq(&ipair));
            assert!(!mpair.eq(&mpair2));
            assert!(mpair.eq(&mpair));
            assert!(ipair.eq(&ipair));
            assert!(plain_rec.eq(&plain_rec));
            assert!(!plain_rec.eq(&rec));
            assert!(emb_str.eq(&emb_str));
            assert!(!emb_str.eq(&plain_rec));
            assert!(!ret_addr.eq(&ret_addr));
            assert!(null.eq(&null));
            assert!(t.eq(&t));
            assert!(!t.eq(&f));

            // Full pairwise check against UnpackedValue::eq (skipping heap numbers,
            // where UnpackedValue::eq compares Value/Arc identity differently from Value::eq).
            for a in vals {
                for b in vals {
                    if a.tag() == Tag::Number || b.tag() == Tag::Number {
                        assert_eq!(a.eq(&b), a.read().0 == b.read().0);
                    } else {
                        assert_eq!(
                            a.eq(&b),
                            a.unpacked_ref().eq(&b.unpacked_ref()),
                            "eq mismatch for tags {:?} vs {:?}",
                            a.tag(),
                            b.tag()
                        );
                    }
                }
            }
        });
    }

    #[test]
    fn direct_construction_and_conversion_fast_paths() {
        let m = &mut Runtime::handle().mutator();
        m.enter(|scope| {
            // Immediate::into_immediate agrees with into_unpacked().without_alloc()
            let sym = Symbol::intern("fast-sym");
            let ret =
                ReturnAddress(NonNull::new(without_provenance::<u8>(0x20) as *mut u8).unwrap());
            assert_eq!(
                Value::immediate_from(true).0,
                true.into_unpacked().without_alloc().unwrap().0
            );
            assert_eq!(
                Value::immediate_from(false).0,
                false.into_unpacked().without_alloc().unwrap().0
            );
            assert_eq!(
                Value::immediate_from('λ').0,
                'λ'.into_unpacked().without_alloc().unwrap().0
            );
            assert_eq!(
                Value::immediate_from(sym).0,
                sym.into_unpacked().without_alloc().unwrap().0
            );
            assert_eq!(
                Value::immediate_from(ret).0,
                ret.into_unpacked().without_alloc().unwrap().0
            );
            assert_eq!(
                Value::immediate_from(3u8).0,
                3u8.into_unpacked().without_alloc().unwrap().0
            );
            assert_eq!(
                Value::immediate_from(-7i32).0,
                (-7i32).into_unpacked().without_alloc().unwrap().0
            );

            // Numeric IntoValue boundaries (fixnum edges, heap fallback, flonum 0.0 / -0.0)
            for n in [0i64, 1, 2, 3, 4, -1, -2, -3, FIXNUM_MIN, FIXNUM_MAX] {
                let v = Value::new(scope, n);
                assert_eq!(v.tag(), Tag::Fixnum);
                assert_eq!(i64::try_from(v).unwrap(), n);
                assert_eq!(v.cast::<i64>(), Some(n));
            }
            let over_max = Value::new(scope, FIXNUM_MAX + 1);
            assert_eq!(over_max.tag(), Tag::Number);
            assert_eq!(i64::try_from(over_max).unwrap(), FIXNUM_MAX + 1);
            assert_eq!(Value::new(scope, u32::MAX).tag(), Tag::Fixnum);
            assert_eq!(
                u32::try_from(Value::new(scope, u32::MAX)).unwrap(),
                u32::MAX
            );
            assert_eq!(Value::new(scope, FIXNUM_MAX as usize).tag(), Tag::Fixnum);
            assert_eq!(
                Value::new(scope, (FIXNUM_MAX as usize) + 1).tag(),
                Tag::Number
            );
            assert_eq!(Value::new(scope, 0.0f64).tag(), Tag::Flonum);
            assert_eq!(f64::try_from(Value::new(scope, 0.0f64)).unwrap(), 0.0);
            assert_eq!(Value::new(scope, -0.0f64).tag(), Tag::Number);
            assert!(
                f64::try_from(Value::new(scope, -0.0f64))
                    .unwrap()
                    .is_sign_negative()
            );
            assert_eq!(Value::new(scope, 2.5f64).cast::<f64>(), Some(2.5));
            assert_eq!(Value::new(scope, -1i64).cast::<u64>(), None);
            assert!(u64::try_from(Value::new(scope, -1i64)).is_err());
            assert!(i64::try_from(Value::null()).is_err());
            assert!(f64::try_from(Value::null()).is_err());

            // From<Pair> preserves mutability bit
            let mp = Pair::mutable(scope, Value::new(scope, 1i64), Value::new(scope, 2i64));
            let ip = Pair::immutable(scope, Value::new(scope, 1i64), Value::new(scope, 2i64));
            let mv = Value::from(mp);
            let iv = Value::from(ip);
            assert_eq!(mv.tag(), Tag::Pair);
            assert_eq!(iv.tag(), Tag::IPair);
            assert!(mv.cast::<Pair>().is_some());
            assert!(iv.cast::<Pair>().is_some());

            // cast does NOT unwrap Cell; try_to DOES unwrap Cell
            let cell_pair = Cell::new(scope, mv).into_value();
            assert!(cell_pair.cast::<Pair>().is_none());
            assert!(cell_pair.try_to::<Pair>().is_ok());
            let cell_sym = Cell::new(scope, Value::immediate_from(sym)).into_value();
            assert_eq!(cell_sym.cast::<Symbol>(), None);
            assert_eq!(cell_sym.try_to::<Symbol>().unwrap(), sym);
            let cell_char = Cell::new(scope, Value::immediate_from('a')).into_value();
            assert_eq!(cell_char.cast::<char>(), None);
            assert_eq!(cell_char.try_to::<char>().unwrap(), 'a');
            assert!(cell_sym.cast::<Cell>().is_some());
            assert!(cell_sym.try_to::<Cell>().is_ok());
            assert!(mv.cast::<Cell>().is_none());
            assert!(mv.try_to::<Cell>().is_err());

            // SchemeString cast & try_to
            use crate::strings::SchemeString;
            let s_val = Value::new(scope, String::from("abc"));
            assert_eq!(&*s_val.cast::<SchemeString>().unwrap(), "abc");
            assert_eq!(&*s_val.try_to::<SchemeString>().unwrap(), "abc");
            assert_eq!(s_val.try_to::<String>().unwrap(), "abc");
            assert!(Value::null().cast::<SchemeString>().is_none());
            assert!(Value::null().try_to::<SchemeString>().is_err());
        });
    }

    #[test]
    fn jit_eq_primop_edge_cases() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.import(m, "(rnrs)").unwrap();

        let eval = |m: &mut Mutator, code: &str| env.eval(m, false, code);
        let check_true = |m: &mut Mutator, code: &str| {
            let v = eval(m, code).unwrap().pop().unwrap();
            m.enter(|scope| assert!(v.read(scope).is_true(), "expected #t for {code}"));
        };
        let check_false = |m: &mut Mutator, code: &str| {
            let v = eval(m, code).unwrap().pop().unwrap();
            m.enter(|scope| assert!(!v.read(scope).is_true(), "expected #f for {code}"));
        };

        check_true(m, "(eq? 'foo 'foo)");
        check_false(m, "(eq? 'foo 'bar)");
        check_true(m, "(eq? 42 42)");
        check_false(m, "(eq? 42 43)");
        check_true(m, "(eq? 0.0 0.0)");
        check_false(m, "(eq? 0.0 -0.0)");
        check_true(m, "(eq? '() '())");
        check_true(m, "(eq? #t #t)");
        check_false(m, "(eq? #t #f)");
        check_true(m, "(eq? #\\a #\\a)");
        check_false(m, "(eq? #\\a #\\b)");
        check_true(m, "(let ((p (cons 1 2))) (eq? p p))");
        check_false(m, "(eq? (cons 1 2) (cons 1 2))");
        check_true(m, "(let ((f (lambda (x) x))) (eq? f f))");
        check_false(m, "(eq? (lambda (x) x) (lambda (x) x))");
        check_true(
            m,
            "(begin (define-record-type box (fields x)) (let ((r (make-box 1))) (eq? r r)))",
        );
        check_false(m, "(eq? (make-box 1) (make-box 1))");
        check_true(m, "(let ((s (string #\\a #\\b))) (eq? s s))");
        check_false(m, "(eq? (string #\\a #\\b) (string #\\a #\\b))");
        check_true(m, "(let ((x 'a)) (set! x 'b) (eq? x 'b))");
        check_false(m, "(let ((x 'a)) (set! x 'b) (eq? x 'a))");
        assert!(eval(m, "(eq? 1)").is_err());
        assert!(eval(m, "(eq? 1 2 3)").is_err());
    }
}
