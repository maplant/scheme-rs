//! Records (also known as structs).
//!
//! [`Records`](Record) are the mechanism by which new types are introduced to
//! scheme and the method by which custom Rust types are stored and accessible
//! to scheme code.
//!
//! Each records is described by its [`RecordTypeDescriptor`], which includes
//! the names of its name and fields among other properties.
//!
//! # Implementing [`Embeddable`]
//!
//! Any type that implements [`Trace`] and [`Debug`](std::fmt::Debug) is
//! eligible to implement `Embeddable`, which allows a value of that type to be
//! embedded directly inside the record's allocation. Once this criteria is
//! fulfilled, we first need to use the [`rtd`] proc macro to fill in the type
//! descriptor.
//!
//! For example, let's say that we have `Enemy` struct that we want to have two
//! immutable fields and one mutable field:
//!
//! ```rust
//! # use std::sync::Mutex;
//! # use scheme_rs::gc::Trace;
//! #[derive(Trace, Debug)]
//! struct Enemy {
//!   // pos_x and pos_y will be immutable
//!   pos_x: f64,
//!   pos_y: f64,
//!   // health will be mutable (thus the mutex)
//!   health: Mutex<f64>,
//! }
//! ```
//!
//! We can now fill in the `rtd` for the type. Note that the `ty` field tells the
//! macro which Rust type is being embedded:
//!
//! ```rust
//! # use std::sync::{Arc, Mutex};
//! # use scheme_rs::{gc::Trace, records::{rtd, Embeddable, RecordTypeDescriptor},
//! # exceptions::Exception };
//! # #[derive(Debug, Trace)]
//! # struct Enemy {
//! #   pos_x: f64,
//! #   pos_y: f64,
//! #   health: Mutex<f64>,
//! # }
//! unsafe impl Embeddable for Enemy {
//!     fn rtd() -> RecordTypeDescriptor {
//!         rtd!(
//!             ty: Enemy,
//!             name: "enemy",
//!             fields: [ "pos-x", "pos-y", mutable("health") ],
//!             constructor: |pos_x, pos_y, health| {
//!                 Ok(Enemy {
//!                     pos_x: pos_x.try_to()?,
//!                     pos_y: pos_y.try_to()?,
//!                     health: Mutex::new(health.try_to()?),
//!                 })
//!             }
//!         )
//!     }
//! }
//! ```
//!
//! It's important to note that you need to provide an argument in the
//! constructor for every field specified in `fields` and every parent field;
//! however, this does not preclude you from omitting fields that are present in
//! your data type from the `fields` list.
//!
//! Technically, [`rtd`](Embeddable::rtd) is the only required method to
//! implement `Embeddable`, but since we populated `fields` it will be
//! possible for the [`get_field`](Embeddable::get_field) and
//! [`set_field`](Embeddable::set_field) functions to be called, which by
//! default error.
//!
//! Thus, we need to provide getters and setters for each field. We only need to
//! provide setters for the mutable fields. Fields are indexed by their position
//! in the `fields` array passed to `rtd`:
//!
//! ```rust
//! # use std::sync::{Arc, Mutex};
//! # use scheme_rs::{gc::Trace, value::Value, records::{rtd, Embeddable, RecordTypeDescriptor}, exceptions::Exception};
//! # #[derive(Debug, Trace)]
//! # struct Enemy {
//! #   pos_x: f64,
//! #   pos_y: f64,
//! #   health: Mutex<f64>,
//! # }
//! unsafe impl Embeddable for Enemy {
//! #    fn rtd() -> RecordTypeDescriptor {
//! #        rtd!(ty: Enemy, name: "enemy", sealed: true)
//! #    }
//!     fn get_field(&self, k: usize) -> Result<Value, Exception> {
//!         match k {
//!             0 => Ok(Value::from(self.pos_x)),
//!             1 => Ok(Value::from(self.pos_y)),
//!             2 => Ok(Value::from(*self.health.lock().unwrap())),
//!             _ => Err(Exception::invalid_record_index(k)),
//!         }
//!     }
//!
//!     fn set_field(&self, k: usize, new_health: Value) -> Result<(), Exception> {
//!         if k != 2 { return Err(Exception::invalid_record_index(k)); }
//!         let new_health = f64::try_from(new_health)?;
//!         *self.health.lock().unwrap() = new_health;
//!         Ok(())
//!     }
//! }
//! ```
//!
//! ## Expressing subtyping relationships
//!
//! It is possible to express the classic child/parent relationship in structs
//! by embedding the parent in the child by value and implementing the
//! [`parent`](Embeddable::parent) function:
//!
//! ```rust
//! # use std::sync::Arc;
//! # use scheme_rs::{gc::Trace, value::Value, records::{rtd, Embeddable, RecordTypeDescriptor}, exceptions::Exception};
//! # #[derive(Debug, Trace)]
//! # struct Enemy {
//! #   pos_x: f64,
//! #   pos_y: f64,
//! #   health: f64,
//! # }
//! # unsafe impl Embeddable for Enemy {
//! #    fn rtd() -> RecordTypeDescriptor {
//! #        rtd!(ty: Enemy, name: "enemy", sealed: true)
//! #    }
//! # }
//! #[derive(Debug, Trace)]
//! struct SpecialEnemy {
//!     parent: Enemy,
//!     special: u64,
//! }
//!
//! unsafe impl Embeddable for SpecialEnemy {
//!     fn rtd() -> RecordTypeDescriptor {
//!         rtd!(
//!             ty: SpecialEnemy,
//!             name: "enemy",
//!             parent: Enemy,
//!             fields: ["special"],
//!             // The constructor must take all of the arguments
//!             // required by all of the parent objects, in order.
//!             constructor: |pos_x, pos_y, health, special| {
//!                 Ok(SpecialEnemy {
//!                     parent: Enemy {
//!                         pos_x: pos_x.try_to()?,
//!                         pos_y: pos_y.try_to()?,
//!                         health: health.try_to()?,
//!                     },
//!                     special: special.try_to()?,
//!                 })
//!             }
//!         )
//!     }
//!
//!     fn get_field(&self, _k: usize) -> Result<Value, Exception> {
//!         Ok(Value::from(self.special))
//!     }
//!
//!     fn parent(&self) -> Option<&dyn Embeddable> {
//!         Some(&self.parent as &dyn Embeddable)
//!     }
//! }
//! ```
//!
//! ## Defining Rust types as Scheme records
//!
//! There is still a little bit more work to do in order to have our Rust type
//! appear fully as a record in scheme. First, we can use the `lib` keyword in
//! the `rtd!` macro to specify a location to put a procedure that returns our
//! type's rtd:
//!
//! ```rust
//! # use std::sync::Arc;
//! # use scheme_rs::{gc::Trace, records::{rtd, Embeddable, RecordTypeDescriptor},
//! # exceptions::Exception };
//! # #[derive(Debug, Trace)]
//! # struct Enemy {}
//! unsafe impl Embeddable for Enemy {
//!     fn rtd() -> RecordTypeDescriptor {
//!         rtd!(
//!             ty: Enemy,
//!             lib: "(enemies (1))",
//!             // ...
//! #           name: "enemy",
//! #           sealed: true, opaque: true,
//!         )
//!     }
//! }
//! ```
//!
//! This will register the procedure `enemy-rtd` in the `(enemies (1))` scheme
//! library. We can expand that library using the `define-rust-type` macro
//! provided by the `(rust (1))` library to define enemy fully as a scheme
//! record:
//!
//! ```scheme
//! (library (enemies (1))
//!  (export enemy make-enemy enemy?)
//!  (import (rust (1)))
//!
//!  (define-rust-type enemy (enemy-rtd) make-enemy enemy?))
//! ```

use std::{
    alloc::Layout,
    any::{Any, TypeId},
    collections::HashMap,
    fmt,
    hash::{Hash, Hasher},
    mem,
    ops::Deref,
    ptr::{self, NonNull},
    slice,
    sync::{Arc, LazyLock, Mutex},
};

use by_address::ByAddress;
use indexmap::IndexSet;

use crate::{
    exceptions::Exception,
    fmt::{Formatter, Mode},
    gc::{self, Gc, HeapObject, Trace},
    lists::{self, iter, split_list},
    proc::{Application, Args, ContBarrier, FuncPtr, Procedure},
    registry::define,
    symbols::Symbol,
    value::{Cell, UnpackedValue, Value},
    vectors::Vector,
};

pub use scheme_rs_macros::{Embeddable, rtd};

/// Type declaration for a record.
#[derive(Trace, Clone)]
pub struct RecordTypeDescriptorInner {
    /// The name of the record.
    pub name: Symbol,
    /// Whether or not the record is "sealed". Sealed records cannot be made the
    /// parent of other records.
    pub sealed: bool,
    /// Whether or not the record is "opaque". Opaque records are not considered
    /// to be records proper and fail the `record?` predicate.
    pub opaque: bool,
    /// An optional universal identifier for the record. Prevents the record
    /// from being "generative," i.e. unique upon each call to
    /// `define-record-type`.
    pub uid: Option<Symbol>,
    /// Embedded type's VTable. Some if the record contains an embedded type.
    /// Child RTDs inherit the `embedded_vtable` of their Parent.
    pub embedded_vtable: Option<EmbeddableVTable>,
    /// The Rust constructor of the embedded type, if it exists. Child RTDs
    /// inherit the `embedded_constructor` of their
    pub embedded_constructor: Option<RustParentConstructor>,
    /// Parent is most recently inserted record type, if one exists.
    pub inherits: indexmap::IndexSet<ByAddress<Embedded<RecordTypeDescriptorInner>>>,
    /// The number of fields inherited by this record.
    pub num_inherited_fields: usize,
    /// The fields of the record, not including any of the ones inherited from
    /// parents.
    pub fields: Vec<Field>,
}

unsafe impl Embeddable for RecordTypeDescriptorInner {
    fn rtd() -> RecordTypeDescriptor
    where
        Self: Sized,
    {
        static RTD: LazyLock<RecordTypeDescriptor> = LazyLock::new(|| {
            let (layout, embed_offset) =
                Layout::from_size_align(RecordInner::fields_offset(), align_of::<RecordInner>())
                    .unwrap()
                    .extend(Layout::new::<RecordTypeDescriptorInner>())
                    .unwrap();
            let layout = layout.pad_to_align();

            let (embedded_ptr, ptr) = unsafe {
                let record = HeapObject::alloc_layout(layout).cast::<RecordInner>();
                let embedded_ptr = record.byte_add(embed_offset).cast();
                record.write(RecordInner {
                    rtd: RecordTypeDescriptor(Embedded::from_raw_parts(
                        embedded_ptr,
                        Record(Gc { ptr: record }),
                    )),
                    fields: [],
                });
                embedded_ptr.write(RecordTypeDescriptorInner {
                    name: Symbol::intern("rtd"),
                    sealed: true,
                    opaque: true,
                    uid: None,
                    embedded_vtable: Some(EmbeddableVTable::new::<RecordTypeDescriptorInner>(0)),
                    embedded_constructor: None,
                    inherits: IndexSet::default(),
                    num_inherited_fields: 0,
                    fields: Vec::new(),
                });
                (embedded_ptr, record)
            };

            let gc = Gc { ptr };

            unsafe {
                Gc::increment_reference_count(ptr.as_ptr());
                gc::unroot(&gc);
            }

            RecordTypeDescriptor(Embedded {
                embedded_ptr,
                record: Record(gc),
            })
        });

        RTD.clone()
    }

    fn fmt(&self, _record: &Record, f: &mut Formatter<'_>) -> fmt::Result {
        write!(f, "{:?}", self)
    }
}

impl RecordTypeDescriptorInner {
    pub fn is_rust_type(&self) -> bool {
        self.embedded_vtable.is_some()
    }

    pub fn is_base_record_type(&self) -> bool {
        self.inherits.is_empty()
    }

    pub fn num_fields(&self) -> usize {
        self.fields.len() + self.num_inherited_fields
    }
}

impl fmt::Debug for RecordTypeDescriptorInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "#<rtd name: {} sealed: {} opaque: {} ", // rust: {} ",
            self.name, self.sealed, self.opaque,
        )?;
        if !self.inherits.is_empty() {
            let parent = self.inherits.last().unwrap();
            write!(f, "parent: {} ", parent.name)?;
        }
        write!(f, "fields: (")?;
        for (i, field) in self.fields.iter().enumerate() {
            if i > 0 {
                write!(f, " ")?;
            }
            field.fmt(f)?;
        }
        write!(f, ")>")?;
        Ok(())
    }
}

#[derive(Trace, Clone)]
pub struct RecordTypeDescriptor(pub Embedded<RecordTypeDescriptorInner>);

impl RecordTypeDescriptor {
    // TODO: Add a constructor that sets everything up from a parent.

    pub fn is_rust_type(&self) -> bool {
        self.0.embedded_vtable.is_some()
    }

    pub fn is_base_record_type(&self) -> bool {
        self.0.inherits.is_empty()
    }

    pub fn is_subtype_of(&self, rtd: &Self) -> bool {
        Embedded::ptr_eq(&self.0, &rtd.0) || self.0.inherits.contains(&ByAddress(rtd.0.clone()))
    }

    pub fn num_fields(&self) -> usize {
        self.0.fields.len() + self.0.num_inherited_fields
    }

    pub fn is_rust_root(&self) -> bool {
        self.embedded_vtable
            .is_some_and(|vt| Embedded::ptr_eq(&self.0, &(vt.rtd)().0))
    }

    pub fn constructor_chain_parent(&self) -> Option<RecordTypeDescriptor> {
        if self.is_rust_root() {
            None
        } else {
            self.inherits
                .last()
                .map(|p| RecordTypeDescriptor(p.0.clone()))
        }
    }

    fn sub_constructor_arity(&self) -> usize {
        if let Some(rust_constructor) = &self.embedded_constructor
            && self.is_rust_root()
        {
            rust_constructor.num_args
        } else {
            self.fields.len()
        }
    }

    fn constructor_arity(&self) -> usize {
        self.sub_constructor_arity()
            + self
                .constructor_chain_parent()
                .map_or(0, |p| p.constructor_arity())
    }
}

impl Deref for RecordTypeDescriptor {
    type Target = RecordTypeDescriptorInner;

    fn deref(&self) -> &Self::Target {
        self.0.as_ref()
    }
}

impl TryFrom<Value> for RecordTypeDescriptor {
    type Error = Exception;

    fn try_from(value: Value) -> Result<Self, Self::Error> {
        Ok(Self(value.try_into()?))
    }
}

impl TryFrom<&'_ Value> for RecordTypeDescriptor {
    type Error = Exception;

    fn try_from(value: &Value) -> Result<Self, Self::Error> {
        Ok(Self(value.try_into()?))
    }
}

impl From<&'_ Value> for Option<RecordTypeDescriptor> {
    fn from(value: &'_ Value) -> Self {
        Some(RecordTypeDescriptor(value.cast()?))
    }
}

impl From<RecordTypeDescriptor> for Value {
    fn from(value: RecordTypeDescriptor) -> Self {
        Value::from(value.0)
    }
}

/// Description of a Record field.
#[derive(Trace, Clone)]
pub enum Field {
    Immutable(Symbol),
    Mutable(Symbol),
}

impl Field {
    fn parse(field: &Value) -> Result<Self, Exception> {
        let (mutability, field_name) = field.clone().try_into()?;
        let mutability: Symbol = mutability.try_into()?;
        let (field_name, _) = field_name.clone().try_into()?;
        let field_name: Symbol = field_name.try_into()?;
        match &*mutability.to_str() {
            "mutable" => Ok(Field::Mutable(field_name)),
            "immutable" => Ok(Field::Immutable(field_name)),
            _ => Err(Exception::error(
                "mutability specifier must be mutable or immutable".to_string(),
            )),
        }
    }

    fn parse_fields(fields: &Value) -> Result<Vec<Self>, Exception> {
        let fields: Vector = fields.clone().try_into()?;
        fields.0.vec.read().iter().map(Self::parse).collect()
    }

    pub fn name(&self) -> Symbol {
        match self {
            Self::Immutable(sym) | Self::Mutable(sym) => *sym,
        }
    }

    pub fn is_mutable(&self) -> bool {
        matches!(self, Self::Mutable(_))
    }
}

impl fmt::Debug for Field {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Immutable(sym) => write!(f, "(immutable {sym})"),
            Self::Mutable(sym) => write!(f, "(mutable {sym})"),
        }
    }
}

/// A Scheme record type. Effectively a tuple of a fixed size array and some type
/// information.
#[derive(Trace, Clone)]
pub struct Record(pub(crate) Gc<RecordInner>);

impl Record {
    pub fn rtd(&self) -> RecordTypeDescriptor {
        self.0.rtd.clone()
    }

    /// Embed a rust value into a record.
    pub fn embed<E: Embeddable>(e: E) -> Self {
        let (layout, embed_offset) =
            Layout::from_size_align(RecordInner::fields_offset(), mem::align_of::<RecordInner>())
                .unwrap()
                .extend(Layout::new::<E>())
                .unwrap();
        let layout = layout.pad_to_align();

        let ptr = unsafe {
            let record = HeapObject::alloc_layout(layout).cast::<RecordInner>();
            record.write(RecordInner {
                rtd: E::rtd(),
                fields: [],
            });
            record.byte_add(embed_offset).cast::<E>().write(e);
            record
        };

        let gc = Gc { ptr };

        unsafe {
            gc::unroot(&gc);
        }

        Self(gc)
    }

    pub fn cast<E: Embeddable>(&self) -> Option<Embedded<E>> {
        let embedded_ptr = self.0.embedded_ptr()?;
        let embedded_vtable = self.0.rtd.embedded_vtable.as_ref()?;

        if TypeId::of::<E>() == embedded_vtable.type_id {
            return Some(Embedded::from_raw_parts(
                NonNull::new(embedded_ptr as *mut E).unwrap(),
                self.clone(),
            ));
        }

        let rtd = E::rtd();
        let embedded = embedded_vtable.ancestor(embedded_ptr, &rtd)?;
        let downcast_embedded = (embedded as &dyn Any).downcast_ref::<E>()?;

        Some(Embedded {
            embedded_ptr: NonNull::from_ref(downcast_embedded),
            record: self.clone(),
        })
    }

    fn rtds(&self) -> impl DoubleEndedIterator<Item = &Embedded<RecordTypeDescriptorInner>> {
        self.0
            .rtd
            .inherits
            .iter()
            .map(|parent| &parent.0)
            .chain([&self.0.rtd.0])
    }

    fn fields(
        &self,
    ) -> impl DoubleEndedIterator<Item = (&Embedded<RecordTypeDescriptorInner>, usize, &Field)>
    {
        self.rtds().flat_map(|rtd| {
            rtd.fields
                .iter()
                .enumerate()
                .map(move |(local_idx, field)| (rtd, local_idx, field))
        })
    }

    pub fn iter_all_fields(&self) -> impl Iterator<Item = (Symbol, Value)> {
        let embedded = if let Some(vtable) = self.0.rtd.embedded_vtable.as_ref() {
            let embedded_ptr = self.0.embedded_ptr().unwrap();
            let first_rtd = (vtable.rtd)();
            first_rtd
                .fields
                .iter()
                .enumerate()
                .rev()
                .map(|(k, field)| (field.name(), (vtable.get_field)(embedded_ptr, k).unwrap()))
                .chain(
                    first_rtd
                        .inherits
                        .iter()
                        .rev()
                        .scan(
                            vtable.ptr_to_parent(embedded_ptr),
                            |parent: &mut Option<&'_ dyn Embeddable>, rtd| {
                                let curr = (*parent)?;
                                *parent = curr.parent();
                                Some(rtd.fields.iter().enumerate().rev().map(move |(k, field)| {
                                    (field.name(), curr.get_field(k).unwrap())
                                }))
                            },
                        )
                        .flatten(),
                )
                .collect::<Vec<_>>()
        } else {
            Vec::new()
        };

        embedded.into_iter().rev().chain(self.iter_scheme_fields())
    }

    pub fn iter_scheme_fields(&self) -> impl Iterator<Item = (Symbol, Value)> {
        self.fields()
            .skip(self.0.num_embedded_fields())
            .map(|(_, _, field)| field.name())
            .zip(self.0.fields().iter().map(Value::read))
    }

    pub fn fmt(&self, fmt: &mut Formatter<'_>) -> fmt::Result {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.fmt)(self.0.embedded_ptr().unwrap(), self, fmt)
        } else {
            let mut record = fmt.fmt_record(self.0.rtd.name);
            for (field_name, field_value) in self.iter_scheme_fields() {
                record.entry(field_name, &field_value)?;
            }
            record.finish()
        }
    }

    #[allow(clippy::should_implement_trait)]
    pub fn eq(&self, rhs: &Record) -> bool {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.eq)(self.0.embedded_ptr().unwrap(), rhs)
        } else {
            Gc::ptr_eq(&self.0, &rhs.0)
        }
    }

    pub fn eqv(&self, rhs: &Record) -> bool {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.eqv)(self.0.embedded_ptr().unwrap(), rhs)
        } else {
            Gc::ptr_eq(&self.0, &rhs.0)
        }
    }

    pub fn equal(&self, rhs: &Record) -> bool {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.equal)(self.0.embedded_ptr().unwrap(), rhs)
        } else {
            Gc::ptr_eq(&self.0, &rhs.0)
        }
    }

    pub fn eq_hash<H: Hasher>(&self, hasher: &mut H) {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.eq_hash)(self.0.embedded_ptr().unwrap(), hasher)
        } else {
            Gc::as_ptr(&self.0).hash(hasher)
        }
    }

    pub fn eqv_hash<H: Hasher>(&self, hasher: &mut H) {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.eqv_hash)(self.0.embedded_ptr().unwrap(), hasher)
        } else {
            Gc::as_ptr(&self.0).hash(hasher)
        }
    }

    pub fn equal_hash<H: Hasher>(&self, recursive: &mut IndexSet<Value>, hasher: &mut H) {
        self.equal_hash_inner(recursive, &mut crate::DynHasher(hasher));
    }

    pub(crate) fn equal_hash_inner(
        &self,
        recursive: &mut IndexSet<Value>,
        hasher: &mut crate::DynHasher<'_>,
    ) {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.equal_hash)(self.0.embedded_ptr().unwrap(), recursive, hasher.0)
        } else {
            Gc::as_ptr(&self.0).hash(hasher)
        }
    }
}

impl fmt::Display for Record {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let value = Value::from(self.clone());
        let mut fmt = Formatter::new(&value, Mode::Display, f);
        fmt.fmt_value(&value)
    }
}

impl fmt::Debug for Record {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let value = Value::from(self.clone());
        let mut fmt = Formatter::new(&value, Mode::Write, f);
        fmt.fmt_value(&value)
    }
}

#[repr(C, align(16))]
pub(crate) struct RecordInner {
    rtd: RecordTypeDescriptor,
    /// Pointer to the first field. If the record contains an embedded value it
    /// will be stored after the last field.
    fields: [Value; 0],
}

impl RecordInner {
    pub(crate) fn num_embedded_fields(&self) -> usize {
        self.rtd
            .embedded_vtable
            .as_ref()
            .map_or(0, |vtable| vtable.embedded_fields)
    }

    pub(crate) fn num_unembedded_fields(&self) -> usize {
        self.rtd.num_fields() - self.num_embedded_fields()
    }

    pub(crate) fn fields(&self) -> &[Value] {
        unsafe { slice::from_raw_parts(self.fields_ptr(), self.num_unembedded_fields()) }
    }

    pub(crate) const fn fields_offset() -> usize {
        std::mem::offset_of!(RecordInner, fields)
    }

    pub(crate) fn fields_ptr(&self) -> *const Value {
        &self.fields as *const Value
    }

    pub(crate) fn fields_ptr_mut(&mut self) -> *mut Value {
        &mut self.fields as *mut Value
    }

    pub(crate) fn embedded_ptr(&self) -> Option<*const ()> {
        let vtable = self.rtd.embedded_vtable?;
        unsafe {
            let fields_end = self
                .fields_ptr()
                .add(self.rtd.num_fields() - vtable.embedded_fields);
            Some(fields_end.add(fields_end.align_offset(vtable.layout.align())) as *const ())
        }
    }

    pub(crate) fn embedded_ptr_mut(&mut self) -> Option<*mut ()> {
        let vtable = self.rtd.embedded_vtable?;
        unsafe {
            let fields_end = self
                .fields_ptr_mut()
                .add(self.rtd.num_fields() - vtable.embedded_fields);
            Some(fields_end.add(fields_end.align_offset(vtable.layout.align())) as *mut ())
        }
    }

    #[inline]
    pub(crate) fn rtd(&self) -> &RecordTypeDescriptor {
        &self.rtd
    }
}

unsafe impl Trace for RecordInner {
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        let num_fields = self.num_unembedded_fields();
        let fields_ptr = self.fields_ptr();
        for i in 0..num_fields {
            unsafe {
                fields_ptr.add(i).as_ref().unwrap().visit_children(visitor);
            }
        }
        if let Some(embedded_vtable) = self.rtd.embedded_vtable {
            unsafe {
                (embedded_vtable.visit_children)(self.embedded_ptr().unwrap(), visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        let num_fields = self.num_unembedded_fields();
        let fields_ptr = self.fields_ptr_mut();
        for i in 0..num_fields {
            unsafe {
                fields_ptr.add(i).as_mut().unwrap().finalize();
            }
        }
        if let Some(embedded_vtable) = self.rtd.embedded_vtable {
            unsafe {
                (embedded_vtable.finalize)(self.embedded_ptr_mut().unwrap());
            }
        }
        unsafe {
            ptr::drop_in_place(&mut self.rtd);
        }
    }
}

/// A Rust type that can be embedded safely in a Scheme record.
///
/// # Safety
///
/// The [rtd] function cannot return a RecordTypeDescriptor created for a
/// different type than the type implementing that function. Doing so is
/// undefined behavior.
///
/// scheme-rs uses the layout of the type to compactly allocate types within
/// scheme records. Those layouts are stored in the RTD.
pub unsafe trait Embeddable: Trace + Any + Send + Sync {
    /// The Record Type Descriptor of the value. Can be constructed at runtime,
    /// but cannot change.
    fn rtd() -> RecordTypeDescriptor
    where
        Self: Sized;

    fn parent(&self) -> Option<&dyn Embeddable> {
        None
    }

    /// Fetch the kth field of the record.
    fn get_field(&self, k: usize) -> Result<Value, Exception> {
        Err(Exception::error(format!("invalid record field: {k}")))
    }

    /// Set the kth field of the record.
    fn set_field(&self, k: usize, _val: Value) -> Result<(), Exception> {
        Err(Exception::error(format!("invalid record field: {k}")))
    }

    fn fmt(&self, record: &Record, f: &mut Formatter<'_>) -> fmt::Result {
        let mut fmt_record = f.fmt_record(record.rtd().name);

        for (name, field) in record.iter_all_fields() {
            fmt_record.entry(name, &field)?;
        }

        fmt_record.finish()
    }

    fn eq(&self, rhs: &Record) -> bool
    where
        Self: Sized,
    {
        let Some(rhs) = rhs.cast::<Self>() else {
            return false;
        };
        std::ptr::eq(
            self as *const Self as *const (),
            rhs.embedded_ptr.as_ptr().cast::<()>(),
        )
    }

    fn eqv(&self, rhs: &Record) -> bool
    where
        Self: Sized,
    {
        self.eq(rhs)
    }

    fn equal(&self, rhs: &Record) -> bool
    where
        Self: Sized,
    {
        self.eqv(rhs)
    }

    fn eq_hash(&self, hasher: &mut dyn Hasher)
    where
        Self: Sized,
    {
        hasher.write_usize(self as *const Self as usize)
    }

    fn eqv_hash(&self, hasher: &mut dyn Hasher)
    where
        Self: Sized,
    {
        self.eq_hash(hasher)
    }

    fn equal_hash(&self, _recursive: &mut IndexSet<Value>, hasher: &mut dyn Hasher)
    where
        Self: Sized,
    {
        self.eqv_hash(hasher)
    }
}

// TODO: add trace(skip_all) attribute
#[derive(Copy, Clone)]
pub struct EmbeddableVTable {
    pub type_id: TypeId,
    pub layout: Layout,
    pub embedded_fields: usize,
    pub visit_children: unsafe fn(*const (), &mut dyn FnMut(HeapObject)),
    pub finalize: unsafe fn(*mut ()),
    pub rtd: fn() -> RecordTypeDescriptor,
    pub parent: fn(*const ()) -> Option<*const dyn Embeddable>,
    pub get_field: fn(*const (), usize) -> Result<Value, Exception>,
    pub set_field: fn(*const (), usize, Value) -> Result<(), Exception>,
    pub fmt: fn(*const (), &Record, &mut Formatter<'_>) -> fmt::Result,
    pub eq: for<'a> fn(*const (), &'a Record) -> bool,
    pub eqv: for<'a> fn(*const (), &'a Record) -> bool,
    pub equal: for<'a> fn(*const (), &'a Record) -> bool,
    pub eq_hash: for<'a> fn(*const (), &'a mut dyn Hasher),
    pub eqv_hash: for<'a> fn(*const (), &'a mut dyn Hasher),
    pub equal_hash: for<'a> fn(*const (), &'a mut IndexSet<Value>, &'a mut dyn Hasher),
}

unsafe impl Trace for EmbeddableVTable {
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}
    unsafe fn finalize(&mut self) {}
}

impl EmbeddableVTable {
    pub const fn new<E: Embeddable>(embedded_fields: usize) -> Self {
        Self {
            type_id: TypeId::of::<E>(),
            layout: Layout::new::<E>(),
            embedded_fields,
            visit_children: |this, visitor| unsafe {
                E::visit_children(this.cast::<E>().as_ref().unwrap(), visitor);
            },
            finalize: |this| unsafe {
                E::finalize(this.cast::<E>().as_mut().unwrap());
            },
            rtd: || E::rtd(),
            parent: |this| {
                E::parent(unsafe { this.cast::<E>().as_ref().unwrap() })
                    .map(|r| r as *const dyn Embeddable)
            },
            get_field: |this, k| E::get_field(unsafe { this.cast::<E>().as_ref().unwrap() }, k),
            set_field: |this, k, val| {
                E::set_field(unsafe { this.cast::<E>().as_ref().unwrap() }, k, val)
            },
            fmt: |this, rec, fmt| E::fmt(unsafe { this.cast::<E>().as_ref().unwrap() }, rec, fmt),
            eq: |lhs, rhs| E::eq(unsafe { lhs.cast::<E>().as_ref().unwrap() }, rhs),
            eqv: |lhs, rhs| E::eqv(unsafe { lhs.cast::<E>().as_ref().unwrap() }, rhs),
            equal: |lhs, rhs| E::equal(unsafe { lhs.cast::<E>().as_ref().unwrap() }, rhs),
            eq_hash: |this, hasher| {
                E::eq_hash(unsafe { this.cast::<E>().as_ref().unwrap() }, hasher)
            },
            eqv_hash: |this, hasher| {
                E::eqv_hash(unsafe { this.cast::<E>().as_ref().unwrap() }, hasher)
            },
            equal_hash: |this, rec, hasher| {
                E::equal_hash(unsafe { this.cast::<E>().as_ref().unwrap() }, rec, hasher)
            },
        }
    }

    fn ancestor(
        &self,
        embedded_ptr: *const (),
        rtd: &RecordTypeDescriptor,
    ) -> Option<&dyn Embeddable> {
        let embedded_rtd = (self.rtd)();
        if !embedded_rtd.is_subtype_of(rtd) {
            return None;
        }
        let mut embedded = self.ptr_to_parent(embedded_ptr)?;
        let steps = embedded_rtd.inherits.len() - rtd.inherits.len();
        for _ in 1..steps {
            embedded = embedded.parent()?;
        }
        Some(embedded)
    }

    fn ptr_to_parent(&self, ptr: *const ()) -> Option<&dyn Embeddable> {
        (self.parent)(ptr).and_then(|ptr| unsafe { ptr.as_ref() })
    }
}

#[derive(Trace)]
pub struct Embedded<T> {
    #[trace(skip)]
    embedded_ptr: NonNull<T>,
    record: Record,
}

unsafe impl<T> Send for Embedded<T> {}
unsafe impl<T> Sync for Embedded<T> {}

impl<T> Clone for Embedded<T> {
    fn clone(&self) -> Self {
        Self {
            embedded_ptr: self.embedded_ptr,
            record: self.record.clone(),
        }
    }
}

impl<T: Embeddable> Embedded<T> {
    pub fn new(embeddable: T) -> Self {
        Record::embed(embeddable)
            .cast::<T>()
            .expect("freshly embedded value must cast back to its own type")
    }
}

impl<T> Embedded<T> {
    pub fn ptr_eq(lhs: &Self, rhs: &Self) -> bool {
        lhs.embedded_ptr == rhs.embedded_ptr
    }

    pub(crate) fn from_raw_parts(embedded_ptr: NonNull<T>, record: Record) -> Self {
        Self {
            embedded_ptr,
            record,
        }
    }
}

impl<T> Deref for Embedded<T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        unsafe { self.embedded_ptr.as_ref() }
    }
}

impl<T> AsRef<T> for Embedded<T> {
    fn as_ref(&self) -> &T {
        unsafe { self.embedded_ptr.as_ref() }
    }
}

impl<T> fmt::Debug for Embedded<T>
where
    T: Embeddable,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let value = Value::from(self.clone());
        let mut fmt = Formatter::new(&value, Mode::Write, f);
        fmt.fmt_value(&value)
    }
}

impl<T> From<&Value> for Option<Embedded<T>>
where
    T: Embeddable,
{
    fn from(value: &Value) -> Self {
        let UnpackedValue::Record(record) = value.clone().unpack() else {
            return None;
        };
        record.cast::<T>()
    }
}

impl<T> TryFrom<&Value> for Embedded<T>
where
    T: Embeddable,
{
    type Error = Exception;

    fn try_from(value: &Value) -> Result<Self, Self::Error> {
        let UnpackedValue::Record(record) = value.clone().unpack() else {
            let type_name = T::rtd().name.to_str();
            return Err(Exception::type_error(&type_name, &value.type_name()));
        };
        record.cast::<T>().ok_or_else(|| {
            let type_name = T::rtd().name.to_str();
            let record_name = record.rtd().name.to_str();
            Exception::type_error(&type_name, &record_name)
        })
    }
}

impl<T> TryFrom<Value> for Embedded<T>
where
    T: Embeddable,
{
    type Error = Exception;

    fn try_from(value: Value) -> Result<Self, Self::Error> {
        (&value).try_into()
    }
}

impl<T> From<T> for Value
where
    T: Embeddable,
{
    fn from(value: T) -> Self {
        Value::from(Record::embed(value))
    }
}

impl<T> From<Embedded<T>> for Value
where
    T: Embeddable,
{
    fn from(value: Embedded<T>) -> Self {
        Value::from(value.record)
    }
}

#[derive(Copy, Clone, Debug, Trace)]
pub struct RustParentConstructor {
    #[trace(skip)]
    constructor: ParentConstructor,
    num_args: usize,
}

impl RustParentConstructor {
    pub fn new(constructor: ParentConstructor, num_args: usize) -> Self {
        Self {
            constructor,
            num_args,
        }
    }
}

type ParentConstructor = fn(&[Value]) -> Result<ParentWriter, Exception>;

type ParentWriter = Box<dyn FnOnce(*mut ())>;

pub(crate) fn is_subtype_of(val: &Value, rt: RecordTypeDescriptor) -> Result<bool, Exception> {
    let UnpackedValue::Record(rec) = val.clone().unpack() else {
        return Ok(false);
    };
    Ok(
        Embedded::ptr_eq(&rec.0.rtd.0, &rt.0)
            || rec.0.rtd.inherits.contains(&ByAddress::from(rt.0)),
    )
}

type NonGenerativeStore =
    LazyLock<Arc<Mutex<HashMap<Symbol, Embedded<RecordTypeDescriptorInner>>>>>;

static NONGENERATIVE: NonGenerativeStore = LazyLock::new(|| Arc::new(Mutex::new(HashMap::new())));

#[define(
    name = "make-record-type-descriptor",
    lib = "(rnrs records procedural (6))"
)]
pub fn make_record_type_descriptor(
    name: Value,
    parent: Value,
    uid: Value,
    sealed: Value,
    opaque: Value,
    fields: Value,
) -> Result<Embedded<RecordTypeDescriptorInner>, Exception> {
    let uid: Option<Symbol> = if uid.is_true() {
        Some(uid.clone().try_into()?)
    } else {
        None
    };

    // If the record is non-generative, check to see if it has already been
    // instanciated.
    if let Some(ref uid) = uid
        && let Some(rtd) = NONGENERATIVE.lock().unwrap().get(uid)
    {
        return Ok(rtd.clone());
    }

    let name: Symbol = name.clone().try_into()?;
    let parent: Option<RecordTypeDescriptor> = parent
        .is_true()
        .then(|| parent.clone().try_into())
        .transpose()?;
    let inherits = if let Some(parent) = parent {
        let mut inherits = parent.inherits.clone();
        inherits.insert(ByAddress(parent.0));
        inherits
    } else {
        indexmap::IndexSet::new()
    };
    let num_inherited_fields = inherits.last().map_or(0, |last_parent| {
        last_parent.num_inherited_fields + last_parent.fields.len()
    });
    let sealed = sealed.is_true();
    let opaque = opaque.is_true();
    let fields = Field::parse_fields(&fields)?;

    // Inherit any embedded vtable or constructors:
    let (embedded_vtable, embedded_constructor) = inherits
        .last()
        .map(|rtd| (rtd.embedded_vtable, rtd.embedded_constructor))
        .unzip();

    let rtd = Embedded::new(RecordTypeDescriptorInner {
        name,
        sealed,
        opaque,
        uid,
        inherits,
        num_inherited_fields,
        fields,
        embedded_vtable: embedded_vtable.flatten(),
        embedded_constructor: embedded_constructor.flatten(),
    });

    if let Some(uid) = uid {
        NONGENERATIVE.lock().unwrap().insert(uid, rtd.clone());
    }

    Ok(rtd)
}

#[define(
    name = "record-type-descriptor?",
    lib = "(rnrs records procedural (6))"
)]
pub fn record_type_descriptor_pred(obj: Value) -> bool {
    obj.is_a::<RecordTypeDescriptor>()
}

/// A description of a record's constructor.
#[derive(Trace, Clone, Embeddable)]
#[scheme(name = "record-constructor-descriptor", sealed = true, opaque = true)]
pub struct RecordConstructorDescriptor {
    parent: Option<Embedded<RecordConstructorDescriptor>>,
    rtd: RecordTypeDescriptor,
    protocol: Procedure,
}

pub fn make_default_record_constructor_descriptor(
    rtd: RecordTypeDescriptor,
) -> Embedded<RecordConstructorDescriptor> {
    let parent = rtd.constructor_chain_parent().map(|parent| {
        make_default_record_constructor_descriptor(RecordTypeDescriptor(parent.0.clone()))
    });
    let protocol = Procedure::new(
        [Value::from(rtd.clone())],
        FuncPtr::Bridge(default_protocol),
    );
    Embedded::new(RecordConstructorDescriptor {
        parent,
        rtd,
        protocol,
    })
}

#[define(
    name = "make-record-constructor-descriptor",
    lib = "(rnrs records procedural (6))"
)]
pub fn make_record_constructor_descriptor(
    rtd: RecordTypeDescriptor,
    parent_rcd: Value,
    protocol: Value,
) -> Result<RecordConstructorDescriptor, Exception> {
    if rtd.is_rust_type() && rtd.embedded_constructor.is_none() {
        return Err(Exception::error(format!(
            "cannot create a record-constructor-descriptor for rust type without a constructor {}",
            rtd.name
        )));
    }

    let parent_rcd = if parent_rcd.is_true() {
        let Some(parent_rtd) = rtd.constructor_chain_parent() else {
            return Err(Exception::error("rtd is a base type or a Rust struct"));
        };
        let parent_rcd = parent_rcd.try_to::<Embedded<RecordConstructorDescriptor>>()?;
        if !Embedded::ptr_eq(&parent_rcd.rtd.0, &parent_rtd.0) {
            return Err(Exception::error("parent rtd does not match parent rcd"));
        }
        Some(parent_rcd)
    } else {
        rtd.constructor_chain_parent()
            .map(make_default_record_constructor_descriptor)
    };

    let protocol = if protocol.is_true() {
        protocol.clone().try_into()?
    } else {
        Procedure::new(
            [Value::from(rtd.clone())],
            FuncPtr::Bridge(default_protocol),
        )
    };

    Ok(RecordConstructorDescriptor {
        parent: parent_rcd,
        rtd,
        protocol,
    })
}

fn next_constructor(mut rtds: Vec<Value>, collected: Value) -> Procedure {
    if rtds.len() == 1 {
        Procedure::new(
            [rtds.pop().unwrap(), collected],
            FuncPtr::Bridge(constructor),
        )
    } else {
        Procedure::new(
            [Value::from(rtds), collected],
            FuncPtr::Bridge(chain_constructors),
        )
    }
}

#[define(name = "record-constructor", lib = "(rnrs records procedural (6))")]
pub fn record_constructor(
    rcd: Embedded<RecordConstructorDescriptor>,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    let (protocols, rtds) = rcd_to_protocols_and_rtds(&rcd);

    let protocols = protocols.into_iter().map(Value::from).collect::<Vec<_>>();
    let rtds = rtds.into_iter().map(Value::from).collect::<Vec<_>>();
    barrier.push_cont([Value::from(protocols)], chain_protocols);

    let first_constructor = next_constructor(rtds, Value::null());
    Ok(barrier.call_cont(Args::pack([Value::from(first_constructor)])))
}

fn rcd_to_protocols_and_rtds(
    rcd: &Embedded<RecordConstructorDescriptor>,
) -> (Vec<Procedure>, Vec<RecordTypeDescriptor>) {
    let (mut protocols, mut rtds) = if let Some(ref parent) = rcd.parent {
        rcd_to_protocols_and_rtds(parent)
    } else {
        (Vec::new(), Vec::new())
    };
    protocols.push(rcd.protocol.clone());
    rtds.push(rcd.rtd.clone());
    (protocols, rtds)
}

fn chain_protocols(env: [Value; 1], constructor: Value, barrier: &mut ContBarrier) -> Application {
    let [protocols] = env;
    let protocols: Vector = protocols.try_into().unwrap();

    let mut protocols = protocols.0.vec.read().clone();
    let remaining_protocols = protocols.split_off(1);
    let curr_protocol: Procedure = protocols[0].clone().try_into().unwrap();

    if !remaining_protocols.is_empty() {
        barrier.push_cont([Value::from(remaining_protocols)], chain_protocols);
    }

    Application::new(curr_protocol, Args::pack([constructor]))
}

#[define]
fn chain_constructors(
    #[env] rtds: Vector,
    #[env] collected: Value,
    #[rest_args] args: Value,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    let mut rtds = rtds.0.vec.read().clone();
    let remaining_rtds = rtds.split_off(1);
    let curr_rtd: RecordTypeDescriptor = rtds[0].clone().try_into()?;

    // Check that the correct number of arguments is passed to this constructor:
    let arity = curr_rtd.sub_constructor_arity();
    let args_len = lists::length(&args)?;
    if arity != args_len {
        return Err(Exception::wrong_num_of_args(arity, args_len));
    }

    let collected = lists::append(&collected, args)?;
    let next_proc = next_constructor(remaining_rtds, collected);

    Ok(barrier.call_cont(Args::pack([Value::from(next_proc)])))
}

#[define]
fn constructor(
    #[env] rtd: RecordTypeDescriptor,
    #[env] collected: Value,
    #[rest_args] args: Value,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    // The fields of the record are the accumulated field list chained with
    // the arguments to this function:
    let mut fields = iter(&collected).chain(iter(&args)).collect::<Vec<_>>();

    // Check that fields matches the constructor arity:
    let arity = rtd.constructor_arity();
    if arity != fields.len() {
        return Err(Exception::wrong_num_of_args(arity, fields.len()));
    }

    let (embedded_vtable_and_writer, fields) =
        if let Some(embedded_constructor) = rtd.embedded_constructor {
            let embedded_vtable = rtd.embedded_vtable.unwrap();
            let remaining_fields = fields.split_off(embedded_constructor.num_args);
            // Call the rust constructor for the embedded type
            let writer = (embedded_constructor.constructor)(&fields)?;
            (Some((embedded_vtable, writer)), remaining_fields)
        } else {
            (None, fields)
        };

    let prefix =
        Layout::from_size_align(RecordInner::fields_offset(), align_of::<RecordInner>()).unwrap();
    let (layout, fields_offset) = prefix
        .extend(Layout::array::<Value>(fields.len()).unwrap())
        .unwrap();

    let (layout, embedded_offset_and_writer) =
        if let Some((embedded_vtable, writer)) = embedded_vtable_and_writer {
            let (layout, embed_offset) = layout.extend(embedded_vtable.layout).unwrap();
            (layout, Some((embed_offset, writer)))
        } else {
            (layout, None)
        };

    let layout = layout.pad_to_align();

    let record = unsafe {
        let record = HeapObject::alloc_layout(layout).cast::<RecordInner>();

        record.write(RecordInner {
            rtd: rtd.clone(),
            fields: [],
        });

        let fields_ptr = record.byte_add(fields_offset).cast::<Value>().as_ptr();

        let field_mutability = rtd
            .inherits
            .iter()
            .flat_map(|parent| parent.fields.iter())
            .chain(rtd.fields.iter())
            .map(|field| field.is_mutable())
            .skip(rtd.embedded_vtable.map_or(0, |vt| vt.embedded_fields));

        for (i, (field, mutable)) in fields.into_iter().zip(field_mutability).enumerate() {
            let field = if mutable {
                Cell::new(field).into_value()
            } else {
                field
            };
            fields_ptr.add(i).write(field);
        }

        if let Some((embedded_offset, writer)) = embedded_offset_and_writer {
            (writer)(record.byte_add(embedded_offset).cast().as_ptr());
        }

        let gc = Gc { ptr: record };

        gc::unroot(&gc);

        Record(gc)
    };

    Ok(barrier.call_cont(Args::pack([Value::from(record)])))
}

#[define]
fn default_protocol(
    #[env] rtd: RecordTypeDescriptor,
    ctor: Value,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    let constructor = Procedure::new(
        [ctor, Value::from(rtd)],
        FuncPtr::Bridge(default_protocol_constructor),
    );

    Ok(barrier.call_cont(Args::pack([Value::from(constructor)])))
}

#[define]
fn default_protocol_constructor(
    #[env] constructor: Procedure,
    #[env] rtd: RecordTypeDescriptor,
    #[rest_args] args: Value,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    let mut args = args;
    if let Some(parent) = rtd.constructor_chain_parent() {
        let (parent_args, remaining) = split_list(args, parent.constructor_arity())?;
        args = parent_args;
        barrier.push_cont([remaining], call_constructor_continuation);
    }

    Ok(Application::new(constructor, Args::from_list(args)))
}

fn call_constructor_continuation(
    env: [Value; 1],
    constructor: Procedure,
    _barrier: &mut ContBarrier,
) -> Application {
    let [args] = env;
    Application::new(constructor, Args::from_list(args))
}

#[define]
fn record_predicate_fn(
    #[env] rtd: RecordTypeDescriptor,
    val: Value,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    Ok(barrier.call_cont(Args::pack([Value::from(is_subtype_of(&val, rtd)?)])))
}

#[define(name = "record-predicate", lib = "(rnrs records procedural (6))")]
pub fn record_predicate(rtd: Value) -> Procedure {
    // TODO: Check if RTD is a record type.
    Procedure::new([rtd.clone()], FuncPtr::Bridge(record_predicate_fn))
}

#[define]
fn record_accessor_fn(
    #[env] rtd: RecordTypeDescriptor,
    #[env] local_idx: Value,
    val: Value,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    let record: Record = val.clone().try_into()?;
    if !is_subtype_of(&val, rtd.clone())? {
        return Err(Exception::error("not a child of this record type"));
    }
    let local_idx: usize = local_idx.try_into()?;
    let abs_idx = local_idx + rtd.num_inherited_fields;
    let val = if abs_idx < record.0.num_embedded_fields() {
        // The field lives inside the embedded Rust value.
        let embedded_ptr = record.0.embedded_ptr().unwrap();
        let embedded_vtable = record.0.rtd.embedded_vtable.as_ref().unwrap();
        if rtd.embedded_vtable.unwrap().type_id == embedded_vtable.type_id {
            (embedded_vtable.get_field)(embedded_ptr, local_idx)?
        } else {
            let embedded = embedded_vtable.ancestor(embedded_ptr, &rtd).unwrap();
            embedded.get_field(local_idx)?
        }
    } else {
        let k = abs_idx - record.0.num_embedded_fields();
        record.0.fields()[k].read()
    };
    if val.is_undefined() {
        return Err(Exception::error(format!(
            "failed to get field: {}, {local_idx}",
            rtd.name
        )));
    }
    Ok(barrier.call_cont(Args::pack([val])))
}

#[define(name = "record-accessor", lib = "(rnrs records procedural (6))")]
pub fn record_accessor(rtd: RecordTypeDescriptor, idx: usize) -> Result<Procedure, Exception> {
    if idx >= rtd.fields.len() {
        return Err(Exception::error(format!(
            "{idx} is out of range 0..{}",
            rtd.fields.len()
        )));
    }
    // Store the local (within-rtd) index; `record_accessor_fn` resolves it to
    // either the embed or an inline slot.
    Ok(Procedure::new(
        [Value::from(rtd), Value::from(idx)],
        FuncPtr::Bridge(record_accessor_fn),
    ))
}

#[define(
    name = "record-accessor-absolute",
    lib = "(rnrs records procedural (6))"
)]
pub fn record_accessor_absolute(
    rtd: RecordTypeDescriptor,
    idx: usize,
) -> Result<Procedure, Exception> {
    for parent in &rtd.inherits {
        let num_fields = parent.fields.len();
        if num_fields + parent.num_inherited_fields > idx {
            return Ok(Procedure::new(
                [
                    Value::from(parent.0.clone()),
                    Value::from(idx - parent.num_inherited_fields),
                ],
                FuncPtr::Bridge(record_accessor_fn),
            ));
        }
    }

    if idx >= rtd.fields.len() + rtd.num_inherited_fields {
        return Err(Exception::error(format!(
            "{idx} is out of range 0..{}",
            rtd.num_inherited_fields + rtd.fields.len(),
        )));
    }

    let idx = idx - rtd.num_inherited_fields;
    Ok(Procedure::new(
        [Value::from(rtd), Value::from(idx)],
        FuncPtr::Bridge(record_accessor_fn),
    ))
}

#[define]
fn record_mutator_fn(
    #[env] rtd: RecordTypeDescriptor,
    #[env] local_idx: Value,
    rec: Value,
    new_val: Value,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    let record: Record = rec.clone().try_into()?;
    if !is_subtype_of(&rec, rtd.clone())? {
        return Err(Exception::error("not a child of this record type"));
    }
    let local_idx: usize = local_idx.try_into()?;
    let abs_idx = local_idx + rtd.num_inherited_fields;
    if abs_idx < record.0.num_embedded_fields() {
        // The field lives inside the embedded Rust value.
        let embedded_ptr = record.0.embedded_ptr().unwrap();
        let embedded_vtable = record.0.rtd.embedded_vtable.as_ref().unwrap();
        if rtd.embedded_vtable.unwrap().type_id == embedded_vtable.type_id {
            (embedded_vtable.set_field)(embedded_ptr, local_idx, new_val.clone())?;
        } else {
            let embedded = embedded_vtable.ancestor(embedded_ptr, &rtd).unwrap();
            embedded.set_field(local_idx, new_val.clone())?;
        }
    } else {
        let slot = abs_idx - record.0.num_embedded_fields();
        record.0.fields()[slot]
            .try_to::<Cell>()?
            .set(new_val.clone());
    }
    Ok(barrier.call_cont(Args::pack([])))
}

#[define(name = "record-mutator", lib = "(rnrs records procedural (6))")]
pub fn record_mutator(rtd: RecordTypeDescriptor, idx: usize) -> Result<Procedure, Exception> {
    if idx >= rtd.fields.len() {
        return Err(Exception::error(format!(
            "{idx} is out of range {}",
            rtd.fields.len()
        )));
    }
    if matches!(rtd.fields[idx], Field::Immutable(_)) {
        return Err(Exception::error(format!("{idx} is immutable")));
    }
    Ok(Procedure::new(
        [Value::from(rtd), Value::from(idx)],
        FuncPtr::Bridge(record_mutator_fn),
    ))
}

#[define(
    name = "record-mutator-absolute",
    lib = "(rnrs records procedural (6))"
)]
pub fn record_mutator_absolute(
    rtd: RecordTypeDescriptor,
    idx: usize,
) -> Result<Procedure, Exception> {
    for parent in &rtd.inherits {
        let num_fields = parent.fields.len();
        if num_fields + parent.num_inherited_fields > idx {
            if matches!(
                parent.fields[idx - parent.num_inherited_fields],
                Field::Immutable(_)
            ) {
                return Err(Exception::error(format!("{idx} is immutable")));
            }
            return Ok(Procedure::new(
                [
                    Value::from(parent.0.clone()),
                    Value::from(idx - parent.num_inherited_fields),
                ],
                FuncPtr::Bridge(record_mutator_fn),
            ));
        }
    }

    if idx >= rtd.num_inherited_fields + rtd.fields.len() {
        return Err(Exception::error(format!(
            "{idx} is out of range {}",
            rtd.num_inherited_fields + rtd.fields.len()
        )));
    }
    if matches!(
        rtd.fields[idx - rtd.num_inherited_fields],
        Field::Immutable(_)
    ) {
        return Err(Exception::error(format!("{idx} is immutable")));
    }
    let idx = idx - rtd.num_inherited_fields;
    Ok(Procedure::new(
        [Value::from(rtd), Value::from(idx)],
        FuncPtr::Bridge(record_mutator_fn),
    ))
}

#[define(
    name = "record-field-absolute-index",
    lib = "(rnrs records procedural (6))"
)]
pub fn record_field_absolute_index(
    rtd: RecordTypeDescriptor,
    name: Symbol,
) -> Result<usize, Exception> {
    rtd.inherits
        .iter()
        .map(|parent| parent.0.as_ref())
        .chain([rtd.0.as_ref()])
        .rev()
        .find_map(|rtd| {
            rtd.fields
                .iter()
                .enumerate()
                .find_map(|(i, field)| (field.name() == name).then(|| i + rtd.num_inherited_fields))
        })
        .ok_or_else(|| Exception::error(format!("no such field {name}")))
}

// Inspection library:

#[define(name = "record?", lib = "(rnrs records inspection (6))")]
pub fn record_pred(obj: Value) -> bool {
    obj.cast::<Record>().is_some_and(|rec| !rec.rtd().opaque)
}

#[define(name = "record-rtd", lib = "(rnrs records inspection (6))")]
pub fn record_rtd(record: Value) -> Result<RecordTypeDescriptor, Exception> {
    match &*record.unpacked_ref() {
        UnpackedValue::Record(rec) if !rec.rtd().opaque => Ok(rec.rtd().clone()),
        _ => Err(Exception::error(
            "expected a non-opaque record type".to_string(),
        )),
    }
}

#[define(name = "record-type-name", lib = "(rnrs records inspection (6))")]
pub fn record_type_name(rtd: RecordTypeDescriptor) -> Symbol {
    rtd.name
}

#[define(name = "record-type-parent", lib = "(rnrs records inspection (6))")]
pub fn record_type_parent(rtd: RecordTypeDescriptor) -> Value {
    if let Some(parent) = rtd.inherits.last() {
        Value::from(parent.0.clone())
    } else {
        Value::from(false)
    }
}

#[define(name = "record-type-uid", lib = "(rnrs records inspection (6))")]
pub fn record_type_uid(rtd: RecordTypeDescriptor) -> Value {
    if let Some(uid) = rtd.uid {
        Value::from(uid)
    } else {
        Value::from(false)
    }
}

#[define(
    name = "record-type-generative?",
    lib = "(rnrs records inspection (6))"
)]
pub fn record_type_generative_pred(rtd: RecordTypeDescriptor) -> bool {
    rtd.uid.is_none()
}

#[define(name = "record-type-sealed?", lib = "(rnrs records inspection (6))")]
pub fn record_type_sealed_pred(rtd: RecordTypeDescriptor) -> bool {
    rtd.sealed
}

#[define(name = "record-type-opaque?", lib = "(rnrs records inspection (6))")]
pub fn record_type_opaque_pred(rtd: RecordTypeDescriptor) -> bool {
    rtd.opaque
}

#[define(
    name = "record-type-field-names",
    lib = "(rnrs records inspection (6))"
)]
pub fn record_type_field_names(rtd: RecordTypeDescriptor) -> Value {
    let fields = rtd
        .fields
        .iter()
        .map(|field| Value::from(field.name()))
        .collect::<Vec<_>>();
    Value::from(fields)
}

#[define(
    name = "record-type-all-field-names",
    lib = "(rnrs records inspection (6))"
)]
pub fn record_type_all_field_names(rtd: RecordTypeDescriptor) -> Value {
    let fields = rtd
        .inherits
        .iter()
        .flat_map(|rtd| rtd.fields.iter())
        .chain(rtd.fields.iter())
        .map(|field| Value::from(field.name()))
        .collect::<Vec<_>>();
    Value::from(fields)
}

#[define(name = "record-field-mutable?", lib = "(rnrs records inspection (6))")]
pub fn record_field_mutable_pred(rtd: RecordTypeDescriptor, k: usize) -> Result<bool, Exception> {
    if k >= rtd.fields.len() {
        return Err(Exception::invalid_index(k, rtd.fields.len()));
    }

    Ok(matches!(rtd.fields[k], Field::Mutable(_)))
}

pub trait GetField {
    fn get(&self) -> Value;
}

impl<T> GetField for T
where
    T: Clone,
    Value: From<T>,
{
    fn get(&self) -> Value {
        Value::from(self.clone())
    }
}

impl GetField for Cell {
    fn get(&self) -> Value {
        self.get()
    }
}

/// Trait for implementing mutable fields via [the Embeddable derive macro](macro@Embeddable).
pub trait SetField: GetField {
    fn set(&self, new_value: Value);
}

impl SetField for Cell {
    fn set(&self, new_value: Value) {
        self.set(new_value);
    }
}
