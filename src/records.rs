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
//!   #[trace(skip)]
//!   health: Mutex<f64>,
//! }
//! ```
//!
//! A lock is not [`Trace`], so the collector must skip it. That is correct for a
//! lock around a number, but not around a [`Value`]: a field with a value that
//! changes is a [`ValueSlot`].
//!
//! We can now fill in the `rtd` for the type. Note that the `ty` field tells the
//! macro which Rust type is being embedded:
//!
//! ```rust
//! # use std::sync::{Arc, Mutex};
//! # use scheme_rs::{gc::{GcScope, Trace}, records::{rtd, Embeddable, RecordTypeDescriptor},
//! # exceptions::Exception };
//! # #[derive(Debug, Trace)]
//! # struct Enemy {
//! #   pos_x: f64,
//! #   pos_y: f64,
//! #   #[trace(skip)]
//! #   health: Mutex<f64>,
//! # }
//! unsafe impl Embeddable for Enemy {
//!     type Scoped<'gc> = Self;
//!
//!     fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
//!         rtd!(
//!             scope,
//!             ty: Enemy,
//!             name: "enemy",
//!             fields: [ "pos-x", "pos-y", mutable("health") ],
//!             constructor: |_scope, pos_x, pos_y, health| {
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
//! The first argument of the constructor is the scope. It's important to note that
//! you need to provide one more for every field specified in `fields` and every
//! parent field; however, this does not preclude you from omitting fields that are
//! present in your data type from the `fields` list.
//!
//! [`Scoped`](Embeddable::Scoped) is `Self` for a type that holds no values.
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
//! # use scheme_rs::{gc::{GcScope, Trace}, value::Value, records::{rtd, Embeddable, RecordTypeDescriptor}, exceptions::Exception};
//! # #[derive(Debug, Trace)]
//! # struct Enemy {
//! #   pos_x: f64,
//! #   pos_y: f64,
//! #   #[trace(skip)]
//! #   health: Mutex<f64>,
//! # }
//! unsafe impl Embeddable for Enemy {
//! #    type Scoped<'gc> = Self;
//! #    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
//! #        rtd!(scope, ty: Enemy, name: "enemy", sealed: true)
//! #    }
//!     fn get_field<'gc>(
//!         this: &Self,
//!         scope: &GcScope<'gc>,
//!         k: usize,
//!     ) -> Result<Value<'gc>, Exception> {
//!         match k {
//!             0 => Ok(Value::new(scope, this.pos_x)),
//!             1 => Ok(Value::new(scope, this.pos_y)),
//!             2 => Ok(Value::new(scope, *this.health.lock().unwrap())),
//!             _ => Err(Exception::invalid_record_index(k)),
//!         }
//!     }
//!
//!     fn set_field<'gc>(
//!         this: &Self,
//!         _scope: &GcScope<'gc>,
//!         k: usize,
//!         new_health: Value<'gc>,
//!     ) -> Result<(), Exception> {
//!         if k != 2 { return Err(Exception::invalid_record_index(k)); }
//!         let new_health = f64::try_from(new_health)?;
//!         *this.health.lock().unwrap() = new_health;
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
//! # use scheme_rs::{gc::{GcScope, Trace}, value::Value, records::{rtd, Embeddable, EmbeddedRef, RecordTypeDescriptor}, exceptions::Exception};
//! # #[derive(Debug, Trace)]
//! # struct Enemy {
//! #   pos_x: f64,
//! #   pos_y: f64,
//! #   health: f64,
//! # }
//! # unsafe impl Embeddable for Enemy {
//! #    type Scoped<'gc> = Self;
//! #    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
//! #        rtd!(scope, ty: Enemy, name: "enemy", sealed: true)
//! #    }
//! # }
//! #[derive(Debug, Trace)]
//! struct SpecialEnemy {
//!     parent: Enemy,
//!     special: u64,
//! }
//!
//! unsafe impl Embeddable for SpecialEnemy {
//!     type Scoped<'gc> = Self;
//!
//!     fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
//!         rtd!(
//!             scope,
//!             ty: SpecialEnemy,
//!             name: "enemy",
//!             parent: Enemy,
//!             fields: ["special"],
//!             // The constructor must take all of the arguments
//!             // required by all of the parent objects, in order.
//!             constructor: |_scope, pos_x, pos_y, health, special| {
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
//!     fn get_field<'gc>(
//!         this: &Self,
//!         scope: &GcScope<'gc>,
//!         _k: usize,
//!     ) -> Result<Value<'gc>, Exception> {
//!         Ok(Value::new(scope, this.special))
//!     }
//!
//!     fn parent<'gc, 'a>(this: &'a Self) -> Option<EmbeddedRef<'gc, 'a>> {
//!         Some(EmbeddedRef::new::<Enemy>(&this.parent))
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
//! # use scheme_rs::{gc::{GcScope, Trace}, records::{rtd, Embeddable, RecordTypeDescriptor},
//! # exceptions::Exception };
//! # #[derive(Debug, Trace)]
//! # struct Enemy {}
//! unsafe impl Embeddable for Enemy {
//!     type Scoped<'gc> = Self;
//!
//!     fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
//!         rtd!(
//!             scope,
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
    iter::{once, successors},
    marker::PhantomData,
    mem,
    ops::Deref,
    ptr::{self, NonNull},
    slice,
    sync::OnceLock,
};

use by_address::ByAddress;
use indexmap::IndexSet;
use parking_lot::Mutex;
use scheme_rs_gc::{Brand, RootedStatic, VTable};

use crate::{
    exceptions::Exception,
    fmt::Formatter,
    gc::{
        Gc, GcScope, HeapObject, StaticRoot, Trace, ValueSlot, alloc_init, assert_heap, branded,
        register_roots, with_rooted,
    },
    lists::{self, iter, split_list},
    proc::{Application, Args, Execution, FuncPtr, Procedure},
    registry::define,
    symbols::Symbol,
    value::{Cell, IntoValue, UnpackedValue, Value},
    vectors::Vector,
};

pub use scheme_rs_macros::{Embeddable, rtd};

/// Type declaration for a record.
///
/// The fields that set the layout of a record are private: a constructor that
/// does not match them leaves part of the record without a value.
///
/// ```compile_fail,E0616
/// use scheme_rs::{exceptions::Message, records::Embeddable, runtime::Runtime};
///
/// Runtime::handle().mutator().enter(|scope| _ = Message::rtd(scope).embedded_vtable);
/// ```
#[derive(Trace, Clone)]
pub struct RecordTypeDescriptorInner<'gc> {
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
    pub(crate) embedded_vtable: Option<EmbeddableVTable>,
    /// The Rust constructor of the embedded type, if it exists. Child RTDs
    /// inherit the `embedded_constructor` of their
    pub(crate) embedded_constructor: Option<RustParentConstructor>,
    /// Parent is most recently inserted record type, if one exists.
    pub(crate) inherits:
        indexmap::IndexSet<ByAddress<Embedded<'gc, RecordTypeDescriptorInner<'static>>>>,
    /// The number of fields inherited by this record.
    pub(crate) num_inherited_fields: usize,
    /// The fields of the record, not including any of the ones inherited from
    /// parents.
    pub(crate) fields: Vec<Field>,
}

unsafe impl Embeddable for RecordTypeDescriptorInner<'static> {
    type Scoped<'gc> = RecordTypeDescriptorInner<'gc>;

    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
        static RTD: StaticEmbedded<RecordTypeDescriptorInner<'static>> =
            StaticEmbedded::new(|scope| {
                let (layout, embed_offset) = Layout::from_size_align(
                    RecordInner::fields_offset(),
                    align_of::<RecordInner>(),
                )
                .unwrap()
                .extend(Layout::new::<RecordTypeDescriptorInner>())
                .unwrap();
                let layout = layout.pad_to_align();

                let record_ptr = unsafe {
                    alloc_init(
                        scope,
                        layout,
                        record_vtable(RecordTypeDescriptorInner::needs_finalize()),
                        |raw| {
                            let record = raw.cast::<RecordInner>();
                            let embedded_ptr = record.byte_add(embed_offset).cast();
                            record.write(RecordInner {
                                rtd: RecordTypeDescriptor(Embedded::from_raw_parts(
                                    embedded_ptr,
                                    Record(Gc::from_ptr(record, PhantomData)),
                                )),
                                fields: [],
                            });
                            embedded_ptr.write(RecordTypeDescriptorInner {
                                name: Symbol::intern("rtd"),
                                sealed: true,
                                opaque: true,
                                uid: None,
                                embedded_vtable: Some(EmbeddableVTable::new::<
                                    RecordTypeDescriptorInner,
                                >(0)),
                                embedded_constructor: None,
                                inherits: IndexSet::default(),
                                num_inherited_fields: 0,
                                fields: Vec::new(),
                            });
                        },
                    )
                    .cast::<RecordInner>()
                };

                let embedded_ptr = unsafe { record_ptr.byte_add(embed_offset).cast() };
                let gc = Gc::from_ptr(record_ptr, PhantomData);

                Embedded {
                    embedded_ptr,
                    record: Record(gc),
                }
            });

        RecordTypeDescriptor(RTD.get(scope))
    }

    fn fmt<'gc>(
        this: &Self::Scoped<'gc>,
        _record: &Record<'gc>,
        f: &mut Formatter<'gc, '_>,
    ) -> fmt::Result {
        write!(f, "{this:?}")
    }
}

impl<'gc> ScopedEmbeddable<'gc> for RecordTypeDescriptorInner<'gc> {
    type Key = RecordTypeDescriptorInner<'static>;
}

impl<'gc> RecordTypeDescriptorInner<'gc> {
    /// For the `rtd` macro.
    ///
    /// ```
    /// use scheme_rs::{
    ///     exceptions::SimpleCondition,
    ///     gc::{GcScope, Trace},
    ///     records::{Embeddable, RecordTypeDescriptor, rtd},
    ///     runtime::Runtime,
    /// };
    ///
    /// #[derive(Debug, Trace)]
    /// struct Child;
    ///
    /// unsafe impl Embeddable for Child {
    ///     type Scoped<'gc> = Self;
    ///
    ///     fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
    ///         rtd!(scope, ty: Child, name: "child", parent: SimpleCondition, sealed: true)
    ///     }
    /// }
    ///
    /// Runtime::handle().mutator().enter(|scope| _ = Child::rtd(scope));
    /// ```
    ///
    /// # Safety
    ///
    /// `constructor` writes an `E`.
    #[doc(hidden)]
    #[allow(clippy::too_many_arguments)]
    pub unsafe fn of_rust_type<E: Embeddable>(
        scope: &GcScope<'gc>,
        name: Symbol,
        parent: Option<RecordTypeDescriptor<'gc>>,
        sealed: bool,
        opaque: bool,
        uid: Option<Symbol>,
        fields: Vec<Field>,
        constructor: Option<RustParentConstructor>,
    ) -> Embedded<'gc, RecordTypeDescriptorInner<'static>> {
        let (mut inherits, num_inherited_fields, parent_embedded_fields) =
            parent.as_ref().map_or_else(Default::default, |parent| {
                (
                    parent.inherits.clone(),
                    parent.num_fields(),
                    parent.embedded_vtable.map_or(0, |vt| vt.embedded_fields),
                )
            });
        inherits.extend(parent.map(|parent| ByAddress(parent.0)));
        Embedded::new(
            scope,
            RecordTypeDescriptorInner {
                name,
                sealed,
                opaque,
                uid,
                embedded_vtable: Some(EmbeddableVTable::new::<E>(
                    parent_embedded_fields + fields.len(),
                )),
                embedded_constructor: constructor,
                inherits,
                num_inherited_fields,
                fields,
            },
        )
    }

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

impl<'gc> fmt::Debug for RecordTypeDescriptorInner<'gc> {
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
pub struct RecordTypeDescriptor<'gc>(pub Embedded<'gc, RecordTypeDescriptorInner<'static>>);

impl<'gc> RecordTypeDescriptor<'gc> {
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

    pub fn is_rust_root(&self, scope: &GcScope<'gc>) -> bool {
        self.embedded_vtable
            .is_some_and(|vt| Embedded::ptr_eq(&self.0, &(vt.rtd)(scope).0))
    }

    pub fn constructor_chain_parent(
        &self,
        scope: &GcScope<'gc>,
    ) -> Option<RecordTypeDescriptor<'gc>> {
        if self.is_rust_root(scope) {
            None
        } else {
            self.inherits
                .last()
                .map(|p| RecordTypeDescriptor(p.0.clone()))
        }
    }

    fn sub_constructor_arity(&self, scope: &GcScope<'gc>) -> usize {
        if let Some(rust_constructor) = &self.embedded_constructor
            && self.is_rust_root(scope)
        {
            rust_constructor.num_args
        } else {
            self.fields.len()
        }
    }

    fn constructor_arity(&self, scope: &GcScope<'gc>) -> usize {
        self.sub_constructor_arity(scope)
            + self
                .constructor_chain_parent(scope)
                .map_or(0, |p| p.constructor_arity(scope))
    }
}

impl<'gc> Deref for RecordTypeDescriptor<'gc> {
    type Target = RecordTypeDescriptorInner<'gc>;

    fn deref(&self) -> &Self::Target {
        self.0.as_ref()
    }
}

impl<'gc> TryFrom<Value<'gc>> for RecordTypeDescriptor<'gc> {
    type Error = Exception;

    fn try_from(value: Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self(value.try_into()?))
    }
}

impl<'gc> TryFrom<&'_ Value<'gc>> for RecordTypeDescriptor<'gc> {
    type Error = Exception;

    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self(value.try_into()?))
    }
}

impl<'gc> From<&'_ Value<'gc>> for Option<RecordTypeDescriptor<'gc>> {
    fn from(value: &'_ Value<'gc>) -> Self {
        Some(RecordTypeDescriptor(value.cast()?))
    }
}

impl<'gc> From<RecordTypeDescriptor<'gc>> for Value<'gc> {
    fn from(value: RecordTypeDescriptor<'gc>) -> Self {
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
        let (mutability, field_name) = (*field).try_into()?;
        let mutability: Symbol = mutability.try_into()?;
        let (field_name, _) = field_name.try_into()?;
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
        let fields: Vector = (*fields).try_into()?;
        fields
            .0
            .vec
            .iter()
            .map(|hv: &ValueSlot| Self::parse(&hv.get()))
            .collect()
    }

    pub fn name(&self) -> Symbol {
        match self {
            Self::Immutable(sym) | Self::Mutable(sym) => *sym,
        }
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
pub struct Record<'gc>(pub(crate) Gc<'gc, RecordInner<'gc>>);

impl<'gc> Record<'gc> {
    pub fn rtd(&self) -> RecordTypeDescriptor<'gc> {
        self.0.rtd.clone()
    }

    /// Embed a rust value into a record.
    pub fn embed<E: Embeddable>(scope: &GcScope<'gc>, e: E::Scoped<'gc>) -> Self {
        let rtd = E::rtd(scope);
        let (layout, embed_offset) =
            Layout::from_size_align(RecordInner::fields_offset(), mem::align_of::<RecordInner>())
                .unwrap()
                .extend(Layout::new::<E>())
                .unwrap();
        let layout = layout.pad_to_align();

        let ptr = unsafe {
            alloc_init(
                scope,
                layout,
                record_vtable(E::Scoped::needs_finalize()),
                |raw| {
                    let record = raw.cast::<RecordInner>();
                    record.write(RecordInner { rtd, fields: [] });
                    record.byte_add(embed_offset).cast().write(e);
                },
            )
            .cast::<RecordInner>()
        };

        Self(Gc::from_ptr(ptr, PhantomData))
    }

    pub fn cast<E: Embeddable>(&self) -> Option<Embedded<'gc, E>> {
        let embedded = self.0.embedded()?.ancestor(TypeId::of::<E>())?;
        Some(Embedded::from_raw_parts(embedded.ptr.cast(), self.clone()))
    }

    fn rtds(
        &self,
    ) -> impl DoubleEndedIterator<Item = &Embedded<'gc, RecordTypeDescriptorInner<'static>>> {
        self.0
            .rtd
            .inherits
            .iter()
            .map(|parent| &parent.0)
            .chain([&self.0.rtd.0])
    }

    fn fields(
        &self,
    ) -> impl DoubleEndedIterator<
        Item = (
            &Embedded<'gc, RecordTypeDescriptorInner<'static>>,
            usize,
            &Field,
        ),
    > {
        self.rtds().flat_map(|rtd| {
            rtd.fields
                .iter()
                .enumerate()
                .map(move |(local_idx, field)| (rtd, local_idx, field))
        })
    }

    pub fn iter_all_fields(
        &self,
        scope: &GcScope<'gc>,
    ) -> impl Iterator<Item = (Symbol, Value<'gc>)> {
        let embedded = if let Some(embedded) = self.0.embedded() {
            let first_rtd = (embedded.vtable.rtd)(scope);
            let ancestors = first_rtd.inherits.iter().rev().map(|rtd| &rtd.0);
            once(&first_rtd.0)
                .chain(ancestors)
                .zip(successors(Some(embedded), EmbeddedRef::parent))
                .flat_map(|(rtd, embedded)| {
                    rtd.fields.iter().enumerate().rev().map(move |(k, field)| {
                        (field.name(), embedded.get_field(scope, k).unwrap())
                    })
                })
                .collect::<Vec<_>>()
        } else {
            Vec::new()
        };

        embedded.into_iter().rev().chain(self.iter_scheme_fields())
    }

    pub fn iter_scheme_fields(&self) -> impl Iterator<Item = (Symbol, Value<'gc>)> {
        self.fields()
            .skip(self.0.num_embedded_fields())
            .map(|(_, _, field)| field.name())
            .zip(self.0.fields().iter().map(ValueSlot::get))
    }

    pub fn fmt(&self, fmt: &mut Formatter<'gc, '_>) -> fmt::Result {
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
    pub fn eq(&self, rhs: &Record<'gc>) -> bool {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.eq)(self.0.embedded_ptr().unwrap(), rhs)
        } else {
            Gc::ptr_eq(&self.0, &rhs.0)
        }
    }

    pub fn eqv(&self, rhs: &Record<'gc>) -> bool {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.eqv)(self.0.embedded_ptr().unwrap(), rhs)
        } else {
            Gc::ptr_eq(&self.0, &rhs.0)
        }
    }

    pub fn equal(&self, rhs: &Record<'gc>) -> bool {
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

    pub fn equal_hash<H: Hasher>(&self, recursive: &mut IndexSet<Value<'gc>>, hasher: &mut H) {
        self.equal_hash_inner(recursive, &mut crate::DynHasher(hasher));
    }

    pub(crate) fn equal_hash_inner(
        &self,
        recursive: &mut IndexSet<Value<'gc>>,
        hasher: &mut crate::DynHasher<'_>,
    ) {
        if let Some(vtable) = self.0.rtd.embedded_vtable {
            (vtable.equal_hash)(self.0.embedded_ptr().unwrap(), recursive, hasher.0)
        } else {
            Gc::as_ptr(&self.0).hash(hasher)
        }
    }
}

impl<'gc> fmt::Display for Record<'gc> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Value::from(self.clone()).fmt(f)
    }
}

impl<'gc> fmt::Debug for Record<'gc> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Value::from(self.clone()).fmt(f)
    }
}

#[repr(C, align(16))]
pub(crate) struct RecordInner<'gc> {
    rtd: RecordTypeDescriptor<'gc>,
    /// Pointer to the first field. If the record contains an embedded value it
    /// will be stored after the last field.
    fields: [ValueSlot<'gc>; 0],
}

impl<'gc> RecordInner<'gc> {
    pub(crate) fn num_embedded_fields(&self) -> usize {
        self.rtd
            .embedded_vtable
            .as_ref()
            .map_or(0, |vtable| vtable.embedded_fields)
    }

    pub(crate) fn num_unembedded_fields(&self) -> usize {
        self.rtd.num_fields() - self.num_embedded_fields()
    }

    pub(crate) fn fields(&self) -> &[ValueSlot<'gc>] {
        unsafe { slice::from_raw_parts(self.fields_ptr(), self.num_unembedded_fields()) }
    }

    pub(crate) const fn fields_offset() -> usize {
        std::mem::offset_of!(RecordInner, fields)
    }

    pub(crate) fn fields_ptr(&self) -> *const ValueSlot<'gc> {
        &self.fields as *const ValueSlot
    }

    pub(crate) fn fields_ptr_mut(&mut self) -> *mut ValueSlot<'gc> {
        &mut self.fields as *mut ValueSlot
    }

    pub(crate) fn embedded_ptr(&self) -> Option<*const ()> {
        let vtable = self.rtd.embedded_vtable?;
        unsafe {
            // Pad in bytes: `align_offset` counts in elements of the pointer's type.
            let fields_end = self
                .fields_ptr()
                .add(self.rtd.num_fields() - vtable.embedded_fields)
                .cast::<u8>();
            Some(fields_end.add(fields_end.align_offset(vtable.layout.align())) as *const ())
        }
    }

    pub(crate) fn embedded_ptr_mut(&mut self) -> Option<*mut ()> {
        let vtable = self.rtd.embedded_vtable?;
        unsafe {
            let fields_end = self
                .fields_ptr_mut()
                .add(self.rtd.num_fields() - vtable.embedded_fields)
                .cast::<u8>();
            Some(fields_end.add(fields_end.align_offset(vtable.layout.align())) as *mut ())
        }
    }

    fn embedded(&self) -> Option<EmbeddedRef<'gc, '_>> {
        Some(EmbeddedRef {
            ptr: NonNull::new(self.embedded_ptr()?.cast_mut())?,
            brand: PhantomData,
            vtable: self.rtd.embedded_vtable.as_ref()?,
        })
    }

    pub(crate) fn is_embedded<E: Embeddable>(&self) -> bool {
        self.embedded()
            .is_some_and(|embedded| embedded.ancestor(TypeId::of::<E>()).is_some())
    }
}

unsafe impl<'gc> Trace for RecordInner<'gc> {
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            self.rtd.visit_children(visitor);
        }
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

/// Unroots a new record. Its Rust type does not tell what it embeds, so
/// `needs_finalize` is the answer of the embedded type, or `false` without one. The
/// finalizer also drops the record type, which only the cycle collector counts, and
/// that one ignores the flag.
///
/// # Safety
///
/// As for [`Gc::unroot`].
fn record_vtable(needs_finalize: bool) -> &'static VTable {
    const PLAIN: &VTable = &VTable {
        needs_finalize: || false,
        ..*Gc::<RecordInner>::VTABLE
    };
    if needs_finalize {
        Gc::<RecordInner>::VTABLE
    } else {
        PLAIN
    }
}

/// A Rust type that can be embedded safely in a Scheme record.
///
/// Immutable [`Value`] fields can be stored directly and traced via [`Trace`].
/// Any [`Value`] that can mutate after publication must be stored in a
/// [`ValueSlot`] (written with [`set`](ValueSlot::set) or
/// [`replace`](ValueSlot::replace)) or a [`Cell`];
/// [`Trace`] enforces this by rejecting unbarriered interior mutability.
///
/// # Safety
///
/// The [rtd] function cannot return a RecordTypeDescriptor created for a
/// different type than the type implementing that function. Doing so is
/// undefined behavior.
///
/// scheme-rs uses the layout of the type to compactly allocate types within
/// scheme records. Those layouts are stored in the RTD.
///
/// `Scoped<'gc>` is `Self`, or `Self` with `'gc` in place of `'static`:
/// scheme-rs casts between the two and uses the layout of `Self` for both. The
/// [rtd] macro checks this.
pub unsafe trait Embeddable: Sized + Any + Send + Sync {
    /// The type as a scope sees it. `Self` for a type that holds no values. A
    /// type that holds values has their lifetime `'gc`, and implements
    /// `Embeddable` for its `'static` form, which only names the type.
    type Scoped<'gc>: Trace + Send + Sync;

    /// The Record Type Descriptor of the value. Can be constructed at runtime,
    /// but cannot change.
    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc>;

    /// The parent value that this one contains, if it has one.
    fn parent<'gc, 'a>(_this: &'a Self::Scoped<'gc>) -> Option<EmbeddedRef<'gc, 'a>> {
        None
    }

    /// Fetch the kth field of the record.
    fn get_field<'gc>(
        _this: &Self::Scoped<'gc>,
        _scope: &GcScope<'gc>,
        k: usize,
    ) -> Result<Value<'gc>, Exception> {
        Err(Exception::error(format!("invalid record field: {k}")))
    }

    /// Set the kth field of the record.
    fn set_field<'gc>(
        _this: &Self::Scoped<'gc>,
        _scope: &GcScope<'gc>,
        k: usize,
        _val: Value<'gc>,
    ) -> Result<(), Exception> {
        Err(Exception::error(format!("invalid record field: {k}")))
    }

    fn fmt<'gc>(
        _this: &Self::Scoped<'gc>,
        record: &Record<'gc>,
        f: &mut Formatter<'gc, '_>,
    ) -> fmt::Result {
        let scope = f.scope();
        let mut fmt_record = f.fmt_record(record.rtd().name);

        for (name, field) in record.iter_all_fields(&scope) {
            fmt_record.entry(name, &field)?;
        }

        fmt_record.finish()
    }

    fn eq<'gc>(this: &Self::Scoped<'gc>, rhs: &Record<'gc>) -> bool {
        let Some(rhs) = rhs.cast::<Self>() else {
            return false;
        };
        ptr::eq(
            ptr::from_ref(this).cast::<()>(),
            rhs.embedded_ptr.as_ptr().cast::<()>(),
        )
    }

    fn eqv<'gc>(this: &Self::Scoped<'gc>, rhs: &Record<'gc>) -> bool {
        Self::eq(this, rhs)
    }

    fn equal<'gc>(this: &Self::Scoped<'gc>, rhs: &Record<'gc>) -> bool {
        Self::eqv(this, rhs)
    }

    fn eq_hash(this: &Self::Scoped<'_>, hasher: &mut dyn Hasher) {
        hasher.write_usize(ptr::from_ref(this) as usize)
    }

    fn eqv_hash(this: &Self::Scoped<'_>, hasher: &mut dyn Hasher) {
        Self::eq_hash(this, hasher)
    }

    fn equal_hash<'gc>(
        this: &Self::Scoped<'gc>,
        _recursive: &mut IndexSet<Value<'gc>>,
        hasher: &mut dyn Hasher,
    ) {
        Self::eqv_hash(this, hasher)
    }
}

/// The form that an [`Embeddable`] type has in the scope `'gc`, with the type
/// that implements `Embeddable` for it. `Node<'gc>` has the key
/// `Node<'static>`, and a type without values is its own key.
///
/// The [rtd] macro and the derive of `Embeddable` implement it.
pub trait ScopedEmbeddable<'gc>: Sized {
    type Key: Embeddable<Scoped<'gc> = Self>;
}

// TODO: add trace(skip_all) attribute
#[derive(Copy, Clone)]
pub(crate) struct EmbeddableVTable {
    pub(crate) type_id: TypeId,
    pub(crate) layout: Layout,
    pub(crate) embedded_fields: usize,
    pub(crate) needs_finalize: fn() -> bool,
    pub(crate) visit_children: unsafe fn(*const (), &mut dyn FnMut(HeapObject)),
    pub(crate) finalize: unsafe fn(*mut ()),
    pub(crate) rtd: for<'gc> fn(&GcScope<'gc>) -> RecordTypeDescriptor<'gc>,
    pub(crate) parent: for<'gc, 'a> fn(&EmbeddedRef<'gc, 'a>) -> Option<EmbeddedRef<'gc, 'a>>,
    pub(crate) get_field:
        for<'gc> fn(&EmbeddedRef<'gc, '_>, &GcScope<'gc>, usize) -> Result<Value<'gc>, Exception>,
    pub(crate) set_field: for<'gc> fn(
        &EmbeddedRef<'gc, '_>,
        &GcScope<'gc>,
        usize,
        Value<'gc>,
    ) -> Result<(), Exception>,
    pub(crate) fmt: for<'gc> fn(*const (), &Record<'gc>, &mut Formatter<'gc, '_>) -> fmt::Result,
    pub(crate) eq: for<'a> fn(*const (), &'a Record) -> bool,
    pub(crate) eqv: for<'a> fn(*const (), &'a Record) -> bool,
    pub(crate) equal: for<'a> fn(*const (), &'a Record) -> bool,
    pub(crate) eq_hash: for<'a> fn(*const (), &'a mut dyn Hasher),
    pub(crate) eqv_hash: for<'a> fn(*const (), &'a mut dyn Hasher),
    pub(crate) equal_hash: for<'a> fn(*const (), &'a mut IndexSet<Value>, &'a mut dyn Hasher),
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
            needs_finalize: <E::Scoped<'static> as Trace>::needs_finalize,
            visit_children: |this, visitor| unsafe {
                Trace::visit_children(scoped::<E>(this), visitor);
            },
            finalize: |this| unsafe {
                this.cast::<E::Scoped<'static>>()
                    .as_mut()
                    .unwrap()
                    .finalize();
            },
            rtd: E::rtd,
            parent: |this| E::parent(unsafe { this.scoped::<E>() }),
            get_field: |this, scope, k| E::get_field(unsafe { this.scoped::<E>() }, scope, k),
            set_field: |this, scope, k, val| {
                E::set_field(unsafe { this.scoped::<E>() }, scope, k, val)
            },
            fmt: |this, rec, fmt| E::fmt(unsafe { scoped::<E>(this) }, rec, fmt),
            eq: |lhs, rhs| E::eq(unsafe { scoped::<E>(lhs) }, rhs),
            eqv: |lhs, rhs| E::eqv(unsafe { scoped::<E>(lhs) }, rhs),
            equal: |lhs, rhs| E::equal(unsafe { scoped::<E>(lhs) }, rhs),
            eq_hash: |this, hasher| E::eq_hash(unsafe { scoped::<E>(this) }, hasher),
            eqv_hash: |this, hasher| E::eqv_hash(unsafe { scoped::<E>(this) }, hasher),
            equal_hash: |this, rec, hasher| {
                E::equal_hash(unsafe { scoped::<E>(this) }, rec, hasher)
            },
        }
    }
}

/// # Safety
///
/// `this` points to an `E` in a record of the scope `'gc`, which is live for
/// `'a`.
unsafe fn scoped<'gc, 'a, E: Embeddable>(this: *const ()) -> &'a E::Scoped<'gc> {
    unsafe { this.cast::<E::Scoped<'gc>>().as_ref().unwrap() }
}

/// A reference to an embedded value of any type.
#[derive(Copy, Clone)]
pub struct EmbeddedRef<'gc: 'a, 'a> {
    ptr: NonNull<()>,
    vtable: &'a EmbeddableVTable,
    brand: Brand<'gc>,
}

impl<'gc, 'a> EmbeddedRef<'gc, 'a> {
    pub fn new<E: Embeddable>(embedded: &'a E::Scoped<'gc>) -> Self {
        Self {
            ptr: NonNull::from(embedded).cast(),
            // The field count is only read from the vtable of an RTD.
            vtable: const { &EmbeddableVTable::new::<E>(0) },
            brand: PhantomData,
        }
    }

    /// # Safety
    ///
    /// The value is an `E`.
    unsafe fn scoped<E: Embeddable>(&self) -> &'a E::Scoped<'gc> {
        unsafe { scoped::<E>(self.ptr.as_ptr()) }
    }

    fn parent(&self) -> Option<Self> {
        (self.vtable.parent)(self)
    }

    fn get_field(&self, scope: &GcScope<'gc>, k: usize) -> Result<Value<'gc>, Exception> {
        (self.vtable.get_field)(self, scope, k)
    }

    fn set_field(&self, scope: &GcScope<'gc>, k: usize, val: Value<'gc>) -> Result<(), Exception> {
        (self.vtable.set_field)(self, scope, k, val)
    }

    /// The value of the type `id` inside this one, or this one.
    fn ancestor(self, id: TypeId) -> Option<Self> {
        successors(Some(self), Self::parent).find(|embedded| embedded.vtable.type_id == id)
    }
}

/// An embedded value and the record that keeps it alive.
///
/// `T` only names the type: the value is a [`T::Scoped<'gc>`](Embeddable::Scoped).
pub struct Embedded<'gc, T> {
    embedded_ptr: NonNull<T>,
    record: Record<'gc>,
}

impl<'gc, T> Embedded<'gc, T> {
    #[inline]
    pub(crate) fn object(&self) -> HeapObject {
        self.record.0.object()
    }
}

unsafe impl<'gc, T> Trace for Embedded<'gc, T> {
    fn needs_finalize() -> bool {
        false
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe { self.record.visit_children(visitor) }
    }

    unsafe fn finalize(&mut self) {
        unsafe { self.record.finalize() }
    }
}

unsafe impl<'gc, T> Send for Embedded<'gc, T> {}
unsafe impl<'gc, T> Sync for Embedded<'gc, T> {}

/// An embedded value in a `static`, made at its first use. It is a root, and a
/// read takes no lock, unlike the read of a handle.
#[doc(hidden)]
pub struct StaticEmbedded<T: Embeddable> {
    value: OnceLock<Embedded<'static, T>>,
    init: for<'gc> fn(&GcScope<'gc>) -> Embedded<'gc, T>,
}

impl<T: Embeddable> StaticEmbedded<T> {
    pub const fn new(init: for<'gc> fn(&GcScope<'gc>) -> Embedded<'gc, T>) -> Self {
        Self {
            value: OnceLock::new(),
            init,
        }
    }

    /// # Panics
    ///
    /// If the scope is of another heap.
    pub fn get<'gc>(&'static self, scope: &GcScope<'gc>) -> Embedded<'gc, T> {
        assert_heap(scope);
        // `init` runs in a scope, so it cannot wait for a pause, which could wait
        // for a thread that waits for `init` in a scope.
        let value = self.value.get_or_init(|| {
            register_roots(&self.value);
            let Embedded {
                embedded_ptr,
                record,
            } = (self.init)(scope);
            let record = unsafe { Record(Gc::from_raw(Gc::into_raw(record.0).cast())) };
            Embedded::from_raw_parts(embedded_ptr, record)
        });
        unsafe { branded(scope, NonNull::from(value)).as_ref() }.clone()
    }
}

unsafe impl<T: 'static> StaticRoot for Embedded<'static, T> {
    type Scoped<'gc> = Embedded<'gc, T>;
}

impl<'gc, T> Clone for Embedded<'gc, T> {
    fn clone(&self) -> Self {
        Self {
            embedded_ptr: self.embedded_ptr,
            record: self.record.clone(),
        }
    }
}

impl<'gc, T: Embeddable> Embedded<'gc, T> {
    /// `T` follows from the type of the value.
    pub fn new<S>(scope: &GcScope<'gc>, embeddable: S) -> Self
    where
        S: ScopedEmbeddable<'gc, Key = T>,
        T: Embeddable<Scoped<'gc> = S>,
    {
        Record::embed::<T>(scope, embeddable)
            .cast::<T>()
            .expect("freshly embedded value must cast back to its own type")
    }
}

impl<'gc, T> Embedded<'gc, T> {
    pub fn ptr_eq(lhs: &Self, rhs: &Self) -> bool {
        lhs.embedded_ptr == rhs.embedded_ptr
    }

    pub(crate) fn from_raw_parts(embedded_ptr: NonNull<T>, record: Record<'gc>) -> Self {
        Self {
            embedded_ptr,
            record,
        }
    }
}

impl<'gc, T: Embeddable> Deref for Embedded<'gc, T> {
    type Target = T::Scoped<'gc>;

    fn deref(&self) -> &Self::Target {
        unsafe { self.embedded_ptr.cast().as_ref() }
    }
}

impl<'gc, T: Embeddable> AsRef<T::Scoped<'gc>> for Embedded<'gc, T> {
    fn as_ref(&self) -> &T::Scoped<'gc> {
        self
    }
}

impl<'gc, T> fmt::Debug for Embedded<'gc, T>
where
    T: Embeddable,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Value::from(self.clone()).fmt(f)
    }
}

impl<'gc, T> From<&Value<'gc>> for Option<Embedded<'gc, T>>
where
    T: Embeddable,
{
    #[inline]
    fn from(value: &Value<'gc>) -> Self {
        value.cast::<Record>()?.cast::<T>()
    }
}

impl<'gc, T> TryFrom<&Value<'gc>> for Embedded<'gc, T>
where
    T: Embeddable,
{
    type Error = Exception;

    #[inline]
    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        let Some(record) = value.cast::<Record>() else {
            return Err(Exception::embedded_type_error::<T>(value.type_name()));
        };
        record
            .cast::<T>()
            .ok_or_else(|| Exception::embedded_type_error::<T>(record.rtd().name.to_str()))
    }
}

impl<'gc, T> TryFrom<Value<'gc>> for Embedded<'gc, T>
where
    T: Embeddable,
{
    type Error = Exception;

    fn try_from(value: Value<'gc>) -> Result<Self, Self::Error> {
        (&value).try_into()
    }
}

impl<'gc, T> IntoValue<'gc> for T
where
    T: ScopedEmbeddable<'gc>,
{
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        Value::from(Embedded::new(scope, self))
    }
}

impl<'gc, T> IntoValue<'gc> for Embedded<'gc, T>
where
    T: Embeddable,
{
    fn into_value(self, _scope: &GcScope<'gc>) -> Value<'gc> {
        Value::from(self)
    }
}

impl<'gc, T> From<Embedded<'gc, T>> for Value<'gc>
where
    T: Embeddable,
{
    fn from(value: Embedded<'gc, T>) -> Self {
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

type ParentConstructor =
    for<'gc> fn(&GcScope<'gc>, &[Value<'gc>]) -> Result<ParentWriter<'gc>, Exception>;

/// Runs the constructor of a type. For the `rtd` macro.
#[doc(hidden)]
pub fn construct<'gc, E: Embeddable, const N: usize>(
    scope: &GcScope<'gc>,
    vals: &[Value<'gc>],
    constructor: impl FnOnce(&GcScope<'gc>, [Value<'gc>; N]) -> Result<E::Scoped<'gc>, Exception>,
) -> Result<ParentWriter<'gc>, Exception> {
    let vals = vals
        .to_vec()
        .try_into()
        .map_err(|vals: Vec<_>| Exception::wrong_num_of_args(N, vals.len()))?;
    let value = constructor(scope, vals)?;
    Ok(Box::new(move |dst| unsafe {
        dst.cast::<E::Scoped<'gc>>().write(value);
    }))
}

#[doc(hidden)]
pub type ParentWriter<'gc> = Box<dyn FnOnce(*mut ()) + 'gc>;

pub(crate) fn is_subtype_of<'gc>(
    val: &Value<'gc>,
    rt: RecordTypeDescriptor<'gc>,
) -> Result<bool, Exception> {
    let UnpackedValue::Record(rec) = (*val).unpack() else {
        return Ok(false);
    };
    Ok(
        Embedded::ptr_eq(&rec.0.rtd.0, &rt.0)
            || rec.0.rtd.inherits.contains(&ByAddress::from(rt.0)),
    )
}

type NonGenerativeStore =
    RootedStatic<HashMap<Symbol, Embedded<'static, RecordTypeDescriptorInner<'static>>>>;

pub(crate) static NONGENERATIVE: NonGenerativeStore =
    RootedStatic::new(|| Mutex::new(HashMap::new()));

#[define(
    name = "make-record-type-descriptor",
    lib = "(rnrs records procedural (6))"
)]
pub fn make_record_type_descriptor<'gc>(
    scope: &GcScope<'gc>,
    name: Value<'gc>,
    parent: Value<'gc>,
    uid: Value<'gc>,
    sealed: Value<'gc>,
    opaque: Value<'gc>,
    fields: Value<'gc>,
) -> Result<Embedded<'gc, RecordTypeDescriptorInner<'static>>, Exception> {
    let uid: Option<Symbol> = if uid.is_true() {
        Some(uid.try_into()?)
    } else {
        None
    };

    // If the record is non-generative, check to see if it has already been
    // instanciated.
    if let Some(ref uid) = uid
        && let Some(rtd) = with_rooted(scope, &NONGENERATIVE, |rtds| rtds.get(uid).cloned())
    {
        return Ok(rtd);
    }

    let name: Symbol = name.try_into()?;
    let parent: Option<RecordTypeDescriptor> =
        parent.is_true().then(|| parent.try_into()).transpose()?;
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

    let rtd = Embedded::new(
        scope,
        RecordTypeDescriptorInner {
            name,
            sealed,
            opaque,
            uid,
            inherits,
            num_inherited_fields,
            fields,
            embedded_vtable: embedded_vtable.flatten(),
            embedded_constructor: embedded_constructor.flatten(),
        },
    );

    if let Some(uid) = uid {
        with_rooted(scope, &NONGENERATIVE, |rtds| rtds.insert(uid, rtd.clone()));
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
pub struct RecordConstructorDescriptor<'gc> {
    parent: Option<Embedded<'gc, RecordConstructorDescriptor<'static>>>,
    rtd: RecordTypeDescriptor<'gc>,
    protocol: Procedure<'gc>,
}

pub fn make_default_record_constructor_descriptor<'gc>(
    scope: &GcScope<'gc>,
    rtd: RecordTypeDescriptor<'gc>,
) -> Embedded<'gc, RecordConstructorDescriptor<'static>> {
    let parent = rtd.constructor_chain_parent(scope).map(|parent| {
        make_default_record_constructor_descriptor(scope, RecordTypeDescriptor(parent.0.clone()))
    });
    let protocol = Procedure::new(
        scope,
        [Value::from(rtd.clone())],
        FuncPtr::Bridge(default_protocol),
    );
    Embedded::new(
        scope,
        RecordConstructorDescriptor {
            parent,
            rtd,
            protocol,
        },
    )
}

#[define(
    name = "make-record-constructor-descriptor",
    lib = "(rnrs records procedural (6))"
)]
pub fn make_record_constructor_descriptor<'gc>(
    scope: &GcScope<'gc>,
    rtd: RecordTypeDescriptor<'gc>,
    parent_rcd: Value<'gc>,
    protocol: Value<'gc>,
) -> Result<Embedded<'gc, RecordConstructorDescriptor<'static>>, Exception> {
    if rtd.is_rust_type() && rtd.embedded_constructor.is_none() {
        return Err(Exception::error(format!(
            "cannot create a record-constructor-descriptor for rust type without a constructor {}",
            rtd.name
        )));
    }

    let parent_rcd = if parent_rcd.is_true() {
        let Some(parent_rtd) = rtd.constructor_chain_parent(scope) else {
            return Err(Exception::error("rtd is a base type or a Rust struct"));
        };
        let parent_rcd = parent_rcd.try_to::<Embedded<RecordConstructorDescriptor>>()?;
        if !Embedded::ptr_eq(&parent_rcd.rtd.0, &parent_rtd.0) {
            return Err(Exception::error("parent rtd does not match parent rcd"));
        }
        Some(parent_rcd)
    } else {
        rtd.constructor_chain_parent(scope)
            .map(|parent| make_default_record_constructor_descriptor(scope, parent))
    };

    let protocol = if protocol.is_true() {
        protocol.try_into()?
    } else {
        Procedure::new(
            scope,
            [Value::from(rtd.clone())],
            FuncPtr::Bridge(default_protocol),
        )
    };

    Ok(Embedded::new(
        scope,
        RecordConstructorDescriptor {
            parent: parent_rcd,
            rtd,
            protocol,
        },
    ))
}

fn next_constructor<'gc>(
    scope: &GcScope<'gc>,
    mut rtds: Vec<Value<'gc>>,
    collected: Value<'gc>,
) -> Procedure<'gc> {
    if rtds.len() == 1 {
        Procedure::new(
            scope,
            [rtds.pop().unwrap(), collected],
            FuncPtr::Bridge(constructor),
        )
    } else {
        Procedure::new(
            scope,
            [Value::new(scope, rtds), collected],
            FuncPtr::Bridge(chain_constructors),
        )
    }
}

#[define(name = "record-constructor", lib = "(rnrs records procedural (6))")]
pub fn record_constructor<'gc>(
    rcd: Embedded<'gc, RecordConstructorDescriptor<'static>>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let (protocols, rtds) = rcd_to_protocols_and_rtds(&rcd);

    let protocols = protocols.into_iter().map(Value::from).collect::<Vec<_>>();
    let rtds = rtds.into_iter().map(Value::from).collect::<Vec<_>>();
    exec.push_cont([Value::new(scope, protocols)], chain_protocols);

    let first_constructor = next_constructor(scope, rtds, Value::null());
    Ok(exec.call_cont([Value::from(first_constructor)]))
}

fn rcd_to_protocols_and_rtds<'gc>(
    rcd: &Embedded<'gc, RecordConstructorDescriptor<'static>>,
) -> (Vec<Procedure<'gc>>, Vec<RecordTypeDescriptor<'gc>>) {
    let (mut protocols, mut rtds) = if let Some(ref parent) = rcd.parent {
        rcd_to_protocols_and_rtds(parent)
    } else {
        (Vec::new(), Vec::new())
    };
    protocols.push(rcd.protocol.clone());
    rtds.push(rcd.rtd.clone());
    (protocols, rtds)
}

fn chain_protocols<'gc>(
    env: [Value<'gc>; 1],
    constructor: Value<'gc>,
    exec: &mut Execution<'gc>,
    scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [protocols] = env;
    let protocols: Vector = protocols.try_into().unwrap();

    let mut protocols = protocols
        .0
        .vec
        .iter()
        .map(ValueSlot::get)
        .collect::<Vec<_>>();
    let remaining_protocols = protocols.split_off(1);
    let curr_protocol: Procedure = protocols[0].try_into().unwrap();

    if !remaining_protocols.is_empty() {
        exec.push_cont([Value::new(scope, remaining_protocols)], chain_protocols);
    }

    Application::new(curr_protocol, [constructor])
}

#[define]
fn chain_constructors<'gc>(
    #[env] rtds: Vector<'gc>,
    #[env] collected: Value<'gc>,
    #[rest_args] args: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let mut rtds = rtds.0.vec.iter().map(ValueSlot::get).collect::<Vec<_>>();
    let remaining_rtds = rtds.split_off(1);
    let curr_rtd: RecordTypeDescriptor = rtds[0].try_into()?;

    // Check that the correct number of arguments is passed to this constructor:
    let arity = curr_rtd.sub_constructor_arity(scope);
    let args_len = lists::length(&args)?;
    if arity != args_len {
        return Err(Exception::wrong_num_of_args(arity, args_len));
    }

    let collected = lists::append(scope, &collected, args)?;
    let next_proc = next_constructor(scope, remaining_rtds, collected);

    Ok(exec.call_cont([Value::from(next_proc)]))
}

#[define]
fn constructor<'gc>(
    #[env] rtd: RecordTypeDescriptor<'gc>,
    #[env] collected: Value<'gc>,
    #[rest_args] args: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    // The fields of the record are the accumulated field list chained with
    // the arguments to this function:
    let mut fields = iter(&collected).chain(iter(&args)).collect::<Vec<_>>();

    // Check that fields matches the constructor arity:
    let arity = rtd.constructor_arity(scope);
    if arity != fields.len() {
        return Err(Exception::wrong_num_of_args(arity, fields.len()));
    }

    let (embedded_vtable_and_writer, fields) =
        if let Some(embedded_constructor) = rtd.embedded_constructor {
            let embedded_vtable = rtd.embedded_vtable.unwrap();
            let remaining_fields = fields.split_off(embedded_constructor.num_args);
            // Call the rust constructor for the embedded type
            let writer = (embedded_constructor.constructor)(scope, &fields)?;
            (Some((embedded_vtable, writer)), remaining_fields)
        } else {
            (None, fields)
        };

    let prefix =
        Layout::from_size_align(RecordInner::fields_offset(), align_of::<RecordInner>()).unwrap();
    let (layout, fields_offset) = prefix
        .extend(Layout::array::<ValueSlot>(fields.len()).unwrap())
        .unwrap();

    let (layout, embedded_offset_and_writer) =
        if let Some((embedded_vtable, writer)) = embedded_vtable_and_writer {
            let (layout, embed_offset) = layout.extend(embedded_vtable.layout).unwrap();
            (layout, Some((embed_offset, writer)))
        } else {
            (layout, None)
        };

    let layout = layout.pad_to_align();

    let needs_finalize = rtd
        .embedded_vtable
        .is_some_and(|vtable| (vtable.needs_finalize)());

    let record = unsafe {
        let ptr = alloc_init(scope, layout, record_vtable(needs_finalize), |raw| {
            let record = raw.cast::<RecordInner>();

            record.write(RecordInner {
                rtd: rtd.clone(),
                fields: [],
            });

            let fields_ptr = record.byte_add(fields_offset).cast::<ValueSlot>().as_ptr();

            // Mutability is still checked in record_mutator
            for (i, field) in fields.into_iter().enumerate() {
                fields_ptr.add(i).write(ValueSlot::new(field));
            }

            if let Some((embedded_offset, writer)) = embedded_offset_and_writer {
                (writer)(record.byte_add(embedded_offset).cast().as_ptr());
            }
        })
        .cast::<RecordInner>();

        Record(Gc::from_ptr(ptr, PhantomData))
    };

    Ok(exec.call_cont([Value::from(record)]))
}

#[define]
fn default_protocol<'gc>(
    #[env] rtd: RecordTypeDescriptor<'gc>,
    ctor: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let constructor = Procedure::new(
        scope,
        [ctor, Value::from(rtd)],
        FuncPtr::Bridge(default_protocol_constructor),
    );

    Ok(exec.call_cont([Value::from(constructor)]))
}

#[define]
fn default_protocol_constructor<'gc>(
    #[env] constructor: Procedure<'gc>,
    #[env] rtd: RecordTypeDescriptor<'gc>,
    #[rest_args] args: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let mut args = args;
    if let Some(parent) = rtd.constructor_chain_parent(scope) {
        let (parent_args, remaining) = split_list(scope, args, parent.constructor_arity(scope))?;
        args = parent_args;
        exec.push_cont([remaining], call_constructor_continuation);
    }

    Ok(Application::new(constructor, Args::from_list(args)))
}

fn call_constructor_continuation<'gc>(
    env: [Value<'gc>; 1],
    constructor: Procedure<'gc>,
    _exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [args] = env;
    Application::new(constructor, Args::from_list(args))
}

#[define]
fn record_predicate_fn<'gc>(
    #[env] rtd: RecordTypeDescriptor<'gc>,
    val: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    Ok(exec.call_cont([Value::immediate_from(is_subtype_of(&val, rtd)?)]))
}

#[define(name = "record-predicate", lib = "(rnrs records procedural (6))")]
pub fn record_predicate<'gc>(scope: &GcScope<'gc>, rtd: Value<'gc>) -> Procedure<'gc> {
    // TODO: Check if RTD is a record type.
    Procedure::new(scope, [rtd], FuncPtr::Bridge(record_predicate_fn))
}

#[define]
fn record_accessor_fn<'gc>(
    #[env] rtd: RecordTypeDescriptor<'gc>,
    #[env] local_idx: Value<'gc>,
    val: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let record: Record = val.try_into()?;
    if !is_subtype_of(&val, rtd.clone())? {
        return Err(Exception::error("not a child of this record type"));
    }
    let local_idx: usize = local_idx.try_into()?;
    let abs_idx = local_idx + rtd.num_inherited_fields;
    let val = if abs_idx < record.0.num_embedded_fields() {
        // The field lives inside the embedded Rust value.
        let id = rtd.embedded_vtable.unwrap().type_id;
        let embedded = record.0.embedded().unwrap().ancestor(id).unwrap();
        embedded.get_field(scope, local_idx)?
    } else {
        let k = abs_idx - record.0.num_embedded_fields();
        record.0.fields()[k].get()
    };
    if val.is_undefined() {
        return Err(Exception::error(format!(
            "failed to get field: {}, {local_idx}",
            rtd.name
        )));
    }
    Ok(exec.call_cont([val]))
}

#[define(name = "record-accessor", lib = "(rnrs records procedural (6))")]
pub fn record_accessor<'gc>(
    scope: &GcScope<'gc>,
    rtd: RecordTypeDescriptor<'gc>,
    idx: usize,
) -> Result<Procedure<'gc>, Exception> {
    if idx >= rtd.fields.len() {
        return Err(Exception::error(format!(
            "{idx} is out of range 0..{}",
            rtd.fields.len()
        )));
    }
    // Store the local (within-rtd) index; `record_accessor_fn` resolves it to
    // either the embed or an inline slot.
    Ok(Procedure::new(
        scope,
        [Value::from(rtd), Value::new(scope, idx)],
        FuncPtr::Bridge(record_accessor_fn),
    ))
}

#[define(
    name = "record-accessor-absolute",
    lib = "(rnrs records procedural (6))"
)]
pub fn record_accessor_absolute<'gc>(
    scope: &GcScope<'gc>,
    rtd: RecordTypeDescriptor<'gc>,
    idx: usize,
) -> Result<Procedure<'gc>, Exception> {
    for parent in &rtd.inherits {
        let num_fields = parent.fields.len();
        if num_fields + parent.num_inherited_fields > idx {
            return Ok(Procedure::new(
                scope,
                [
                    Value::from(parent.0.clone()),
                    Value::new(scope, idx - parent.num_inherited_fields),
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
        scope,
        [Value::from(rtd), Value::new(scope, idx)],
        FuncPtr::Bridge(record_accessor_fn),
    ))
}

#[define]
fn record_mutator_fn<'gc>(
    #[env] rtd: RecordTypeDescriptor<'gc>,
    #[env] local_idx: Value<'gc>,
    rec: Value<'gc>,
    new_val: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let record: Record = rec.try_into()?;
    if !is_subtype_of(&rec, rtd.clone())? {
        return Err(Exception::error("not a child of this record type"));
    }
    let local_idx: usize = local_idx.try_into()?;
    let abs_idx = local_idx + rtd.num_inherited_fields;
    if abs_idx < record.0.num_embedded_fields() {
        // The field lives inside the embedded Rust value.
        let id = rtd.embedded_vtable.unwrap().type_id;
        let embedded = record.0.embedded().unwrap().ancestor(id).unwrap();
        embedded.set_field(scope, local_idx, new_val)?;
    } else {
        let slot = abs_idx - record.0.num_embedded_fields();
        record.0.fields()[slot].set(scope, record.0.object(), new_val);
    }
    Ok(exec.call_cont([]))
}

#[define(name = "record-mutator", lib = "(rnrs records procedural (6))")]
pub fn record_mutator<'gc>(
    scope: &GcScope<'gc>,
    rtd: RecordTypeDescriptor<'gc>,
    idx: usize,
) -> Result<Procedure<'gc>, Exception> {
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
        scope,
        [Value::from(rtd), Value::new(scope, idx)],
        FuncPtr::Bridge(record_mutator_fn),
    ))
}

#[define(
    name = "record-mutator-absolute",
    lib = "(rnrs records procedural (6))"
)]
pub fn record_mutator_absolute<'gc>(
    scope: &GcScope<'gc>,
    rtd: RecordTypeDescriptor<'gc>,
    idx: usize,
) -> Result<Procedure<'gc>, Exception> {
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
                scope,
                [
                    Value::from(parent.0.clone()),
                    Value::new(scope, idx - parent.num_inherited_fields),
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
        scope,
        [Value::from(rtd), Value::new(scope, idx)],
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
        Value::immediate_from(false)
    }
}

#[define(name = "record-type-uid", lib = "(rnrs records inspection (6))")]
pub fn record_type_uid(rtd: RecordTypeDescriptor) -> Value {
    if let Some(uid) = rtd.uid {
        Value::immediate_from(uid)
    } else {
        Value::immediate_from(false)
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
pub fn record_type_field_names<'gc>(
    scope: &GcScope<'gc>,
    rtd: RecordTypeDescriptor<'gc>,
) -> Value<'gc> {
    let fields = rtd
        .fields
        .iter()
        .map(|field| Value::immediate_from(field.name()))
        .collect::<Vec<_>>();
    Value::new(scope, fields)
}

#[define(
    name = "record-type-all-field-names",
    lib = "(rnrs records inspection (6))"
)]
pub fn record_type_all_field_names<'gc>(
    scope: &GcScope<'gc>,
    rtd: RecordTypeDescriptor<'gc>,
) -> Value<'gc> {
    let fields = rtd
        .inherits
        .iter()
        .flat_map(|rtd| rtd.fields.iter())
        .chain(rtd.fields.iter())
        .map(|field| Value::immediate_from(field.name()))
        .collect::<Vec<_>>();
    Value::new(scope, fields)
}

#[define(name = "record-field-mutable?", lib = "(rnrs records inspection (6))")]
pub fn record_field_mutable_pred(rtd: RecordTypeDescriptor, k: usize) -> Result<bool, Exception> {
    if k >= rtd.fields.len() {
        return Err(Exception::invalid_index(k, rtd.fields.len()));
    }

    Ok(matches!(rtd.fields[k], Field::Mutable(_)))
}

pub trait GetField<'gc> {
    fn get(&self, scope: &GcScope<'gc>) -> Value<'gc>;
}

impl<'gc, T> GetField<'gc> for T
where
    T: Clone + IntoValue<'gc>,
{
    fn get(&self, scope: &GcScope<'gc>) -> Value<'gc> {
        Value::new(scope, self.clone())
    }
}

impl<'gc> GetField<'gc> for Cell<'gc> {
    fn get(&self, _scope: &GcScope<'gc>) -> Value<'gc> {
        self.get()
    }
}

/// Trait for implementing mutable fields via [the Embeddable derive macro](macro@Embeddable).
pub trait SetField<'gc>: GetField<'gc> {
    fn set(&self, scope: &GcScope<'gc>, new_value: Value<'gc>);
}

impl<'gc> SetField<'gc> for Cell<'gc> {
    fn set(&self, scope: &GcScope<'gc>, new_value: Value<'gc>) {
        self.set(scope, new_value);
    }
}

#[cfg(test)]
mod tests {
    use crate::env::TopLevelEnvironment;
    use crate::gc::assert_rooted;
    use crate::runtime::Runtime;
    use scheme_rs_macros::{maybe_async, maybe_await};

    use super::*;

    #[derive(Trace)]
    struct Grandparent<'gc> {
        a: ValueSlot<'gc>,
    }

    unsafe impl Embeddable for Grandparent<'static> {
        type Scoped<'gc> = Grandparent<'gc>;

        fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
            rtd!(
                scope,
                ty: Grandparent<'static>,
                name: "grandparent",
                fields: ["a"],
                constructor: |_scope, a| Ok(Grandparent { a: slot(a.try_to()?) })
            )
        }

        fn get_field<'gc>(
            this: &Self::Scoped<'gc>,
            _scope: &GcScope<'gc>,
            _k: usize,
        ) -> Result<Value<'gc>, Exception> {
            Ok(this.a.get())
        }
    }

    #[derive(Trace)]
    struct Parent<'gc> {
        grandparent: Grandparent<'gc>,
        b: ValueSlot<'gc>,
    }

    unsafe impl Embeddable for Parent<'static> {
        type Scoped<'gc> = Parent<'gc>;

        fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
            rtd!(
                scope,
                ty: Parent<'static>,
                name: "parent",
                parent: Grandparent<'static>,
                fields: ["b"],
                constructor: |_scope, a, b| Ok(parent(a.try_to()?, b.try_to()?))
            )
        }

        fn parent<'gc, 'a>(this: &'a Self::Scoped<'gc>) -> Option<EmbeddedRef<'gc, 'a>> {
            Some(EmbeddedRef::new::<Grandparent<'static>>(&this.grandparent))
        }

        fn get_field<'gc>(
            this: &Self::Scoped<'gc>,
            _scope: &GcScope<'gc>,
            _k: usize,
        ) -> Result<Value<'gc>, Exception> {
            Ok(this.b.get())
        }
    }

    #[derive(Trace)]
    struct Child<'gc> {
        c: ValueSlot<'gc>,
        parent: Parent<'gc>,
    }

    unsafe impl Embeddable for Child<'static> {
        type Scoped<'gc> = Child<'gc>;

        fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
            rtd!(
                scope,
                ty: Child<'static>,
                name: "child",
                parent: Parent<'static>,
                fields: ["c"],
                sealed: true
            )
        }

        fn parent<'gc, 'a>(this: &'a Self::Scoped<'gc>) -> Option<EmbeddedRef<'gc, 'a>> {
            Some(EmbeddedRef::new::<Parent<'static>>(&this.parent))
        }

        fn get_field<'gc>(
            this: &Self::Scoped<'gc>,
            _scope: &GcScope<'gc>,
            _k: usize,
        ) -> Result<Value<'gc>, Exception> {
            Ok(this.c.get())
        }
    }

    #[derive(Trace)]
    struct Listed<'gc>(ValueSlot<'gc>);

    unsafe impl Embeddable for Listed<'static> {
        type Scoped<'gc> = Listed<'gc>;

        fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
            rtd!(
                scope,
                ty: Listed<'static>,
                name: "listed",
                fields: ["list"],
                constructor: |scope, val| {
                    let list = Value::cons(scope, val, Value::null());
                    Ok(Listed(unsafe { ValueSlot::new(list) }))
                },
                lib: "(tests listed)"
            )
        }

        fn get_field<'gc>(
            this: &Self::Scoped<'gc>,
            _scope: &GcScope<'gc>,
            _k: usize,
        ) -> Result<Value<'gc>, Exception> {
            Ok(this.0.get())
        }
    }

    #[maybe_async]
    #[cfg_attr(not(feature = "async"), test)]
    #[cfg_attr(feature = "async", tokio::test)]
    fn a_constructor_can_allocate() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        let code = "(import (rnrs) (tests listed))
                    (define make
                      (record-constructor
                        (make-record-constructor-descriptor (listed-rtd) #f #f)))
                    ((record-accessor (listed-rtd) 0) (make 1))";
        let result = maybe_await!(env.eval(m, true, code)).unwrap();
        m.enter(|scope| assert_eq!(result[0].read(scope).to_string(), "(1)"));
    }

    #[derive(Trace, Embeddable)]
    #[scheme(sealed = true)]
    struct LifetimeNamedThis<'this> {
        #[parent]
        parent: Grandparent<'this>,
    }

    fn slot<'gc>(n: i32) -> ValueSlot<'gc> {
        unsafe { ValueSlot::new(Value::immediate_from(n)) }
    }

    fn parent<'gc>(a: i32, b: i32) -> Parent<'gc> {
        Parent {
            grandparent: Grandparent { a: slot(a) },
            b: slot(b),
        }
    }

    #[test]
    fn embedded_inheritance_casts_and_fields() {
        Runtime::handle().mutator().enter(|scope| {
            let child = Value::new(
                scope,
                Child {
                    c: slot(3),
                    parent: parent(1, 2),
                },
            );
            let c: Embedded<Child<'static>> = child.try_to().unwrap();
            let b: Embedded<Parent<'static>> = child.try_to().unwrap();
            let a: Embedded<Grandparent<'static>> = child.try_to().unwrap();
            assert_eq!(
                [&a.a, &b.b, &c.c].map(ValueSlot::get),
                [1, 2, 3].map(|v| Value::new(scope, v))
            );

            let parent_val = Value::new(scope, parent(1, 2));
            assert!(
                parent_val
                    .cast::<Embedded<Grandparent<'static>>>()
                    .is_some()
            );
            assert!(parent_val.cast::<Embedded<Child<'static>>>().is_none());

            let named_this = Record::embed::<LifetimeNamedThis<'static>>(
                scope,
                LifetimeNamedThis {
                    parent: Grandparent { a: slot(1) },
                },
            );
            assert_eq!(
                named_this.cast::<Grandparent<'static>>().unwrap().a.get(),
                Value::new(scope, 1)
            );

            let child_rec = Record::embed::<Child<'static>>(
                scope,
                Child {
                    c: slot(3),
                    parent: parent(1, 2),
                },
            );
            let fields: Vec<_> = child_rec
                .iter_all_fields(scope)
                .map(|(name, value)| (name.to_str().to_string(), value.try_to::<i64>().unwrap()))
                .collect();
            assert_eq!(fields, [("a".into(), 1), ("b".into(), 2), ("c".into(), 3)]);
        })
    }

    #[test]
    fn rtds_are_roots() {
        Runtime::handle().mutator().enter(|scope| {
            assert_rooted(
                scope,
                "the rtd of rtds",
                RecordTypeDescriptorInner::rtd(scope),
            );
            assert_rooted(scope, "an rtd", Child::rtd(scope));
        })
    }

    /// Holds a value, and memory of its own.
    #[derive(Trace)]
    struct Named<'gc>(ValueSlot<'gc>, #[trace(skip)] String);

    unsafe impl Embeddable for Named<'static> {
        type Scoped<'gc> = Named<'gc>;

        fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
            rtd!(
                scope,
                ty: Named<'static>,
                name: "named",
                fields: ["value"],
                constructor: |_scope, _value| Ok(Named(slot(1), String::from("name"))),
                lib: "(tests named)"
            )
        }
    }

    fn needs_finalize(record: &Record) -> bool {
        unsafe { record.0.as_opaque().needs_finalize() }
    }

    #[test]
    fn a_record_from_rust_is_finalized_if_its_embedded_type_is() {
        Runtime::handle().mutator().enter(|scope| {
            let listed = Record::embed::<Listed<'static>>(scope, Listed(slot(1)));
            let child = Record::embed::<Child<'static>>(
                scope,
                Child {
                    c: slot(3),
                    parent: parent(1, 2),
                },
            );
            let named = Record::embed::<Named<'static>>(scope, Named(slot(1), String::new()));
            let rtd = listed.rtd().0.record;
            let rtd_of_rtds = rtd.rtd().0.record;
            let flags = [listed, child, named, rtd, rtd_of_rtds];
            assert_eq!(
                flags.each_ref().map(needs_finalize),
                [false, false, true, true, true]
            );
        });
    }

    #[maybe_async]
    #[cfg_attr(not(feature = "async"), test)]
    #[cfg_attr(feature = "async", tokio::test)]
    fn a_record_from_scheme_is_finalized_if_its_embedded_type_is() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        let code = "(import (rnrs) (tests listed) (tests named))
                    (define-syntax make
                      (syntax-rules ()
                        ((_ rtd arg ...)
                         ((record-constructor
                            (make-record-constructor-descriptor rtd #f #f)) arg ...))))
                    (define (child rtd)
                      (make-record-type-descriptor 'child rtd #f #f #f '#((mutable x))))
                    (values (make (child #f) 1)
                            (make (listed-rtd) 1)
                            (make (child (listed-rtd)) 1 2)
                            (make (named-rtd) 1)
                            (make (child (named-rtd)) 1 2))";
        let values = maybe_await!(env.eval(m, true, code)).unwrap();
        m.enter(|scope| {
            let flags: Vec<_> = values
                .iter()
                .map(|value| match value.read(scope).unpack() {
                    UnpackedValue::Record(record) => needs_finalize(&record),
                    _ => unreachable!(),
                })
                .collect();
            assert_eq!(flags, [false, false, false, true, true]);
        });
    }

    #[maybe_async]
    #[cfg_attr(not(feature = "async"), test)]
    #[cfg_attr(feature = "async", tokio::test)]
    fn generative_rtd_is_traced_not_permanently_rooted() {
        use crate::gc::{collect_cycles, collect_garbage, heap};
        use scheme_rs_gc::stop_the_world;

        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        let code = "(import (rnrs))
                    (let ((rtd (make-record-type-descriptor 'gen-traced #f #f #f #f '#((immutable x)))))
                      ((record-constructor (make-record-constructor-descriptor rtd #f #f)) 42))";
        let values = maybe_await!(env.eval(m, true, code)).unwrap();
        maybe_await!(collect_garbage());
        maybe_await!(collect_cycles());
        m.enter(|scope| {
            let record = match values[0].read(scope).unpack() {
                UnpackedValue::Record(record) => record,
                _ => unreachable!(),
            };
            let rtd = record.rtd();
            assert_eq!(rtd.name, Symbol::intern("gen-traced"));

            let obj = unsafe { rtd.0.record.0.as_opaque() };
            let mut children = Vec::new();
            unsafe { record.0.visit_children(&mut |child| children.push(child)) };
            assert!(children.contains(&obj));

            unsafe {
                scope.outside(&(), |_| {
                    let _stopped = stop_the_world();
                    let mut rooted = false;
                    heap().for_each_root(&mut |root| rooted |= root == obj);
                    assert!(!rooted, "generative RTD should not be permanently rooted");
                });
            }
        });
    }
}
