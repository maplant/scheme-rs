//! Growable mutable vectors.

#[cfg(target_endian = "little")]
use crate::symbols::Symbol;
use crate::{
    DynHasher,
    exceptions::Exception,
    fmt::Formatter,
    gc::{GcScope, Trace, ValueSlot, value_slots},
    lists::{List, iter, value_slots_to_list},
    records::{Embeddable, Embedded, Record, RecordTypeDescriptor},
    registry::define,
    value::Value,
};
use indexmap::IndexSet;
use parking_lot::{
    MappedRwLockReadGuard, MappedRwLockWriteGuard, RwLock, RwLockReadGuard, RwLockWriteGuard,
};
use scheme_rs_gc::HeapArray;
use scheme_rs_macros::rtd;
use std::{clone::Clone, fmt, hash::Hash, ops::Range};

#[derive(Trace)]
#[repr(align(16))]
pub(crate) struct VecInner<'gc> {
    pub(crate) vec: HeapArray<'gc, ValueSlot<'gc>>,
    pub(crate) mutable: bool,
}

#[derive(Trace)]
#[repr(align(16))]
pub(crate) struct ByteVectorInner {
    #[trace(skip)]
    pub(crate) vec: RwLock<Vec<u8>>,
    pub(crate) mutable: bool,
}

unsafe impl Embeddable for VecInner<'static> {
    type Scoped<'gc> = VecInner<'gc>;

    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
        rtd!(scope, ty: VecInner<'static>, name: "vector", sealed: true, opaque: true)
    }

    fn fmt<'gc>(
        this: &Self::Scoped<'gc>,
        _record: &Record<'gc>,
        fmt: &mut Formatter<'gc, '_>,
    ) -> fmt::Result {
        write_vec(this, fmt)
    }

    fn equal<'gc>(this: &Self::Scoped<'gc>, rhs: &Record<'gc>) -> bool {
        let Some(rhs) = rhs.cast::<Self>() else {
            return false;
        };
        this.vec.len() == rhs.vec.len()
            && this
                .vec
                .iter()
                .zip(rhs.vec.iter())
                .all(|(a, b)| a.get() == b.get())
    }

    fn equal_hash<'gc>(
        this: &Self::Scoped<'gc>,
        recursive: &mut IndexSet<Value<'gc>>,
        hasher: &mut dyn std::hash::Hasher,
    ) {
        hasher.write_usize(this.vec.len());
        for val in this.vec.iter() {
            val.get()
                .equal_hash_inner(recursive, &mut DynHasher(hasher));
        }
    }
}

/// A vector of values
#[derive(Clone, Trace)]
pub struct Vector<'gc>(pub(crate) Embedded<'gc, VecInner<'static>>);

impl<'gc> Vector<'gc> {
    pub fn immutable(scope: &GcScope<'gc>, vec: Vec<Value<'gc>>) -> Self {
        Self::new(scope, vec, false)
    }

    pub fn mutable(scope: &GcScope<'gc>, vec: Vec<Value<'gc>>) -> Self {
        Self::new(scope, vec, true)
    }

    fn new(scope: &GcScope<'gc>, vec: Vec<Value<'gc>>, mutable: bool) -> Self {
        let vec = value_slots(scope, vec);
        Self(Embedded::new(scope, VecInner { vec, mutable }))
    }

    pub fn get(&self, index: usize) -> Option<Value<'gc>> {
        self.0.vec.get(index).map(ValueSlot::get)
    }

    pub fn first(&self) -> Option<Value<'gc>> {
        self.get(0)
    }

    pub fn last(&self) -> Option<Value<'gc>> {
        self.0.vec.last().map(ValueSlot::get)
    }

    // TODO: Add more convenience functions here
    pub fn to_list(&self, scope: &GcScope<'gc>) -> Value<'gc> {
        value_slots_to_list(scope, &self.0.vec)
    }

    pub fn clone_inner_vec(&self) -> Vec<Value<'gc>> {
        self.0.vec.iter().map(ValueSlot::get).collect()
    }

    pub fn iter(&self) -> impl Iterator<Item = Value<'gc>> {
        self.0.vec.iter().map(ValueSlot::get)
    }

    pub fn is_empty(&self) -> bool {
        self.0.vec.is_empty()
    }
}

impl<'gc> TryFrom<Value<'gc>> for Vector<'gc> {
    type Error = Exception;

    fn try_from(value: Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self((&value).try_into()?))
    }
}

impl<'gc> From<&Value<'gc>> for Option<Vector<'gc>> {
    fn from(value: &Value<'gc>) -> Self {
        Some(Vector(value.cast()?))
    }
}

impl<'gc> TryFrom<&Value<'gc>> for Vector<'gc> {
    type Error = Exception;

    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self(value.try_into()?))
    }
}

impl<'gc> From<Vector<'gc>> for Value<'gc> {
    fn from(vec: Vector<'gc>) -> Self {
        Value::from(vec.0)
    }
}

unsafe impl Embeddable for ByteVectorInner {
    type Scoped<'gc> = Self;

    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
        rtd!(scope, ty: ByteVectorInner, name: "bytevector", sealed: true, opaque: true)
    }

    fn fmt(this: &Self, _record: &Record, fmt: &mut Formatter) -> fmt::Result {
        write_bytevec(this, fmt)
    }

    fn equal(this: &Self, rhs: &Record) -> bool {
        let Some(rhs) = rhs.cast::<Self>() else {
            return false;
        };
        *this.vec.read() == *rhs.vec.read()
    }

    fn equal_hash(
        this: &Self,
        _recursive: &mut IndexSet<Value>,
        hasher: &mut dyn std::hash::Hasher,
    ) {
        this.vec.read().hash(&mut DynHasher(hasher))
    }
}

/// A vector of bytes
#[derive(Clone, Trace)]
pub struct ByteVector<'gc>(pub(crate) Embedded<'gc, ByteVectorInner>);

impl<'gc> ByteVector<'gc> {
    pub fn immutable(scope: &GcScope<'gc>, vec: Vec<u8>) -> Self {
        Self::new(scope, vec, false)
    }

    pub fn mutable(scope: &GcScope<'gc>, vec: Vec<u8>) -> Self {
        Self::new(scope, vec, true)
    }

    fn new(scope: &GcScope<'gc>, vec: Vec<u8>, mutable: bool) -> Self {
        let vec = RwLock::new(vec);
        Self(Embedded::new(scope, ByteVectorInner { vec, mutable }))
    }

    pub fn as_slice(&self) -> MappedRwLockReadGuard<'_, [u8]> {
        RwLockReadGuard::map(self.0.vec.read(), |vec| vec.as_slice())
    }

    pub fn as_mut_slice(&self) -> Result<MappedRwLockWriteGuard<'_, [u8]>, Exception> {
        if self.0.mutable {
            Ok(RwLockWriteGuard::map(self.0.vec.write(), |vec| {
                vec.as_mut_slice()
            }))
        } else {
            Err(Exception::error("bytevector is not mutable"))
        }
    }

    pub fn as_mut_vec(&self) -> Result<RwLockWriteGuard<'_, Vec<u8>>, Exception> {
        if self.0.mutable {
            Ok(self.0.vec.write())
        } else {
            Err(Exception::error("bytevector is not mutable"))
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub fn len(&self) -> usize {
        self.0.vec.read().len()
    }

    pub fn clear(&self) -> Result<(), Exception> {
        if self.0.mutable {
            self.0.vec.write().clear();
            Ok(())
        } else {
            Err(Exception::error("bytevector is not mutable"))
        }
    }

    pub fn get(&self, idx: usize) -> Option<u8> {
        self.0.vec.read().get(idx).copied()
    }
}

impl<'gc> Hash for ByteVector<'gc> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.vec.read().hash(state)
    }
}

impl<'gc> PartialEq<[u8]> for ByteVector<'gc> {
    fn eq(&self, rhs: &[u8]) -> bool {
        *self.0.vec.read() == rhs
    }
}

impl<'gc> PartialEq for ByteVector<'gc> {
    fn eq(&self, rhs: &Self) -> bool {
        *self.0.vec.read() == *rhs.0.vec.read()
    }
}

impl<'gc> TryFrom<Value<'gc>> for ByteVector<'gc> {
    type Error = Exception;

    fn try_from(value: Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self((&value).try_into()?))
    }
}

impl<'gc> From<&Value<'gc>> for Option<ByteVector<'gc>> {
    fn from(value: &Value<'gc>) -> Self {
        Some(ByteVector(value.cast()?))
    }
}

impl<'gc> TryFrom<&Value<'gc>> for ByteVector<'gc> {
    type Error = Exception;

    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self(value.try_into()?))
    }
}

impl<'gc> From<ByteVector<'gc>> for Value<'gc> {
    fn from(vec: ByteVector<'gc>) -> Self {
        Value::from(vec.0)
    }
}

pub(crate) fn write_vec<'gc>(
    v: &VecInner<'gc>,
    f: &mut Formatter<'gc, '_>,
) -> Result<(), fmt::Error> {
    write!(f, "#(")?;

    for (i, value) in v.vec.iter().enumerate() {
        if i > 0 {
            write!(f, " ")?;
        }
        f.fmt_value(&value.get())?;
    }

    write!(f, ")")
}

pub(crate) fn write_bytevec(
    v: &ByteVectorInner,
    f: &mut Formatter<'_, '_>,
) -> Result<(), fmt::Error> {
    write!(f, "#vu8(")?;

    let bytes = v.vec.read();
    for (i, byte) in bytes.iter().enumerate() {
        if i > 0 {
            write!(f, " ")?;
        }
        write!(f, "{byte}")?;
    }

    write!(f, ")")
}

fn try_make_range(start: usize, end: usize) -> Result<Range<usize>, Exception> {
    if end < start {
        Err(Exception::error(format!(
            "range end {end} is less than start {start}",
        )))
    } else {
        Ok(start..end)
    }
}

trait Indexer<'gc> {
    type Collection: TryFrom<Value<'gc>, Error = Exception>;

    fn get_len(_: &Self::Collection) -> usize;

    fn get_range(_: &GcScope<'gc>, _: &Self::Collection, _: Range<usize>) -> Self::Collection;

    fn index(
        scope: &GcScope<'gc>,
        from: &Value<'gc>,
        start: Option<usize>,
        end: Option<usize>,
    ) -> Result<Self::Collection, Exception> {
        let collection = Self::Collection::try_from(*from)?;
        let len = Self::get_len(&collection);

        let start = start.unwrap_or(0);
        let end = end.unwrap_or(len);

        let range = try_make_range(start, end)?;
        if range.end > len {
            return Err(Exception::invalid_range(range, len));
        }

        Ok(Self::get_range(scope, &collection, range))
    }
}

struct VectorIndexer;

impl<'gc> Indexer<'gc> for VectorIndexer {
    // type Collection = Gc<RwLock<AlignedVector<Value>>>;
    type Collection = Vector<'gc>;

    fn get_len(vec: &Self::Collection) -> usize {
        vec.0.vec.len()
    }

    fn get_range(
        scope: &GcScope<'gc>,
        vec: &Self::Collection,
        range: Range<usize>,
    ) -> Self::Collection {
        let range = vec.0.vec[range].iter().map(ValueSlot::get);
        Vector::mutable(scope, range.collect())
    }
}

#[define(name = "vector?", lib = "(rnrs base builtins (6))")]
pub fn vector_pred(arg: Value) -> bool {
    arg.is_a::<Vector>()
}

#[define(name = "make-vector", lib = "(rnrs base builtins (6))")]
pub fn make_vector<'gc>(
    scope: &GcScope<'gc>,
    n: usize,
    with: Option<Value<'gc>>,
) -> Result<Vector<'gc>, Exception> {
    let with = with.unwrap_or_else(Value::null);
    Ok(Vector::mutable(
        scope,
        (0..n).map(|_| with).collect::<Vec<_>>(),
    ))
}

#[define(name = "vector", lib = "(rnrs base builtins (6))")]
pub fn vector<'gc>(scope: &GcScope<'gc>, #[rest_args] args: Value<'gc>) -> Vector<'gc> {
    Vector::mutable(scope, iter(&args).collect())
}

#[define(name = "vector-ref", lib = "(rnrs base builtins (6))")]
pub fn vector_ref(vec: Vector, index: usize) -> Result<Value, Exception> {
    vec.0
        .vec
        .get(index)
        .map(ValueSlot::get)
        .ok_or_else(|| Exception::invalid_index(index, vec.0.vec.len()))
}

#[define(name = "vector-length", lib = "(rnrs base builtins (6))")]
pub fn vector_length(vec: Vector) -> usize {
    vec.0.vec.len()
}

#[define(name = "bytevector-length", lib = "(rnrs base builtins (6))")]
pub fn bytevector_len(vec: ByteVector) -> usize {
    vec.0.vec.read().len()
}

#[define(name = "vector-set!", lib = "(rnrs base builtins (6))")]
pub fn vector_set_bang<'gc>(
    scope: &GcScope<'gc>,
    vec: Vector<'gc>,
    index: usize,
    with: Value<'gc>,
) -> Result<(), Exception> {
    if !vec.0.mutable {
        return Err(Exception::error("vector is immutable"));
    }

    let host = vec.0.vec.object();
    vec.0
        .vec
        .get(index)
        .ok_or_else(|| Exception::invalid_index(index, vec.0.vec.len()))?
        .set(scope, host, with);

    Ok(())
}

#[define(name = "vector->list", lib = "(rnrs base builtins (6))")]
pub fn vector_to_list<'gc>(
    scope: &GcScope<'gc>,
    from: Value<'gc>,
    start: Option<usize>,
    end: Option<usize>,
) -> Result<Value<'gc>, Exception> {
    let vec = VectorIndexer::index(scope, &from, start, end)?;
    let vec_read = &vec.0.vec;
    Ok(value_slots_to_list(scope, vec_read))
}

#[define(name = "vector->string", lib = "(rnrs base builtins (6))")]
pub fn vector_to_string<'gc>(
    scope: &GcScope<'gc>,
    from: Value<'gc>,
    start: Option<usize>,
    end: Option<usize>,
) -> Result<String, Exception> {
    let vec = VectorIndexer::index(scope, &from, start, end)?;
    vec.0
        .vec
        .iter()
        .map(ValueSlot::get)
        .map(<Value as TryInto<char>>::try_into)
        .collect::<Result<String, _>>()
}

#[define(name = "vector-copy", lib = "(rnrs base builtins (6))")]
pub fn vector_copy<'gc>(
    scope: &GcScope<'gc>,
    from: Value<'gc>,
    start: Option<usize>,
    end: Option<usize>,
) -> Result<Value<'gc>, Exception> {
    Ok(Value::from(VectorIndexer::index(scope, &from, start, end)?))
}

#[define(name = "vector-copy!", lib = "(rnrs base builtins (6))")]
pub fn vector_copy_to<'gc>(
    scope: &GcScope<'gc>,
    to: Vector<'gc>,
    at: usize,
    from: Value<'gc>,
    start: Option<usize>,
    end: Option<usize>,
) -> Result<(), Exception> {
    let to = &to.0.vec;

    if at >= to.len() {
        return Err(Exception::invalid_index(at, to.len()));
    }

    let copies = VectorIndexer::index(scope, &from, start, end)?;
    let copies = &copies.0.vec;
    if copies.len() + at > to.len() {
        return Err(Exception::invalid_range(at..at + copies.len(), to.len()));
    }

    let host = to.object();
    for (dst, src) in to[at..].iter().zip(copies.iter()) {
        dst.set(scope, host, src.get());
    }

    Ok(())
}

#[define(name = "vector-append", lib = "(rnrs base builtins (6))")]
pub fn vector_append<'gc>(
    scope: &GcScope<'gc>,
    #[rest_args] args: Value<'gc>,
) -> Result<Value<'gc>, Exception> {
    if args.is_null() {
        return Err(Exception::wrong_num_of_var_args(1..usize::MAX, 0));
    }

    let mut appended = Vec::new();
    for arg in iter(&args) {
        let vec: Vector = arg.try_into()?;
        appended.extend(vec.iter());
    }
    Ok(Value::from(Vector::mutable(scope, appended)))
}

#[define(name = "vector-fill!", lib = "(rnrs base builtins (6))")]
pub fn vector_fill<'gc>(
    scope: &GcScope<'gc>,
    vector: Vector<'gc>,
    with: Value<'gc>,
    start: Value<'gc>,
    end: Option<usize>,
) -> Result<(), Exception> {
    let vector = &vector.0.vec;

    let start: usize = start.try_into()?;
    let end = match end {
        Some(end) => end,
        None => vector.len(),
    };

    let range = try_make_range(start, end)?;
    if range.end > vector.len() {
        return Err(Exception::invalid_range(range, vector.len()));
    }

    let host = vector.object();
    for slot in &vector[range] {
        slot.set(scope, host, with)
    }

    Ok(())
}

#[define(name = "native-endianness", lib = "(rnrs bytevectors (6))")]
pub fn native_endianness() -> Symbol {
    #[cfg(target_endian = "little")]
    {
        Symbol::intern("little")
    }
    #[cfg(target_endian = "big")]
    {
        Symbol::intern("big")
    }
}

#[define(name = "bytevector?", lib = "(rnrs bytevectors (6))")]
pub fn bytevector_pred(arg: Value) -> bool {
    arg.is_a::<Embedded<ByteVectorInner>>()
}

#[define(name = "make-bytevector", lib = "(rnrs bytevectors (6))")]
pub fn make_bytevector<'gc>(
    scope: &GcScope<'gc>,
    k: usize,
    fill: Option<u8>,
) -> Result<ByteVector<'gc>, Exception> {
    let fill = fill.unwrap_or(0);
    Ok(ByteVector::mutable(scope, vec![fill; k]))
}

#[define(name = "bytevector-length", lib = "(rnrs bytevectors (6))")]
pub fn bytevector_length(bytevector: ByteVector) -> usize {
    bytevector.len()
}

#[define(name = "bytevector=?", lib = "(rnrs bytevectors (6))")]
pub fn bytevector_equal_pred<'gc>(lhs: ByteVector<'gc>, rhs: ByteVector<'gc>) -> bool {
    lhs == rhs
}

#[define(name = "bytevector-u8-ref", lib = "(rnrs bytevectors (6))")]
pub fn bytevector_u8_ref(bytevector: ByteVector, k: usize) -> Result<u8, Exception> {
    Ok(bytevector
        .get(k)
        .ok_or_else(|| Exception::invalid_index(k, bytevector.len()))?)
}

#[define(name = "bytevector-u8-set!", lib = "(rnrs bytevectors (6))")]
pub fn bytevector_u8_set(bytevector: ByteVector, k: usize, octet: u8) -> Result<(), Exception> {
    let mut slice = bytevector.as_mut_slice()?;
    let len = slice.len();
    *slice
        .get_mut(k)
        .ok_or_else(|| Exception::invalid_index(k, len))? = octet;
    Ok(())
}

#[define(name = "u8-list->bytevector", lib = "(rnrs bytevectors (6))")]
pub fn u8_list_to_bytevector<'gc>(
    scope: &GcScope<'gc>,
    list: List<'gc>,
) -> Result<ByteVector<'gc>, Exception> {
    Ok(ByteVector::mutable(
        scope,
        list.into_iter()
            .map(u8::try_from)
            .collect::<Result<Vec<_>, _>>()?,
    ))
}

#[define(name = "bytevector-push!", lib = "(rnrs bytevectors (6))")]
pub fn bytevector_push(bytevector: ByteVector, byte: u8) -> Result<(), Exception> {
    bytevector.as_mut_vec()?.push(byte);
    Ok(())
}

#[define(name = "bytevector-insert!", lib = "(rnrs bytevectors (6))")]
pub fn bytevector_insert(bytevector: ByteVector, idx: usize, byte: u8) -> Result<(), Exception> {
    let mut bv = bytevector.as_mut_vec()?;
    if idx > bv.len() {
        return Err(Exception::invalid_index(idx, bv.len()));
    } else {
        bv.insert(idx, byte);
    }
    Ok(())
}

#[define(name = "bytevector-take!", lib = "(rnrs bytevectors (6))")]
pub fn bytevector_take<'gc>(
    scope: &GcScope<'gc>,
    bytevector: ByteVector<'gc>,
) -> Result<ByteVector<'gc>, Exception> {
    Ok(ByteVector::mutable(
        scope,
        std::mem::take(&mut *bytevector.as_mut_vec()?),
    ))
}

#[cfg(all(test, feature = "barrier_count", not(feature = "async")))]
mod vector_tests {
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

    #[test]
    pub fn vector_set_triggers_barrier() {
        let setup = "(define x (make-vector 2 0))";
        let code = "(vector-set! x 0 1)";
        assert_eq!(barriers_during(setup, code), 1);
    }

    #[test]
    pub fn vector_fill_triggers_barrier() {
        let setup = "(define x (make-vector 2 0))";
        let code = "(vector-fill! x 2 0 1)";
        assert_eq!(barriers_during(setup, code), 1);
    }

    #[test]
    pub fn vector_copy_triggers_barrier() {
        let setup = "(define x (make-vector 2 0)) (define y (make-vector 2 1))";
        let code = "(vector-copy! x 0 y)";
        assert_eq!(barriers_during(setup, code), 2);
    }
}
