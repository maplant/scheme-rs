//! Scheme compatible hashtables

use indexmap::IndexSet;
use parking_lot::RwLock;
use scheme_rs_gc::{HeapArray, HeapSlot};
use scheme_rs_macros::{maybe_async, maybe_await};
use std::{
    hash::{DefaultHasher, Hash, Hasher},
    iter::{empty, repeat_with},
    ptr::fn_addr_eq,
    slice,
};

use crate::{
    Either,
    exceptions::Exception,
    gc::{
        GcScope, HeapObject, Mutator, Rooted, RootedType, RootedValue, StaticRoot, Trace, Unscoped,
        ValueSlot, heap_array_with_len,
    },
    proc::{
        Application, BridgePtr, Call, Execution, FuncPtr, Known, KnownFnPtr1, KnownFnPtr2,
        KnownFunc, MaybeAsyncBridgePtr, Procedure, RootedProcedure, apply_outside,
    },
    records::{Embeddable, Embedded},
    registry::define,
    strings::{SchemeString, is_string_eq},
    symbols::{Symbol, symbol_equal_pred},
    value::{Value, eq, equal_pred, eqv},
};

#[derive(Trace)]
struct TableEntry<'gc> {
    key: ValueSlot<'gc>,
    val: ValueSlot<'gc>,
}

impl<'gc> TableEntry<'gc> {
    /// An array of `len` entries: `entries`, then undefined ones.
    fn array(
        scope: &GcScope<'gc>,
        len: usize,
        entries: impl Iterator<Item = (Value<'gc>, Value<'gc>)>,
    ) -> HeapArray<'gc, Self> {
        let undefined = repeat_with(|| (Value::undefined(), Value::undefined()));
        let entries = entries.chain(undefined).map(|(key, val)| unsafe {
            Self {
                key: ValueSlot::new(key),
                val: ValueSlot::new(val),
            }
        });
        heap_array_with_len(scope, len, entries)
    }
}

#[derive(Clone)]
struct IndexEntry {
    slot: usize,
    hash: u64,
}

#[derive(Clone, Default)]
struct Index {
    map: hashbrown::HashTable<IndexEntry>,
    next_free: usize,
    live: usize,
    /// How many times a key got or lost its slot.
    changes: u64,
}

impl Index {
    /// The slots of the keys with this hash.
    fn candidates(&self, hash: u64) -> impl Iterator<Item = usize> {
        self.map
            .iter_hash(hash)
            .filter(move |entry| entry.hash == hash)
            .map(|entry| entry.slot)
    }

    fn replace(&mut self, new: Index) {
        let changes = self.changes + 1;
        *self = Index { changes, ..new };
    }
}

impl IndexEntry {
    pub(crate) fn get_hash(&self) -> u64 {
        self.hash
    }
}

/// The Rust functions behind the procedures of a table. They call no Scheme and do
/// not pause.
#[derive(Copy, Clone)]
struct Builtin {
    hash: HashFn,
    eq: EqFn,
}

type HashFn = for<'gc> fn(&Value<'gc>) -> Result<u64, Exception>;
type EqFn = for<'gc> fn(&Value<'gc>, &Value<'gc>) -> Result<bool, Exception>;

impl Builtin {
    fn new(hash: &Procedure<'_>, eq: &Procedure<'_>) -> Option<Self> {
        Some(Self {
            hash: builtin_hash(hash)?,
            eq: builtin_eq(eq)?,
        })
    }
}

fn builtin_hash(proc: &Procedure<'_>) -> Option<HashFn> {
    const HASHES: [(KnownFnPtr1, HashFn); 6] = [
        (eq_hash, |key| Ok(hash_with(|state| key.eq_hash(state)))),
        (eqv_hash, |key| Ok(hash_with(|state| key.eqv_hash(state)))),
        (equal_hash, |key| Ok(hash_equal(key))),
        (string_hash, |key| Ok(hash_string(&key.try_to()?))),
        (string_ci_hash, |key| Ok(hash_string_ci(&key.try_to()?))),
        (symbol_hash, |key| {
            let symbol: Symbol = key.try_to()?;
            Ok(hash_with(|state| symbol.hash(state)))
        }),
    ];
    let Some(KnownFunc::Known1x1(func)) = proc.to_known() else {
        return None;
    };
    HASHES
        .iter()
        .find_map(|(builtin, hash)| fn_addr_eq(func, *builtin).then_some(*hash))
}

fn builtin_eq(proc: &Procedure<'_>) -> Option<EqFn> {
    const KNOWN: [(KnownFnPtr2, EqFn); 3] = [
        (eq, |lhs, rhs| Ok(lhs.eq(rhs))),
        (eqv, |lhs, rhs| Ok(lhs.eqv(rhs))),
        (equal_pred, |lhs, rhs| Ok(lhs.equal(rhs))),
    ];
    const VARIADIC: [(BridgePtr, EqFn); 2] = [
        (is_string_eq, |lhs, rhs| {
            let (lhs, rhs): (SchemeString, SchemeString) = (lhs.try_to()?, rhs.try_to()?);
            Ok(lhs == rhs)
        }),
        (symbol_equal_pred, |lhs, rhs| {
            let (lhs, rhs): (Symbol, Symbol) = (lhs.try_to()?, rhs.try_to()?);
            Ok(lhs == rhs)
        }),
    ];
    match proc.0.func {
        FuncPtr::Known(KnownFunc::Known2x1(func)) => KNOWN
            .iter()
            .find_map(|(builtin, eq)| fn_addr_eq(func, *builtin).then_some(*eq)),
        FuncPtr::Bridge(func) => VARIADIC
            .iter()
            .find_map(|(builtin, eq)| fn_addr_eq(func, *builtin).then_some(*eq)),
        _ => None,
    }
}

/// The slot of a key in a table, if it has one, after that many changes of the
/// table.
#[derive(Copy, Clone)]
struct Place {
    hash: u64,
    slot: Option<usize>,
    changes: u64,
}

#[derive(Trace, Embeddable)]
#[scheme(name = "hash-table", sealed = true, opaque = true)]
pub(crate) struct HashTableInner<'gc> {
    /// Inner table that keeps track of indexes in to an array.
    /// TODO: Move some of the code to scheme.
    ///
    /// We can't use the std library hashmap since we don't want to bundle the
    /// eq and hash functions with the key Value, so we use hashbrown's
    /// HashTable
    ///
    /// Not held while Scheme runs, nor during a pause, so a thread in a scope can
    /// wait for it.
    #[trace(skip)]
    index: RwLock<Index>,
    entries: HeapSlot<HeapArray<'gc, TableEntry<'gc>>>,
    /// Equivalence function.
    eq: Procedure<'gc>,
    /// Hash function.
    hash: Procedure<'gc>,
    /// `None` if `hash` or `eq` is a procedure of the user.
    #[trace(skip)]
    builtin: Option<Builtin>,
    /// Whether or not the hashtable is mutable
    mutable: bool,
}

impl<'gc> HashTableInner<'gc> {
    fn check_mutable(&self) -> Result<(), Exception> {
        if self.mutable {
            Ok(())
        } else {
            Err(Exception::error("hashtable is immutable"))
        }
    }

    fn find(
        &self,
        index: &Index,
        builtin: Builtin,
        hash: u64,
        key: &Value<'gc>,
    ) -> Result<Place, Exception> {
        let entries = self.entries.get();
        let mut slot = None;
        for candidate in index.candidates(hash) {
            if (builtin.eq)(key, &entries[candidate].key.get())? {
                slot = Some(candidate);
                break;
            }
        }
        Ok(Place {
            hash,
            slot,
            changes: index.changes,
        })
    }

    fn value(&self, place: Place, default: &Value<'gc>) -> Value<'gc> {
        match place.slot {
            Some(slot) => self.entries.get()[slot].val.get(),
            None => *default,
        }
    }

    fn store(
        &self,
        scope: &GcScope<'gc>,
        host: HeapObject,
        index: &mut Index,
        place: Place,
        key: &Value<'gc>,
        val: &Value<'gc>,
    ) {
        match place.slot {
            Some(slot) => {
                let entries = self.entries.get();
                entries[slot].val.set(scope, entries.object(), *val);
            }
            None => self.insert(scope, host, index, place.hash, key, val),
        }
    }

    fn remove(&self, scope: &GcScope<'gc>, index: &mut Index, place: Place) {
        let Some(slot) = place.slot else {
            return;
        };

        if let Ok(entry) = index
            .map
            .find_entry(place.hash, |index_entry| index_entry.slot == slot)
        {
            entry.remove();
        }

        let entries = self.entries.get();
        let entries_host = entries.object();
        entries[slot]
            .key
            .set(scope, entries_host, Value::undefined());
        entries[slot]
            .val
            .set(scope, entries_host, Value::undefined());
        index.live -= 1;
        index.changes += 1;
    }

    fn insert(
        &self,
        scope: &GcScope<'gc>,
        host: HeapObject,
        index: &mut Index,
        hash: u64,
        key: &Value<'gc>,
        val: &Value<'gc>,
    ) {
        if index.next_free == self.entries.get().len() {
            self.grow(scope, host, index)
        }

        let slot = index.next_free;

        let entries = self.entries.get();
        let entries_host = entries.object();
        let next_entry = &entries[slot];
        next_entry.key.set(scope, entries_host, *key);
        next_entry.val.set(scope, entries_host, *val);

        // Insert the new entry, guaranteed to be unique.
        index.map.insert_unique(
            hash,
            IndexEntry {
                slot: index.next_free,
                hash,
            },
            IndexEntry::get_hash,
        );

        index.next_free += 1;
        index.live += 1;
        index.changes += 1;
    }

    pub fn clear(
        &self,
        scope: &GcScope<'gc>,
        host: HeapObject,
        k: Option<usize>,
    ) -> Result<(), Exception> {
        self.check_mutable()?;

        let mut index = self.index.write();

        if let Some(new_size) = k {
            let (new_index, array) = self.rebuild(scope, &Index::default(), new_size);
            index.replace(new_index);
            self.entries.set(scope, host, array);
            return Ok(());
        }

        let entries = self.entries.get();
        let entries_host = entries.object();
        for index_entry in index.map.drain() {
            let slot = index_entry.slot;
            let entry = &entries[slot];
            entry.key.set(scope, entries_host, Value::undefined());
            entry.val.set(scope, entries_host, Value::undefined());
        }

        index.live = 0;
        index.next_free = 0;
        index.changes += 1;

        Ok(())
    }

    pub fn keys(&self) -> Vec<Value<'gc>> {
        let index = self.index.read();
        let entries = self.entries.get();
        index
            .map
            .iter()
            .map(|index_entry| entries[index_entry.slot].key.get())
            .collect()
    }

    pub fn entries(&self) -> (Vec<Value<'gc>>, Vec<Value<'gc>>) {
        let index = self.index.read();
        let entries = self.entries.get();
        index
            .map
            .iter()
            .map(|index_entry| {
                let entry = &entries[index_entry.slot];
                (entry.key.get(), entry.val.get())
            })
            .unzip()
    }

    fn grow(&self, scope: &GcScope<'gc>, host: HeapObject, index: &mut Index) {
        let capacity = self.entries.get().len();
        let new_cap = if capacity > 0 && index.live <= capacity / 2 {
            capacity
        } else {
            (capacity * 2).max(8)
        };
        let (new_index, new_entries) = self.rebuild(scope, index, new_cap);
        index.replace(new_index);
        self.entries.set(scope, host, new_entries);
    }

    fn rebuild(
        &self,
        scope: &GcScope<'gc>,
        index: &Index,
        capacity: usize,
    ) -> (Index, HeapArray<'gc, TableEntry<'gc>>) {
        let capacity = capacity.max(index.live);
        let entries = self.entries.get();
        let live = index.map.len();
        let mut map = hashbrown::HashTable::with_capacity(capacity);

        let copied = index.map.iter().enumerate().map(|(slot, ie)| {
            map.insert_unique(
                ie.hash,
                IndexEntry {
                    slot,
                    hash: ie.hash,
                },
                IndexEntry::get_hash,
            );
            let old = &entries[ie.slot];
            (old.key.get(), old.val.get())
        });
        let array = TableEntry::array(scope, capacity, copied);

        (
            Index {
                map,
                next_free: live,
                live,
                changes: 0,
            },
            array,
        )
    }
}

#[derive(Clone, Trace, Debug)]
pub struct HashTable<'gc>(pub(crate) Embedded<'gc, HashTableInner<'static>>);

impl<'gc> HashTable<'gc> {
    /*
    pub fn new_eq() -> Self {
        todo!()
    }

    pub fn new_eqv() -> Self {
        todo!()
    }

    pub fn new_equal() -> Self {
        todo!()
    }
    */

    pub fn new(scope: &GcScope<'gc>, hash: Procedure<'gc>, eq: Procedure<'gc>) -> Self {
        Self::with_capacity(scope, hash, eq, 0)
    }

    pub fn with_capacity(
        scope: &GcScope<'gc>,
        hash: Procedure<'gc>,
        eq: Procedure<'gc>,
        cap: usize,
    ) -> Self {
        let index = Index {
            map: hashbrown::HashTable::with_capacity(cap),
            next_free: 0,
            live: 0,
            changes: 0,
        };
        Self::from_parts(
            scope,
            index,
            TableEntry::array(scope, cap, empty()),
            hash,
            eq,
            true,
        )
    }

    fn from_parts(
        scope: &GcScope<'gc>,
        index: Index,
        entries: HeapArray<'gc, TableEntry<'gc>>,
        hash: Procedure<'gc>,
        eq: Procedure<'gc>,
        mutable: bool,
    ) -> Self {
        Self(Embedded::new(
            scope,
            HashTableInner {
                index: RwLock::new(index),
                entries: unsafe { HeapSlot::new(entries) },
                builtin: Builtin::new(&hash, &eq),
                eq,
                hash,
                mutable,
            },
        ))
    }

    /// The functions of the table. Only they can run in a scope.
    fn builtin(&self) -> Result<Builtin, Exception> {
        self.0.builtin.ok_or_else(|| {
            Exception::error(
                "a hashtable with procedures of the user cannot be used in a scope: use a \
                 `RootedHashTable`",
            )
        })
    }

    pub fn size(&self) -> usize {
        self.0.index.read().map.len()
    }

    /// Equivalent to `hashtable-ref`.
    ///
    /// This, `set`, `delete` and `contains` fail if the table has procedures of the
    /// user, which cannot run in a scope. A [`RootedHashTable`] works for each table.
    pub fn get(&self, key: &Value<'gc>, default: &Value<'gc>) -> Result<Value<'gc>, Exception> {
        let builtin = self.builtin()?;
        let hash = (builtin.hash)(key)?;
        let index = self.0.index.read();
        let place = self.0.find(&index, builtin, hash, key)?;
        Ok(self.0.value(place, default))
    }

    pub fn set(
        &self,
        scope: &GcScope<'gc>,
        key: &Value<'gc>,
        val: &Value<'gc>,
    ) -> Result<(), Exception> {
        self.0.check_mutable()?;
        let builtin = self.builtin()?;
        let hash = (builtin.hash)(key)?;
        let mut index = self.0.index.write();
        let place = self.0.find(&index, builtin, hash, key)?;
        self.0
            .store(scope, self.0.object(), &mut index, place, key, val);
        Ok(())
    }

    pub fn delete(&self, scope: &GcScope<'gc>, key: &Value<'gc>) -> Result<(), Exception> {
        self.0.check_mutable()?;
        let builtin = self.builtin()?;
        let hash = (builtin.hash)(key)?;
        let mut index = self.0.index.write();
        let place = self.0.find(&index, builtin, hash, key)?;
        self.0.remove(scope, &mut index, place);
        Ok(())
    }

    pub fn contains(&self, key: &Value<'gc>) -> Result<bool, Exception> {
        let builtin = self.builtin()?;
        let hash = (builtin.hash)(key)?;
        let index = self.0.index.read();
        Ok(self.0.find(&index, builtin, hash, key)?.slot.is_some())
    }

    pub fn copy(&self, scope: &GcScope<'gc>, mutable: bool) -> Self {
        let (index, entries) =
            self.0
                .rebuild(scope, &self.0.index.read(), self.0.entries.get().len());
        Self::from_parts(
            scope,
            index,
            entries,
            self.0.hash.clone(),
            self.0.eq.clone(),
            mutable,
        )
    }

    pub fn clear(&self, scope: &GcScope<'gc>, k: Option<usize>) -> Result<(), Exception> {
        self.0.clear(scope, self.0.object(), k)
    }

    pub fn keys(&self) -> Vec<Value<'gc>> {
        self.0.keys()
    }

    pub fn entries(&self) -> (Vec<Value<'gc>>, Vec<Value<'gc>>) {
        self.0.entries()
    }
}

impl RootedType for HashTable<'static> {
    type Scoped<'gc> = HashTable<'gc>;
}

/// A hashtable for Rust code that is outside of a scope. The procedures of the table
/// run without its lock, so they can use the table, and so can other threads.
pub type RootedHashTable = Rooted<HashTable<'static>>;

impl Rooted<HashTable<'static>> {
    /// Equivalent to `hashtable-ref`.
    #[maybe_async]
    pub fn get(
        &self,
        m: &mut Mutator,
        key: &RootedValue,
        default: &RootedValue,
    ) -> Result<RootedValue, Exception> {
        let place = maybe_await!(self.find(m, key))?;
        maybe_await!(self.with_place(m, key, place, |scope, _, table, _, place| {
            table.value(place, &default.read(scope)).root(scope)
        }))
    }

    #[maybe_async]
    pub fn set(
        &self,
        m: &mut Mutator,
        key: &RootedValue,
        val: &RootedValue,
    ) -> Result<(), Exception> {
        self.check_mutable(m)?;
        let place = maybe_await!(self.find(m, key))?;
        maybe_await!(self.store(m, key, place, val))
    }

    #[maybe_async]
    pub fn delete(&self, m: &mut Mutator, key: &RootedValue) -> Result<(), Exception> {
        self.check_mutable(m)?;
        let place = maybe_await!(self.find(m, key))?;
        maybe_await!(
            self.with_place(m, key, place, |scope, _, table, index, place| {
                table.remove(scope, index, place)
            })
        )
    }

    #[maybe_async]
    pub fn contains(&self, m: &mut Mutator, key: &RootedValue) -> Result<bool, Exception> {
        let place = maybe_await!(self.find(m, key))?;
        maybe_await!(self.with_place(m, key, place, |_, _, _, _, place| place.slot.is_some()))
    }

    /// Equivalent to `hashtable-update!`. Another thread can change the table
    /// while `proc` runs.
    #[maybe_async]
    pub fn update(
        &self,
        m: &mut Mutator,
        key: &RootedValue,
        proc: &RootedProcedure,
        default: &RootedValue,
    ) -> Result<(), Exception> {
        self.check_mutable(m)?;
        let place = maybe_await!(self.find(m, key))?;
        let current = maybe_await!(self.with_place(m, key, place, |scope, _, table, _, place| {
            table.value(place, &default.read(scope)).root(scope)
        }))?;
        let updated = maybe_await!(m.call(proc, &[current]))?;
        let updated = updated.first().ok_or_else(wrong_number_of_values)?;
        maybe_await!(self.store(m, key, place, updated))
    }

    fn check_mutable(&self, m: &mut Mutator) -> Result<(), Exception> {
        m.enter(|scope| self.read(scope).0.check_mutable())
    }

    #[maybe_async]
    fn store(
        &self,
        m: &mut Mutator,
        key: &RootedValue,
        place: Place,
        val: &RootedValue,
    ) -> Result<(), Exception> {
        maybe_await!(
            self.with_place(m, key, place, |scope, host, table, index, place| {
                table.store(
                    scope,
                    host,
                    index,
                    place,
                    &key.read(scope),
                    &val.read(scope),
                )
            })
        )
    }

    /// Runs `f` with the lock of the table and the place of the key. Finds the key
    /// again if the table changed after `place` was found.
    #[maybe_async]
    fn with_place<R>(
        &self,
        m: &mut Mutator,
        key: &RootedValue,
        mut place: Place,
        f: impl for<'gc> Fn(&GcScope<'gc>, HeapObject, &HashTableInner<'gc>, &mut Index, Place) -> R,
    ) -> Result<R, Exception> {
        loop {
            let result = m.enter(|scope| {
                let table = self.read(scope);
                let host = table.0.object();
                let mut index = table.0.index.write();
                (index.changes == place.changes)
                    .then(|| f(scope, host, &table.0, &mut index, place))
            });
            if let Some(result) = result {
                return Ok(result);
            }
            place = maybe_await!(self.find_hash(m, key, place.hash))?;
        }
    }

    #[maybe_async]
    fn find(&self, m: &mut Mutator, key: &RootedValue) -> Result<Place, Exception> {
        let hash = m.enter(|scope| {
            let table = self.read(scope);
            match table.0.builtin {
                Some(builtin) => (builtin.hash)(&key.read(scope)).map(Either::Left),
                None => Ok(Either::Right(RootedProcedure::new(
                    scope,
                    table.0.hash.clone(),
                ))),
            }
        })?;
        let hash = match hash {
            Either::Left(hash) => hash,
            Either::Right(hash) => maybe_await!(call1(m, &hash, slice::from_ref(key)))?,
        };
        maybe_await!(self.find_hash(m, key, hash))
    }

    #[maybe_async]
    fn find_hash(&self, m: &mut Mutator, key: &RootedValue, hash: u64) -> Result<Place, Exception> {
        let candidates = m.enter(|scope| {
            let table = self.read(scope);
            let index = table.0.index.read();
            if let Some(builtin) = table.0.builtin {
                return table
                    .0
                    .find(&index, builtin, hash, &key.read(scope))
                    .map(Either::Left);
            }
            let entries = table.0.entries.get();
            let keys: Vec<_> = index
                .candidates(hash)
                .map(|slot| (slot, entries[slot].key.get().root(scope)))
                .collect();
            let eq = RootedProcedure::new(scope, table.0.eq.clone());
            Ok(Either::Right((eq, keys, index.changes)))
        })?;
        let (eq, keys, changes) = match candidates {
            Either::Left(place) => return Ok(place),
            Either::Right(candidates) => candidates,
        };
        let mut slot = None;
        for (candidate, other) in keys {
            if maybe_await!(call1(m, &eq, &[key.clone(), other]))? {
                slot = Some(candidate);
                break;
            }
        }
        Ok(Place {
            hash,
            slot,
            changes,
        })
    }
}

/// Calls a procedure that returns one value.
#[maybe_async]
fn call1<T: Unscoped>(
    m: &mut Mutator,
    proc: &RootedProcedure,
    args: &[RootedValue],
) -> Result<T, Exception> {
    let [result] = maybe_await!(m.call(proc, args))?
        .try_into()
        .map_err(|_| wrong_number_of_values())?;
    m.enter(|scope| T::from_value(scope, result.read(scope)))
}

fn wrong_number_of_values() -> Exception {
    Exception::error("wrong number of values")
}

#[derive(Default, Trace)]
pub struct EqualHashSet<'gc> {
    /// Each value with its hash, so that growth reads no value.
    set: hashbrown::HashTable<(u64, EqualValue<'gc>)>,
}

impl<'gc> EqualHashSet<'gc> {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn insert(&mut self, new_value: Value<'gc>) {
        let hash = hash_equal(&new_value);
        let new_value = EqualValue(new_value);
        self.set
            .entry(
                hash,
                |entry| entry.0 == hash && entry.1 == new_value,
                |entry| entry.0,
            )
            .or_insert((hash, new_value));
    }

    pub fn get(&mut self, val: &Value<'gc>) -> &Value<'gc> {
        let hash = hash_equal(val);
        let is_equal = |entry: &(u64, EqualValue<'gc>)| entry.0 == hash && entry.1.0.equal(val);
        &self.set.find(hash, is_equal).unwrap().1.0
    }
}

unsafe impl StaticRoot for EqualHashSet<'static> {
    type Scoped<'gc> = EqualHashSet<'gc>;
}

#[derive(Clone, Eq, Trace)]
pub struct EqualValue<'gc>(pub Value<'gc>);

impl<'gc> PartialEq for EqualValue<'gc> {
    fn eq(&self, rhs: &Self) -> bool {
        self.0.equal(&rhs.0)
    }
}

impl<'gc> Hash for EqualValue<'gc> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.equal_hash(&mut IndexSet::new(), state)
    }
}

impl<'gc> From<HashTable<'gc>> for Value<'gc> {
    fn from(value: HashTable<'gc>) -> Self {
        Value::from(value.0)
    }
}

impl<'gc> TryFrom<Value<'gc>> for HashTable<'gc> {
    type Error = Exception;

    fn try_from(value: Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self((&value).try_into()?))
    }
}

impl<'gc> From<&Value<'gc>> for Option<HashTable<'gc>> {
    fn from(value: &Value<'gc>) -> Self {
        Some(HashTable(value.cast()?))
    }
}

impl<'gc> TryFrom<&Value<'gc>> for HashTable<'gc> {
    type Error = Exception;

    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self(value.try_into()?))
    }
}

#[define(name = "make-hashtable", lib = "(rnrs hashtables builtins (6))")]
pub fn make_hashtable<'gc>(
    scope: &GcScope<'gc>,
    hash_function: Value<'gc>,
    equiv: Value<'gc>,
    k: Option<usize>,
) -> Result<Value<'gc>, Exception> {
    let hash: Procedure = hash_function.try_into()?;
    let equiv: Procedure = equiv.try_into()?;
    let hashtable = if let Some(k) = k {
        HashTable::with_capacity(scope, hash, equiv, k)
    } else {
        HashTable::new(scope, hash, equiv)
    };
    Ok(Value::from(hashtable))
}

#[define(name = "hashtable?", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_pred(obj: Value) -> bool {
    obj.is_a::<Embedded<HashTableInner>>()
}

#[define(name = "hashtable-size", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_size(hashtable: HashTable) -> usize {
    hashtable.size()
}

#[define(name = "hashtable-ref", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_ref<'gc>(
    hashtable: HashTable<'gc>,
    key: Value<'gc>,
    default: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    if hashtable.0.builtin.is_none() {
        let scope = &exec.scope();
        return Ok(apply_outside(
            scope,
            ref_outside as MaybeAsyncBridgePtr,
            hashtable,
            [key, default],
        ));
    }
    let value = hashtable.get(&key, &default)?;
    Ok(exec.call_cont([value]))
}

#[maybe_async]
#[define]
fn ref_outside(
    m: &mut Mutator,
    #[env] hashtable: RootedHashTable,
    key: RootedValue,
    default: RootedValue,
) -> Result<RootedValue, Exception> {
    maybe_await!(hashtable.get(m, &key, &default))
}

#[define(name = "hashtable-set!", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_set_bang<'gc>(
    scope: &GcScope<'gc>,
    hashtable: HashTable<'gc>,
    key: Value<'gc>,
    obj: Value<'gc>,
) -> Result<Known<'gc, ()>, Exception> {
    if hashtable.0.builtin.is_none() {
        return Ok(Known::Slow(apply_outside(
            scope,
            set_outside as MaybeAsyncBridgePtr,
            hashtable,
            [key, obj],
        )));
    }
    hashtable.set(scope, &key, &obj).map(Known::Done)
}

#[maybe_async]
#[define]
fn set_outside(
    m: &mut Mutator,
    #[env] hashtable: RootedHashTable,
    key: RootedValue,
    obj: RootedValue,
) -> Result<(), Exception> {
    maybe_await!(hashtable.set(m, &key, &obj))
}

#[define(name = "hashtable-delete!", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_delete_bang<'gc>(
    scope: &GcScope<'gc>,
    hashtable: HashTable<'gc>,
    key: Value<'gc>,
) -> Result<Known<'gc, ()>, Exception> {
    if hashtable.0.builtin.is_none() {
        return Ok(Known::Slow(apply_outside(
            scope,
            delete_outside as MaybeAsyncBridgePtr,
            hashtable,
            [key],
        )));
    }
    hashtable.delete(scope, &key).map(Known::Done)
}

#[maybe_async]
#[define]
fn delete_outside(
    m: &mut Mutator,
    #[env] hashtable: RootedHashTable,
    key: RootedValue,
) -> Result<(), Exception> {
    maybe_await!(hashtable.delete(m, &key))
}

#[define(name = "hashtable-contains?", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_contains_pred<'gc>(
    hashtable: HashTable<'gc>,
    key: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    if hashtable.0.builtin.is_none() {
        let scope = &exec.scope();
        return Ok(apply_outside(
            scope,
            contains_outside as MaybeAsyncBridgePtr,
            hashtable,
            [key],
        ));
    }
    let contains = hashtable.contains(&key)?;
    Ok(exec.call_cont([Value::immediate_from(contains)]))
}

#[maybe_async]
#[define]
fn contains_outside(
    m: &mut Mutator,
    #[env] hashtable: RootedHashTable,
    key: RootedValue,
) -> Result<bool, Exception> {
    maybe_await!(hashtable.contains(m, &key))
}

#[maybe_async]
#[define(name = "hashtable-update!", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_update_bang(
    m: &mut Mutator,
    hashtable: RootedHashTable,
    key: RootedValue,
    proc: RootedProcedure,
    default: RootedValue,
) -> Result<(), Exception> {
    maybe_await!(hashtable.update(m, &key, &proc, &default))
}

#[define(name = "hashtable-copy", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_copy<'gc>(
    scope: &GcScope<'gc>,
    hashtable: HashTable<'gc>,
    mutable: Option<bool>,
) -> Result<Value<'gc>, Exception> {
    let mutable = mutable.unwrap_or(false);
    let new_hashtable = hashtable.copy(scope, mutable);
    Ok(Value::from(new_hashtable))
}

#[define(name = "hashtable-clear!", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_clear_bang<'gc>(
    scope: &GcScope<'gc>,
    hashtable: HashTable<'gc>,
    k: Option<usize>,
) -> Result<(), Exception> {
    hashtable.clear(scope, k)
}

#[define(name = "hashtable-keys", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_keys(hashtable: HashTable) -> Vec<Value> {
    hashtable.keys()
}

#[define(name = "hashtable-entries", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_entries<'gc>(hashtable: HashTable<'gc>) -> (Vec<Value<'gc>>, Vec<Value<'gc>>) {
    hashtable.entries()
}

#[define(
    name = "hashtable-equivalence-function",
    lib = "(rnrs hashtables builtins (6))"
)]
pub fn hashtable_equivalence_function(hashtable: HashTable) -> Procedure {
    hashtable.0.eq.clone()
}

#[define(
    name = "hashtable-hash-function",
    lib = "(rnrs hashtables builtins (6))"
)]
pub fn hashtable_hash_function(hashtable: HashTable) -> Procedure {
    hashtable.0.hash.clone()
}

#[define(name = "hashtable-mutable?", lib = "(rnrs hashtables builtins (6))")]
pub fn hashtable_mutable_pred(hashtable: HashTable) -> bool {
    hashtable.0.mutable
}

fn hash_with(hash: impl FnOnce(&mut DefaultHasher)) -> u64 {
    let mut hasher = DefaultHasher::new();
    hash(&mut hasher);
    hasher.finish()
}

fn hash_equal(obj: &Value) -> u64 {
    hash_with(|state| obj.equal_hash(&mut IndexSet::default(), state))
}

fn hash_string(string: &SchemeString) -> u64 {
    hash_with(|state| string.as_str().hash(state))
}

fn hash_string_ci(string: &SchemeString) -> u64 {
    hash_with(|state| {
        // I hope this is okay, otherwise we have to collect the chars to a vec
        state.write_usize(string.len());
        for lowercase in string.chars().flat_map(char::to_lowercase) {
            lowercase.hash(state);
        }
    })
}

#[define(name = "eq-hash", lib = "(rnrs hashtables builtins (6))")]
pub fn eq_hash(obj: Value) -> u64 {
    hash_with(|state| obj.eq_hash(state))
}

#[define(name = "eqv-hash", lib = "(rnrs hashtables builtins (6))")]
pub fn eqv_hash(obj: Value) -> u64 {
    hash_with(|state| obj.eqv_hash(state))
}

#[define(name = "equal-hash", lib = "(rnrs hashtables builtins (6))")]
pub fn equal_hash(obj: Value) -> u64 {
    hash_equal(&obj)
}

#[define(name = "string-hash", lib = "(rnrs hashtables builtins (6))")]
pub fn string_hash(string: SchemeString) -> u64 {
    hash_string(&string)
}

#[define(name = "string-ci-hash", lib = "(rnrs hashtables builtins (6))")]
pub fn string_ci_hash(string: SchemeString) -> u64 {
    hash_string_ci(&string)
}

#[define(name = "symbol-hash", lib = "(rnrs hashtables builtins (6))")]
pub fn symbol_hash(symbol: Symbol) -> u64 {
    hash_with(|state| symbol.hash(state))
}

#[cfg(all(test, not(feature = "async")))]
mod tests {
    use crate::{
        env::TopLevelEnvironment,
        gc::{GcScope, Trace, roots_made},
        hashtables::{EqualHashSet, HashTable, RootedHashTable},
        proc::{Call, RootedProcedure},
        records::{Embeddable, RecordTypeDescriptor, rtd},
        runtime::Runtime,
        value::Value,
    };
    use indexmap::IndexSet;
    use std::{
        hash::Hasher,
        sync::atomic::{AtomicUsize, Ordering},
    };

    static HASHED: AtomicUsize = AtomicUsize::new(0);

    #[derive(Trace)]
    struct CountsHashes;

    unsafe impl Embeddable for CountsHashes {
        type Scoped<'gc> = Self;

        fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
            rtd!(scope, ty: CountsHashes, name: "counts-hashes", sealed: true)
        }

        fn equal_hash<'gc>(_: &Self, _: &mut IndexSet<Value<'gc>>, hasher: &mut dyn Hasher) {
            hasher.write_usize(HASHED.fetch_add(1, Ordering::Relaxed));
        }
    }

    #[test]
    fn a_set_that_grows_does_not_hash_its_values_again() {
        Runtime::handle().mutator().enter(|scope| {
            let mut set = EqualHashSet::new();
            for _ in 0..1000 {
                set.insert(Value::new(scope, CountsHashes));
            }
            assert_eq!(HASHED.load(Ordering::Relaxed), 1000);
        })
    }

    /// How many handles the calls of `uses` make on a table that `make` makes.
    fn handles_during(make: &str, uses: &str) -> usize {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        let code = format!(
            "(import (rnrs))
             (define t {make})
             (hashtable-set! t \"one\" 1)
             (lambda () {uses} (values))"
        );
        let uses = env.eval(m, true, &code).unwrap();
        let uses =
            m.enter(|scope| RootedProcedure::new(scope, uses[0].read(scope).try_into().unwrap()));
        let before = roots_made();
        m.call(&uses, &[]).unwrap();
        roots_made() - before
    }

    const USES: &str = "(hashtable-set! t \"two\" 2)
                        (hashtable-ref t \"two\" #f)
                        (hashtable-contains? t \"one\")
                        (hashtable-delete! t \"one\")";

    #[test]
    fn a_table_with_built_in_procedures_makes_no_handles() {
        for make in [
            "(make-hashtable equal-hash equal?)",
            "(make-hashtable string-hash string=?)",
            "(make-hashtable string-ci-hash equal? 10)",
            "(make-eq-hashtable)",
            "(make-eqv-hashtable)",
            "(hashtable-copy (make-hashtable equal-hash equal?) #t)",
        ] {
            assert_eq!(handles_during(make, USES), 0, "{make}");
        }
        let user = "(make-hashtable equal-hash (lambda (x y) (equal? x y)))";
        assert!(handles_during(user, USES) > 0);
    }

    #[test]
    fn a_table_with_procedures_of_the_user_is_not_used_in_a_scope() {
        let mut m = Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        let code = "(import (rnrs)) (make-hashtable (lambda (k) k) =)";
        let table = env.eval(&mut m, true, code).unwrap();
        let (table, key, val) = m.enter(|scope| {
            let table: HashTable = table[0].read(scope).try_into().unwrap();
            let key = Value::immediate_from(1);
            assert!(table.get(&key, &key).is_err());
            assert!(table.contains(&key).is_err());
            assert!(table.set(scope, &key, &key).is_err());
            assert!(table.delete(scope, &key).is_err());
            let val = Value::immediate_from('v').root(scope);
            (RootedHashTable::new(scope, table), key.root(scope), val)
        });
        table.set(&mut m, &key, &val).unwrap();
        assert!(table.contains(&mut m, &key).unwrap());
        assert_eq!(table.get(&mut m, &key, &key).unwrap(), val);
        table.delete(&mut m, &key).unwrap();
        assert_eq!(table.get(&mut m, &key, &key).unwrap(), key);
    }
}
