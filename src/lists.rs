//! Scheme pairs and lists.

use std::{
    marker::PhantomData,
    mem::{ManuallyDrop, offset_of},
    num::NonZeroUsize,
    ptr::NonNull,
};

use hashbrown::HashSet;
use scheme_rs_gc::HeapObject;

use crate::{
    exceptions::Exception,
    gc::{Gc, GcScope, Trace, ValueSlot},
    proc::{Application, Args, Execution, Procedure},
    registry::define,
    value::{UnpackedValue, Value, ValueType},
};

#[derive(Trace)]
#[repr(C, align(16))]
pub(crate) struct PairInner<'gc> {
    /// The head of the pair
    pub(crate) car: ValueSlot<'gc>,
    /// The tail of the pair
    pub(crate) cdr: ValueSlot<'gc>,
}

pub(crate) const PAIR_CAR_OFFSET: usize = offset_of!(PairInner<'static>, car);
pub(crate) const PAIR_CDR_OFFSET: usize = offset_of!(PairInner<'static>, cdr);

const _: () = assert!(size_of::<PairInner<'_>>() == 16);
const _: () = assert!(PAIR_CAR_OFFSET == 0 && PAIR_CDR_OFFSET == 8);

/// A pair of Scheme [Values](Value). Has a head (the [car](Pair::car())) and a
/// tail (the [cdr](Pair::cdr())).
pub struct Pair<'gc> {
    /// The car and cdr of the pair. The mutability is stored in the lowest bit
    /// of the pointer
    pub(crate) inner: NonNull<PairInner<'gc>>,
}

impl<'gc> PairInner<'gc> {
    fn alloc(scope: &GcScope<'gc>, car: Value<'gc>, cdr: Value<'gc>) -> NonNull<Self> {
        let inner = unsafe {
            Self {
                car: ValueSlot::new(car),
                cdr: ValueSlot::new(cdr),
            }
        };
        NonNull::new(Gc::into_raw(Gc::new(scope, inner))).unwrap()
    }
}

impl<'gc> Pair<'gc> {
    /// Construct a new mutable Pair from a car and cdr
    pub fn mutable(scope: &GcScope<'gc>, car: Value<'gc>, cdr: Value<'gc>) -> Self {
        Self {
            inner: PairInner::alloc(scope, car, cdr).map_addr(|addr| addr | 1),
        }
    }

    /// Construct a new immutable Pair from a car and cdr
    pub fn immutable(scope: &GcScope<'gc>, car: Value<'gc>, cdr: Value<'gc>) -> Self {
        Self {
            inner: PairInner::alloc(scope, car, cdr),
        }
    }

    pub fn ptr_eq(lhs: &Self, rhs: &Self) -> bool {
        lhs.inner == rhs.inner
    }

    #[inline]
    fn inner_and_mutability(&self) -> (ManuallyDrop<Gc<'gc, PairInner<'gc>>>, bool) {
        let mutable = self.inner.as_ptr() as usize & 1 == 1;
        let inner = ManuallyDrop::new(unsafe {
            Gc::from_raw(
                self.inner
                    .map_addr(|raw| NonZeroUsize::new_unchecked(raw.get() & !1))
                    .as_ptr(),
            )
        });
        (inner, mutable)
    }

    /// Extract the car (aka the head) from the Pair.
    pub fn car(&self) -> Value<'gc> {
        let (inner, _) = self.inner_and_mutability();
        inner.car.get()
    }

    /// Alias for [`car`](Pair::car())
    pub fn head(&self) -> Value<'gc> {
        self.car()
    }

    /// Extract the cdr (aka the tail) from the Pair.
    pub fn cdr(&self) -> Value<'gc> {
        let (inner, _) = self.inner_and_mutability();
        inner.cdr.get()
    }

    /// Alias for [`cdr`](Pair::cdr())
    pub fn tail(&self) -> Value<'gc> {
        self.cdr()
    }

    /// Set the car of the Pair. Returns an error if pair is immutable.
    pub fn set_car(&self, scope: &GcScope<'gc>, new_car: Value<'gc>) -> Result<(), Exception> {
        let (inner, mutable) = self.inner_and_mutability();
        if mutable {
            inner.car.set(scope, inner.object(), new_car);
            Ok(())
        } else {
            Err(Exception::error("pair is not mutable"))
        }
    }

    /// Set the cdr of the Pair. Returns an error if pair is immutable.
    pub fn set_cdr(&self, scope: &GcScope<'gc>, new_cdr: Value<'gc>) -> Result<(), Exception> {
        let (inner, mutable) = self.inner_and_mutability();
        if mutable {
            inner.cdr.set(scope, inner.object(), new_cdr);
            Ok(())
        } else {
            Err(Exception::error("pair is not mutable"))
        }
    }
}

unsafe impl<'gc> Trace for Pair<'gc> {
    fn needs_finalize() -> bool {
        false
    }

    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            visitor(HeapObject::from_data(
                self.inner
                    .map_addr(|addr| NonZeroUsize::new_unchecked(addr.get() & !1)),
            ))
        }
    }

    unsafe fn finalize(&mut self) {}
}

impl<'gc> Clone for Pair<'gc> {
    fn clone(&self) -> Self {
        Self { inner: self.inner }
    }
}

impl<'gc> From<Pair<'gc>> for (Value<'gc>, Value<'gc>) {
    fn from(value: Pair<'gc>) -> Self {
        (value.car(), value.cdr())
    }
}

pub struct PairRef<'gc, 'a> {
    pub(crate) inner: ManuallyDrop<Pair<'gc>>,
    pub(crate) phantom: PhantomData<&'a (Value<'gc>, Value<'gc>)>,
}

impl<'gc> PairRef<'gc, '_> {
    pub fn car(&self) -> Value<'gc> {
        // Temporary: see Pair::car.
        let (inner, _) = self.inner.inner_and_mutability();
        inner.car.get()
    }

    pub fn cdr(&self) -> Value<'gc> {
        // Temporary: see Pair::cdr.
        let (inner, _) = self.inner.inner_and_mutability();
        inner.cdr.get()
    }
}

/// A proper list.
///
/// Conversion to this type guarantees that a type is a proper list and allows
/// for fast retrieval of the length or any individual element of the list.
///
/// # Performance
///
/// This is done by copying the list into a `Vec`, which can be a quite
/// expensive operation, so only use this if you need all elements of the list.
pub struct List<'gc> {
    head: Value<'gc>,
    items: Vec<Value<'gc>>,
}

impl<'gc> List<'gc> {
    pub fn new(scope: &GcScope<'gc>, items: Vec<Value<'gc>>) -> Self {
        let mut head = Value::null();
        for item in items.iter().rev() {
            head = Value::cons(scope, *item, head);
        }
        Self { head, items }
    }

    pub fn as_slice(&self) -> &[Value<'gc>] {
        self.items.as_slice()
    }

    pub fn into_vec(self) -> Vec<Value<'gc>> {
        self.items
    }

    pub fn len(&self) -> usize {
        self.items.len() - 1
    }

    pub fn is_empty(&self) -> bool {
        self.items.len() == 1
    }
}

impl<'gc> IntoIterator for List<'gc> {
    type Item = Value<'gc>;
    type IntoIter = std::vec::IntoIter<Value<'gc>>;

    fn into_iter(self) -> Self::IntoIter {
        self.items.into_iter()
    }
}

impl<'gc> From<List<'gc>> for Value<'gc> {
    fn from(value: List<'gc>) -> Self {
        value.head
    }
}

impl<'gc> From<&Value<'gc>> for Option<List<'gc>> {
    fn from(value: &Value<'gc>) -> Self {
        let mut seen = HashSet::new();
        let mut cdr = *value;
        let mut items = Vec::new();
        while !cdr.is_null() {
            if !seen.insert(cdr) {
                return None;
            }
            let (car, new_cdr) = cdr.cast()?;
            items.push(car);
            cdr = new_cdr;
        }
        Some(List {
            head: *value,
            items,
        })
    }
}

impl<'gc> TryFrom<&Value<'gc>> for List<'gc> {
    type Error = Exception;

    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        value
            .cast::<List>()
            .ok_or_else(|| Exception::error("value is not a proper list"))
    }
}

impl<'gc> TryFrom<Value<'gc>> for List<'gc> {
    type Error = Exception;

    fn try_from(value: Value<'gc>) -> Result<Self, Self::Error> {
        (&value).try_into()
    }
}

/// An iterator over the elements of a scheme list, fetching each element with
/// car/cdr. Iteration ends at the first non-pair value.
pub struct ListIterator<'gc> {
    curr: Value<'gc>,
}

impl<'gc> Iterator for ListIterator<'gc> {
    type Item = Value<'gc>;

    fn next(&mut self) -> Option<Value<'gc>> {
        let pair = self.curr.cast::<Pair>()?;
        let car = pair.car();
        self.curr = pair.cdr();
        Some(car)
    }
}

/// Iterate over the elements of a scheme list without collecting them.
pub fn iter<'gc>(list: &Value<'gc>) -> ListIterator<'gc> {
    ListIterator { curr: *list }
}

/// Split a list at index `at`, returning the first `at` elements as a newly
/// allocated list along with the remainder. The remainder shares structure
/// with the input list.
pub fn split_list<'gc>(
    scope: &GcScope<'gc>,
    list: Value<'gc>,
    at: usize,
) -> Result<(Value<'gc>, Value<'gc>), Exception> {
    if at == 0 {
        return Ok((Value::null(), list));
    }
    let pair: Pair = list.try_to()?;
    let (prefix, tail) = split_list(scope, pair.cdr(), at - 1)?;
    Ok((
        Value::from(Pair::immutable(scope, pair.car(), prefix)),
        tail,
    ))
}

/// Convert a slice of values to a proper list
pub fn slice_to_list<'gc>(scope: &GcScope<'gc>, items: &[Value<'gc>]) -> Value<'gc> {
    match items {
        [] => Value::null(),
        [head, tail @ ..] => Value::from(Pair::immutable(scope, *head, slice_to_list(scope, tail))),
    }
}

pub fn value_slots_to_list<'gc>(scope: &GcScope<'gc>, values: &[ValueSlot<'gc>]) -> Value<'gc> {
    values.iter().rev().fold(Value::null(), |tail, v| {
        Value::from(Pair::immutable(scope, v.get(), tail))
    })
}

pub fn list_to_vec<'gc>(curr: &Value<'gc>, out: &mut Vec<Value<'gc>>) {
    match &*curr.unpacked_ref() {
        UnpackedValue::Pair(pair) => {
            let (car, cdr) = pair.clone().into();
            out.push(car);
            list_to_vec(&cdr, out);
        }
        UnpackedValue::Null => (),
        _ => out.push(*curr),
    }
}

pub fn list_to_vec_with_null<'gc>(curr: &Value<'gc>, out: &mut Vec<Value<'gc>>) {
    match &*curr.unpacked_ref() {
        UnpackedValue::Pair(pair) => {
            let (car, cdr) = pair.clone().into();
            out.push(car);
            list_to_vec_with_null(&cdr, out);
        }
        _ => out.push(*curr),
    }
}

pub fn is_list<'gc>(curr: &Value<'gc>, seen: &mut HashSet<Value<'gc>>) -> bool {
    if curr.is_null() {
        return true;
    }

    if !seen.insert(*curr) {
        return false;
    }

    let Some(curr) = curr.cast::<Pair>() else {
        return false;
    };

    is_list(&curr.cdr(), seen)
}

#[define(name = "list?", lib = "(rnrs base builtins (6))")]
pub fn list_pred(arg: Value) -> bool {
    is_list(&arg, &mut HashSet::default())
}

#[define(name = "list", lib = "(rnrs base builtins (6))")]
pub fn list<'gc>(scope: &GcScope<'gc>, #[rest_args] args: Value<'gc>) -> Value<'gc> {
    // Rebuild the rest args as a fresh mutable list:
    fn rebuild<'gc>(scope: &GcScope<'gc>, args: &Value<'gc>) -> Value<'gc> {
        match args.cast::<Pair>() {
            Some(pair) => Value::from(Pair::mutable(
                scope,
                pair.car(),
                rebuild(scope, &pair.cdr()),
            )),
            None => Value::null(),
        }
    }
    rebuild(scope, &args)
}

#[define(name = "cons", lib = "(rnrs base builtins (6))")]
pub fn cons<'gc>(
    scope: &GcScope<'gc>,
    car: Value<'gc>,
    cdr: Value<'gc>,
    _: &mut Execution<'gc>,
) -> Pair<'gc> {
    Pair::mutable(scope, car, cdr)
}

#[define(name = "car", lib = "(rnrs base builtins (6))")]
pub fn car<'gc>(val: Pair<'gc>, _: &mut Execution<'gc>) -> Value<'gc> {
    val.car()
}

#[define(name = "cdr", lib = "(rnrs base builtins (6))")]
pub fn cdr<'gc>(val: Pair<'gc>, _: &mut Execution<'gc>) -> Value<'gc> {
    val.cdr()
}

#[define(name = "set-car!", lib = "(rnrs mutable-pairs (6))")]
pub fn set_car<'gc>(
    scope: &GcScope<'gc>,
    pair: Pair<'gc>,
    val: Value<'gc>,
) -> Result<(), Exception> {
    pair.set_car(scope, val)?;
    Ok(())
}

#[define(name = "set-cdr!", lib = "(rnrs mutable-pairs (6))")]
pub fn set_cdr<'gc>(
    scope: &GcScope<'gc>,
    pair: Pair<'gc>,
    val: Value<'gc>,
) -> Result<(), Exception> {
    pair.set_cdr(scope, val)?;
    Ok(())
}

#[define(name = "length", lib = "(rnrs base builtins (6))")]
pub fn length_builtin(arg: Value) -> Result<usize, Exception> {
    length(&arg)
}

pub fn length(arg: &Value) -> Result<usize, Exception> {
    let mut length = 0usize;
    let mut arg = *arg;
    loop {
        arg = {
            match &*arg.unpacked_ref() {
                UnpackedValue::Pair(pair) => pair.cdr(),
                UnpackedValue::Null => break,
                _ => return Err(Exception::error("list must be proper")),
            }
        };
        length += 1;
    }
    Ok(length)
}

#[define(name = "list->vector", lib = "(rnrs base builtins (6))")]
pub fn list_to_vector<'gc>(scope: &GcScope<'gc>, List { items, .. }: List<'gc>) -> Value<'gc> {
    Value::new(scope, items)
}

#[define(name = "list->string", lib = "(rnrs base builtins (6))")]
pub fn list_to_string<'gc>(List { items, .. }: List<'gc>) -> Result<String, Exception> {
    items.into_iter().map(char::try_from).collect()
}

pub(crate) fn append<'gc>(
    scope: &GcScope<'gc>,
    list: &Value<'gc>,
    tail: Value<'gc>,
) -> Result<Value<'gc>, Exception> {
    if list.is_null() {
        return Ok(tail);
    }

    let Some(first) = list.cast::<Pair>() else {
        return Err(Exception::error("append: argument must be a proper list"));
    };

    let head = Pair::mutable(scope, first.car(), Value::null());
    let mut last = head.clone();
    let mut cursor = first.cdr();

    while let Some(pair) = cursor.cast::<Pair>() {
        let new = Pair::mutable(scope, pair.car(), Value::null());
        last.set_cdr(scope, Value::from(new.clone()))?;
        last = new;
        cursor = pair.cdr();
    }

    if !cursor.is_null() {
        return Err(Exception::error("append: argument must be a proper list"));
    }

    last.set_cdr(scope, tail)?;

    Ok(Value::from(head))
}

#[define(name = "append", lib = "(rnrs base builtins (6))")]
pub fn append_builtin<'gc>(
    scope: &GcScope<'gc>,
    #[rest_args] lists: Value<'gc>,
) -> Result<Value<'gc>, Exception> {
    fn append_lists<'gc>(
        scope: &GcScope<'gc>,
        lists: &Value<'gc>,
    ) -> Result<Value<'gc>, Exception> {
        let Some(pair) = lists.cast::<Pair>() else {
            return Ok(Value::null());
        };
        let cdr = pair.cdr();
        if cdr.is_null() {
            Ok(pair.car())
        } else {
            append(scope, &pair.car(), append_lists(scope, &cdr)?)
        }
    }

    append_lists(scope, &lists)
}

fn split_heads<'gc>(
    scope: &GcScope<'gc>,
    inputs: &Value<'gc>,
) -> Result<Option<(Value<'gc>, Value<'gc>)>, Exception> {
    let Some(inputs) = inputs.cast::<Pair>() else {
        return Ok(Some((Value::null(), Value::null())));
    };
    let input = inputs.car();
    if input.type_of() == ValueType::Null {
        // TODO: Check if the rest are also empty
        return Ok(None);
    }
    let (car, cdr) = input.try_to::<Pair>()?.into();
    let Some((cars, cdrs)) = split_heads(scope, &inputs.cdr())? else {
        return Ok(None);
    };
    Ok(Some((
        Value::from(Pair::immutable(scope, car, cars)),
        Value::from(Pair::immutable(scope, cdr, cdrs)),
    )))
}

/// Append a mapper result to the output list, returning the updated head and
/// tail. The list is built in order with mutable pairs; a null tail means the
/// list is empty.
fn push_map_output<'gc>(
    scope: &GcScope<'gc>,
    head: Value<'gc>,
    tail: Value<'gc>,
    val: Value<'gc>,
) -> (Value<'gc>, Value<'gc>) {
    let new_tail = Value::from(Pair::mutable(scope, val, Value::null()));
    if let Some(tail) = tail.cast::<Pair>() {
        tail.set_cdr(scope, new_tail).unwrap();
        (head, new_tail)
    } else {
        (new_tail, new_tail)
    }
}

#[define(name = "map", lib = "(rnrs base builtins (6))")]
pub fn map<'gc>(
    mapper: Value<'gc>,
    list_1: Value<'gc>,
    #[rest_args] list_n: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let mapper_proc: Procedure = mapper.try_into()?;

    if list_n.is_null() {
        if list_1.type_of() == ValueType::Null {
            return Ok(exec.call_cont([Value::null()]));
        }
        let (car, rest) = list_1.try_to::<Pair>()?.into();
        exec.push_cont([mapper, rest, Value::null(), Value::null()], map1_k);
        return Ok(Application::new(mapper_proc, [car]));
    }

    let inputs = Value::from(Pair::immutable(scope, list_1, list_n));
    let Some((args, next_inputs)) = split_heads(scope, &inputs)? else {
        return Ok(exec.call_cont([Value::null()]));
    };

    exec.push_cont([mapper, next_inputs, Value::null(), Value::null()], mapn_k);
    Ok(Application::new(mapper_proc, Args::from_list(args)))
}

fn map1_k<'gc>(
    env: [Value<'gc>; 4],
    mapped: Value<'gc>,
    exec: &mut Execution<'gc>,
    scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [mapper, input, head, tail] = env;

    let (head, tail) = push_map_output(scope, head, tail, mapped);

    if input.type_of() == ValueType::Null {
        return exec.call_cont([head]);
    }
    match input.try_to::<Pair>() {
        Ok(pair) => {
            let (car, rest) = pair.into();
            let mapper_proc = mapper.cast::<Procedure>().unwrap();
            exec.push_cont([mapper, rest, head, tail], map1_k);
            Application::new(mapper_proc, [car])
        }
        Err(err) => crate::exceptions::raise(err, exec),
    }
}

fn mapn_k<'gc>(
    env: [Value<'gc>; 4],
    mapped: Value<'gc>,
    exec: &mut Execution<'gc>,
    scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [mapper, inputs, head, tail] = env;

    let (head, tail) = push_map_output(scope, head, tail, mapped);

    match split_heads(scope, &inputs) {
        Ok(Some((args, next_inputs))) => {
            let mapper_proc = mapper.cast::<Procedure>().unwrap();
            exec.push_cont([mapper, next_inputs, head, tail], mapn_k);
            Application::new(mapper_proc, Args::from_list(args))
        }
        Ok(None) => exec.call_cont([head]),
        Err(err) => crate::exceptions::raise(err, exec),
    }
}

#[define(name = "zip", lib = "(rnrs base builtins (6))")]
pub fn zip<'gc>(
    scope: &GcScope<'gc>,
    list1: Value<'gc>,
    #[rest_args] listn: Value<'gc>,
) -> Result<Value<'gc>, Exception> {
    fn zip_one<'gc>(
        scope: &GcScope<'gc>,
        list: &Value<'gc>,
        output: &mut Option<Vec<Value<'gc>>>,
    ) -> Result<(), Exception> {
        let List { items, .. } = list.try_to()?;
        if let Some(output) = &output {
            if output.len() != items.len() {
                return Err(Exception::error("lists do not have the same length"));
            }
        } else {
            *output = Some(vec![Value::null(); items.len()]);
        }

        let output = output.as_mut().unwrap();
        for (i, item) in items.into_iter().enumerate() {
            output[i] = Value::cons(scope, item, output[i]);
        }
        Ok(())
    }

    // The lists are processed back to front:
    fn zip_rev<'gc>(
        scope: &GcScope<'gc>,
        lists: &Value<'gc>,
        output: &mut Option<Vec<Value<'gc>>>,
    ) -> Result<(), Exception> {
        let Some(pair) = lists.cast::<Pair>() else {
            return Ok(());
        };
        zip_rev(scope, &pair.cdr(), output)?;
        zip_one(scope, &pair.car(), output)
    }

    let mut output: Option<Vec<Value>> = None;
    zip_rev(scope, &listn, &mut output)?;
    zip_one(scope, &list1, &mut output)?;

    if let Some(output) = output {
        Ok(slice_to_list(scope, &output))
    } else {
        Ok(Value::null())
    }
}

#[cfg(all(test, feature = "barrier_count", not(feature = "async")))]
mod pair_tests {
    use crate::{ast::ImportPolicy, env::TopLevelEnvironment, runtime::Runtime};
    use scheme_rs_gc::barrier_count;

    /// Runs `setup`, then counts the barriers while `code` runs.
    fn barriers_during(setup: &str, code: &str) -> usize {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.eval(
            m,
            ImportPolicy::Allow,
            "(import (rnrs) (rnrs mutable-pairs))",
        )
        .unwrap();
        env.eval(m, ImportPolicy::Allow, setup).unwrap();
        let before = barrier_count();
        env.eval(m, ImportPolicy::Allow, code).unwrap();
        barrier_count() - before
    }

    #[test]
    pub fn set_car_triggers_barrier() {
        let setup = "(define x (cons 1 '(2)))";
        let code = "(set-car! x 2)";
        assert_eq!(barriers_during(setup, code), 1);
    }

    #[test]
    pub fn set_cdr_triggers_barrier() {
        let setup = "(define x (cons 1 '(2)))";
        let code = "(set-cdr! x '(3))";
        assert_eq!(barriers_during(setup, code), 1);
    }
}

#[cfg(all(test, not(feature = "async")))]
mod jit_pair_tests {
    use super::Pair;
    use crate::{env::TopLevelEnvironment, gc::Mutator, runtime::Runtime};

    #[test]
    fn jit_car_cdr_and_argn_edge_cases() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        env.import(m, "(rnrs)").unwrap();

        let eval = |m: &mut Mutator, code: &str| env.eval(m, false, code);

        // Immutable quoted pair
        let out = eval(m, "(equal? (list (car '(1 . 2)) (cdr '(1 . 2))) '(1 2))")
            .unwrap()
            .pop()
            .unwrap();
        m.enter(|scope| assert!(out.read(scope).is_true()));

        // Mutated let binding (CPS reads the Cell before calling car/cdr)
        let out = eval(
            m,
            "(let ((x (cons 1 2))) (set! x (cons 3 4)) (list (car x) (cdr x)))",
        )
        .unwrap()
        .pop()
        .unwrap();
        m.enter(|scope| {
            let p = out.read(scope).cast::<Pair>().unwrap();
            assert_eq!(i64::try_from(p.car()).unwrap(), 3);
            assert_eq!(
                i64::try_from(p.cdr().cast::<Pair>().unwrap().car()).unwrap(),
                4
            );
        });

        // Type errors go through slow path
        assert!(eval(m, "(car '())").is_err());
        assert!(eval(m, "(cdr 42)").is_err());

        // 6-required-arg procedure exercises argn prologue inline extraction
        let out = eval(
            m,
            "((lambda (a b c d e f) (+ (* a 100000) (* b 10000) (* c 1000) (* d 100) (* e 10) f)) 1 2 3 4 5 6)",
        )
        .unwrap()
        .pop()
        .unwrap();
        m.enter(|scope| assert_eq!(i64::try_from(out.read(scope)).unwrap(), 123456));
        assert!(eval(m, "((lambda (a b c d e f) f) 1 2 3 4 5)").is_err());
        assert!(eval(m, "((lambda (a b c d e f) f) 1 2 3 4 5 6 7)").is_err());
    }
}
