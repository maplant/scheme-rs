//! Scheme Procedures.
//!
//! Scheme procedures, more commonly known as [`closures`](https://en.wikipedia.org/wiki/Closure_(computer_programming))
//! as they capture their environment, are the fundamental and only way to
//! transfer control from a Rust context to a Scheme context.
//!
//! # Calling procedures from Rust
//!
//! # Manually creating closures
//!
//! Generally procedures are created in Scheme contexts. However, it is
//! occasionally desirable to create a closure in Rust contexts. This can be
//! done with a bridge function taking `#[env]` parameters and a call to
//! [`Procedure::new`]. The `#[env]` parameters are converted from the vector
//! passed to the `new` function:
//!
//! ```
//! # use scheme_rs::{proc::{Procedure, BridgePtr, Application, ContBarrier, Args},
//! # registry::define, value::Value, exceptions::Exception};
//! #[define]
//! fn closure(
//!     #[env] captured: Value,
//!     barrier: &mut ContBarrier,
//! ) -> Result<Application, Exception> {
//!     Ok(barrier.call_cont(Args::pack([captured])))
//! }
//!
//! # fn main() {
//! let closure = Procedure::new(
//!     [ Value::from(3.1415) ],
//!     closure as BridgePtr,
//! );
//! # }
//! ```
//!
//! By default the environment is immutable. If the environment needs to be
//! modified, a [`Cell`](scheme_rs::value::Cell) can be used:
//!
//! ```
//! # use scheme_rs::{
//! #     proc::{Procedure, BridgePtr, Application, ContBarrier, Args},
//! #     registry::define, value::{Value, Cell},
//! #     exceptions::Exception,
//! #     num::Number,
//! # };
//! #[define]
//! fn next_num(
//!     #[env] cell: Cell,
//!     barrier: &mut ContBarrier,
//! ) -> Result<Application, Exception> {
//!     let curr: Number = cell.get().try_into()?;
//!
//!     // Increment the cell
//!     cell.set(Value::from(curr.clone() + Number::from(1)));
//!
//!     // Return the previous value:
//!     Ok(barrier.call_cont(Args::pack([Value::from(curr)])))
//! }
//!
//! # fn main() {
//! let next_num = Procedure::new(
//!     // Cells must be converted to values:
//!     [ Cell::new(Value::from(3.1415)).into_value() ],
//!     next_num as BridgePtr,
//! );
//! # }
//! ```
//!
//! # Categories of procedures
//!
//! In scheme-rs, procedures can be placed into a few different categories, the
//! most obvious is that procedures are either _user_ functions or
//! [_continuations_](https://en.wikipedia.org/wiki/Continuation). This
//! categorization is mostly transparent to the user.

use crate::{
    cps::PrimOp,
    env::Local,
    exceptions::{Exception, raise},
    gc::{self, Gc, Trace},
    lists::{self, Pair, list_to_vec},
    ports::{BufferMode, Port, Transcoder},
    records::{Embeddable, Embedded},
    registry::BridgeFnDebugInfo,
    runtime::Runtime,
    stack::{SealedStackRecord, StackRecord},
    symbols::Symbol,
    syntax::Span,
    value::Value,
};
use scheme_rs_gc::HeapObject;
use scheme_rs_macros::{define, maybe_async, maybe_await};
use std::{
    alloc::Layout,
    any::Any,
    collections::HashMap,
    fmt,
    mem::{self, MaybeUninit},
    ops::DerefMut,
    ptr::NonNull,
    slice,
    sync::{
        LazyLock,
        atomic::{AtomicUsize, Ordering},
    },
};

/// An opaque pointer to the tail calling convention body of a JIT compiled
/// continuation
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
#[repr(transparent)]
pub struct ReturnAddress(pub(crate) NonNull<u8>);

unsafe impl Send for ReturnAddress {}
unsafe impl Sync for ReturnAddress {}

/// An opaque pointer to the tail calling convention body of a JIT compiled
/// user function
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
#[repr(transparent)]
pub struct UserPtr(pub(crate) NonNull<u8>);

unsafe impl Send for UserPtr {}
unsafe impl Sync for UserPtr {}

/// A function pointer to a sync Rust bridge function.
pub type BridgePtr = extern "C" fn(
    proc: Procedure,
    arg1: Value,
    arg2: Value,
    arg3: Value,
    arg4: Value,
    argn: Value,
    barrier: &mut ContBarrier<'_>,
) -> Application;

/// A function pointer to an async Rust bridge function.
#[cfg(feature = "async")]
pub type AsyncBridgePtr = for<'a> fn(
    proc: Procedure,
    arg1: Value,
    arg2: Value,
    arg3: Value,
    arg4: Value,
    argn: Value,
    barrier: &'a mut ContBarrier<'_>,
) -> futures::future::BoxFuture<'a, Application>;

pub const MAX_DIRECT_ARGS: usize = 4;

#[repr(transparent)]
pub struct Args(pub [Value; MAX_DIRECT_ARGS + 1]);

impl Args {
    pub fn pack(args: impl IntoIterator<IntoIter: DoubleEndedIterator<Item = Value>>) -> Self {
        let mut slots = Self::empty();
        let mut args = args.into_iter();
        for slot in slots.0.iter_mut().take(MAX_DIRECT_ARGS) {
            let Some(arg) = args.next() else {
                return slots;
            };
            *slot = arg;
        }
        let mut argn = Value::null();
        while let Some(arg) = args.next_back() {
            argn = Value::from(Pair::immutable(arg, argn));
        }
        slots.0[MAX_DIRECT_ARGS] = argn;
        slots
    }

    pub fn from_slice(args: &[Value]) -> Self {
        Self::pack(args.iter().cloned())
    }

    pub fn empty() -> Self {
        Self([
            Value::undefined(),
            Value::undefined(),
            Value::undefined(),
            Value::undefined(),
            Value::null(),
        ])
    }

    pub fn from_list(mut list: Value) -> Self {
        let mut slots = Self::empty();
        for slot in slots.0.iter_mut().take(MAX_DIRECT_ARGS) {
            let Some(pair) = list.cast::<Pair>() else {
                return slots;
            };
            *slot = pair.car();
            list = pair.cdr();
        }
        slots.0[MAX_DIRECT_ARGS] = list;
        slots
    }

    pub fn into_list(self) -> Value {
        let Self([arg1, arg2, arg3, arg4, argn]) = self;
        cons_direct_args([arg1, arg2, arg3, arg4], argn)
    }

    pub fn into_vec(self) -> Vec<Value> {
        let Self([arg1, arg2, arg3, arg4, argn]) = self;
        let mut out = Vec::new();
        for arg in [arg1, arg2, arg3, arg4] {
            if arg.is_undefined() {
                return out;
            }
            out.push(arg);
        }
        list_to_vec(&argn, &mut out);
        out
    }

    pub fn len(&self) -> usize {
        let mut count = 0;
        for arg in &self.0[..MAX_DIRECT_ARGS] {
            if arg.is_undefined() {
                return count;
            }
            count += 1;
        }
        count + lists::iter(&self.0[MAX_DIRECT_ARGS]).count()
    }

    pub fn is_empty(&self) -> bool {
        self.0[0].is_undefined()
    }
}

/// Cons the provided direct argument slots onto `tail`, skipping any that
/// are undefined.
fn cons_direct_args<const N: usize>(direct: [Value; N], tail: Value) -> Value {
    let mut list = tail;
    for arg in direct.into_iter().rev() {
        if !arg.is_undefined() {
            list = Value::from(Pair::immutable(arg, list));
        }
    }
    list
}

impl Default for Args {
    fn default() -> Self {
        Self::empty()
    }
}

pub type KnownFnPtr0 = extern "C" fn(error: &mut Value) -> Value;
pub type KnownFnPtr1 = extern "C" fn(Value, error: &mut Value) -> Value;
pub type KnownFnPtr2 = extern "C" fn(Value, Value, error: &mut Value) -> Value;
pub type KnownFnPtr3 = extern "C" fn(Value, Value, Value, error: &mut Value) -> Value;

#[derive(Copy, Clone, Debug)]
pub enum KnownFunc {
    Known0x1(KnownFnPtr0),
    Known1x0(KnownFnPtr1),
    Known1x1(KnownFnPtr1),
    Known2x0(KnownFnPtr2),
    Known2x1(KnownFnPtr2),
    Known3x0(KnownFnPtr3),
    Known3x1(KnownFnPtr3),
}

impl KnownFunc {
    fn apply(self, args: Args, barrier: &mut ContBarrier<'_>) -> Application {
        let expected = self.num_args();
        if args.0[..expected].iter().any(Value::is_undefined) || !args.0[expected].is_undefined() {
            return raise(
                Exception::wrong_num_of_args(expected, args.len()).into(),
                barrier,
            );
        }
        let Args([arg1, arg2, arg3, _, _]) = args;
        let mut error = Value::undefined();
        let res = match self {
            Self::Known0x1(func) => func(&mut error),
            Self::Known1x0(func) | Self::Known1x1(func) => func(arg1, &mut error),
            Self::Known2x0(func) | Self::Known2x1(func) => func(arg1, arg2, &mut error),
            Self::Known3x0(func) | Self::Known3x1(func) => func(arg1, arg2, arg3, &mut error),
        };
        if res.is_undefined() {
            raise(error, barrier)
        } else if self.returns_value() {
            barrier.call_cont(Args::pack([res]))
        } else {
            barrier.call_cont(Args::empty())
        }
    }

    pub(crate) fn returns_value(&self) -> bool {
        matches!(
            self,
            Self::Known0x1(_) | Self::Known1x1(_) | Self::Known2x1(_) | Self::Known3x1(_)
        )
    }

    /// The number of arguments the function takes.
    pub fn num_args(&self) -> usize {
        match self {
            Self::Known0x1(_) => 0,
            Self::Known1x0(_) | Self::Known1x1(_) => 1,
            Self::Known2x0(_) | Self::Known2x1(_) => 2,
            Self::Known3x0(_) | Self::Known3x1(_) => 3,
        }
    }

    pub(crate) fn cast_to_usize(&self) -> usize {
        match self {
            Self::Known0x1(ptr) => *ptr as usize,
            Self::Known1x0(ptr) => *ptr as usize,
            Self::Known1x1(ptr) => *ptr as usize,
            Self::Known2x0(ptr) => *ptr as usize,
            Self::Known2x1(ptr) => *ptr as usize,
            Self::Known3x0(ptr) => *ptr as usize,
            Self::Known3x1(ptr) => *ptr as usize,
        }
    }

    pub(crate) fn matches_args(&self, num: usize) -> bool {
        match self {
            Self::Known0x1(_) => num == 0,
            Self::Known1x0(_) | Self::Known1x1(_) => num == 1,
            Self::Known2x0(_) | Self::Known2x1(_) => num == 2,
            Self::Known3x0(_) | Self::Known3x1(_) => num == 3,
        }
    }
}

#[derive(Copy, Clone, Debug)]
pub(crate) enum FuncPtr {
    /// A function defined in Rust
    Bridge(BridgePtr),
    #[cfg(feature = "async")]
    /// An async function defined in Rust
    AsyncBridge(AsyncBridgePtr),
    /// A JIT compiled user function: its tail callable body
    User(UserPtr),
    /// A known function
    Known(KnownFunc),
}

impl From<BridgePtr> for FuncPtr {
    fn from(ptr: BridgePtr) -> Self {
        Self::Bridge(ptr)
    }
}

#[cfg(feature = "async")]
impl From<AsyncBridgePtr> for FuncPtr {
    fn from(ptr: AsyncBridgePtr) -> Self {
        Self::AsyncBridge(ptr)
    }
}

#[repr(C, align(16))]
pub(crate) struct ProcedureInner {
    /// Fuction pointer to the body of the procecure.
    pub(crate) func: FuncPtr,
    /// Whether or not this function is a variable transformer.
    pub(crate) is_variable_transformer: bool,
    /// Debug information for this function. Only applicable if the function is
    /// a user function, i.e. not a continuation.
    pub(crate) debug_info: Option<&'static ProcDebugInfo>,
    /// Number of environmental variables used by the procedure.
    pub(crate) num_envs: usize,
    /// Pointer to the first environmental variable.
    pub(crate) env: [Value; 0],
}

impl ProcedureInner {
    /// Allocate a new rooted ProcedureInner.
    pub(crate) fn new_rooted(
        env: impl ExactSizeIterator<Item = Value>,
        func: FuncPtr,
        is_variable_transformer: bool,
        debug_info: Option<&'static ProcDebugInfo>,
    ) -> Gc<Self> {
        let num_envs = env.len();

        let (layout, env_offset) =
            Layout::from_size_align(Self::env_offset(), mem::align_of::<Self>())
                .unwrap()
                .extend(Layout::array::<Value>(num_envs).unwrap())
                .unwrap();

        let layout = layout.pad_to_align();

        let proc = unsafe {
            let proc = HeapObject::alloc_layout(layout).cast::<Self>();

            proc.write(Self {
                func,
                is_variable_transformer,
                debug_info,
                num_envs,
                env: [],
            });

            let env_ptr = proc.byte_add(env_offset).cast::<Value>().as_ptr();

            // Write the environment
            let mut written = 0;
            for (i, env) in env.enumerate().take(num_envs) {
                env_ptr.add(i).write(env);
                written += 1;
            }

            // Write undefineds if the iterator lied about its length and we
            // came up short
            while written < num_envs {
                env_ptr.add(written).write(Value::undefined());
                written += 1;
            }

            proc
        };

        Gc { ptr: proc }
    }

    pub(crate) fn env(&self) -> &[Value] {
        unsafe { slice::from_raw_parts(self.env_ptr(), self.num_envs) }
    }

    pub(crate) fn env_mut(&mut self) -> &mut [Value] {
        unsafe { slice::from_raw_parts_mut(self.env_ptr_mut(), self.num_envs) }
    }

    pub(crate) fn env_ptr(&self) -> *const Value {
        &self.env as *const Value
    }

    pub(crate) fn env_ptr_mut(&mut self) -> *mut Value {
        &mut self.env as *mut Value
    }

    pub(crate) const fn env_offset() -> usize {
        mem::offset_of!(Self, env)
    }
}

unsafe impl Trace for ProcedureInner {
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        for env in self.env() {
            unsafe {
                env.visit_children(visitor);
            }
        }
    }

    unsafe fn finalize(&mut self) {
        for env in self.env_mut() {
            unsafe {
                env.finalize();
            }
        }
    }
}

#[cfg(feature = "async")]
async fn apply_async_bridge(
    proc: Procedure,
    func: AsyncBridgePtr,
    args: Args,
    barrier: &mut ContBarrier<'_>,
) -> Application {
    let Args([arg1, arg2, arg3, arg4, argn]) = args;
    (func)(proc, arg1, arg2, arg3, arg4, argn, barrier).await
}

fn apply_bridge(
    proc: Procedure,
    func: BridgePtr,
    args: Args,
    barrier: &mut ContBarrier,
) -> Application {
    let Args([arg1, arg2, arg3, arg4, argn]) = args;
    (func)(proc, arg1, arg2, arg3, arg4, argn, barrier)
}

impl Procedure {
    /// Apply the arguments to the procedure, returning the next application.
    #[maybe_async]
    pub(crate) fn apply(self, args: Args, barrier: &mut ContBarrier<'_>) -> Application {
        match self.0.func {
            FuncPtr::Bridge(sbridge) => apply_bridge(self, sbridge, args, barrier),
            #[cfg(feature = "async")]
            FuncPtr::AsyncBridge(abridge) => apply_async_bridge(self, abridge, args, barrier).await,
            FuncPtr::User(addr) => Runtime::handle().enter_jit_user(addr, self, args, barrier),
            FuncPtr::Known(known) => known.apply(args, barrier),
        }
    }

    #[cfg(feature = "async")]
    /// Attempt to call the function, and throw an error if is async
    pub(crate) fn apply_sync(self, args: Args, barrier: &mut ContBarrier) -> Application {
        match self.0.func {
            FuncPtr::Bridge(sbridge) => apply_bridge(self, sbridge, args, barrier),
            FuncPtr::AsyncBridge(_) => raise(
                Exception::error("attempt to apply async function in a sync-only context").into(),
                barrier,
            ),
            FuncPtr::User(addr) => Runtime::handle().enter_jit_user(addr, self, args, barrier),
            FuncPtr::Known(known) => known.apply(args, barrier),
        }
    }
}

impl fmt::Debug for ProcedureInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Some(debug_info) = self.debug_info else {
            return write!(f, "(<lambda> . unknown)");
        };

        write!(f, "({}", debug_info.name)?;

        if let Some((last, args)) = debug_info.args.split_last() {
            for arg in args {
                write!(f, " {arg}")?;
            }
            if debug_info.is_variadic {
                write!(f, " .")?;
            }
            write!(f, " {last}")?;
        }

        write!(f, ") at {}", debug_info.location)
    }
}

/// The runtime representation of a scheme Procedure. Contains a function
/// pointer to the body of the procedure as well as a reference to all of the
/// environmental variables used in its body.
#[derive(Clone, Trace)]
#[repr(transparent)]
pub struct Procedure(pub(crate) Gc<ProcedureInner>);

impl Procedure {
    #[allow(private_bounds)]
    /// Creates a new procedure. `func` must be a [`BridgePtr`] or an
    /// `AsyncBridgePtr` if `async` is enabled.
    pub fn new(
        env: impl IntoIterator<IntoIter: ExactSizeIterator, Item = Value>,
        func: impl Into<FuncPtr>,
    ) -> Self {
        Self::with_debug_info(env, func.into(), None)
    }

    pub(crate) fn with_debug_info(
        env: impl IntoIterator<IntoIter: ExactSizeIterator, Item = Value>,
        func: FuncPtr,
        debug_info: Option<&'static ProcDebugInfo>,
    ) -> Self {
        let proc_inner = ProcedureInner::new_rooted(env.into_iter(), func, false, debug_info);

        unsafe {
            gc::unroot(&proc_inner);
        }

        Self(proc_inner)
    }

    pub fn to_variable_transformer(&self) -> Self {
        let proc_inner = ProcedureInner::new_rooted(
            self.env().iter().cloned(),
            self.0.func,
            true,
            self.0.debug_info,
        );

        unsafe {
            gc::unroot(&proc_inner);
        }

        Self(proc_inner)
    }

    /// Borrow the environment slice of this procedure.
    pub fn env(&self) -> &[Value] {
        self.0.env()
    }

    /// Return the debug information associated with procedure, if it exists.
    pub fn get_debug_info(&self) -> Option<&'static ProcDebugInfo> {
        self.0.debug_info
    }

    pub fn is_variable_transformer(&self) -> bool {
        self.0.is_variable_transformer
    }

    #[allow(private_bounds)]
    pub fn call_with_cont<A, const N: usize>(
        &self,
        args: Args,
        env: [Value; N],
        cont: impl IntoRustContinuation<A, N>,
        barrier: &mut ContBarrier<'_>,
    ) -> Application {
        for env in env.into_iter() {
            barrier.call_stack.push(env);
        }
        barrier.call_stack.push(Value::from(cont.into_rust_cont()));
        Application::new(self.clone(), args)
    }

    /// Applies `args` to the procedure and returns the values it evaluates to.
    #[maybe_async]
    pub fn call(
        &self,
        args: &[Value],
        barrier: &mut ContBarrier<'_>,
    ) -> Result<Vec<Value>, Exception> {
        maybe_await!(Application::new(self.clone(), Args::from_slice(args)).eval(barrier))
    }

    #[cfg(feature = "async")]
    pub fn call_sync(
        &self,
        args: &[Value],
        barrier: &mut ContBarrier<'_>,
    ) -> Result<Vec<Value>, Exception> {
        Application::new(self.clone(), Args::from_slice(args)).eval_sync(barrier)
    }

    pub(crate) fn to_primop(&self) -> Option<PrimOp> {
        use crate::{
            lists::{append_builtin, car, cdr, cons, list},
            num::{add, div, is_eq, is_greater, is_greater_eq, is_less, is_less_eq, mul, sub},
            proc::{BridgePtr, FuncPtr::Bridge},
            strings::{
                is_string_eq, is_string_greater, is_string_greater_eq, is_string_less,
                is_string_less_eq,
            },
            value::{not, null_pred, pair_pred},
        };
        use std::ptr::fn_addr_eq;

        const PRIMOP_TAB: &[(BridgePtr, PrimOp)] = &[
            (add, PrimOp::Add),
            (sub, PrimOp::Sub),
            (mul, PrimOp::Mul),
            (div, PrimOp::Div),
            (is_eq, PrimOp::Equal),
            (is_greater, PrimOp::Greater),
            (is_greater_eq, PrimOp::GreaterEqual),
            (is_less, PrimOp::Less),
            (is_less_eq, PrimOp::LessEqual),
            (is_string_eq, PrimOp::StrEqual),
            (is_string_greater, PrimOp::StrGreater),
            (is_string_greater_eq, PrimOp::StrGreaterEqual),
            (is_string_less, PrimOp::StrLess),
            (is_string_less_eq, PrimOp::StrLessEqual),
            (list, PrimOp::List),
            (append_builtin, PrimOp::Append),
            (cons, PrimOp::Cons),
            (car, PrimOp::Car),
            (cdr, PrimOp::Cdr),
            (not, PrimOp::Not),
            (null_pred, PrimOp::IsNull),
            (pair_pred, PrimOp::IsPair),
        ];

        let Bridge(ptr) = self.0.func else {
            return None;
        };

        for (builtin, primop) in PRIMOP_TAB.iter().copied() {
            // These function pointer comparisons are guaranteed to be meaningful since
            // they are returned from a store.
            if fn_addr_eq(ptr, builtin) {
                return Some(primop);
            }
        }

        None
    }

    pub(crate) fn to_known(&self) -> Option<KnownFunc> {
        match self.0.func {
            FuncPtr::Known(known) => Some(known),
            _ => None,
        }
    }
}

fn halt(_env: [Value; 0], args: Rest, _barrier: &mut ContBarrier) -> Application {
    Application::halt_ok(Args::from_list(args.0))
}

impl fmt::Debug for Procedure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl PartialEq for Procedure {
    fn eq(&self, rhs: &Procedure) -> bool {
        Gc::ptr_eq(&self.0, &rhs.0)
    }
}

#[repr(C, u8)]
pub(crate) enum OpType {
    ReturnAddr(ReturnAddress) = 0,
    Proc(Procedure),
    HaltOk,
    HaltErr,
}

/// An application of a function to a given set of values.
#[repr(C)]
pub struct Application {
    pub(crate) op: OpType,
    pub(crate) args: Args,
}

impl Application {
    pub fn new(op: Procedure, args: Args) -> Self {
        Self {
            op: OpType::Proc(op),
            args,
        }
    }

    pub fn halt_ok(args: Args) -> Self {
        Self {
            op: OpType::HaltOk,
            args,
        }
    }

    pub fn halt_err(arg: Value) -> Self {
        Self {
            op: OpType::HaltErr,
            args: Args::pack([arg]),
        }
    }

    /// Evaluate the application - and all subsequent application - until all that
    /// remains are values. This is the main trampoline of the evaluation engine.
    #[maybe_async]
    pub fn eval(mut self, barrier: &mut ContBarrier<'_>) -> Result<Vec<Value>, Exception> {
        loop {
            let Application { op, args } = self;
            self = match op {
                OpType::Proc(proc) => maybe_await!(proc.apply(args, barrier)),
                OpType::ReturnAddr(ret) => Runtime::handle().enter_jit_cont(ret, args, barrier),
                OpType::HaltOk => return Ok(args.into_vec()),
                OpType::HaltErr => {
                    let Args([err, _, _, _, _]) = args;
                    return Err(Exception(err));
                }
            };
        }
    }

    #[cfg(feature = "async")]
    /// Just like [eval] but throws an error if we encounter an async function.
    pub fn eval_sync(mut self, barrier: &mut ContBarrier) -> Result<Vec<Value>, Exception> {
        loop {
            let Application { op, args } = self;
            self = match op {
                OpType::Proc(proc) => proc.apply_sync(args, barrier),
                OpType::ReturnAddr(ret) => Runtime::handle().enter_jit_cont(ret, args, barrier),
                OpType::HaltOk => return Ok(args.into_vec()),
                OpType::HaltErr => {
                    let Args([err, _, _, _, _]) = args;
                    return Err(Exception(err));
                }
            };
        }
    }
}

pub trait IntoApplication {
    fn into_application(self, barrier: &mut ContBarrier) -> Application;
}

impl IntoApplication for Application {
    fn into_application(self, _barrier: &mut ContBarrier) -> Application {
        self
    }
}

impl IntoApplication for () {
    fn into_application(self, barrier: &mut ContBarrier) -> Application {
        barrier.call_cont(Args::pack([]))
    }
}

impl<A, B> IntoApplication for (A, B)
where
    Value: From<A>,
    Value: From<B>,
{
    fn into_application(self, barrier: &mut ContBarrier) -> Application {
        barrier.call_cont(Args::pack([Value::from(self.0), Value::from(self.1)]))
    }
}

impl<A, B, C> IntoApplication for (A, B, C)
where
    Value: From<A>,
    Value: From<B>,
    Value: From<C>,
{
    fn into_application(self, barrier: &mut ContBarrier) -> Application {
        barrier.call_cont(Args::pack([
            Value::from(self.0),
            Value::from(self.1),
            Value::from(self.2),
        ]))
    }
}

impl<T, E> IntoApplication for Result<T, E>
where
    T: IntoApplication,
    Value: From<E>,
{
    fn into_application(self, barrier: &mut ContBarrier) -> Application {
        match self {
            Ok(val) => val.into_application(barrier),
            Err(err) => raise(err.into(), barrier),
        }
    }
}

impl<T> IntoApplication for T
where
    Value: From<T>,
{
    fn into_application(self, barrier: &mut ContBarrier) -> Application {
        barrier.call_cont(Args::pack([Value::from(self)]))
    }
}

/// A continuation derived from a Rust function
#[derive(Copy, Clone, Trace, Embeddable)]
#[scheme(name = "%rust-continuation", sealed = true, opaque = true)]
pub(crate) struct RustContinuation(#[trace(skip)] fn(Args, &mut ContBarrier<'_>) -> Application);

pub(crate) trait IntoRustContinuation<A, const N: usize> {
    fn into_rust_cont(self) -> RustContinuation;
}

/// Type to declare that a Rust continuation is variadic
pub struct Rest(pub Value);

const fn assert_non_capturing<F>() {
    assert!(
        size_of::<F>() == 0,
        "a Rust continuation must be convertible to a function pointer"
    );
}

impl<F, R, const N: usize> IntoRustContinuation<(), N> for F
where
    F: Fn([Value; N], &mut ContBarrier) -> R + Send + Sync + 'static,
    R: IntoApplication + 'static,
{
    fn into_rust_cont(self) -> RustContinuation {
        const {
            assert_non_capturing::<F>();
        }

        RustContinuation(|args, barrier: &mut ContBarrier<'_>| {
            let env = barrier.pop_env_n::<N>();
            if !args.0[0].is_undefined() {
                return raise(Exception::wrong_num_of_args(0, args.len()).into(), barrier);
            }
            (unsafe { mem::conjure_zst::<F>() })(env, barrier).into_application(barrier)
        })
    }
}

impl<F, R, const N: usize> IntoRustContinuation<(Rest,), N> for F
where
    F: Fn([Value; N], Rest, &mut ContBarrier) -> R + Send + Sync + 'static,
    R: IntoApplication + 'static,
{
    fn into_rust_cont(self) -> RustContinuation {
        const {
            assert_non_capturing::<F>();
        }

        RustContinuation(|args, barrier: &mut ContBarrier<'_>| {
            let env = barrier.pop_env_n::<N>();
            (unsafe { mem::conjure_zst::<F>() })(env, Rest(args.into_list()), barrier)
                .into_application(barrier)
        })
    }
}

macro_rules! count {
    () => {
        0usize
    };

    ($head:ident, $( $tail:ident, )*) => {
        1 + count!($($tail,)*)
    };
}

macro_rules! direct_args {
    ($args:ident, $barrier:ident; $( $t:ident )*) => {{
        let expected = count!($( $t, )*);
        let direct = expected.min(MAX_DIRECT_ARGS);
        let required_present = $args.0[..direct].iter().all(|arg| !arg.is_undefined());

        let no_extra = if expected < MAX_DIRECT_ARGS {
            $args.0[expected].is_undefined()
        } else {
            lists::iter(&$args.0[MAX_DIRECT_ARGS]).count() == expected - MAX_DIRECT_ARGS
        };

        if !required_present || !no_extra {
            return raise(
                Exception::wrong_num_of_args(expected, $args.len()).into(),
                $barrier,
            );
        }

        direct_args!(@extract $args; $( $t )*)
    }};

    (@extract $args:ident; $t1:ident) => {{
        let Args([arg1, ..]) = $args;
        [arg1]
    }};

    (@extract $args:ident; $t1:ident $t2:ident) => {{
        let Args([arg1, arg2, ..]) = $args;
        [arg1, arg2]
    }};

    (@extract $args:ident; $t1:ident $t2:ident $t3:ident) => {{
        let Args([arg1, arg2, arg3, ..]) = $args;
        [arg1, arg2, arg3]
    }};

    (@extract $args:ident; $t1:ident $t2:ident $t3:ident $t4:ident) => {{
        let Args([arg1, arg2, arg3, arg4, _]) = $args;
        [arg1, arg2, arg3, arg4]
    }};

    (@extract $args:ident; $t1:ident $t2:ident $t3:ident $t4:ident $t5:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        let arg5 = argn.cast::<Pair>().unwrap().car();
        [arg1, arg2, arg3, arg4, arg5]
    }};
}

macro_rules! direct_args_rest {
    ($args:ident, $barrier:ident; $( $t:ident )*) => {{
        let expected = count!($( $t, )*);
        let direct = expected.min(MAX_DIRECT_ARGS);

        let required_present = $args.0[..direct].iter().all(|arg| !arg.is_undefined())
            && (expected <= MAX_DIRECT_ARGS
                || lists::iter(&$args.0[MAX_DIRECT_ARGS]).count() >= expected - MAX_DIRECT_ARGS);

        if !required_present {
            return raise(
                Exception::wrong_num_of_args(expected, $args.len()).into(),
                $barrier,
            );
        }

        direct_args_rest!(@extract $args; $( $t )*)
    }};

    (@extract $args:ident; $t1:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        ([arg1], cons_direct_args([arg2, arg3, arg4], argn))
    }};

    (@extract $args:ident; $t1:ident $t2:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        ([arg1, arg2], cons_direct_args([arg3, arg4], argn))
    }};

    (@extract $args:ident; $t1:ident $t2:ident $t3:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        ([arg1, arg2, arg3], cons_direct_args([arg4], argn))
    }};

    (@extract $args:ident; $t1:ident $t2:ident $t3:ident $t4:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        ([arg1, arg2, arg3, arg4], argn)
    }};

    (@extract $args:ident; $t1:ident $t2:ident $t3:ident $t4:ident $t5:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        let pair = argn.cast::<Pair>().unwrap();
        ([arg1, arg2, arg3, arg4, pair.car()], pair.cdr())
    }};
}

macro_rules! impl_rust_cont {
    ( $( $arg:ident ),* ) => {
        impl<F, R, $( $arg, )* const N: usize> IntoRustContinuation<($($arg,)*), N> for F
        where
            F: Fn([Value; N], $( $arg, )* &mut ContBarrier) -> R + Send + Sync + 'static,
            R: IntoApplication + 'static,
        $(
            Value: TryInto<$arg>,
            <Value as TryInto<$arg>>::Error: Into<Value>,
        )*
        {
            fn into_rust_cont(self) -> RustContinuation {
                const {
                    assert_non_capturing::<F>();
                }

                RustContinuation(|args, barrier: &mut ContBarrier<'_>| {
                    let env = barrier.pop_env_n::<N>();
                    let values = direct_args!(args, barrier; $( $arg )*);
                    let mut values = values.into_iter();
                    (unsafe { mem::conjure_zst::<F>() })(
                        env,
                        $(
                            match <Value as TryInto<$arg>>::try_into(values.next().unwrap()) {
                                Ok(val) => val,
                                Err(err) => return raise(err.into(), barrier),
                            },
                        )*
                        barrier
                    ).into_application(barrier)
                })
            }
        }

        impl<F, R, $( $arg, )* const N: usize> IntoRustContinuation<($($arg,)* Rest), N> for F
        where
            F: Fn([Value; N], $( $arg, )* Rest) -> R + Send + Sync + 'static,
            R: IntoApplication + 'static,
        $(
            Value: TryInto<$arg>,
            <Value as TryInto<$arg>>::Error: Into<Value>,
        )*
        {
            fn into_rust_cont(self) -> RustContinuation {
                const {
                    assert_non_capturing::<F>();
                }

                RustContinuation(|args, barrier: &mut ContBarrier<'_>| {
                    let env = barrier.pop_env_n::<N>();
                    let (values, rest) = direct_args_rest!(args, barrier; $( $arg )*);
                    let mut values = values.into_iter();
                    (unsafe { mem::conjure_zst::<F>() })(
                        env,
                        $(
                            match <Value as TryInto<$arg>>::try_into(values.next().unwrap()) {
                                Ok(val) => val,
                                Err(err) => return raise(err.into(), barrier),
                            },
                        )*
                        Rest(rest)
                    ).into_application(barrier)
                })
            }
        }
    }
}

impl_rust_cont!(T1);
impl_rust_cont!(T1, T2);
impl_rust_cont!(T1, T2, T3);
impl_rust_cont!(T1, T2, T3, T4);
impl_rust_cont!(T1, T2, T3, T4, T5);

/// Debug information associated with a procedure, including its name, argument
/// names, and source location.
// TODO: We need to add a field for number of required arguments so that we can
// distinguish optional arguments in bridge functions
#[derive(Debug)]
pub struct ProcDebugInfo {
    /// The name of the function.
    pub name: Symbol,
    /// Named arguments for the function.
    pub args: Vec<Local>,
    /// Whether or not the function is variadic.
    pub is_variadic: bool,
    /// Location of the function definition
    pub location: Span,
    /// Documentation captured from the function definition.
    pub docs: Option<String>,
}

impl ProcDebugInfo {
    pub fn new(
        name: Option<Symbol>,
        args: Vec<Local>,
        is_variadic: bool,
        location: Span,
    ) -> &'static Self {
        Box::leak(Box::new(Self {
            name: name.unwrap_or_else(|| Symbol::intern("<lambda>")),
            args,
            location,
            is_variadic,
            docs: None,
        }))
    }

    pub fn from_bridge_fn(name: &'static str, debug_info: BridgeFnDebugInfo) -> &'static Self {
        Box::leak(Box::new(Self {
            name: Symbol::intern(name),
            args: debug_info
                .args
                .iter()
                .map(|arg| Local::gensym_with_name(Symbol::intern(arg)))
                .collect(),
            is_variadic: debug_info.is_variadic,
            location: Span {
                line: debug_info.line,
                column: debug_info.column as usize,
                offset: debug_info.offset,
                file: std::sync::Arc::from(debug_info.file.to_string()),
            },
            docs: (!debug_info.docs.is_empty()).then(|| debug_info.docs.to_string()),
        }))
    }
}

#[define(name = "apply", lib = "(rnrs base builtins (6))")]
pub fn apply(proc: Procedure, #[rest_args] args: Value) -> Result<Application, Exception> {
    Ok(Application::new(proc, Args::from_list(splice_last(args)?)))
}

/// Flatten the last element of a list with its own elements, i.e.
/// `(a b (c d))` becomes `(a b c d)`.
fn splice_last(args: Value) -> Result<Value, Exception> {
    let Some(pair) = args.cast::<Pair>() else {
        return Err(Exception::wrong_num_of_args(2, 1));
    };
    let cdr = pair.cdr();
    if cdr.is_null() {
        Ok(pair.car())
    } else {
        Ok(Value::from(Pair::immutable(pair.car(), splice_last(cdr)?)))
    }
}

////////////////////////////////////////////////////////////////////////////////
//
// Continuation barriers
//

#[cfg(feature = "async")]
type Param<'a> = &'a mut (dyn Any + Send + Sync);

#[cfg(not(feature = "async"))]
type Param<'a> = &'a mut dyn Any;

/// A continuation barrier. Escape procedures created within a continuation
/// barrier cannot be called within another barrier.
///
/// This structure also contains the dynamic state of the running program
/// including winders, exception handlers, continuation marks, and parameters.
pub struct ContBarrier<'a> {
    /// The id of the barrier. Checked when calling an escape procedure
    id: usize,
    /// The active dynamic state
    state: DynState,
    /// The active call stack for the program
    pub(crate) call_stack: StackRecord,
    /// The active installed mutable parameters
    params: HashMap<Symbol, Param<'a>>,
    /// The application returned from the evaluation
    ///
    /// # Safety:
    ///
    /// `out` will be uninitialized unless we have immediately returned from a
    /// JIT function, in which case it will contain a value. All of the places
    /// in which that occurs are on the scheme-rs side and we immediately take
    /// the value afterwards.
    pub(crate) out: MaybeUninit<Application>,
}

static NEXT_BARRIER_ID: AtomicUsize = AtomicUsize::new(0);

impl<'a> ContBarrier<'a> {
    pub fn new() -> Self {
        let mut this = Self {
            id: NEXT_BARRIER_ID.fetch_add(1, Ordering::Relaxed),
            state: DynState::default(),
            call_stack: StackRecord::alloc(None),
            params: HashMap::new(),
            out: MaybeUninit::uninit(),
        };

        // The call stack always contains a top-level halt continuation:
        this.push_cont([], halt);

        this
    }

    #[inline]
    pub fn apply(&mut self, app: Application) {
        self.out.write(app);
    }

    pub fn save(&mut self) -> CapturedContinuation {
        CapturedContinuation {
            id: self.id,
            state: self.state.clone(),
            call_stack: self.call_stack.seal(),
        }
    }

    pub fn add_param(
        &mut self,
        key: impl Into<Symbol>,
        #[cfg(feature = "async")] val: &'a mut (impl Any + Send + Sync),
        #[cfg(not(feature = "async"))] val: &'a mut impl Any,
    ) {
        self.params.insert(key.into(), val);
    }

    pub fn get_param<'b>(&'b mut self, key: impl Into<Symbol>) -> Option<Param<'b>> {
        self.params.get_mut(&key.into()).map(|v| v.deref_mut())
    }

    pub fn get_params_disjoint<'b, const N: usize>(
        &'b mut self,
        keys: [&Symbol; N],
    ) -> [Option<Param<'b>>; N] {
        self.params
            .get_disjoint_mut(keys)
            .map(|v| v.map(|v| v.deref_mut()))
    }

    pub fn iter_params<'b>(&'b mut self) -> impl Iterator<Item = (Symbol, Param<'b>)> {
        self.params.iter_mut().map(|(k, v)| (*k, v.deref_mut()))
    }

    /// Constructs a child barrier from the current barrier, extracting an array
    /// of parameters that are not automatically passed onto the child.
    pub fn child_barrier<'b, 'c, const N: usize>(
        &'b mut self,
        params: [impl Into<Symbol>; N],
    ) -> ([Option<Param<'b>>; N], ContBarrier<'c>)
    where
        'b: 'c,
    {
        let param_to_index = params
            .into_iter()
            .enumerate()
            .map(|(idx, param)| (param.into(), idx))
            .collect::<HashMap<_, _>>();
        let mut params = [const { None }; N];
        let mut child_barrier = ContBarrier::from(self.save());
        for (key, value) in self.params.iter_mut() {
            let value = value.deref_mut();
            if let Some(idx) = param_to_index.get(key) {
                params[*idx] = Some(value);
            } else {
                child_barrier.params.insert(*key, value);
            }
        }
        (params, child_barrier)
    }

    /*

    #[cfg(feature = "continuation-marks")]
    pub(crate) fn current_marks(&self, tag: Symbol) -> Vec<Value> {
        self.cont_stack
            .frames
            .iter()
            .rev()
            .map(|frame| &frame.marks)
            .flat_map(|marks| marks.get(&tag).cloned())
            .collect()
    }

    #[cfg(feature = "continuation-marks")]
    pub(crate) fn set_continuation_mark(&mut self, tag: Symbol, val: Value) {
        self.cont_stack
            .frames
            .last_mut()
            .unwrap()
            .marks
            .insert(tag, val);
    }

    */

    // TODO: We should certainly try to optimize these functions. Linear
    // searching isn't _great_, although in practice I can't imagine this stack
    // will ever get very large.

    pub fn current_exception_handler(&self) -> Option<Procedure> {
        self.state
            .dyn_stack
            .iter()
            .rev()
            .find_map(|elem| match elem {
                DynStackElem::ExceptionHandler(proc) => Some(proc.clone()),
                _ => None,
            })
    }

    pub fn current_input_port(&self) -> Port {
        static STDIN: LazyLock<Port> = LazyLock::new(|| {
            Port::new(
                "<stdin>",
                #[cfg(not(feature = "async"))]
                std::io::stdin(),
                #[cfg(feature = "tokio")]
                tokio::io::stdin(),
                BufferMode::Line,
                Some(Transcoder::native()),
            )
        });
        self.state
            .dyn_stack
            .iter()
            .rev()
            .find_map(|elem| match elem {
                DynStackElem::CurrentInputPort(port) => Some(port.clone()),
                _ => None,
            })
            .unwrap_or_else(|| STDIN.clone())
    }

    pub fn current_output_port(&self) -> Port {
        static STDOUT: LazyLock<Port> = LazyLock::new(|| {
            Port::new(
                "<stdout>",
                #[cfg(not(feature = "async"))]
                std::io::stdout(),
                #[cfg(feature = "tokio")]
                tokio::io::stdout(),
                // TODO: Probably should change this to line, but that
                // doesn't play nicely with rustyline
                BufferMode::None,
                Some(Transcoder::native()),
            )
        });
        self.state
            .dyn_stack
            .iter()
            .rev()
            .find_map(|elem| match elem {
                DynStackElem::CurrentOutputPort(port) => Some(port.clone()),
                _ => None,
            })
            .unwrap_or_else(|| STDOUT.clone())
    }

    pub(crate) fn push_dyn_stack(&mut self, elem: DynStackElem) {
        self.state.dyn_stack.push(elem);
    }

    pub(crate) fn pop_dyn_stack(&mut self) -> Option<DynStackElem> {
        self.state.dyn_stack.pop()
    }

    pub(crate) fn dyn_stack_last(&self) -> Option<&DynStackElem> {
        self.state.dyn_stack.last()
    }

    pub(crate) fn dyn_stack_len(&self) -> usize {
        self.state.dyn_stack.len()
    }

    pub(crate) fn dyn_stack_is_empty(&self) -> bool {
        self.state.dyn_stack.is_empty()
    }

    /// Push a Rust continuation onto the current call stack.
    #[allow(private_bounds)]
    pub fn push_cont<A, const N: usize>(
        &mut self,
        env: [Value; N],
        cont: impl IntoRustContinuation<A, N>,
    ) {
        for env in env.into_iter() {
            self.call_stack.push(env);
        }
        self.call_stack.push(Value::from(cont.into_rust_cont()));
    }

    pub fn call_cont(&mut self, args: Args) -> Application {
        let ret_addr = self.call_stack.pop();
        if let Some(ret_addr) = ret_addr.cast::<ReturnAddress>() {
            // Return the JIT continuation to the trampoline. When
            // `become` is stabalized this will no longer be necessary.
            Application {
                op: OpType::ReturnAddr(ret_addr),
                args,
            }
        } else {
            let rust_cont = ret_addr.cast::<Embedded<RustContinuation>>().unwrap();
            (rust_cont.0)(args, self)
        }
    }

    pub(crate) fn pop_env_n<const N: usize>(&mut self) -> [Value; N] {
        let mut env = std::array::from_fn(|_| self.pop_env());
        env.reverse();
        env
    }

    pub(crate) fn pop_env(&mut self) -> Value {
        self.call_stack.pop()
    }

    pub(crate) fn pop_return_address(&mut self) -> Option<ReturnAddress> {
        let top = self.call_stack.top();
        if let Some(ret_addr) = top.cast() {
            let _ = self.call_stack.pop();
            Some(ret_addr)
        } else {
            None
        }
    }
}

impl Default for ContBarrier<'_> {
    fn default() -> Self {
        Self::new()
    }
}

impl<'a, 'b, 'c> From<&'b mut ContBarrier<'a>> for ContBarrier<'c>
where
    'b: 'c,
{
    fn from(value: &'b mut ContBarrier<'a>) -> Self {
        let mut new_barrier = ContBarrier::from(value.save());
        for (key, value) in value.params.iter_mut() {
            new_barrier.params.insert(*key, value.deref_mut());
        }
        new_barrier
    }
}

/// A copy of [`ContBarrier`] without mutable parameters
#[derive(Clone, Trace, Embeddable)]
#[scheme(name = "%captured-continuation", sealed = true, opaque = true)]
pub struct CapturedContinuation {
    id: usize,
    state: DynState,
    call_stack: SealedStackRecord,
}

impl CapturedContinuation {
    pub(crate) fn dyn_stack_get(&self, idx: usize) -> Option<&DynStackElem> {
        self.state.dyn_stack.get(idx)
    }

    pub(crate) fn dyn_stack_len(&self) -> usize {
        self.state.dyn_stack.len()
    }
}

impl From<CapturedContinuation> for ContBarrier<'_> {
    fn from(value: CapturedContinuation) -> Self {
        ContBarrier {
            id: NEXT_BARRIER_ID.fetch_add(1, Ordering::Relaxed),
            state: value.state,
            call_stack: StackRecord::alloc(Some(value.call_stack)),
            params: HashMap::default(),
            out: MaybeUninit::uninit(),
        }
    }
}

#[derive(Clone, Default, Trace)]
pub(crate) struct DynState {
    dyn_stack: Vec<DynStackElem>,
}

impl DynState {
    /// Ports cross a spawn boundary; winders, handlers, and prompts do not.
    #[allow(dead_code)]
    fn spawn_snapshot(&self) -> DynState {
        DynState {
            dyn_stack: self
                .dyn_stack
                .iter()
                .filter(|elem| elem.crosses_spawn())
                .cloned()
                .collect(),
        }
    }
}

#[derive(Clone, PartialEq, Trace)]
pub(crate) enum DynStackElem {
    Prompt(Prompt),
    Winder(Winder),
    ExceptionHandler(Procedure),
    CurrentInputPort(Port),
    CurrentOutputPort(Port),
}

impl DynStackElem {
    #[allow(dead_code)]
    fn crosses_spawn(&self) -> bool {
        matches!(
            self,
            DynStackElem::CurrentInputPort(_) | DynStackElem::CurrentOutputPort(_)
        )
    }
}

pub(crate) fn pop_dyn_stack(
    _env: [Value; 0],
    args: Rest,
    barrier: &mut ContBarrier,
) -> Application {
    barrier.pop_dyn_stack();
    barrier.call_cont(Args::from_list(args.0))
}

/*
#[cfg(feature = "continuation-marks")]
#[define(name = "print-trace", lib = "(scheme-rs tracing (6))")]
pub fn print_trace(barrier: &mut ContBarrier) {
    println!(
        "trace: {:#?}",
        barrier.current_marks(Symbol::intern("trace"))
    );
}
*/

////////////////////////////////////////////////////////////////////////////////
//
// Call with current continuation
//

#[define(
    name = "call-with-current-continuation",
    lib = "(rnrs base builtins (6))"
)]
pub fn call_with_current_continuation(proc: Procedure, barrier: &mut ContBarrier) -> Application {
    let escape_proc = Procedure::new([Value::from(barrier.save())], FuncPtr::Bridge(escape_proc));

    Application::new(proc, Args::pack([Value::from(escape_proc)]))
}

/// Prepare the continuation for call/cc. Clones the continuation environment
/// and creates a closure that calls the appropriate winders.
#[define]
fn escape_proc(
    #[env] new_program_state: Embedded<CapturedContinuation>,
    #[rest_args] args: Value,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    if new_program_state.id != barrier.id {
        return Err(Exception::error("attempt to cross continuation barrier"));
    }

    barrier
        .call_stack
        .reinstate(new_program_state.call_stack.clone());
    barrier.push_cont([args, Value::from(new_program_state)], unwind);

    Ok(barrier.call_cont(Args::pack([])))
}

fn unwind(env: [Value; 2], _args: Rest, barrier: &mut ContBarrier) -> Application {
    let [args, dest_stack_val] = env;
    let dest_stack = dest_stack_val
        .clone()
        .try_to::<Embedded<CapturedContinuation>>()
        .unwrap();
    let dest_stack_read = dest_stack.as_ref();

    while !barrier.dyn_stack_is_empty()
        && (barrier.dyn_stack_len() > dest_stack_read.dyn_stack_len()
            || barrier.dyn_stack_last()
                != dest_stack_read.dyn_stack_get(barrier.dyn_stack_len() - 1))
    {
        match barrier.pop_dyn_stack() {
            None => {
                break;
            }
            Some(DynStackElem::Winder(winder)) => {
                // Call the out winder while unwinding
                barrier.push_cont([args, dest_stack_val], unwind);
                return Application::new(winder.out_thunk, Args::pack([]));
            }
            _ => (),
        };
    }

    // Begin winding
    barrier.push_cont([args, dest_stack_val, Value::from(false)], wind);
    barrier.call_cont(Args::pack([]))
}

fn wind(env: [Value; 3], _args: Rest, barrier: &mut ContBarrier) -> Application {
    let [args, dest_stack_val, winder] = env;
    let dest_stack = dest_stack_val
        .clone()
        .try_to::<Embedded<CapturedContinuation>>()
        .unwrap();
    let dest_stack_read = dest_stack.as_ref();

    if winder.is_true() {
        let winder = winder.try_to::<Embedded<Winder>>().unwrap();
        barrier.push_dyn_stack(DynStackElem::Winder(winder.as_ref().clone()));
    }

    while barrier.dyn_stack_len() < dest_stack_read.dyn_stack_len() {
        match dest_stack_read
            .dyn_stack_get(barrier.dyn_stack_len())
            .cloned()
        {
            None => {
                break;
            }
            Some(DynStackElem::Winder(winder)) => {
                // Call the in winder while winding
                let in_thunk = winder.in_thunk.clone();
                barrier.push_cont([args, dest_stack_val, Value::from(winder)], wind);
                return Application::new(in_thunk, Args::pack([]));
            }
            Some(elem) => barrier.push_dyn_stack(elem),
        }
    }

    barrier.call_cont(Args::from_list(args))
}

#[define(name = "call-with-values", lib = "(rnrs base builtins (6))")]
pub fn call_with_values(
    producer: Procedure,
    consumer: Procedure,
    barrier: &mut ContBarrier,
) -> Application {
    producer.call_with_cont(
        Args::pack([]),
        [Value::from(consumer)],
        |[consumer]: [Value; 1], args: Rest, _: &mut ContBarrier| {
            Application::new(
                consumer.cast::<Procedure>().unwrap(),
                Args::from_list(args.0),
            )
        },
        barrier,
    )
}

////////////////////////////////////////////////////////////////////////////////
//
// Dynamic wind
//

#[derive(Clone, Debug, Trace, PartialEq, Embeddable)]
#[scheme(name = "%winder", sealed = true, opaque = true)]
pub(crate) struct Winder {
    pub(crate) in_thunk: Procedure,
    pub(crate) out_thunk: Procedure,
}

#[define(name = "dynamic-wind", lib = "(rnrs base builtins (6))")]
pub fn dynamic_wind(
    in_thunk: Procedure,
    body_thunk: Procedure,
    out_thunk: Procedure,
    barrier: &mut ContBarrier,
) -> Application {
    // Call the in thunk:
    in_thunk.call_with_cont(
        Args::pack([]),
        [
            Value::from(in_thunk.clone()),
            Value::from(body_thunk),
            Value::from(out_thunk),
        ],
        |[in_thunk, body_thunk, out_thunk]: [Value; 3], _: Rest, barrier: &mut ContBarrier| {
            barrier.push_dyn_stack(DynStackElem::Winder(Winder {
                in_thunk: in_thunk.cast().unwrap(),
                out_thunk: out_thunk.cast().unwrap(),
            }));
            // Call the body thunk:
            body_thunk.cast::<Procedure>().unwrap().call_with_cont(
                Args::pack([]),
                [out_thunk.clone()],
                |[out_thunk]: [Value; 1], args: Rest, barrier: &mut ContBarrier| {
                    // Pop the dyn stack:
                    barrier.pop_dyn_stack();
                    // Save the arguments and call the out thunk:
                    out_thunk.cast::<Procedure>().unwrap().call_with_cont(
                        Args::pack([]),
                        [args.0],
                        |[body_thunk_res]: [Value; 1], _: Rest, barrier: &mut ContBarrier| {
                            barrier.call_cont(Args::from_list(body_thunk_res.clone()))
                        },
                        barrier,
                    )
                },
                barrier,
            )
        },
        barrier,
    )
}

////////////////////////////////////////////////////////////////////////////////
//
// Prompts and delimited continuations
//

#[derive(Clone, PartialEq, Trace)]
pub(crate) struct Prompt {
    tag: Symbol,
    handler: Procedure,
    k: SealedStackRecord,
}

#[derive(Trace, Embeddable)]
#[scheme(name = "%delimited-continuation", sealed = true, opaque = true)]
struct DelimitedContinuation {
    id: usize,
    state: DynState,
    delim_call_stack: Option<SealedStackRecord>,
}

impl DelimitedContinuation {
    pub(crate) fn dyn_stack_get(&self, idx: usize) -> Option<&DynStackElem> {
        self.state.dyn_stack.get(idx)
    }
}

#[define(name = "call-with-prompt", lib = "(prompts)")]
pub fn call_with_prompt(
    tag: Symbol,
    thunk: Procedure,
    handler: Procedure,
    barrier: &mut ContBarrier,
) -> Application {
    let k = barrier.call_stack.seal();
    barrier.push_dyn_stack(DynStackElem::Prompt(Prompt { tag, handler, k }));
    barrier.push_cont([], pop_dyn_stack);
    Application::new(thunk, Args::pack([]))
}

#[define(name = "abort-to-prompt", lib = "(prompts)")]
pub fn abort_to_prompt(
    tag: Symbol,
    #[rest_args] rest_args: Value,
    barrier: &mut ContBarrier,
) -> Application {
    let saved = Value::from(barrier.save());
    barrier.push_cont([rest_args, Value::from(tag), saved], unwind_to_prompt);
    barrier.call_cont(Args::pack([]))
}

fn unwind_to_prompt(env: [Value; 3], _args: Rest, barrier: &mut ContBarrier) -> Application {
    let [args, tag_val, saved_barrier] = env;
    let tag: Symbol = tag_val.clone().try_into().unwrap();

    loop {
        return match barrier.pop_dyn_stack() {
            None => Application::halt_err(Value::from(Exception::error(format!(
                "no prompt tag {tag} found"
            )))),
            Some(DynStackElem::Prompt(Prompt {
                tag: prompt_tag,
                handler,
                k,
            })) if prompt_tag == tag => {
                let saved_barrier = saved_barrier
                    .try_to::<Embedded<CapturedContinuation>>()
                    .unwrap();
                let delimited = DelimitedContinuation {
                    id: saved_barrier.id,
                    state: DynState {
                        dyn_stack: saved_barrier.as_ref().state.dyn_stack
                            [barrier.dyn_stack_len() + 1..]
                            .to_vec(),
                    },
                    delim_call_stack: saved_barrier.call_stack.delimit(&k),
                };
                let delimited_escape_proc = Procedure::new(
                    [Value::from(delimited)],
                    FuncPtr::Bridge(delimited_continuation),
                );
                barrier.call_stack.reinstate(k);
                let args = Value::from(Pair::immutable(Value::from(delimited_escape_proc), args));
                Application::new(handler, Args::from_list(args))
            }
            Some(DynStackElem::Winder(winder)) => {
                barrier.push_cont([args, tag_val, saved_barrier], unwind_to_prompt);
                Application::new(winder.out_thunk, Args::pack([]))
            }
            _ => continue,
        };
    }
}

#[define]
fn delimited_continuation(
    #[env] new_program_state: Embedded<DelimitedContinuation>,
    #[rest_args] rest_args: Value,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    if new_program_state.id != barrier.id {
        return Err(Exception::error("attempt to cross continuation barrier"));
    }

    let caller = barrier.call_stack.seal();
    if let Some(delim_call_stack) = &new_program_state.delim_call_stack {
        barrier
            .call_stack
            .reinstate(delim_call_stack.splice_onto(caller));
    }

    // Restore the captured dynamic stack entries and rewind
    barrier.push_cont(
        [
            rest_args,
            Value::from(new_program_state),
            Value::from(0),
            Value::from(false),
        ],
        wind_delim,
    );
    Ok(barrier.call_cont(Args::pack([])))
}

fn wind_delim(env: [Value; 4], _args: Rest, barrier: &mut ContBarrier) -> Application {
    let [args, dest_stack_val, idx, winder] = env;
    let dest_stack = dest_stack_val
        .clone()
        .try_to::<Embedded<DelimitedContinuation>>()
        .unwrap();
    let mut idx: usize = idx.cast().unwrap();

    if winder.is_true() {
        let winder = winder.try_to::<Embedded<Winder>>().unwrap();
        barrier.push_dyn_stack(DynStackElem::Winder(winder.as_ref().clone()));
    }

    while let Some(elem) = dest_stack.as_ref().dyn_stack_get(idx) {
        idx += 1;

        if let DynStackElem::Winder(winder) = elem {
            barrier.push_cont(
                [
                    args,
                    dest_stack_val,
                    Value::from(idx),
                    Value::from(winder.clone()),
                ],
                wind_delim,
            );
            return Application::new(winder.in_thunk.clone(), Args::pack([]));
        }
        barrier.push_dyn_stack(elem.clone());
    }

    barrier.call_cont(Args::from_list(args))
}
