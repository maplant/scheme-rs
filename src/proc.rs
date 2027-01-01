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
//! # use scheme_rs::{proc::{Procedure, BridgePtr, Application, Execution, Args},
//! # registry::define, runtime::Runtime, value::Value, exceptions::Exception};
//! #[define]
//! fn closure<'gc>(
//!     #[env] captured: Value<'gc>,
//!     exec: &mut Execution<'gc>,
//! ) -> Result<Application<'gc>, Exception> {
//!     Ok(exec.call_cont([captured]))
//! }
//!
//! # fn main() {
//! # Runtime::handle().mutator().enter(|scope| {
//! let closure = Procedure::new(
//!     scope,
//!     [ Value::new(scope, 3.1415) ],
//!     closure as BridgePtr,
//! );
//! # });
//! # }
//! ```
//!
//! By default the environment is immutable. If the environment needs to be
//! modified, a [`Cell`](scheme_rs::value::Cell) can be used:
//!
//! ```
//! # use scheme_rs::{
//! #     proc::{Procedure, BridgePtr, Application, Execution, Args},
//! #     registry::define, value::{Value, Cell},
//! #     exceptions::Exception,
//! #     num::Number,
//! #     gc::GcScope,
//! #     runtime::Runtime,
//! # };
//! #[define]
//! fn next_num<'gc>(
//!     #[env] cell: Cell<'gc>,
//!     exec: &mut Execution<'gc>,
//!     scope: &GcScope<'gc>,
//! ) -> Result<Application<'gc>, Exception> {
//!     let curr: Number = cell.get().try_into()?;
//!
//!     // Increment the cell
//!     cell.set(scope, Value::new(scope, curr.clone() + Number::from(1)));
//!
//!     // Return the previous value:
//!     Ok(exec.call_cont([Value::new(scope, curr)]))
//! }
//!
//! # fn main() {
//! # Runtime::handle().mutator().enter(|scope| {
//! let next_num = Procedure::new(
//!     scope,
//!     // Cells must be converted to values:
//!     [ Cell::new(scope, Value::new(scope, 3.1415)).into_value() ],
//!     next_num as BridgePtr,
//! );
//! # });
//! # }
//! ```
//!
//! # Categories of procedures
//!
//! In scheme-rs, procedures can be placed into a few different categories, the
//! most obvious is that procedures are either _user_ functions or
//! [_continuations_](https://en.wikipedia.org/wiki/Continuation). This
//! categorization is mostly transparent to the user.

use crate::gc::{Mutator, RootedValue, root_values};
#[cfg(feature = "async")]
use crate::stack::SuspendedStack;

use crate::{
    cps::PrimOp,
    env::Local,
    exceptions::{Exception, raise},
    gc::{Gc, GcScope, Rooted, RootedType, Trace, alloc_init, heap_array, heap_array_with_len},
    lists::{self, Pair, list_to_vec},
    ports::{BufferMode, Port, PortInner, Transcoder},
    records::{Embeddable, Embedded, StaticEmbedded},
    registry::BridgeFnDebugInfo,
    runtime::Runtime,
    stack::{SealedStackRecord, StackRecord},
    symbols::Symbol,
    syntax::Span,
    value::{IntoValue, Value},
};
use scheme_rs_gc::{HeapArray, HeapObject, needs_barrier};
use scheme_rs_macros::{define, runtime_fn};
use std::{
    alloc::Layout,
    fmt,
    iter::once,
    marker::PhantomData,
    mem::{self, MaybeUninit},
    ptr::NonNull,
    slice,
    sync::atomic::{AtomicUsize, Ordering},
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
///
/// It is unsafe because a function with a `&mut Mutator` leaves the scope of `exec`.
/// Only the trampoline may call it.
pub type BridgePtr = for<'gc> unsafe extern "C" fn(
    proc: Procedure<'gc>,
    arg1: Value<'gc>,
    arg2: Value<'gc>,
    arg3: Value<'gc>,
    arg4: Value<'gc>,
    argn: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc>;

/// Resume callback produced by an async bridge after awaiting outside a scope.
#[cfg(feature = "async")]
pub type AsyncResume = Box<dyn for<'gc> FnOnce(&mut Execution<'gc>) -> Application<'gc> + Send>;

/// Wraps an async bridge result into an [`AsyncResume`].
#[cfg(feature = "async")]
pub fn async_resume<T>(res: T) -> AsyncResume
where
    T: for<'gc> IntoApplication<'gc> + Send + 'static,
{
    Box::new(move |exec| res.into_application(exec))
}

/// Async work returned by an async bridge to run outside a GC scope.
#[cfg(feature = "async")]
pub type AsyncPending =
    Box<dyn for<'m> FnOnce(&'m mut Mutator) -> futures::future::BoxFuture<'m, AsyncResume> + Send>;

/// Result of calling an [`AsyncBridgePtr`] from the async trampoline.
#[cfg(feature = "async")]
pub enum AsyncStep<'gc> {
    /// Finished synchronously inside the scope (for example, an arity or type error).
    Sync(Application<'gc>),
    /// Suspends the execution, awaits outside the scope, then produces the next application.
    Pending(AsyncPending),
}

/// A function pointer to an async Rust bridge function.
#[cfg(feature = "async")]
pub type AsyncBridgePtr = for<'gc> fn(
    proc: Procedure<'gc>,
    arg1: Value<'gc>,
    arg2: Value<'gc>,
    arg3: Value<'gc>,
    arg4: Value<'gc>,
    argn: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> AsyncStep<'gc>;

/// Function pointer type of a `#[define]` bridge: [`BridgePtr`] in sync builds,
/// [`AsyncBridgePtr`] in async builds.
#[cfg(not(feature = "async"))]
pub type MaybeAsyncBridgePtr = BridgePtr;

/// Function pointer type of a `#[define]` bridge: [`BridgePtr`] in sync builds,
/// [`AsyncBridgePtr`] in async builds.
#[cfg(feature = "async")]
pub type MaybeAsyncBridgePtr = AsyncBridgePtr;

pub const MAX_DIRECT_ARGS: usize = 4;

#[derive(Trace)]
#[repr(transparent)]
pub struct Args<'gc>(pub [Value<'gc>; MAX_DIRECT_ARGS + 1]);

impl<'gc> Args<'gc> {
    pub fn pack(
        scope: &GcScope<'gc>,
        args: impl IntoIterator<IntoIter: DoubleEndedIterator<Item = Value<'gc>>>,
    ) -> Self {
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
            argn = Value::from(Pair::immutable(scope, arg, argn));
        }
        slots.0[MAX_DIRECT_ARGS] = argn;
        slots
    }

    pub fn from_slice(scope: &GcScope<'gc>, args: &[Value<'gc>]) -> Self {
        Self::pack(scope, args.iter().cloned())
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

    pub fn from_list(mut list: Value<'gc>) -> Self {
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

    pub fn into_list(self, scope: &GcScope<'gc>) -> Value<'gc> {
        let Self([arg1, arg2, arg3, arg4, argn]) = self;
        cons_direct_args(scope, [arg1, arg2, arg3, arg4], argn)
    }

    pub fn into_vec(self) -> Vec<Value<'gc>> {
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
fn cons_direct_args<'gc, const N: usize>(
    scope: &GcScope<'gc>,
    direct: [Value<'gc>; N],
    tail: Value<'gc>,
) -> Value<'gc> {
    let mut list = tail;
    for arg in direct.into_iter().rev() {
        if !arg.is_undefined() {
            list = Value::from(Pair::immutable(scope, arg, list));
        }
    }
    list
}

impl<'gc> Default for Args<'gc> {
    fn default() -> Self {
        Self::empty()
    }
}

/// Arguments that fit in the slots, so they need no list.
impl<'gc, const N: usize> From<[Value<'gc>; N]> for Args<'gc> {
    fn from(args: [Value<'gc>; N]) -> Self {
        const {
            assert!(
                N <= MAX_DIRECT_ARGS,
                "use `Args::pack` for more than 4 arguments"
            );
        }
        let mut slots = Self::empty();
        for (slot, arg) in slots.0.iter_mut().zip(args) {
            *slot = arg;
        }
        slots
    }
}

pub type KnownFnPtr0 =
    for<'gc> extern "C" fn(error: &mut Value<'gc>, exec: &mut Execution<'gc>) -> Value<'gc>;
pub type KnownFnPtr1 = for<'gc> extern "C" fn(
    Value<'gc>,
    error: &mut Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Value<'gc>;
pub type KnownFnPtr2 = for<'gc> extern "C" fn(
    Value<'gc>,
    Value<'gc>,
    error: &mut Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Value<'gc>;
pub type KnownFnPtr3 = for<'gc> extern "C" fn(
    Value<'gc>,
    Value<'gc>,
    Value<'gc>,
    error: &mut Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Value<'gc>;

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
    fn apply<'gc>(self, args: Args<'gc>, exec: &mut Execution<'gc>) -> Application<'gc> {
        let expected = self.num_args();
        if args.0[..expected].iter().any(Value::is_undefined) || !args.0[expected].is_undefined() {
            return raise(Exception::wrong_num_of_args(expected, args.len()), exec);
        }
        let Args([arg1, arg2, arg3, _, _]) = args;
        let mut error = Value::undefined();
        let res = match self {
            Self::Known0x1(func) => func(&mut error, exec),
            Self::Known1x0(func) | Self::Known1x1(func) => func(arg1, &mut error, exec),
            Self::Known2x0(func) | Self::Known2x1(func) => func(arg1, arg2, &mut error, exec),
            Self::Known3x0(func) | Self::Known3x1(func) => func(arg1, arg2, arg3, &mut error, exec),
        };
        if res.is_undefined() {
            if let Some(app) = exec.slow_call.take() {
                if !self.returns_value() {
                    exec.push_cont([], no_values);
                }
                return app;
            }
            raise(error, exec)
        } else if self.returns_value() {
            exec.call_cont([res])
        } else {
            exec.call_cont(Args::empty())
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
pub(crate) struct ProcedureInner<'gc> {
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
    pub(crate) env: [Value<'gc>; 0],
}

impl<'gc> ProcedureInner<'gc> {
    /// Allocate and publish a new `ProcedureInner`.
    pub(crate) fn new(
        scope: &GcScope<'gc>,
        env: impl ExactSizeIterator<Item = Value<'gc>>,
        func: FuncPtr,
        is_variable_transformer: bool,
        debug_info: Option<&'static ProcDebugInfo>,
    ) -> Gc<'gc, Self> {
        let num_envs = env.len();

        let (layout, env_offset) =
            Layout::from_size_align(Self::env_offset(), mem::align_of::<Self>())
                .unwrap()
                .extend(Layout::array::<Value>(num_envs).unwrap())
                .unwrap();

        let layout = layout.pad_to_align();

        let proc = unsafe {
            alloc_init(scope, layout, Gc::<Self>::VTABLE, |raw| {
                let proc = raw.cast::<Self>();

                proc.write(Self {
                    func,
                    is_variable_transformer,
                    debug_info,
                    num_envs,
                    env: [],
                });

                let env_ptr = proc.byte_add(env_offset).cast::<Value>().as_ptr();

                debug_assert!(
                    num_envs == 0
                        || !needs_barrier(
                            HeapObject::from_data(proc),
                            NonNull::new_unchecked(env_ptr).cast()
                        )
                );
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
            })
            .cast::<Self>()
        };

        Gc::from_ptr(proc, PhantomData)
    }

    pub(crate) fn env(&self) -> &[Value<'gc>] {
        unsafe { slice::from_raw_parts(self.env_ptr(), self.num_envs) }
    }

    pub(crate) fn env_mut(&mut self) -> &mut [Value<'gc>] {
        unsafe { slice::from_raw_parts_mut(self.env_ptr_mut(), self.num_envs) }
    }

    pub(crate) fn env_ptr(&self) -> *const Value<'gc> {
        &self.env as *const Value
    }

    pub(crate) fn env_ptr_mut(&mut self) -> *mut Value<'gc> {
        &mut self.env as *mut Value
    }

    pub(crate) const fn env_offset() -> usize {
        mem::offset_of!(Self, env)
    }
}

unsafe impl<'gc> Trace for ProcedureInner<'gc> {
    fn needs_finalize() -> bool {
        false
    }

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
fn apply_async_bridge<'gc>(
    proc: Procedure<'gc>,
    func: AsyncBridgePtr,
    args: Args<'gc>,
    exec: &mut Execution<'gc>,
) -> AsyncStep<'gc> {
    let Args([arg1, arg2, arg3, arg4, argn]) = args;
    (func)(proc, arg1, arg2, arg3, arg4, argn, exec)
}

/// # Safety
///
/// As for [`Procedure::call`].
unsafe fn apply_bridge<'gc>(
    proc: Procedure<'gc>,
    func: BridgePtr,
    args: Args<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    let Args([arg1, arg2, arg3, arg4, argn]) = args;
    unsafe { (func)(proc, arg1, arg2, arg3, arg4, argn, exec) }
}

impl<'gc> Procedure<'gc> {
    /// Apply the arguments to the procedure, returning the next application.
    ///
    /// # Safety
    ///
    /// As for [`Self::call`].
    #[cfg(not(feature = "async"))]
    pub(crate) unsafe fn apply(
        self,
        args: Args<'gc>,
        exec: &mut Execution<'gc>,
    ) -> Application<'gc> {
        match self.0.func {
            FuncPtr::Bridge(sbridge) => unsafe { apply_bridge(self, sbridge, args, exec) },
            FuncPtr::User(addr) => unsafe {
                Runtime::handle().enter_jit_user(addr, self, args, exec)
            },
            FuncPtr::Known(known) => known.apply(args, exec),
        }
    }

    #[cfg(feature = "async")]
    /// Attempt to call the function, and throw an error if is async
    ///
    /// # Safety
    ///
    /// As for [`Self::call`].
    pub(crate) unsafe fn apply_sync(
        self,
        args: Args<'gc>,
        exec: &mut Execution<'gc>,
    ) -> Application<'gc> {
        match self.0.func {
            FuncPtr::Bridge(sbridge) => unsafe { apply_bridge(self, sbridge, args, exec) },
            FuncPtr::AsyncBridge(_) => raise(
                Exception::error("attempt to apply async function in a sync-only context"),
                exec,
            ),
            FuncPtr::User(addr) => unsafe {
                Runtime::handle().enter_jit_user(addr, self, args, exec)
            },
            FuncPtr::Known(known) => known.apply(args, exec),
        }
    }

    #[cfg(feature = "async")]
    unsafe fn apply_step(self, args: Args<'gc>, exec: &mut Execution<'gc>) -> AsyncStep<'gc> {
        match self.0.func {
            FuncPtr::Bridge(sbridge) => {
                AsyncStep::Sync(unsafe { apply_bridge(self, sbridge, args, exec) })
            }
            FuncPtr::AsyncBridge(abridge) => apply_async_bridge(self, abridge, args, exec),
            FuncPtr::User(addr) => {
                AsyncStep::Sync(unsafe { Runtime::handle().enter_jit_user(addr, self, args, exec) })
            }
            FuncPtr::Known(known) => AsyncStep::Sync(known.apply(args, exec)),
        }
    }
}

impl<'gc> fmt::Debug for ProcedureInner<'gc> {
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
pub struct Procedure<'gc>(pub(crate) Gc<'gc, ProcedureInner<'gc>>);

impl RootedType for Procedure<'static> {
    type Scoped<'gc> = Procedure<'gc>;
}

/// A procedure that Rust code keeps outside of a scope. See [`Call`].
pub type RootedProcedure = Rooted<Procedure<'static>>;

/// The way to call Scheme from Rust code that is outside of a scope.
///
/// ```
/// # use scheme_rs::{
/// #     exceptions::Exception, gc::{Mutator, RootedValue}, proc::{Call, RootedProcedure},
/// #     registry::define, value::Value,
/// # };
/// #[define(name = "apply-and-inc", lib = "(example)")]
/// fn apply_and_inc(
///     m: &mut Mutator,
///     f: RootedProcedure,
///     x: RootedValue,
/// ) -> Result<RootedValue, Exception> {
///     let r = m.call(&f, &[x])?;
///     m.enter(|scope| Ok(Value::new(scope, i64::try_from(r[0].read(scope))? + 1).root(scope)))
/// }
/// ```
#[cfg(not(feature = "async"))]
pub trait Call {
    /// Applies the procedure in a new [`Execution`]. A pause can occur during the
    /// call.
    ///
    /// # Panics
    ///
    /// If the thread is in a scope.
    fn call(
        &mut self,
        proc: &RootedProcedure,
        args: &[RootedValue],
    ) -> Result<Vec<RootedValue>, Exception>;
}

#[cfg(feature = "async")]
pub trait Call {
    /// Applies the procedure in a new [`Execution`], suspending outside the GC
    /// scope whenever an async bridge awaits.
    fn call<'a>(
        &'a mut self,
        proc: &'a RootedProcedure,
        args: &'a [RootedValue],
    ) -> futures::future::BoxFuture<'a, Result<Vec<RootedValue>, Exception>>;
}

#[cfg(not(feature = "async"))]
impl Call for Mutator {
    fn call(
        &mut self,
        proc: &RootedProcedure,
        args: &[RootedValue],
    ) -> Result<Vec<RootedValue>, Exception> {
        self.enter(|scope| {
            let args = Args::pack(scope, args.iter().map(|arg| arg.read(scope)));
            let app = Application::new(proc.read(scope), args);
            let results = unsafe { app.eval(&mut Execution::new(scope)) }?;
            Ok(root_values(scope, results))
        })
    }
}

#[cfg(feature = "async")]
impl Call for Mutator {
    fn call<'a>(
        &'a mut self,
        proc: &'a RootedProcedure,
        args: &'a [RootedValue],
    ) -> futures::future::BoxFuture<'a, Result<Vec<RootedValue>, Exception>> {
        Box::pin(run_async(self, move |scope, _| {
            let args = Args::pack(scope, args.iter().map(|arg| arg.read(scope)));
            Application::new(proc.read(scope), args)
        }))
    }
}

impl<'gc> Procedure<'gc> {
    #[allow(private_bounds)]
    /// Creates a new procedure. `func` must be a [`BridgePtr`] or an
    /// `AsyncBridgePtr` if `async` is enabled.
    pub fn new(
        scope: &GcScope<'gc>,
        env: impl IntoIterator<IntoIter: ExactSizeIterator, Item = Value<'gc>>,
        func: impl Into<FuncPtr>,
    ) -> Self {
        Self::with_debug_info(scope, env, func.into(), None)
    }

    pub(crate) fn with_debug_info(
        scope: &GcScope<'gc>,
        env: impl IntoIterator<IntoIter: ExactSizeIterator, Item = Value<'gc>>,
        func: FuncPtr,
        debug_info: Option<&'static ProcDebugInfo>,
    ) -> Self {
        let proc_inner = ProcedureInner::new(scope, env.into_iter(), func, false, debug_info);

        Self(proc_inner)
    }

    pub fn to_variable_transformer(&self, scope: &GcScope<'gc>) -> Self {
        let proc_inner = ProcedureInner::new(
            scope,
            self.env().iter().cloned(),
            self.0.func,
            true,
            self.0.debug_info,
        );

        Self(proc_inner)
    }

    /// Borrow the environment slice of this procedure.
    pub fn env(&self) -> &[Value<'gc>] {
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
        args: impl Into<Args<'gc>>,
        env: [Value<'gc>; N],
        cont: impl IntoRustContinuation<'gc, A, N>,
        exec: &mut Execution<'gc>,
    ) -> Application<'gc> {
        exec.push_cont(env, cont);
        Application::new(self.clone(), args)
    }

    /// Applies `args` to the procedure and returns the values it evaluates to.
    /// [`Call::call`] is the safe way.
    ///
    /// # Safety
    ///
    /// A pause can occur during the call: no value of the scope that the calling
    /// frames have is used after it, unless it is stashed or traced.
    #[cfg(not(feature = "async"))]
    pub unsafe fn call(
        &self,
        args: &[Value<'gc>],
        exec: &mut Execution<'gc>,
    ) -> Result<Vec<Value<'gc>>, Exception> {
        let app = Application::new(self.clone(), Args::from_slice(&exec.scope, args));
        unsafe { app.eval(exec) }
    }

    /// # Safety
    ///
    /// As for [`Self::call`].
    #[cfg(feature = "async")]
    pub unsafe fn call_sync(
        &self,
        args: &[Value<'gc>],
        exec: &mut Execution<'gc>,
    ) -> Result<Vec<Value<'gc>>, Exception> {
        let app = Application::new(self.clone(), Args::from_slice(&exec.scope, args));
        unsafe { app.eval_sync(exec) }
    }

    pub(crate) fn to_primop(&self) -> Option<PrimOp> {
        use crate::{
            lists::{append_builtin, car, cdr, cons, list},
            num::{add, div, equal, greater, greater_equal, lesser, lesser_equal, mul, sub},
            proc::{
                BridgePtr,
                FuncPtr::{Bridge, Known},
                KnownFnPtr2, KnownFunc,
            },
            value::{eq, not, null_pred, pair_pred},
        };
        use std::ptr::fn_addr_eq;

        const PRIMOP_TAB: &[(BridgePtr, PrimOp)] = &[
            (add, PrimOp::Add),
            (sub, PrimOp::Sub),
            (mul, PrimOp::Mul),
            (div, PrimOp::Div),
            (equal, PrimOp::Equal),
            (greater, PrimOp::Greater),
            (greater_equal, PrimOp::GreaterEqual),
            (lesser, PrimOp::Lesser),
            (lesser_equal, PrimOp::LesserEqual),
            (list, PrimOp::List),
            (append_builtin, PrimOp::Append),
            (cons, PrimOp::Cons),
            (car, PrimOp::Car),
            (cdr, PrimOp::Cdr),
            (not, PrimOp::Not),
            (null_pred, PrimOp::IsNull),
            (pair_pred, PrimOp::IsPair),
        ];

        match self.0.func {
            Bridge(ptr) => PRIMOP_TAB
                .iter()
                .copied()
                .find_map(|(builtin, primop)| fn_addr_eq(ptr, builtin).then_some(primop)),
            Known(KnownFunc::Known2x1(ptr)) if fn_addr_eq(ptr, eq as KnownFnPtr2) => {
                Some(PrimOp::Eq)
            }
            _ => None,
        }
    }

    pub(crate) fn to_known(&self) -> Option<KnownFunc> {
        match self.0.func {
            FuncPtr::Known(known) => Some(known),
            _ => None,
        }
    }
}

fn no_values<'gc>(
    _env: [Value<'gc>; 0],
    _args: Rest<'gc>,
    exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Application<'gc> {
    exec.call_cont(Args::empty())
}

fn halt<'gc>(
    _env: [Value<'gc>; 0],
    args: Rest<'gc>,
    _exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Application<'gc> {
    Application::halt_ok(Args::from_list(args.0))
}

impl<'gc> fmt::Debug for Procedure<'gc> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl<'gc> PartialEq for Procedure<'gc> {
    fn eq(&self, rhs: &Procedure<'gc>) -> bool {
        Gc::ptr_eq(&self.0, &rhs.0)
    }
}

#[derive(Trace)]
#[repr(C, u8)]
pub(crate) enum OpType<'gc> {
    ReturnAddr(#[trace(skip)] ReturnAddress) = 0,
    Proc(Procedure<'gc>),
    HaltOk,
    HaltErr,
}

/// An application of a function to a given set of values.
#[derive(Trace)]
#[repr(C)]
pub struct Application<'gc> {
    pub(crate) op: OpType<'gc>,
    pub(crate) args: Args<'gc>,
}

impl<'gc> Application<'gc> {
    pub fn new(op: Procedure<'gc>, args: impl Into<Args<'gc>>) -> Self {
        Self {
            op: OpType::Proc(op),
            args: args.into(),
        }
    }

    pub fn halt_ok(args: Args<'gc>) -> Self {
        Self {
            op: OpType::HaltOk,
            args,
        }
    }

    pub fn halt_err(arg: Value<'gc>) -> Self {
        Self {
            op: OpType::HaltErr,
            args: [arg].into(),
        }
    }

    /// Evaluate the application - and all subsequent application - until all that
    /// remains are values. This is the main trampoline of the evaluation engine.
    ///
    /// # Safety
    ///
    /// As for [`Procedure::call`].
    #[cfg(not(feature = "async"))]
    pub(crate) unsafe fn eval(
        mut self,
        exec: &mut Execution<'gc>,
    ) -> Result<Vec<Value<'gc>>, Exception> {
        loop {
            unsafe { exec.scope.park(&Step(exec, &self)) };
            let Application { op, args } = self;
            self = match op {
                OpType::Proc(proc) => unsafe { proc.apply(args, exec) },
                OpType::ReturnAddr(ret) => unsafe {
                    Runtime::handle().enter_jit_cont(ret, args, exec)
                },
                OpType::HaltOk => return Ok(args.into_vec()),
                OpType::HaltErr => {
                    let Args([err, _, _, _, _]) = args;
                    return Err(Exception::new(&exec.scope, err));
                }
            };
        }
    }

    #[cfg(feature = "async")]
    unsafe fn step_until_async(mut self, exec: &mut Execution<'gc>) -> StepOutcome {
        loop {
            unsafe { exec.scope.park(&Step(exec, &self)) };
            let Application { op, args } = self;
            self = match op {
                OpType::Proc(proc) => match unsafe { proc.apply_step(args, exec) } {
                    AsyncStep::Sync(app) => app,
                    AsyncStep::Pending(pending) => {
                        let scope = exec.scope();
                        let saved = Value::new(&scope, exec.suspend()).root(&scope);
                        return StepOutcome::Suspend { saved, pending };
                    }
                },
                OpType::ReturnAddr(ret) => unsafe {
                    Runtime::handle().enter_jit_cont(ret, args, exec)
                },
                OpType::HaltOk => {
                    return StepOutcome::Done(Ok(root_values(&exec.scope, args.into_vec())));
                }
                OpType::HaltErr => {
                    let Args([err, _, _, _, _]) = args;
                    return StepOutcome::Done(Err(Exception::new(&exec.scope, err)));
                }
            };
        }
    }

    #[cfg(feature = "async")]
    /// Just like [eval] but throws an error if we encounter an async function.
    ///
    /// # Safety
    ///
    /// As for [`Procedure::call`].
    pub(crate) unsafe fn eval_sync(
        mut self,
        exec: &mut Execution<'gc>,
    ) -> Result<Vec<Value<'gc>>, Exception> {
        loop {
            unsafe { exec.scope.park(&Step(exec, &self)) };
            let Application { op, args } = self;
            self = match op {
                OpType::Proc(proc) => unsafe { proc.apply_sync(args, exec) },
                OpType::ReturnAddr(ret) => unsafe {
                    Runtime::handle().enter_jit_cont(ret, args, exec)
                },
                OpType::HaltOk => return Ok(args.into_vec()),
                OpType::HaltErr => {
                    let Args([err, _, _, _, _]) = args;
                    return Err(Exception::new(&exec.scope, err));
                }
            };
        }
    }
}

#[cfg(feature = "async")]
enum StepOutcome {
    Done(Result<Vec<RootedValue>, Exception>),
    Suspend {
        saved: RootedValue,
        pending: AsyncPending,
    },
}

/// Runs Scheme code on `m`, leaving the GC scope only while an async bridge awaits.
#[cfg(feature = "async")]
pub(crate) async fn run_async(
    m: &mut Mutator,
    init: impl for<'gc> FnOnce(&GcScope<'gc>, &mut Execution<'gc>) -> Application<'gc>,
) -> Result<Vec<RootedValue>, Exception> {
    let mut outcome = m.enter(|scope| {
        let mut exec = Execution::new(scope);
        let app = init(scope, &mut exec);
        unsafe { app.step_until_async(&mut exec) }
    });
    loop {
        match outcome {
            StepOutcome::Done(res) => return res,
            StepOutcome::Suspend { saved, pending } => {
                let resume = pending(m).await;
                outcome = m.enter(|scope| {
                    let suspended: Embedded<SuspendedExecution> =
                        saved.read(scope).try_into().unwrap();
                    let mut exec = Execution::resume(scope, suspended.as_ref());
                    drop(saved);
                    let app = resume(&mut exec);
                    unsafe { app.step_until_async(&mut exec) }
                });
            }
        }
    }
}

/// The values of a run between two steps of the trampoline.
struct Step<'a, 'gc>(&'a Execution<'gc>, &'a Application<'gc>);

unsafe impl Trace for Step<'_, '_> {
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            self.0.visit_children(visitor);
            self.1.visit_children(visitor);
        }
    }

    /// Never called: it is not in the heap.
    unsafe fn finalize(&mut self) {}
}

/// The values of a run whose compiled code waits.
pub(crate) struct Frame<'a, 'gc> {
    pub(crate) exec: &'a Execution<'gc>,
    /// The values of the frame of that code. It writes no values without `lxr`.
    pub(crate) values: *const Value<'gc>,
    pub(crate) num_values: u32,
}

unsafe impl Trace for Frame<'_, '_> {
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe {
            self.exec.visit_children(visitor);
            for i in 0..self.num_values as usize {
                (*self.values.add(i)).visit_children(visitor);
            }
        }
    }

    /// Never called: it is not in the heap.
    unsafe fn finalize(&mut self) {}
}

pub trait IntoApplication<'gc> {
    fn into_application(self, exec: &mut Execution<'gc>) -> Application<'gc>;
}

impl<'gc> IntoApplication<'gc> for Application<'gc> {
    fn into_application(self, _exec: &mut Execution<'gc>) -> Application<'gc> {
        self
    }
}

impl<'gc> IntoApplication<'gc> for () {
    fn into_application(self, exec: &mut Execution<'gc>) -> Application<'gc> {
        exec.call_cont([])
    }
}

/// Each handle is a value, as in the result of [`Call::call`].
impl<'gc> IntoApplication<'gc> for Vec<RootedValue> {
    fn into_application(self, exec: &mut Execution<'gc>) -> Application<'gc> {
        let scope = exec.scope();
        let values = self.iter().map(|value| value.read(&scope));
        exec.call_cont(Args::pack(&scope, values))
    }
}

impl<'gc, A, B> IntoApplication<'gc> for (A, B)
where
    A: IntoValue<'gc>,
    B: IntoValue<'gc>,
{
    fn into_application(self, exec: &mut Execution<'gc>) -> Application<'gc> {
        let scope = &exec.scope();
        exec.call_cont([Value::new(scope, self.0), Value::new(scope, self.1)])
    }
}

impl<'gc, A, B, C> IntoApplication<'gc> for (A, B, C)
where
    A: IntoValue<'gc>,
    B: IntoValue<'gc>,
    C: IntoValue<'gc>,
{
    fn into_application(self, exec: &mut Execution<'gc>) -> Application<'gc> {
        let scope = &exec.scope();
        exec.call_cont([
            Value::new(scope, self.0),
            Value::new(scope, self.1),
            Value::new(scope, self.2),
        ])
    }
}

impl<'gc, T, E> IntoApplication<'gc> for Result<T, E>
where
    T: IntoApplication<'gc>,
    E: IntoValue<'gc>,
{
    fn into_application(self, exec: &mut Execution<'gc>) -> Application<'gc> {
        match self {
            Ok(val) => val.into_application(exec),
            Err(err) => raise(err, exec),
        }
    }
}

impl<'gc, T> IntoApplication<'gc> for T
where
    T: IntoValue<'gc>,
{
    fn into_application(self, exec: &mut Execution<'gc>) -> Application<'gc> {
        let scope = &exec.scope();
        exec.call_cont([Value::new(scope, self)])
    }
}

/// A continuation derived from a Rust function
///
/// It is made in one scope and can be called in another: the function captures
/// nothing (see `assert_non_capturing`), so it holds no value of the first
/// scope, and its code is the same for each `'gc`.
#[derive(Copy, Clone, Embeddable)]
#[scheme(name = "%rust-continuation", sealed = true, opaque = true)]
pub(crate) struct RustContinuation<'gc>(fn(Args<'gc>, &mut Execution<'gc>) -> Application<'gc>);

unsafe impl Trace for RustContinuation<'_> {
    fn needs_finalize() -> bool {
        false
    }

    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {}
}

pub(crate) trait IntoRustContinuation<'gc, A, const N: usize> {
    fn into_rust_cont(self) -> RustContinuation<'gc>;
}

/// Type to declare that a Rust continuation is variadic
pub struct Rest<'gc>(pub Value<'gc>);

const fn assert_non_capturing<F>() {
    assert!(
        size_of::<F>() == 0,
        "a Rust continuation must be convertible to a function pointer"
    );
}

impl<'gc, F, R, const N: usize> IntoRustContinuation<'gc, (), N> for F
where
    F: Fn([Value<'gc>; N], &mut Execution<'gc>, &GcScope<'gc>) -> R + Send + Sync + 'static,
    R: IntoApplication<'gc>,
{
    fn into_rust_cont(self) -> RustContinuation<'gc> {
        const {
            assert_non_capturing::<F>();
        }

        RustContinuation(|args, exec: &mut Execution<'gc>| {
            let scope = &exec.scope();
            let env = exec.pop_env_n::<N>();
            if !args.0[0].is_undefined() {
                return raise(Exception::wrong_num_of_args(0, args.len()), exec);
            }
            (unsafe { mem::conjure_zst::<F>() })(env, exec, scope).into_application(exec)
        })
    }
}

impl<'gc, F, R, const N: usize> IntoRustContinuation<'gc, (Rest<'gc>,), N> for F
where
    F: Fn([Value<'gc>; N], Rest<'gc>, &mut Execution<'gc>, &GcScope<'gc>) -> R
        + Send
        + Sync
        + 'static,
    R: IntoApplication<'gc>,
{
    fn into_rust_cont(self) -> RustContinuation<'gc> {
        const {
            assert_non_capturing::<F>();
        }

        RustContinuation(|args, exec: &mut Execution<'gc>| {
            let scope = &exec.scope();
            let env = exec.pop_env_n::<N>();
            (unsafe { mem::conjure_zst::<F>() })(env, Rest(args.into_list(scope)), exec, scope)
                .into_application(exec)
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
    ($args:ident, $exec:ident; $( $t:ident )*) => {{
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
                Exception::wrong_num_of_args(expected, $args.len()),
                $exec,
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
    ($args:ident, $exec:ident; $( $t:ident )*) => {{
        let expected = count!($( $t, )*);
        let direct = expected.min(MAX_DIRECT_ARGS);

        let required_present = $args.0[..direct].iter().all(|arg| !arg.is_undefined())
            && (expected <= MAX_DIRECT_ARGS
                || lists::iter(&$args.0[MAX_DIRECT_ARGS]).count() >= expected - MAX_DIRECT_ARGS);

        if !required_present {
            return raise(
                Exception::wrong_num_of_args(expected, $args.len()),
                $exec,
            );
        }

        direct_args_rest!(@extract $args, $exec; $( $t )*)
    }};

    (@extract $args:ident, $exec:ident; $t1:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        ([arg1], cons_direct_args(&$exec.scope, [arg2, arg3, arg4], argn))
    }};

    (@extract $args:ident, $exec:ident; $t1:ident $t2:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        ([arg1, arg2], cons_direct_args(&$exec.scope, [arg3, arg4], argn))
    }};

    (@extract $args:ident, $exec:ident; $t1:ident $t2:ident $t3:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        ([arg1, arg2, arg3], cons_direct_args(&$exec.scope, [arg4], argn))
    }};

    (@extract $args:ident, $exec:ident; $t1:ident $t2:ident $t3:ident $t4:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        ([arg1, arg2, arg3, arg4], argn)
    }};

    (@extract $args:ident, $exec:ident; $t1:ident $t2:ident $t3:ident $t4:ident $t5:ident) => {{
        let Args([arg1, arg2, arg3, arg4, argn]) = $args;
        let pair = argn.cast::<Pair>().unwrap();
        ([arg1, arg2, arg3, arg4, pair.car()], pair.cdr())
    }};
}

macro_rules! impl_rust_cont {
    ( $( $arg:ident ),* ) => {
        impl<'gc, F, R, $( $arg, )* const N: usize> IntoRustContinuation<'gc, ($($arg,)*), N> for F
        where
            F: Fn([Value<'gc>; N], $( $arg, )* &mut Execution<'gc>, &GcScope<'gc>) -> R + Send + Sync + 'static,
            R: IntoApplication<'gc>,
        $(
            Value<'gc>: TryInto<$arg>,
            <Value<'gc> as TryInto<$arg>>::Error: IntoValue<'gc>,
        )*
        {
            fn into_rust_cont(self) -> RustContinuation<'gc> {
                const {
                    assert_non_capturing::<F>();
                }

                RustContinuation(|args, exec: &mut Execution<'gc>| {
                    let scope = &exec.scope();
                    let env = exec.pop_env_n::<N>();
                    let values = direct_args!(args, exec; $( $arg )*);
                    let mut values = values.into_iter();
                    (unsafe { mem::conjure_zst::<F>() })(
                        env,
                        $(
                            match <Value<'gc> as TryInto<$arg>>::try_into(values.next().unwrap()) {
                                Ok(val) => val,
                                Err(err) => return raise(err, exec),
                            },
                        )*
                        exec,
                        scope,
                    ).into_application(exec)
                })
            }
        }

        impl<'gc, F, R, $( $arg, )* const N: usize> IntoRustContinuation<'gc, ($($arg,)* Rest<'gc>), N> for F
        where
            F: Fn([Value<'gc>; N], $( $arg, )* Rest<'gc>) -> R + Send + Sync + 'static,
            R: IntoApplication<'gc>,
        $(
            Value<'gc>: TryInto<$arg>,
            <Value<'gc> as TryInto<$arg>>::Error: IntoValue<'gc>,
        )*
        {
            fn into_rust_cont(self) -> RustContinuation<'gc> {
                const {
                    assert_non_capturing::<F>();
                }

                RustContinuation(|args, exec: &mut Execution<'gc>| {
                    let env = exec.pop_env_n::<N>();
                    let (values, rest) = direct_args_rest!(args, exec; $( $arg )*);
                    let mut values = values.into_iter();
                    (unsafe { mem::conjure_zst::<F>() })(
                        env,
                        $(
                            match <Value<'gc> as TryInto<$arg>>::try_into(values.next().unwrap()) {
                                Ok(val) => val,
                                Err(err) => return raise(err, exec),
                            },
                        )*
                        Rest(rest)
                    ).into_application(exec)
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
pub fn apply<'gc>(
    scope: &GcScope<'gc>,
    proc: Procedure<'gc>,
    #[rest_args] args: Value<'gc>,
) -> Result<Application<'gc>, Exception> {
    Ok(Application::new(
        proc,
        Args::from_list(splice_last(scope, args)?),
    ))
}

/// Flatten the last element of a list with its own elements, i.e.
/// `(a b (c d))` becomes `(a b c d)`.
fn splice_last<'gc>(scope: &GcScope<'gc>, args: Value<'gc>) -> Result<Value<'gc>, Exception> {
    let Some(pair) = args.cast::<Pair>() else {
        return Err(Exception::wrong_num_of_args(2, 1));
    };
    let cdr = pair.cdr();
    if cdr.is_null() {
        Ok(pair.car())
    } else {
        Ok(Value::from(Pair::immutable(
            scope,
            pair.car(),
            splice_last(scope, cdr)?,
        )))
    }
}

////////////////////////////////////////////////////////////////////////////////
//
// Executions
//

/// One run of Scheme code. An escape procedure created within an execution
/// cannot be called within another one.
///
/// This structure also contains the dynamic state of the running program
/// including winders, exception handlers, continuation marks, and parameters.
pub struct Execution<'gc> {
    /// The scope that the run is in.
    scope: GcScope<'gc>,
    /// The id of the execution. Checked when calling an escape procedure
    id: usize,
    /// The active dynamic state
    state: DynState<'gc>,
    /// The active call stack for the program
    pub(crate) call_stack: StackRecord<'gc>,
    /// The application returned from the evaluation
    ///
    /// # Safety:
    ///
    /// `out` will be uninitialized unless we have immediately returned from a
    /// JIT function, in which case it will contain a value. All of the places
    /// in which that occurs are on the scheme-rs side and we immediately take
    /// the value afterwards.
    pub(crate) out: MaybeUninit<Application<'gc>>,
    /// Set by a known function that returned undefined and raised nothing: the
    /// application that gives its result.
    slow_call: Option<Application<'gc>>,
}

unsafe impl<'gc> Trace for Execution<'gc> {
    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
        // Not `out`: it is initialized only while JIT code returns.
        let Self {
            scope: _,
            id: _,
            state,
            call_stack,
            out: _,
            slow_call,
        } = self;
        unsafe {
            state.visit_children(visitor);
            call_stack.visit_children(visitor);
            slow_call.visit_children(visitor);
        }
    }

    /// Never called: an execution is a root, and not in the heap.
    unsafe fn finalize(&mut self) {}
}

/// The result of a bridge that JIT code can call directly, but that must leave the
/// scope in some cases: to call Scheme, or to wait.
///
/// Such a bridge has one to three arguments and no [`Execution`].
pub enum Known<'gc, T> {
    Done(T),
    /// The result is the one of this application, of a bridge with a `&mut Mutator`.
    Slow(Application<'gc>),
}

/// Applies a bridge whose `#[env]` is `subject`.
pub(crate) fn apply_outside<'gc, const N: usize>(
    scope: &GcScope<'gc>,
    primitive: impl Into<FuncPtr>,
    subject: impl Into<Value<'gc>>,
    args: [Value<'gc>; N],
) -> Application<'gc> {
    Application::new(Procedure::new(scope, [subject.into()], primitive), args)
}

impl<'gc> Execution<'gc> {
    /// For the code that the macro makes.
    #[doc(hidden)]
    #[cold]
    pub fn request(&mut self, app: Application<'gc>) -> Value<'gc> {
        self.slow_call = Some(app);
        Value::undefined()
    }
}

/// After a known function returned undefined: runs its request, if it made one.
/// Returns undefined if there is an error.
///
/// A pause can occur during the call. `values` are those that the frame of the JIT
/// code has.
#[runtime_fn]
unsafe extern "C" fn call_slow<'gc>(
    error: *mut Value<'gc>,
    exec: *mut Execution<'gc>,
    values: *const Value<'gc>,
    num_values: u32,
) -> *const () {
    let exec = unsafe { exec.as_mut().unwrap_unchecked() };
    let Some(app) = exec.slow_call.take() else {
        return Value::into_raw(Value::undefined());
    };
    let scope = &exec.scope();
    let callee = &mut Execution::new(scope);
    let frame = Frame {
        exec,
        values,
        num_values,
    };
    #[cfg(not(feature = "async"))]
    let results = unsafe { scope.with_roots(&frame, || app.eval(callee)) };
    #[cfg(feature = "async")]
    let results = unsafe { scope.with_roots(&frame, || app.eval_sync(callee)) };
    match results {
        Ok(values) => Value::into_raw(values.into_iter().next().unwrap_or_else(Value::null)),
        Err(err) => {
            unsafe { error.write(Value::new(scope, err)) };
            Value::into_raw(Value::undefined())
        }
    }
}

static NEXT_EXECUTION_ID: AtomicUsize = AtomicUsize::new(0);

impl<'gc> Execution<'gc> {
    pub(crate) const CALL_STACK_OFFSET: usize = mem::offset_of!(Self, call_stack);

    pub fn new(scope: &GcScope<'gc>) -> Self {
        let mut this = Self {
            scope: scope.clone(),
            id: NEXT_EXECUTION_ID.fetch_add(1, Ordering::Relaxed),
            state: DynState::default(),
            call_stack: StackRecord::alloc(scope, None),
            out: MaybeUninit::uninit(),
            slow_call: None,
        };

        // The call stack always contains a top-level halt continuation:
        this.push_cont([], halt);

        this
    }

    pub fn scope(&self) -> GcScope<'gc> {
        self.scope.clone()
    }

    #[inline]
    pub fn apply(&mut self, app: Application<'gc>) {
        self.out.write(app);
    }

    pub fn save(&mut self) -> CapturedContinuation<'gc> {
        CapturedContinuation {
            id: self.id,
            state: self.state.clone(),
            call_stack: self.call_stack.seal(&self.scope),
        }
    }

    /// Suspend an [`Execution`] for a one-shot async await, retaining its `StackBlock`
    /// tail so resume avoids allocating a new 16 KiB block.
    #[cfg(feature = "async")]
    pub(crate) fn suspend(&mut self) -> SuspendedExecution<'gc> {
        let scope = self.scope();
        SuspendedExecution {
            id: self.id,
            state: self.state.clone(),
            stack: self.call_stack.suspend(&scope),
        }
    }

    /// Resume an [`Execution`] from a [`SuspendedExecution`].
    #[cfg(feature = "async")]
    pub(crate) fn resume(scope: &GcScope<'gc>, suspended: &SuspendedExecution<'gc>) -> Self {
        Self {
            scope: scope.clone(),
            id: suspended.id,
            state: suspended.state.clone(),
            call_stack: StackRecord::resume(scope, &suspended.stack),
            out: MaybeUninit::uninit(),
            slow_call: None,
        }
    }

    /// An execution that inherits the dynamic state of this one.
    pub fn child(&mut self) -> Execution<'gc> {
        let CapturedContinuation {
            state, call_stack, ..
        } = self.save();
        Execution {
            scope: self.scope(),
            id: NEXT_EXECUTION_ID.fetch_add(1, Ordering::Relaxed),
            state,
            call_stack: StackRecord::alloc(&self.scope, Some(call_stack)),
            slow_call: None,
            out: MaybeUninit::uninit(),
        }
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

    pub fn current_exception_handler(&self) -> Option<Procedure<'gc>> {
        self.state.stack().iter().rev().find_map(|elem| match elem {
            DynStackElem::ExceptionHandler(proc) => Some(proc.clone()),
            _ => None,
        })
    }

    pub fn current_input_port(&self) -> Port<'gc> {
        static STDIN: StaticEmbedded<PortInner<'static>> = StaticEmbedded::new(|scope| {
            Port::new(
                scope,
                "<stdin>",
                #[cfg(not(feature = "async"))]
                std::io::stdin(),
                #[cfg(feature = "tokio")]
                tokio::io::stdin(),
                BufferMode::Line,
                Some(Transcoder::native()),
            )
            .0
        });
        self.state
            .stack()
            .iter()
            .rev()
            .find_map(|elem| match elem {
                DynStackElem::CurrentInputPort(port) => Some(port.clone()),
                _ => None,
            })
            .unwrap_or_else(|| Port(STDIN.get(&self.scope)))
    }

    pub fn current_output_port(&self) -> Port<'gc> {
        static STDOUT: StaticEmbedded<PortInner<'static>> = StaticEmbedded::new(|scope| {
            Port::new(
                scope,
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
            .0
        });
        self.state
            .stack()
            .iter()
            .rev()
            .find_map(|elem| match elem {
                DynStackElem::CurrentOutputPort(port) => Some(port.clone()),
                _ => None,
            })
            .unwrap_or_else(|| Port(STDOUT.get(&self.scope)))
    }

    pub(crate) fn push_dyn_stack(&mut self, elem: DynStackElem<'gc>) {
        self.state.push(&self.scope, elem);
    }

    pub(crate) fn pop_dyn_stack(&mut self) -> Option<DynStackElem<'gc>> {
        self.state.pop(&self.scope)
    }

    pub(crate) fn dyn_stack_last(&self) -> Option<&DynStackElem<'gc>> {
        self.state.stack().last()
    }

    pub(crate) fn dyn_stack_len(&self) -> usize {
        self.state.stack().len()
    }

    pub(crate) fn dyn_stack_is_empty(&self) -> bool {
        self.state.stack().is_empty()
    }

    /// Push a Rust continuation onto the current call stack.
    #[allow(private_bounds)]
    pub fn push_cont<A, const N: usize>(
        &mut self,
        env: [Value<'gc>; N],
        cont: impl IntoRustContinuation<'gc, A, N>,
    ) {
        for env in env.into_iter() {
            self.push_env(env);
        }
        self.push_env(Value::new(&self.scope, cont.into_rust_cont()));
    }

    pub fn call_cont(&mut self, args: impl Into<Args<'gc>>) -> Application<'gc> {
        let args = args.into();
        let ret_addr = self.pop_env();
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

    pub(crate) fn pop_env_n<const N: usize>(&mut self) -> [Value<'gc>; N] {
        let mut env = std::array::from_fn(|_| self.pop_env());
        env.reverse();
        env
    }

    pub(crate) fn push_env(&mut self, value: Value<'gc>) {
        self.call_stack.push(&self.scope, value);
    }

    pub(crate) fn pop_env(&mut self) -> Value<'gc> {
        self.call_stack.pop(&self.scope)
    }

    pub(crate) fn pop_return_address(&mut self) -> Option<ReturnAddress> {
        let top = self.call_stack.top();
        if let Some(ret_addr) = top.cast() {
            let _ = self.pop_env();
            Some(ret_addr)
        } else {
            None
        }
    }
}

/// The state of an [`Execution`] that a continuation reinstates.
#[cfg(feature = "async")]
#[derive(Trace, Embeddable)]
#[scheme(name = "suspended-execution", sealed = true, opaque = true)]
pub(crate) struct SuspendedExecution<'gc> {
    #[trace(skip)]
    id: usize,
    state: DynState<'gc>,
    stack: SuspendedStack<'gc>,
}

#[derive(Clone, Trace, Embeddable)]
#[scheme(name = "%captured-continuation", sealed = true, opaque = true)]
pub struct CapturedContinuation<'gc> {
    id: usize,
    state: DynState<'gc>,
    call_stack: SealedStackRecord<'gc>,
}

impl<'gc> CapturedContinuation<'gc> {
    pub(crate) fn dyn_stack_get(&self, idx: usize) -> Option<&DynStackElem<'gc>> {
        self.state.stack().get(idx)
    }

    pub(crate) fn dyn_stack_len(&self) -> usize {
        self.state.stack().len()
    }
}

fn captured_continuation<'gc>(exec: &mut Execution<'gc>) -> Value<'gc> {
    let scope = &exec.scope();
    Value::new(scope, exec.save())
}

#[derive(Clone, Default, Trace)]
pub(crate) struct DynState<'gc> {
    dyn_stack: Option<HeapArray<'gc, DynStackElem<'gc>>>,
}

impl<'gc> DynState<'gc> {
    /// Ports cross a spawn boundary; winders, handlers, and prompts do not.
    #[allow(dead_code)]
    fn spawn_snapshot(&self, scope: &GcScope<'gc>) -> DynState<'gc> {
        let kept: Vec<_> = self
            .stack()
            .iter()
            .filter(|elem| elem.crosses_spawn())
            .cloned()
            .collect();

        DynState {
            dyn_stack: (!kept.is_empty()).then(|| heap_array(scope, kept)),
        }
    }

    fn stack(&self) -> &[DynStackElem<'gc>] {
        self.dyn_stack.as_deref().unwrap_or(&[])
    }

    fn push(&mut self, scope: &GcScope<'gc>, elem: DynStackElem<'gc>) {
        let stack = self.stack();
        let new = heap_array_with_len(
            scope,
            stack.len() + 1,
            stack.iter().cloned().chain(once(elem)),
        );
        self.dyn_stack = Some(new);
    }

    fn pop(&mut self, scope: &GcScope<'gc>) -> Option<DynStackElem<'gc>> {
        let (last, rest) = self.stack().split_last()?;
        let last = last.clone();
        self.dyn_stack = (!rest.is_empty()).then(|| heap_array(scope, rest.iter().cloned()));
        Some(last)
    }
}

#[derive(Clone, PartialEq, Trace)]
pub(crate) enum DynStackElem<'gc> {
    Prompt(Prompt<'gc>),
    Winder(Winder<'gc>),
    ExceptionHandler(Procedure<'gc>),
    CurrentInputPort(Port<'gc>),
    CurrentOutputPort(Port<'gc>),
}

impl<'gc> DynStackElem<'gc> {
    #[allow(dead_code)]
    fn crosses_spawn(&self) -> bool {
        matches!(
            self,
            DynStackElem::CurrentInputPort(_) | DynStackElem::CurrentOutputPort(_)
        )
    }
}

pub(crate) fn pop_dyn_stack<'gc>(
    _env: [Value<'gc>; 0],
    args: Rest<'gc>,
    exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Application<'gc> {
    exec.pop_dyn_stack();
    exec.call_cont(Args::from_list(args.0))
}

/*
#[cfg(feature = "continuation-marks")]
#[define(name = "print-trace", lib = "(scheme-rs tracing (6))")]
pub fn print_trace(exec: &mut Execution) {
    println!(
        "trace: {:#?}",
        exec.current_marks(Symbol::intern("trace"))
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
pub fn call_with_current_continuation<'gc>(
    proc: Procedure<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    let scope = &exec.scope();
    let escape_proc = Procedure::new(
        scope,
        [captured_continuation(exec)],
        FuncPtr::Bridge(escape_proc),
    );

    Application::new(proc, [Value::from(escape_proc)])
}

/// Prepare the continuation for call/cc. Clones the continuation environment
/// and creates a closure that calls the appropriate winders.
#[define]
fn escape_proc<'gc>(
    #[env] new_program_state: Embedded<'gc, CapturedContinuation<'static>>,
    #[rest_args] args: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    if new_program_state.id != exec.id {
        return Err(Exception::error("attempt to cross continuation barrier"));
    }

    exec.call_stack
        .reinstate(scope, new_program_state.call_stack.clone());
    exec.push_cont([args, Value::from(new_program_state)], unwind);

    Ok(exec.call_cont([]))
}

fn unwind<'gc>(
    env: [Value<'gc>; 2],
    _args: Rest<'gc>,
    exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [args, dest_stack_val] = env;
    let dest_stack = dest_stack_val
        .clone()
        .try_to::<Embedded<CapturedContinuation>>()
        .unwrap();
    let dest_stack_read = dest_stack.as_ref();

    while !exec.dyn_stack_is_empty()
        && (exec.dyn_stack_len() > dest_stack_read.dyn_stack_len()
            || exec.dyn_stack_last() != dest_stack_read.dyn_stack_get(exec.dyn_stack_len() - 1))
    {
        match exec.pop_dyn_stack() {
            None => {
                break;
            }
            Some(DynStackElem::Winder(winder)) => {
                // Call the out winder while unwinding
                exec.push_cont([args, dest_stack_val], unwind);
                return Application::new(winder.out_thunk, []);
            }
            _ => (),
        };
    }

    // Begin winding
    exec.push_cont([args, dest_stack_val, Value::immediate_from(false)], wind);
    exec.call_cont([])
}

fn wind<'gc>(
    env: [Value<'gc>; 3],
    _args: Rest<'gc>,
    exec: &mut Execution<'gc>,
    scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [args, dest_stack_val, winder] = env;
    let dest_stack = dest_stack_val
        .clone()
        .try_to::<Embedded<CapturedContinuation>>()
        .unwrap();
    let dest_stack_read = dest_stack.as_ref();

    if winder.is_true() {
        let winder = winder.try_to::<Embedded<Winder>>().unwrap();
        exec.push_dyn_stack(DynStackElem::Winder(winder.as_ref().clone()));
    }

    while exec.dyn_stack_len() < dest_stack_read.dyn_stack_len() {
        match dest_stack_read.dyn_stack_get(exec.dyn_stack_len()).cloned() {
            None => {
                break;
            }
            Some(DynStackElem::Winder(winder)) => {
                // Call the in winder while winding
                let in_thunk = winder.in_thunk.clone();
                let winder = Value::new(scope, winder);
                exec.push_cont([args, dest_stack_val, winder], wind);
                return Application::new(in_thunk, []);
            }
            Some(elem) => exec.push_dyn_stack(elem),
        }
    }

    exec.call_cont(Args::from_list(args))
}

#[define(name = "call-with-values", lib = "(rnrs base builtins (6))")]
pub fn call_with_values<'gc>(
    producer: Procedure<'gc>,
    consumer: Procedure<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    producer.call_with_cont(
        [],
        [Value::from(consumer)],
        |[consumer]: [Value<'gc>; 1], args: Rest<'gc>, _: &mut Execution<'gc>, _: &GcScope<'gc>| {
            Application::new(
                consumer.cast::<Procedure>().unwrap(),
                Args::from_list(args.0),
            )
        },
        exec,
    )
}

////////////////////////////////////////////////////////////////////////////////
//
// Dynamic wind
//

#[derive(Clone, Debug, Trace, PartialEq, Embeddable)]
#[scheme(name = "%winder", sealed = true, opaque = true)]
pub(crate) struct Winder<'gc> {
    pub(crate) in_thunk: Procedure<'gc>,
    pub(crate) out_thunk: Procedure<'gc>,
}

#[define(name = "dynamic-wind", lib = "(rnrs base builtins (6))")]
pub fn dynamic_wind<'gc>(
    in_thunk: Procedure<'gc>,
    body_thunk: Procedure<'gc>,
    out_thunk: Procedure<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    // Call the in thunk:
    in_thunk.call_with_cont(
        [],
        [
            Value::from(in_thunk.clone()),
            Value::from(body_thunk),
            Value::from(out_thunk),
        ],
        |[in_thunk, body_thunk, out_thunk]: [Value<'gc>; 3],
         _: Rest<'gc>,
         exec: &mut Execution<'gc>,
         _: &GcScope<'gc>| {
            exec.push_dyn_stack(DynStackElem::Winder(Winder {
                in_thunk: in_thunk.cast().unwrap(),
                out_thunk: out_thunk.cast().unwrap(),
            }));
            // Call the body thunk:
            body_thunk.cast::<Procedure>().unwrap().call_with_cont(
                [],
                [out_thunk],
                |[out_thunk]: [Value<'gc>; 1],
                 args: Rest<'gc>,
                 exec: &mut Execution<'gc>,
                 _: &GcScope<'gc>| {
                    // Pop the dyn stack:
                    exec.pop_dyn_stack();
                    // Save the arguments and call the out thunk:
                    out_thunk.cast::<Procedure>().unwrap().call_with_cont(
                        [],
                        [args.0],
                        |[body_thunk_res]: [Value<'gc>; 1],
                         _: Rest<'gc>,
                         exec: &mut Execution<'gc>,
                         _: &GcScope<'gc>| {
                            exec.call_cont(Args::from_list(body_thunk_res))
                        },
                        exec,
                    )
                },
                exec,
            )
        },
        exec,
    )
}

////////////////////////////////////////////////////////////////////////////////
//
// Prompts and delimited continuations
//

#[derive(Clone, PartialEq, Trace)]
pub(crate) struct Prompt<'gc> {
    tag: Symbol,
    handler: Procedure<'gc>,
    k: SealedStackRecord<'gc>,
}

#[derive(Trace, Embeddable)]
#[scheme(name = "%delimited-continuation", sealed = true, opaque = true)]
struct DelimitedContinuation<'gc> {
    id: usize,
    state: DynState<'gc>,
    delim_call_stack: Option<SealedStackRecord<'gc>>,
}

impl<'gc> DelimitedContinuation<'gc> {
    pub(crate) fn dyn_stack_get(&self, idx: usize) -> Option<&DynStackElem<'gc>> {
        self.state.stack().get(idx)
    }
}

#[define(name = "call-with-prompt", lib = "(prompts)")]
pub fn call_with_prompt<'gc>(
    tag: Symbol,
    thunk: Procedure<'gc>,
    handler: Procedure<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    let scope = &exec.scope();
    let k = exec.call_stack.seal(scope);
    exec.push_dyn_stack(DynStackElem::Prompt(Prompt { tag, handler, k }));
    exec.push_cont([], pop_dyn_stack);
    Application::new(thunk, [])
}

#[define(name = "abort-to-prompt", lib = "(prompts)")]
pub fn abort_to_prompt<'gc>(
    tag: Symbol,
    #[rest_args] rest_args: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    let saved = captured_continuation(exec);
    exec.push_cont(
        [rest_args, Value::immediate_from(tag), saved],
        unwind_to_prompt,
    );
    exec.call_cont([])
}

fn unwind_to_prompt<'gc>(
    env: [Value<'gc>; 3],
    _args: Rest<'gc>,
    exec: &mut Execution<'gc>,
    scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [args, tag_val, saved_exec] = env;
    let tag: Symbol = tag_val.try_into().unwrap();

    loop {
        return match exec.pop_dyn_stack() {
            None => Application::halt_err(Value::new(
                scope,
                Exception::error(format!("no prompt tag {tag} found")),
            )),
            Some(DynStackElem::Prompt(Prompt {
                tag: prompt_tag,
                handler,
                k,
            })) if prompt_tag == tag => {
                let saved_exec = saved_exec
                    .try_to::<Embedded<CapturedContinuation>>()
                    .unwrap();
                let saved = saved_exec.as_ref().state.stack();
                let rest = &saved[exec.dyn_stack_len() + 1..];
                let delimited = DelimitedContinuation {
                    id: saved_exec.id,
                    state: DynState {
                        dyn_stack: (!rest.is_empty())
                            .then(|| heap_array(scope, rest.iter().cloned())),
                    },
                    delim_call_stack: saved_exec.call_stack.delimit(scope, &k),
                };
                let delimited_escape_proc = Procedure::new(
                    scope,
                    [Value::new(scope, delimited)],
                    FuncPtr::Bridge(delimited_continuation),
                );
                exec.call_stack.reinstate(scope, k);
                let args = Value::from(Pair::immutable(
                    scope,
                    Value::from(delimited_escape_proc),
                    args,
                ));
                Application::new(handler, Args::from_list(args))
            }
            Some(DynStackElem::Winder(winder)) => {
                exec.push_cont([args, tag_val, saved_exec], unwind_to_prompt);
                Application::new(winder.out_thunk, [])
            }
            _ => continue,
        };
    }
}

#[define]
fn delimited_continuation<'gc>(
    #[env] new_program_state: Embedded<'gc, DelimitedContinuation<'static>>,
    #[rest_args] rest_args: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    if new_program_state.id != exec.id {
        return Err(Exception::error("attempt to cross continuation barrier"));
    }

    let caller = exec.call_stack.seal(scope);
    if let Some(delim_call_stack) = &new_program_state.delim_call_stack {
        exec.call_stack
            .reinstate(scope, delim_call_stack.splice_onto(scope, caller));
    }

    // Restore the captured dynamic stack entries and rewind
    exec.push_cont(
        [
            rest_args,
            Value::from(new_program_state),
            Value::new(scope, 0),
            Value::immediate_from(false),
        ],
        wind_delim,
    );
    Ok(exec.call_cont([]))
}

fn wind_delim<'gc>(
    env: [Value<'gc>; 4],
    _args: Rest<'gc>,
    exec: &mut Execution<'gc>,
    scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [args, dest_stack_val, idx, winder] = env;
    let dest_stack = dest_stack_val
        .clone()
        .try_to::<Embedded<DelimitedContinuation>>()
        .unwrap();
    let mut idx: usize = idx.cast().unwrap();

    if winder.is_true() {
        let winder = winder.try_to::<Embedded<Winder>>().unwrap();
        exec.push_dyn_stack(DynStackElem::Winder(winder.as_ref().clone()));
    }

    while let Some(elem) = dest_stack.as_ref().dyn_stack_get(idx) {
        idx += 1;

        if let DynStackElem::Winder(winder) = elem {
            exec.push_cont(
                [
                    args,
                    dest_stack_val,
                    Value::new(scope, idx),
                    Value::new(scope, winder.clone()),
                ],
                wind_delim,
            );
            return Application::new(winder.in_thunk.clone(), []);
        }
        exec.push_dyn_stack(elem.clone());
    }

    exec.call_cont(Args::from_list(args))
}

#[cfg(all(test, not(feature = "async")))]
mod test {
    use super::*;
    use crate::{
        gc::{heap, init_gc},
        stack::test::{canary, collect},
    };

    #[test]
    fn an_execution_keeps_its_winders_and_its_slow_call() {
        static FREED: [AtomicUsize; 3] = [const { AtomicUsize::new(0) }; 3];
        let freed = || FREED.each_ref().map(|n| n.load(Ordering::Relaxed));
        _ = init_gc();
        heap().mutator().enter(|scope| unsafe {
            let [in_thunk, out_thunk, slow] = FREED
                .each_ref()
                .map(|n| Procedure::new(scope, [canary(scope, n)], escape_proc as BridgePtr));
            let mut exec = Execution::new(scope);
            exec.push_dyn_stack(DynStackElem::Winder(Winder {
                in_thunk,
                out_thunk,
            }));
            exec.request(Application::new(slow, []));
            collect(scope, &exec);
            assert_eq!(freed(), [0, 0, 0]);
            drop(exec);
            collect(scope, &());
            assert_eq!(freed(), [1, 1, 1]);
        });
    }
}
