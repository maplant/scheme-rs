//! Scheme-rs core runtime.
//!
//! The [`Runtime`] struct initializes and stores the core runtime for
//! scheme-rs. It contains a registry of libraries and the memory associated
//! with the JIT compiled [`Procedures`](Procedure).

#[cfg(not(feature = "async"))]
use crate::gc::root_values;
#[cfg(feature = "async")]
use crate::proc::run_async;

use crate::{
    ast::{Definitions, Primitive},
    cps::{
        Cps,
        codegen::{
            JitContEntryFn, JitUserEntryFn, RuntimeFunctionsBuilder, codegen_jit_cont_entry_fn,
            codegen_jit_user_entry_fn,
        },
        compile::evaluate,
    },
    env::{Environment, Global, Scope, TopLevelEnvironment},
    exceptions::{Exception, SourceCache, raise},
    gc::{GcScope, Mutator, RootedValue, Trace, branded, heap, init_gc, register_roots},
    hashtables::EqualHashSet,
    lists::Pair,
    num::{self, NumberObject, NumberRef},
    ports::{poll_immediate, with_text_outside},
    proc::{
        Application, Args, Execution, Frame, FuncPtr, ProcDebugInfo, Procedure, ProcedureInner,
        ReturnAddress, UserPtr,
    },
    registry::Registry,
    symbols::Symbol,
    syntax::{Span, Syntax, parse::Parser},
    value::{Cell, FIXNUM_SHIFT, TAG, Tag, UnpackedValue, Value, decode_flonum},
};
use cranelift_jit::{ArenaMemoryProvider, JITModule};
use parking_lot::Mutex;
use scheme_rs_gc::{HeapObject, Roots, needs_barrier};
use scheme_rs_macros::{maybe_async, maybe_await, runtime_fn};
use std::{
    collections::HashSet,
    fs::read,
    mem::ManuallyDrop,
    path::Path,
    ptr::NonNull,
    sync::{Arc, OnceLock},
};

/// Scheme-rs core runtime
///
/// Practically, the runtime is the core entry point for running Scheme programs
/// with scheme-rs. It initializes the garbage collector and JIT compiler tasks
/// and creates a new library registry.
///
/// There is not much you can do with a Runtime beyond creating it and using it
/// to [run programs](Runtime::run_program), however a lot of functions require
/// it as an arguments, such as [TopLevelEnvironment::new_repl].
///
/// You can also use the runtime to [define libraries](Runtime::def_lib) from
/// Rust code.
///
/// There is only one Runtime per running program.
///
/// # Safety
///
/// The runtime contains the only live references to the Cranelift Context and
/// therefore modules and allocated functions in the form a Sender of
/// compilation tasks.
///
/// When that sender's ref count is zero, it will cause the receiver to fail and
/// the compilation task will exit, allowing for a graceful shutdown.
///
/// However, this is dropping a lifetime. If we clone a procedure and drop the
/// runtime from whence it was cleaved, we're left with a dangling pointer.
///
/// In order to remedy this we keep a Runtime alive for the lifetime of a
/// program.
#[derive(Trace, Copy, Clone)]
pub struct Runtime(#[trace(skip)] pub(crate) &'static RuntimeInner);

impl Default for Runtime {
    fn default() -> Self {
        Self::handle()
    }
}

impl Runtime {
    /// Creates a handle to the application's runtime, initializing the garbage
    /// collector and creating a default registry with the bridge functions
    /// populated.
    ///
    /// # Panics
    ///
    /// If the first call is in a scope, which is of another heap.
    pub fn handle() -> Self {
        static APP_RUNTIME: OnceLock<&'static RuntimeInner> = OnceLock::new();
        if let Some(runtime) = APP_RUNTIME.get() {
            return Self(runtime);
        }
        // Outside the scope: `shutdown_gc` holds the lock that this takes while
        // it waits for the collector.
        let _ = init_gc();
        // The runtime is made in a scope, as the value of a `StaticEmbedded` is.
        heap().mutator().enter(|scope| {
            Self(APP_RUNTIME.get_or_init(|| {
                let runtime = Box::leak(Box::new(RuntimeInner::new(scope)));
                register_roots(runtime);
                runtime
            }))
        })
    }

    /// Makes the context that a thread needs to use Scheme values:
    /// [`Mutator::enter`] opens a scope, in which values live. Keep one for each
    /// thread.
    pub fn mutator(self) -> Mutator {
        heap().mutator()
    }

    /// Run a program at the given location and return the values.
    ///
    /// # Panics
    ///
    /// If the thread is in a scope.
    #[maybe_async]
    pub fn run_program(self, m: &mut Mutator, path: &Path) -> Result<Vec<RootedValue>, Exception> {
        let progm = TopLevelEnvironment::new_program(path);
        let inner_scope = Scope::new();
        let env = Environment::new_program_contour(&progm, inner_scope);

        let mut form = {
            let text = read(path).map_err(Exception::io_error)?;
            let file_name = path.file_name().unwrap().to_str().unwrap_or("<unknown>");
            let span = Span::new(file_name);
            with_text_outside(m, text, |session| {
                poll_immediate(Parser::new(session, span).all_sexprs())
            })?
        };

        form.add_scope(m, progm.scope());
        form.add_scope(m, inner_scope);

        // Check if the first form is an import
        let add_rnrs_import = m.enter(|scope| {
            let form = form.read(scope);
            if let Some(first_form) = form.car()
                && let Some(ident) = first_form.car().and_then(Syntax::as_ident)
                && let Some(binding) = ident.resolve()
            {
                env.lookup_primitive(binding) != Some(Primitive::Import)
            } else {
                true
            }
        });

        // If the first form is not an import, import (rnrs)
        if add_rnrs_import {
            let rnrs = m.enter(|scope| env.parse_import_set(scope, "(library (rnrs))"))?;
            maybe_await!(env.import_set(m, rnrs))?;
        }

        let mut mutable_vars = HashSet::default();
        let body = maybe_await!(Definitions::parse_lib_body(
            m,
            &form,
            &env,
            &mut mutable_vars
        ))?;

        maybe_await!(evaluate(m, mutable_vars, &body))
    }

    // TODO: Move to registry:

    /// Define a library from Rust code. Useful if file system access is disabled.
    ///
    /// # Panics
    ///
    /// If the thread is in a scope.
    #[cfg(not(feature = "async"))]
    #[track_caller]
    pub fn def_lib(&self, m: &mut Mutator, lib: &str) -> Result<(), Exception> {
        use std::panic::Location;

        self.get_registry()
            .def_lib(m, lib, Location::caller().file())
    }

    /// Define a library from Rust code. Useful if file system access is disabled.
    #[cfg(feature = "async")]
    pub async fn def_lib(&self, m: &mut Mutator, lib: &str) -> Result<(), Exception> {
        use std::panic::Location;

        self.get_registry()
            .def_lib(m, lib, Location::caller().file())
            .await
    }

    pub(crate) fn get_registry(&self) -> Registry {
        self.0.registry.clone()
    }

    #[cfg(not(feature = "async"))]
    pub(crate) fn compile_expr(
        &self,
        m: &mut Mutator,
        expr: Cps,
    ) -> Result<Vec<RootedValue>, Exception> {
        let (completion_tx, completion_rx) = completion();
        let task = CompilationTask {
            completion_tx,
            compilation_unit: expr,
        };
        let sender = { self.0.compilation_buffer_tx.clone() };
        let jit = run_compilation_task(m, sender, task, completion_rx);
        m.enter(|scope| {
            let mut exec = Execution::new(scope);
            let app = unsafe { self.enter_jit_cont(jit, Args::empty(), &mut exec) };
            let results = unsafe { app.eval(&mut exec) }?;
            Ok(root_values(scope, results))
        })
    }

    #[cfg(feature = "async")]
    pub(crate) async fn compile_expr(
        &self,
        m: &mut Mutator,
        expr: Cps,
    ) -> Result<Vec<RootedValue>, Exception> {
        let (completion_tx, completion_rx) = completion();
        let task = CompilationTask {
            completion_tx,
            compilation_unit: expr,
        };
        let sender = { self.0.compilation_buffer_tx.clone() };
        let jit = run_compilation_task(m, sender, task, completion_rx).await;
        run_async(m, move |_, exec| unsafe {
            self.enter_jit_cont(jit, Args::empty(), exec)
        })
        .await
    }

    /// # Safety
    ///
    /// The code can pause: as for [`Procedure::call`].
    pub(crate) unsafe fn enter_jit_cont<'gc>(
        &self,
        jit: ReturnAddress,
        args: Args<'gc>,
        exec: &mut Execution<'gc>,
    ) -> Application<'gc> {
        let Args([arg1, arg2, arg3, arg4, argn]) = args;
        (self.0.jit_cont_entry_fn)(jit, arg1, arg2, arg3, arg4, argn, exec);
        unsafe { exec.out.assume_init_read() }
    }

    /// # Safety
    ///
    /// The code can pause: as for [`Procedure::call`].
    pub(crate) unsafe fn enter_jit_user<'gc>(
        &self,
        jit: UserPtr,
        proc: Procedure<'gc>,
        args: Args<'gc>,
        exec: &mut Execution<'gc>,
    ) -> Application<'gc> {
        let Args([arg1, arg2, arg3, arg4, argn]) = args;
        (self.0.jit_user_entry_fn)(jit, proc, arg1, arg2, arg3, arg4, argn, exec);
        unsafe { exec.out.assume_init_read() }
    }

    /// Stores the text of a source that is not a file, so that an error message can
    /// show its lines. `file_name` is that of the [`Span`]s of the source.
    pub fn store_source(&self, file_name: Arc<str>, text: &str) {
        self.0.source_cache.store(file_name, text);
    }
}

#[allow(unused)]
#[cfg(not(feature = "async"))]
fn read_to_string(path: &Path) -> std::io::Result<String> {
    std::fs::read_to_string(path)
}

#[allow(unused)]
#[cfg(feature = "tokio")]
async fn read_to_string(path: &Path) -> std::io::Result<String> {
    tokio::fs::read_to_string(path).await
}

#[cfg(not(feature = "async"))]
type CompilationBufferTx = std::sync::mpsc::SyncSender<CompilationTask>;
#[cfg(not(feature = "async"))]
type CompilationBufferRx = std::sync::mpsc::Receiver<CompilationTask>;

#[cfg(feature = "async")]
type CompilationBufferTx = tokio::sync::mpsc::Sender<CompilationTask>;
#[cfg(feature = "async")]
type CompilationBufferRx = tokio::sync::mpsc::Receiver<CompilationTask>;

pub(crate) struct RuntimeInner {
    /// Package registry
    pub(crate) registry: Registry,
    /// Channel to compilation task
    compilation_buffer_tx: CompilationBufferTx,
    constants_pool: Mutex<EqualHashSet<'static>>,
    globals_pool: Mutex<HashSet<Global>>,
    pub(crate) source_cache: SourceCache,
    /// Functions for jumping into JIT code
    jit_cont_entry_fn: JitContEntryFn,
    jit_user_entry_fn: JitUserEntryFn,
}

unsafe impl Roots for RuntimeInner {
    fn visit_roots(&self, visitor: &mut dyn FnMut(HeapObject)) {
        unsafe { self.constants_pool.lock().visit_children(visitor) }
    }
}

const MAX_COMPILATION_TASKS: usize = 5; // Shrug

#[cfg(not(feature = "async"))]
fn compilation_buffer() -> (CompilationBufferTx, CompilationBufferRx) {
    std::sync::mpsc::sync_channel(MAX_COMPILATION_TASKS)
}

#[cfg(feature = "async")]
fn compilation_buffer() -> (CompilationBufferTx, CompilationBufferRx) {
    tokio::sync::mpsc::channel(MAX_COMPILATION_TASKS)
}

impl RuntimeInner {
    fn new(scope: &GcScope<'_>) -> Self {
        // Obtain the JIT entry functions:
        let mut module = make_jit_module();
        let jit_cont_entry_fn = codegen_jit_cont_entry_fn(&mut module);
        let jit_user_entry_fn = codegen_jit_user_entry_fn(&mut module);

        // Spawn the compilation task:
        let (compilation_buffer_tx, compilation_buffer_rx) = compilation_buffer();
        std::thread::spawn(move || compilation_task(module, compilation_buffer_rx));

        RuntimeInner {
            registry: Registry::new(scope),
            compilation_buffer_tx,
            constants_pool: Mutex::new(EqualHashSet::new()),
            globals_pool: Mutex::new(HashSet::new()),
            source_cache: SourceCache::default(),
            jit_cont_entry_fn,
            jit_user_entry_fn,
        }
    }

    /// Keeps a constant of compiled code alive. Returns the equal value that
    /// the pool holds, for the code to refer to.
    pub(crate) fn pool_constant<'gc>(&self, scope: &GcScope<'gc>, val: Value<'gc>) -> *const () {
        let mut pool = self.constants_pool.lock();
        let pool = unsafe { branded(scope, NonNull::from(&mut *pool)).as_mut() };
        pool.insert(val);
        Value::as_raw(pool.get(&val))
    }

    /// Keeps a global of compiled code alive. Returns its cell.
    pub(crate) fn pool_global(&self, scope: &GcScope<'_>, global: &Global) -> *const () {
        self.globals_pool.lock().insert(global.clone());
        Value::as_raw(&global.val.read(scope).into_value())
    }
}

#[cfg(not(feature = "async"))]
type CompletionTx = std::sync::mpsc::SyncSender<ReturnAddress>;
#[cfg(not(feature = "async"))]
type CompletionRx = std::sync::mpsc::Receiver<ReturnAddress>;

#[cfg(feature = "async")]
type CompletionTx = tokio::sync::oneshot::Sender<ReturnAddress>;
#[cfg(feature = "async")]
type CompletionRx = tokio::sync::oneshot::Receiver<ReturnAddress>;

#[cfg(not(feature = "async"))]
fn completion() -> (CompletionTx, CompletionRx) {
    std::sync::mpsc::sync_channel(1)
}

#[cfg(feature = "async")]
fn completion() -> (CompletionTx, CompletionRx) {
    tokio::sync::oneshot::channel()
}

/// The caller must be outside of a scope, because the compile thread enters one.
#[cfg(not(feature = "async"))]
fn run_compilation_task(
    _: &Mutator,
    tx: CompilationBufferTx,
    task: CompilationTask,
    rx: CompletionRx,
) -> ReturnAddress {
    let _ = tx.send(task);
    rx.recv().unwrap()
}

#[cfg(feature = "async")]
async fn run_compilation_task(
    _: &mut Mutator,
    tx: CompilationBufferTx,
    task: CompilationTask,
    rx: CompletionRx,
) -> ReturnAddress {
    let _ = tx.send(task).await;
    rx.await.unwrap()
}

struct CompilationTask {
    compilation_unit: Cps,
    completion_tx: CompletionTx,
}

#[cfg(not(feature = "async"))]
fn recv_compilation_task(rx: &mut CompilationBufferRx) -> Option<CompilationTask> {
    rx.recv().ok()
}

#[cfg(feature = "async")]
fn recv_compilation_task(rx: &mut CompilationBufferRx) -> Option<CompilationTask> {
    rx.blocking_recv()
}

fn make_jit_module() -> JITModule {
    use cranelift::prelude::*;
    use cranelift_jit::JITBuilder;

    let mut flag_builder = settings::builder();

    // Return addresses must be 16 byte aligned to be stored in values:
    flag_builder
        .set("log2_min_function_alignment", "4")
        .unwrap();

    // Enable pinned registers for the execution:
    flag_builder.set("enable_pinned_reg", "true").unwrap();

    // Cranelift's tail call implementation requires frame pointers:
    flag_builder.set("preserve_frame_pointers", "true").unwrap();

    // The verifier finds only errors of our code generation, and takes a quarter of
    // the time of a compilation:
    let verify = cfg!(debug_assertions).to_string();
    flag_builder.set("enable_verifier", &verify).unwrap();

    let isa_builder = cranelift_native::builder().unwrap_or_else(|msg| {
        panic!("host machine is not supported: {msg}");
    });

    let isa = isa_builder
        .finish(settings::Flags::new(flag_builder))
        .unwrap();

    let mut jit_builder = JITBuilder::with_isa(isa, cranelift_module::default_libcall_names());

    // Without giving the JIT a dedicated memory pool, the scheme-rs-gc can
    // interrupt the contiguity of the JIT's memory, which can lead to a panic
    // if two functions are more than 2GB apart.
    const JIT_RESERVED_MEMORY: usize = 512 * 1024 * 1024;
    jit_builder.memory_provider(Box::new(
        ArenaMemoryProvider::new_with_size(JIT_RESERVED_MEMORY).unwrap(),
    ));

    for runtime_fn in inventory::iter::<RuntimeFn> {
        (runtime_fn.install_symbol)(&mut jit_builder);
    }

    JITModule::new(jit_builder)
}

fn compilation_task(mut module: JITModule, mut compilation_queue_rx: CompilationBufferRx) {
    let mut runtime_funcs_builder = RuntimeFunctionsBuilder::default();

    for runtime_fn in inventory::iter::<RuntimeFn> {
        (runtime_fn.install_decl)(&mut runtime_funcs_builder, &mut module);
    }

    let runtime_funcs = runtime_funcs_builder.build().unwrap();
    let mut mutator = heap().mutator();

    while let Some(task) = recv_compilation_task(&mut compilation_queue_rx) {
        let CompilationTask {
            completion_tx,
            compilation_unit,
        } = task;

        let proc = compilation_unit.compile(&mut mutator, &runtime_funcs, &mut module);

        let _ = completion_tx.send(proc);
    }

    // Free the JITed memory
    unsafe {
        module.free_memory();
    }
}

pub(crate) struct RuntimeFn {
    install_decl:
        for<'a> fn(&'a mut RuntimeFunctionsBuilder, module: &'a mut cranelift_jit::JITModule),
    install_symbol: for<'a> fn(&'a mut cranelift_jit::JITBuilder),
}

impl RuntimeFn {
    pub(crate) const fn new(
        install_decl: for<'a> fn(
            &'a mut RuntimeFunctionsBuilder,
            module: &'a mut cranelift_jit::JITModule,
        ),
        install_symbol: for<'a> fn(&'a mut cranelift_jit::JITBuilder),
    ) -> Self {
        Self {
            install_decl,
            install_symbol,
        }
    }
}

inventory::collect!(RuntimeFn);

/// The scope of a runtime function that JIT code called.
///
/// # Safety
///
/// `exec` is the pinned register of that code.
pub(crate) unsafe fn scope_of<'gc>(exec: *mut Execution<'gc>) -> GcScope<'gc> {
    unsafe { exec.as_ref().unwrap_unchecked() }.scope()
}

/// Waits for a stop as [`GcScope::park`] does. `values` are those that the frame of the JIT code
/// has.
#[runtime_fn]
unsafe extern "C" fn park<'gc>(
    exec: *mut Execution<'gc>,
    values: *const Value<'gc>,
    num_values: u32,
) {
    unsafe {
        let exec = exec.as_ref().unwrap_unchecked();
        exec.scope().park(&Frame {
            exec,
            values,
            num_values,
        })
    }
}

/// Allocate a new Gc with a value of undefined
#[runtime_fn]
unsafe extern "C" fn alloc_cell(exec: *mut Execution) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    Value::into_raw(Cell::new(scope, Value::undefined()).into_value())
}

/// Create a boxed application.
#[runtime_fn]
unsafe extern "C" fn apply(
    op: *const (),
    arg1: *const (),
    arg2: *const (),
    arg3: *const (),
    arg4: *const (),
    argn: *const (),
    exec: *mut Execution,
) {
    unsafe {
        let args = Args([
            Value::from_raw(arg1),
            Value::from_raw(arg2),
            Value::from_raw(arg3),
            Value::from_raw(arg4),
            Value::from_raw(argn),
        ]);

        let exec = exec.as_mut().unwrap_unchecked();

        let op = match Value::from_raw(op).unpack() {
            UnpackedValue::Procedure(op) => op,
            x => {
                let raised = raise(Exception::invalid_operator(&x.type_name()), exec);
                exec.apply(raised);
                return;
            }
        };

        exec.apply(Application::new(op, args));
    }
}

/// Slow path for `eq?` when either operand is a Record, Cell, or ReturnAddress.
#[runtime_fn]
unsafe extern "C" fn eq_slow(lhs: *const (), rhs: *const ()) -> *const () {
    let lhs = unsafe { Value::from_raw(lhs) };
    let rhs = unsafe { Value::from_raw(rhs) };
    Value::into_raw(Value::immediate_from(lhs.eq(&rhs)))
}

/// Return a pointer to a cranelift ABI function that can be tail-called, or a
/// null ptr if it cannot.
#[runtime_fn]
unsafe extern "C" fn tail_callable(op: *const ()) -> Option<NonNull<u8>> {
    if (op.addr() & TAG) != Tag::Procedure as usize {
        return None;
    }
    let ptr = op.map_addr(|raw| raw & !TAG) as *const ProcedureInner;
    match unsafe { (*ptr).func } {
        FuncPtr::User(func) => Some(func.0),
        _ => None,
    }
}

/// Pop the top environment value off the call stack.
#[runtime_fn]
unsafe extern "C" fn pop_env(exec: *mut Execution) -> *const () {
    unsafe { Value::into_raw(exec.as_mut().unwrap_unchecked().pop_env()) }
}

/// Push a value to the top of the call stack.
#[runtime_fn]
unsafe extern "C" fn push_env(exec: *mut Execution, val: *const ()) {
    unsafe {
        let exec = exec.as_mut().unwrap_unchecked();
        exec.push_env(Value::from_raw(val));
    }
}

/// Raise a wrong number of arguments exception and drop the arguments
#[runtime_fn]
unsafe extern "C" fn raise_wrong_num_args(
    arg1: *const (),
    arg2: *const (),
    arg3: *const (),
    arg4: *const (),
    argn: *const (),
    num_required: u32,
    exec: *mut Execution,
) {
    unsafe {
        let args = Args([
            Value::from_raw(arg1),
            Value::from_raw(arg2),
            Value::from_raw(arg3),
            Value::from_raw(arg4),
            Value::from_raw(argn),
        ]);
        let provided = args.len();
        let exec = exec.as_mut().unwrap_unchecked();
        let app = raise(
            Exception::wrong_num_of_args(num_required as usize, provided),
            exec,
        );
        exec.apply(app);
    }
}

/// Get a frame from a procedure and a span
#[cfg(feature = "continuation-marks")]
#[runtime_fn]
unsafe extern "C" fn get_frame<'gc>(
    op: *const (),
    span: *const (),
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        use std::collections::BTreeSet;

        use crate::{records::Embedded, syntax::Identifier};

        let op = Value::from_raw(op);
        let Some(op) = op.cast::<Procedure>() else {
            return Value::into_raw(Value::null());
        };
        let span = Value::from_raw(span);
        let span = span.cast::<Embedded<Span>>().unwrap();
        let frame = Syntax::from_ident(
            scope,
            Identifier {
                sym: op
                    .get_debug_info()
                    .map_or_else(|| Symbol::intern("<lambda>"), |dbg| dbg.name),
                scopes: BTreeSet::new(),
            },
            span.as_ref().clone(),
        );
        Value::into_raw(Value::from(frame))
    }
}

/// Set the value for continuation mark
#[cfg(feature = "continuation-marks")]
#[runtime_fn]
unsafe extern "C" fn set_continuation_mark(
    _tag: *const (),
    _val: *const (),
    _exec: *mut Execution,
) {
    /*
    unsafe {
        let tag = Value::from_raw(tag);
        let val = Value::from_raw(val);
        exec
            .as_mut()
            .unwrap()
            .set_continuation_mark(tag.cast().unwrap(), val);
    }
     */
}

/// Create a boxed application that simply returns its arguments
#[runtime_fn]
pub(crate) unsafe extern "C" fn halt(args: *const (), exec: *mut Execution) {
    unsafe {
        let args = ManuallyDrop::new(Value::from_raw(args));
        exec.as_mut()
            .unwrap_unchecked()
            .apply(Application::halt_ok(Args::from_list(*args)));
    }
}

/// Replace the value pointed to at to with the value contained in from.
#[runtime_fn]
unsafe extern "C" fn store(from: *const (), to: *const (), exec: *mut Execution) {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        // We do not need to increment the ref count for to, it is dropped
        // immediately.
        let from = Value::from_raw(from);
        let to: ManuallyDrop<Cell> = ManuallyDrop::new(Value::from_raw(to).try_into().unwrap());
        to.set(scope, from);
    }
}

/// Return the car of the argument
#[runtime_fn]
unsafe extern "C" fn car<'gc>(
    val: *const (),
    error: *mut Value<'gc>,
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        let val = ManuallyDrop::new(Value::from_raw(val));
        if let Some(car) = val.borrow_pair().map(|p| p.car()) {
            return Value::into_raw(car);
        }
        match val.try_to::<Pair>() {
            Ok(pair) => Value::into_raw(pair.car()),
            Err(condition) => {
                error.write(Value::new(scope, condition));
                Value::into_raw(Value::undefined())
            }
        }
    }
}

/// Return the cdr of the argument
#[runtime_fn]
unsafe extern "C" fn cdr<'gc>(
    val: *const (),
    error: *mut Value<'gc>,
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        let val = ManuallyDrop::new(Value::from_raw(val));
        if let Some(cdr) = val.borrow_pair().map(|p| p.cdr()) {
            return Value::into_raw(cdr);
        }
        match val.try_to::<Pair>() {
            Ok(pair) => Value::into_raw(pair.cdr()),
            Err(condition) => {
                error.write(Value::new(scope, condition));
                Value::into_raw(Value::undefined())
            }
        }
    }
}

/// Return the cons of the two arguments
#[runtime_fn]
unsafe extern "C" fn cons(car: *const (), cdr: *const (), exec: *mut Execution) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        let car = Value::from_raw(car);
        let cdr = Value::from_raw(cdr);
        Value::into_raw(Value::from(Pair::mutable(scope, car, cdr)))
    }
}

/// Return the arguments appended together as a list.
#[runtime_fn]
unsafe extern "C" fn append<'gc>(
    vals: *const *const (),
    num_vals: u32,
    error: *mut Value<'gc>,
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe fn append_raw<'gc>(
        scope: &GcScope<'gc>,
        vals: *const *const (),
        num_vals: u32,
    ) -> Result<Value<'gc>, Exception> {
        unsafe {
            if num_vals == 0 {
                return Ok(Value::null());
            }
            let first = ManuallyDrop::new(Value::from_raw(vals.read()));
            if num_vals == 1 {
                return Ok(*first);
            }
            crate::lists::append(scope, &first, append_raw(scope, vals.add(1), num_vals - 1)?)
        }
    }

    match unsafe { append_raw(scope, vals, num_vals) } {
        Ok(lst) => Value::into_raw(lst),
        Err(e) => unsafe {
            error.write(Value::new(scope, e));
            Value::into_raw(Value::undefined())
        },
    }
}

/// Return the proper list of the arguments
#[runtime_fn]
unsafe extern "C" fn list(
    vals: *const *const (),
    num_vals: u32,
    exec: *mut Execution,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    let mut list = Value::null();
    unsafe {
        for i in (0..num_vals).rev() {
            list = Value::from(Pair::mutable(
                scope,
                Value::from_raw(vals.add(i as usize).read()),
                list,
            ));
        }
    }
    Value::into_raw(list)
}

/// Call the continuation at the top of the stack.
#[runtime_fn]
unsafe extern "C" fn call_continuation<'gc>(
    arg1: Value<'gc>,
    arg2: Value<'gc>,
    arg3: Value<'gc>,
    arg4: Value<'gc>,
    argn: Value<'gc>,
    exec: *mut Execution<'gc>,
) {
    unsafe {
        let exec = exec.as_mut().unwrap_unchecked();
        let app = exec.call_cont(Args([arg1, arg2, arg3, arg4, argn]));
        exec.apply(app)
    }
}

/// Pop the JIT continuation at the top of the stack, returning null if none exists.
#[runtime_fn]
unsafe extern "C" fn pop_return_address(exec: *mut Execution) -> Option<ReturnAddress> {
    unsafe { exec.as_mut().unwrap().pop_return_address() }
}

/// Allocate a user function
#[runtime_fn]
unsafe extern "C" fn make_user(
    fn_ptr: NonNull<u8>,
    env: *const *const (),
    num_envs: u32,
    debug_info: *const ProcDebugInfo,
    exec: *mut Execution,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        // Collect the environment:
        let proc = Procedure(ProcedureInner::new(
            scope,
            (0..num_envs).map(|i| Value::from_raw(env.add(i as usize).read())),
            FuncPtr::User(UserPtr(fn_ptr)),
            false,
            debug_info.as_ref(),
        ));

        Value::into_raw(Value::from(proc))
    }
}

/// Patch a value into a procedure's env array after allocation, before the
/// next safepoint.
#[runtime_fn]
unsafe extern "C" fn patch_env_slot(proc: *const (), slot_idx: u32, value: *const ()) {
    unsafe {
        let proc_ptr = proc.map_addr(|raw| raw & !TAG) as *mut ProcedureInner;
        let slot = proc_ptr
            .byte_add(ProcedureInner::env_offset())
            .cast::<Value>()
            .add(slot_idx as usize);
        debug_assert!(!needs_barrier(
            HeapObject::from_data(NonNull::new_unchecked(proc_ptr)),
            NonNull::new_unchecked(slot).cast()
        ));
        slot.write(Value::from_raw(value));
    }
}

/// Return an error in the case that a value is undefined
#[runtime_fn]
unsafe extern "C" fn error_unbound_variable<'gc>(
    symbol: u32,
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    let sym = Symbol(symbol);
    let condition = Exception::error(format!("undefined variable {sym}"));
    Value::into_raw(Value::new(scope, condition))
}

#[runtime_fn]
unsafe extern "C" fn i64_to_number<'gc>(value: i64, exec: *mut Execution<'gc>) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    Value::into_raw(Value::new(scope, num::Number::from(value)))
}

#[runtime_fn]
unsafe extern "C" fn i128_to_number<'gc>(lo: i64, hi: i64, exec: *mut Execution<'gc>) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    let value = ((hi as i128) << 64) | ((lo as u64) as i128);
    Value::into_raw(Value::new(scope, num::Number::from(value)))
}

#[runtime_fn]
unsafe extern "C" fn f64_to_number<'gc>(value: f64, exec: *mut Execution<'gc>) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    Value::into_raw(Value::new(scope, num::Number::from(value)))
}

#[inline(always)]
unsafe fn val_to_flo(raw: *const ()) -> Option<f64> {
    let tagged = raw as usize;

    if tagged & 0b11 == 0b11 {
        Some(decode_flonum(tagged))
    } else if tagged & 0b11 == 0b01 {
        // This is a fixnum. Check if it fits in a flonum
        let fixed = (tagged as i64) >> FIXNUM_SHIFT;
        (fixed.unsigned_abs() <= 1 << 53).then_some(fixed as f64)
    } else if tagged & TAG == Tag::Number as usize
        && let NumberRef::Float(flo) =
            unsafe { NumberObject::read(raw.map_addr(|a| a & !TAG) as *const NumberObject) }
    {
        Some(flo)
    } else {
        None
    }
}

#[inline(always)]
unsafe fn args_to_flos(vals: *const *const (), num_vals: u32) -> Option<(f64, f64)> {
    if num_vals != 2 {
        return None;
    }
    let a = unsafe { vals.read() };
    let b = unsafe { vals.add(1).read() };
    // Both values cannot be fixed numbers
    if a as usize & 0b11 == 0b01 && b as usize & 0b11 == 0b01 {
        return None;
    }
    unsafe { Some((val_to_flo(a)?, val_to_flo(b)?)) }
}

#[inline(always)]
fn flo_to_val(scope: &GcScope<'_>, flo: f64) -> *const () {
    Value::into_raw(Value::new(scope, flo))
}

#[runtime_fn]
unsafe extern "C" fn add<'gc>(
    vals: *const *const (),
    num_vals: u32,
    error: *mut Value<'gc>,
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        if let Some((x, y)) = args_to_flos(vals, num_vals) {
            return flo_to_val(scope, x + y);
        }
        let vals: Vec<_> = (0..num_vals)
            // Can't easily wrap these in a ManuallyDrop, so we dec the rc.
            .map(|i| Value::from_raw(vals.add(i as usize).read()))
            .collect();
        match num::add_prim(vals) {
            Ok(num) => Value::into_raw(Value::new(scope, num)),
            Err(condition) => {
                error.write(Value::new(scope, condition));
                Value::into_raw(Value::undefined())
            }
        }
    }
}

#[runtime_fn]
unsafe extern "C" fn sub<'gc>(
    vals: *const *const (),
    num_vals: u32,
    error: *mut Value<'gc>,
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        if let Some((x, y)) = args_to_flos(vals, num_vals) {
            return flo_to_val(scope, x - y);
        }
        let vals: Vec<_> = (0..num_vals)
            .map(|i| Value::from_raw(vals.add(i as usize).read()))
            .collect();
        match num::sub_prim(&vals[0], vals[1..].iter().cloned()) {
            Ok(num) => Value::into_raw(Value::new(scope, num)),
            Err(condition) => {
                error.write(Value::new(scope, condition));
                Value::into_raw(Value::undefined())
            }
        }
    }
}

#[runtime_fn]
unsafe extern "C" fn mul<'gc>(
    vals: *const *const (),
    num_vals: u32,
    error: *mut Value<'gc>,
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        if let Some((x, y)) = args_to_flos(vals, num_vals) {
            return flo_to_val(scope, x * y);
        }
        let vals: Vec<_> = (0..num_vals)
            .map(|i| Value::from_raw(vals.add(i as usize).read()))
            .collect();
        match num::mul_prim(vals) {
            Ok(num) => Value::into_raw(Value::new(scope, num)),
            Err(condition) => {
                error.write(Value::new(scope, condition));
                Value::into_raw(Value::undefined())
            }
        }
    }
}

#[runtime_fn]
unsafe extern "C" fn div<'gc>(
    vals: *const *const (),
    num_vals: u32,
    error: *mut Value<'gc>,
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    unsafe {
        if let Some((x, y)) = args_to_flos(vals, num_vals)
            && vals.add(1).read() as usize != 1
        {
            return flo_to_val(scope, x / y);
        }
        let vals: Vec<_> = (0..num_vals)
            .map(|i| Value::from_raw(vals.add(i as usize).read()))
            .collect();
        match num::div_prim(&vals[0], vals[1..].iter().cloned()) {
            Ok(num) => Value::into_raw(Value::new(scope, num)),
            Err(condition) => {
                error.write(Value::new(scope, condition));
                Value::into_raw(Value::undefined())
            }
        }
    }
}

macro_rules! define_comparison_fn {
    ( $name:ident, $prim:ident, $fast:expr ) => {
        #[runtime_fn]
        unsafe extern "C" fn $name<'gc>(
            vals: *const *const (),
            num_vals: u32,
            error: *mut Value<'gc>,
            exec: *mut Execution<'gc>,
        ) -> *const () {
            let scope = unsafe { &scope_of(exec) };
            unsafe {
                if let Some((x, y)) = args_to_flos(vals, num_vals) {
                    let fast: fn(f64, f64) -> bool = $fast;
                    return Value::into_raw(Value::immediate_from(fast(x, y)));
                }
                let vals: Vec<_> = (0..num_vals)
                    .map(|i| Value::from_raw(vals.add(i as usize).read()))
                    .collect();
                match num::$prim(vals) {
                    Ok(res) => Value::into_raw(Value::immediate_from(res)),
                    Err(condition) => {
                        error.write(Value::new(scope, condition));
                        Value::into_raw(Value::undefined())
                    }
                }
            }
        }
    };
}

define_comparison_fn!(equal, equal_prim, |x, y| x == y);
define_comparison_fn!(greater, greater_prim, |x, y| x > y);
define_comparison_fn!(greater_equal, greater_equal_prim, |x, y| x >= y);
define_comparison_fn!(lesser, lesser_prim, |x, y| x < y);
define_comparison_fn!(lesser_equal, lesser_equal_prim, |x, y| x <= y);

#[cfg(all(test, not(feature = "async")))]
mod test {
    use crate::runtime::Runtime;
    use std::{
        sync::mpsc::channel,
        thread::{sleep, spawn},
        time::Duration,
    };

    use scheme_rs_gc::stop_the_world;

    use crate::{ast::ImportPolicy, env::TopLevelEnvironment};

    #[test]
    fn a_stop_during_a_compilation_ends() {
        let (done_tx, done) = channel();
        spawn(move || {
            let env = TopLevelEnvironment::new_repl();
            let mut m = Runtime::handle().mutator();
            env.import(&mut m, "(rnrs)").unwrap();
            let evaluation = spawn(move || {
                for _ in 0..50 {
                    env.eval(&mut m, ImportPolicy::Allow, "(map list '(1 2))")
                        .unwrap();
                }
            });
            while !evaluation.is_finished() {
                drop(stop_the_world());
                sleep(Duration::from_millis(1));
            }
            done_tx.send(evaluation.join().is_ok()).unwrap();
        });
        let evaluated = done
            .recv_timeout(Duration::from_secs(60))
            .expect("the compile thread waits for a stop that waits for its sender");
        assert!(evaluated);
    }
}
