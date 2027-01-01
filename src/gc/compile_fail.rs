//! Tests that scoped values, bridges, and private record hooks stay within
//! their scope contracts at compile time.

/// ```compile_fail,E0616
/// use scheme_rs::{
///     exceptions::Message,
///     gc::GcScope,
///     records::{Embeddable, RecordTypeDescriptorInner, RustParentConstructor},
/// };
///
/// fn change(scope: &GcScope<'_>) {
///     let mut rtd = RecordTypeDescriptorInner::clone(&Message::rtd(scope));
///     rtd.embedded_constructor = Some(RustParentConstructor::new(|_, _| Ok(Box::new(|_| ())), 0));
/// }
///
/// fn main() {}
/// ```
struct ConstructorThatWritesNothing;

/// ```compile_fail,E0499
/// use scheme_rs::{env::TopLevelEnvironment, runtime::Runtime};
///
/// fn main() {
///     let mut m = Runtime::handle().mutator();
///     let env = TopLevelEnvironment::new_repl();
///     m.enter(|_| env.eval(&mut m, true, "1").map(drop)).unwrap();
/// }
/// ```
struct EvalInAScope;

/// ```compile_fail,E0133
/// use scheme_rs::{
///     exceptions::Exception,
///     gc::{Mutator, RootedValue},
///     proc::{Call, Execution, Procedure, RootedProcedure},
///     registry::define,
///     value::Value,
/// };
///
/// #[define(name = "run", lib = "(fail)")]
/// fn run(m: &mut Mutator, f: RootedProcedure) -> Result<Vec<RootedValue>, Exception> {
///     m.call(&f, &[])
/// }
///
/// fn in_a_scope<'gc>(f: Procedure<'gc>, exec: &mut Execution<'gc>) {
///     let none = Value::undefined;
///     let null = Value::null;
///     run(f.clone(), f.clone().into(), none(), none(), none(), null(), exec);
/// }
///
/// fn main() {}
/// ```
struct MutatorBridgeInAScope;

/// ```compile_fail,E0133
/// use scheme_rs::proc::{Execution, Procedure};
///
/// fn call<'gc>(f: Procedure<'gc>, exec: &mut Execution<'gc>) {
///     let _ = f.call(&[], exec);
/// }
///
/// fn main() {}
/// ```
struct ProcedureCall;

/// ```compile_fail
/// use scheme_rs::{
///     gc::{GcScope, Mutator},
///     registry::define,
/// };
///
/// #[define(name = "scope", lib = "(fail)")]
/// fn scope(_m: &mut Mutator, _scope: &GcScope) {}
///
/// fn main() {}
/// ```
struct ScopeInAMutatorBridge;

/// ```compile_fail,E0271
/// use scheme_rs::{
///     gc::{GcScope, Trace},
///     records::{Embeddable, RecordTypeDescriptor, rtd},
/// };
///
/// #[derive(Trace)]
/// struct Large([usize; 64]);
///
/// #[derive(Trace)]
/// struct Small(u8);
///
/// unsafe impl Embeddable for Small {
///     type Scoped<'gc> = Large;
///
///     fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
///         rtd!(scope, ty: Small, name: "small", sealed: true)
///     }
/// }
///
/// fn main() {}
/// ```
struct ScopedOfAnotherType;

/// ```compile_fail
/// use scheme_rs::{
///     gc::{GcScope, HeapObject, ValueSlot},
///     value::Value,
/// };
///
/// fn write<'a, 'b>(
///     scope: &GcScope<'b>,
///     host: HeapObject,
///     slot: &ValueSlot<'a>,
///     value: Value<'a>,
/// ) {
///     slot.set(scope, host, value);
/// }
///
/// fn main() {}
/// ```
struct SlotSetInAnotherScope;

/// ```compile_fail
/// use scheme_rs::{gc::Mutator, registry::define, value::Value};
///
/// #[define(name = "call", lib = "(fail)")]
/// fn call<'gc>(_m: &mut Mutator, _x: Value<'gc>) {}
///
/// fn main() {}
/// ```
struct ValueInAMutatorBridge;

/// ```compile_fail
/// use scheme_rs::{registry::define, value::Value};
///
/// #[define(name = "value", lib = "(fail)")]
/// async fn value<'gc>(_x: Value<'gc>) {}
///
/// fn main() {}
/// ```
struct ValueInAnAsyncBridge;

/// ```compile_fail
/// use scheme_rs::gc::{Mutator, RootedValue};
///
/// fn escape(mutator: &mut Mutator, handle: &RootedValue) {
///     let _ = mutator.enter(|scope| handle.read(scope));
/// }
///
/// fn main() {}
/// ```
struct ValueOutOfEnter;
