scheme-rs is an implementation of the
[R6RS](https://www.r6rs.org/final/r6rs.pdf) specification of the [Scheme programming
language](https://en.wikipedia.org/wiki/Scheme_(programming_language)) that is
designed to embedded within sync and async Rust.

# Feature flags
- `async`: Enables support for async functions. Requires the `tokio` feature
  flag.
- `tokio`: Enables support for the [tokio](https://tokio.rs/) async
  executor.
- `load-libraries-from-fs`: Enables automatically loading libraries from the 
  file system. The library name specifies its location on the filesystem 
  relative to the currently running process. Enabled by default.

# Getting started

To get started using scheme-rs in your project, create a
[`Runtime`](runtime::Runtime):

```rust
# use scheme_rs::runtime::Runtime;
let runtime = Runtime::handle();
```

The `Runtime` struct initializes the garbage collector and handles the
memory of JIT compiled functions. The `Runtime` struct is automatically
garbage collected so you only need it for as long as you're creating new
scheme procedures.

 # Running Scheme code from Rust

The simplest way to run scheme code from Rust is to use the
[`TopLevelEnvironment::eval`](env::TopLevelEnvironment::eval) function which evaluates a
string and returns the evaluated scheme values. Before you can call `eval`,
you need to create a [`TopLevelEnvironment`](env::TopLevelEnvironment) which defines the
set of imports provided to the scheme code.

Each function that runs Scheme code takes the [`Mutator`](gc::Mutator) of the
thread, which [`Runtime::mutator`](runtime::Runtime::mutator) makes:

```rust
# use scheme_rs::{runtime::Runtime, env::TopLevelEnvironment};
let env = TopLevelEnvironment::new_repl();
let mut m = Runtime::handle().mutator();
env.import(&mut m, "(rnrs)").unwrap();
```

Now that you have an environment, you can call `eval` on it. The first
argument after the mutator determines whether or not the code is allowed to import
external packages. If you are running untrusted user code, be sure to pass
false and think careful of the functions you provide.

The results are [`RootedValue`](gc::RootedValue)s, which keep a value alive. To
use the value itself, open a scope with [`Mutator::enter`](gc::Mutator::enter) and
read the handle. A handle also converts to one that knows the type of its value, here
a [`RootedProcedure`](proc::RootedProcedure):

```rust
# use scheme_rs::{env::TopLevelEnvironment, proc::RootedProcedure, runtime::Runtime};
# let env = TopLevelEnvironment::new_repl();
# let mut m = Runtime::handle().mutator();
# env.import(&mut m, "(rnrs)").unwrap();
let vals = env.eval(
    &mut m,
    false,
    "
    (define (fact n)
      (if (= n 1)
          1
          (* n (fact (- n 1)))))
    fact
    "
)
.unwrap();
let factorial: RootedProcedure = vals[0].clone().try_into().unwrap();
```

## Procedures

Evaluating the previous code example returns a factorial 
[`Procedure`](proc::Procedure) which can be called from Rust. To do so, use
[`m.call`](proc::Call::call), which takes and returns handles. Procedures are
automatically garbage collected.

```rust
# use scheme_rs::{
# env::TopLevelEnvironment, value::Value, proc::{Call, RootedProcedure}, runtime::Runtime,
# };
# let env = TopLevelEnvironment::new_repl();
# let mut m = Runtime::handle().mutator();
# env.import(&mut m, "(rnrs)").unwrap();
# let vals = env.eval(
#     &mut m,
#     false,
#     "
#     (define (fact n)
#       (if (= n 1)
#           1
#           (* n (fact (- n 1)))))
#     fact
#     "
# )
# .unwrap();
# let factorial: RootedProcedure = vals[0].clone().try_into().unwrap();
let five = m.enter(|scope| Value::new(scope, 5).root(scope));
let results = m.call(&factorial, &[five]).unwrap();
let result: u64 = m.enter(|scope| results[0].read(scope).try_into().unwrap());
assert_eq!(result, 120);
```

# Running Rust code from Scheme

The simplest way to create Rust functions that are callable from Scheme
is with the [`define`](registry::define) procedural macro. The `define` proc 
macro allows one to write Scheme functions in a direct style in Rust that are
automatically registered into a given library:

```rust
# use scheme_rs::{
# registry::define, gc::GcScope, value::Value, exceptions::Exception};
#[define(name = "add-five", lib = "(add-five-lib)")]
fn add_five<'gc>(scope: &GcScope<'gc>, num: Value<'gc>) -> Result<Value<'gc>, Exception> {
    let num: usize = num.try_into()?;
    Ok(Value::new(scope, num + 5))
}
```

The parameter of type `&GcScope` is not an argument of the Scheme procedure. A
bridge function has one only if it needs it.

Bridge functions can also optionally automatically type-check their arguments at
run-time, and convert their result, so the following definition is also valid:

```rust
# use scheme_rs::registry::define;
#[define(name = "add-five", lib = "(add-five-lib)")]
fn add_five(num: usize) -> usize {
    num + 5
}
```

A [`Value`](value::Value) and each type that holds one has a lifetime `'gc`: the
scope in which the value is live. As with other lifetimes, a function names it
if Rust cannot infer it for the result, as in the first example, or if two arguments must have
the same one.

Once you've defined a bridge function it can be imported and called from scheme:

```rust
# use scheme_rs::{
# registry::define,
# env::TopLevelEnvironment, runtime::Runtime};
# #[define(name = "add-five", lib = "(add-five-lib)")]
# fn add_five(num: usize) -> usize {
#    num + 5
# }
# fn main() {
# let env = TopLevelEnvironment::new_repl();
# let mut m = Runtime::handle().mutator();
# env.import(&mut m, "(rnrs)").unwrap();
let val = env.eval(
  &mut m,
  true,
  "
  (import (add-five-lib))
  (add-five 12)
  "
)
.unwrap();
m.enter(|scope| assert_eq!(val[0].read(scope).cast::<u64>().unwrap(), 17));
# }
```

## Calling Scheme from a bridge function

The bridge functions above are in _scope form_: the whole body is one scope, so it
cannot run Scheme code. A function in _mutator form_ can. It takes a `&mut Mutator`,
its arguments are handles, and it opens a scope only to read or make values:

```rust
# use scheme_rs::{
# registry::define, exceptions::Exception, gc::{Mutator, RootedValue},
# proc::{Call, RootedProcedure}, value::Value};
#[define(name = "apply-and-inc", lib = "(example)")]
fn apply_and_inc(
    m: &mut Mutator,
    f: RootedProcedure,
    x: RootedValue,
) -> Result<RootedValue, Exception> {
    let r = m.call(&f, &[x])?;
    m.enter(|scope| Ok(Value::new(scope, i64::try_from(r[0].read(scope))? + 1).root(scope)))
}
```

A function in scope form can still end with a call. It returns an
[`Application`](proc::Application), which runs after the function has returned, so
this is a tail call:

```rust
# use scheme_rs::{registry::define, proc::{Application, Procedure}, value::Value};
#[define(name = "apply-to", lib = "(example)")]
fn apply_to<'gc>(f: Procedure<'gc>, x: Value<'gc>) -> Application<'gc> {
    Application::new(f, [x])
}
```

With a `&mut Execution` parameter, such a function can also push a continuation
first ([continuation-passing
style](https://en.wikipedia.org/wiki/Continuation-passing_style)). Use a tail call
if `f` must be able to escape to a continuation from before the call: an escape
cannot cross `m.call`.

## Values

Scheme [`Values`](value::Value) can be created from most primitives and std
library objects with [`Value::new`](value::Value::new), which takes the scope that
the value is for:

```rust
# use scheme_rs::{runtime::Runtime, value::Value};
# Runtime::handle().mutator().enter(|scope| {
let pi = Value::new(scope, 3.0);
let pair = Value::cons(scope, 1, Value::cons(scope, 2, Value::null()));
# });
```

To keep a value after its scope ends, or to send it to another thread, make a
[`RootedValue`](gc::RootedValue) of it with [`Value::root`](value::Value::root):

```rust
# use scheme_rs::{runtime::Runtime, value::Value};
let mut mutator = Runtime::handle().mutator();
let pi = mutator.enter(|scope| Value::new(scope, 3.0).root(scope));
mutator.enter(|scope| assert_eq!(pi.read(scope), Value::new(scope, 3.0)));
```

A `bool`, a `char` and an integer of at most 32 bits with a sign never need the
heap, so [`Value::immediate_from`](value::Value::immediate_from) converts them
without a scope.

Rust objects that implement [`Embeddable`](records::Embeddable) can also be
converted with `Value::new`:

```rust
# use scheme_rs::{value::Value, records::{rtd, Embeddable, RecordTypeDescriptor}, gc::{GcScope, Trace}, exceptions::Exception, runtime::Runtime};
# use std::sync::Arc;
#[derive(Debug, Trace)]
struct Vec3 {
    x: f64,
    y: f64
}

unsafe impl Embeddable for Vec3 {
    type Scoped<'gc> = Self;

    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
        rtd!(
            scope,
            ty: Vec3,
            name: "vec3",
            fields: ["x", "y"],
            constructor: |_scope, x, y| {
                Ok(Vec3 {
                    x: x.try_to()?,
                    y: y.try_to()?,
                })
            }
        )
    }
    
    fn get_field<'gc>(
        this: &Self,
        scope: &GcScope<'gc>,
        k: usize,
    ) -> Result<Value<'gc>, Exception> {
        match k {
            0 => Ok(Value::new(scope, this.x)),
            1 => Ok(Value::new(scope, this.y)),
            _ => unreachable!(),
        }
    }
}

# Runtime::handle().mutator().enter(|scope| {
let pos = Value::new(scope, Vec3 { x: 1.0, y: 2.0 });
# });
```

`Values` can be converted back to primitive Rust types with the 
- [`cast`](value::Value::cast)
- and [`try_to`](value::Value::try_to) functions.

The `cast` function converts values to `Option<_>`, and `try_to` 
provides more detailed error conditions of the conversion failure. To recover an
embedded Rust type, cast to an [`Embedded<T>`](records::Embedded), e.g.
`value.try_to::<Embedded<Vec3>>()`.

```rust
# use scheme_rs::{runtime::Runtime, value::Value};
# Runtime::handle().mutator().enter(|scope| {
# let pi = Value::new(scope, 3.0);
assert_eq!(pi.cast::<f64>(), Some(3.0));
# });
```

See [the `value` module for more information](value).


# Error handling

All scheme-rs functions that return an error return an [`Exception`](exceptions)
which adhere to the scheme condition system. See
[the `exceptions` module for more information](exceptions).
