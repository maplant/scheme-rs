# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Changed

- **New Immix heap and LXR garbage collector:** Replaced the legacy
  reference-counting and cycle collector with a precise, scoped LXR collector
  backed by a V8-style page-based memory arena. Allocation uses thread-local
  bump cursors. Objects are born "dead", and short-lived objects are reclaimed
  via deferred reference counting with write-barrier logs and per-line live
  counts, and cycles/old garbage are reclaimed by a stop-the-world backup trace.
  All GC-managed types (Value, and now also heap-allocated `SchemeString`,
  syntax objects, vectors, hashtables, and boxed numbers) carry an invariant
  `'gc` scope lifetime tied to `&GcScope<'gc>`. GC pauses are cooperative,
  mutators yield at safepoints, and values that outlive a scope or cross threads
  must be explicitly rooted (`RootedValue`, `Rooted<T>`). The LXR collector is
  between 25-85% faster on microbenchmarks.
- **New Scope-based memory API:** For the new collector and arena, we needed a
  new API to make handling gc-references safe. Hence a new API model, graciously
  borrowed from the great `gc-arena` crate, has been introduced. Below is the
  lower-level `scheme-rs-gc` crate API (`scheme-rs` exposes `Mutator` and
  `GcScope` via `Runtime::handle()`):
  ```rust
  let mut mutator = arena.mutator();

  // Plain Rust values can be returned out of a scope, while heap values
  // branded with `'gc` (such as `arr`) cannot escape the closure.
  let sum = mutator.enter(|scope| {
      let arr = HeapArray::from_iter(scope, [1usize, 2, 3]).unwrap();
      arr.iter().sum::<usize>()
  });
  assert_eq!(sum, 6);
  // Long-running scopes can periodically yield to the collector at a
  // safepoint, passing all live heap references used after the park.
  mutator.enter(|scope| {
      let arr = HeapArray::from_iter(scope, [10usize, 20]).unwrap();
      // SAFETY: Every live heap reference used after `park` must be reachable
      // from the roots passed here, or it may be reclaimed by the collector.
      unsafe { scope.park(&arr) };
      assert_eq!(arr[0] + arr[1], 30);
  });
  ```
  The `Mutator` is the unit of the arena. It's safe to pass the mutator between threads, so
  it's compatible with tokio tasks and async usage. 
- **Changed `Embeddable` to now require `type Scoped<'gc>` (and `ValueSlot<'gc>` for mutable
  GC fields):**
  `Embeddable` requires `Any` (`'static`) so scheme-rs can key embedded types by
  `TypeId` and store a single static layout/vtable in the RTD, whereas types
  holding GC references carry the non-`'static` scope lifetime `'gc`. Implement
  `Embeddable` for the `'static` key type (`MyType<'static>`) with
  `type Scoped<'gc> = MyType<'gc>` (or `type Scoped<'gc> = Self` when the type
  holds no GC values). `#[derive(Embeddable)]` and `rtd!` implement
  `ScopedEmbeddable<'gc>` and check that `Self` and `Self::Scoped<'gc>` have
  identical layout. Types holding GC references must implement `Trace`
  (`#[derive(Trace)]`); immutable `Value<'gc>` fields can be stored directly,
  while any GC value that mutates after publication must be wrapped in
  `ValueSlot<'gc>` (or `Cell<'gc>`) so writes go through the LXR write barrier:

  ```rust
  // Plain Rust type (no GC references):
  #[derive(Trace)]
  struct Vec2 { x: f64, y: f64 }

  unsafe impl Embeddable for Vec2 {
      type Scoped<'gc> = Self;

      fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
          rtd!(scope, ty: Vec2, name: "vec2", sealed: true)
      }
  }

  // Type holding a mutable GC value:
  #[derive(Trace)]
  struct Boxed<'gc>(ValueSlot<'gc>);

  unsafe impl Embeddable for Boxed<'static> {
      type Scoped<'gc> = Boxed<'gc>;

      fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
          rtd!(
              scope,
              ty: Boxed<'static>,
              name: "boxed",
              fields: ["val"],
              constructor: |_scope, val| Ok(Boxed(unsafe { ValueSlot::new(val) }))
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
  ```

- **Changed embedder API:** Each thread that enters Scheme creates a `Mutator` via
  `Runtime::handle().mutator()`, reads or allocates values inside
  `m.enter(|scope| ...)`, and keeps values across scopes with
  `value.root(scope)` / `rooted.read(scope)` (or typed handles like
  `RootedProcedure`). Constructing values from Rust types that may allocate uses
  `Value::new(scope, x)` and the `IntoValue<'gc>` trait (with
  `Value::immediate_from(x)` for non-allocating immediates).

  `#[define]` bridge functions now come in two forms:
  - Scope form, in which the function runs inside a `GcScope`. Cannot (safely)
    call Scheme directly, but can tail-call via returning `Application`. These
    functions delay GC pauses and should not perform long work without yielding.
    These functions get to work on `Value<'gc>` directly.
  - Mutator form, which runs outside a `GcScope` with the possibility to enter
    one using the provided `Mutator`. These functions operate on rooted values
    (`RootedValue`, `Rooted<T>`) or plain Rust types.

  ```rust
  // Scope form: runs inside a single GC scope. Cannot call Scheme directly,
  // but can allocate with `&GcScope<'gc>` and tail-call via `Application<'gc>`.
  #[define(name = "inc", lib = "(example)")]
  fn inc<'gc>(scope: &GcScope<'gc>, x: Value<'gc>) -> Result<Value<'gc>, Exception> {
      Ok(Value::new(scope, i64::try_from(x)? + 1))
  }

  #[define(name = "apply-to", lib = "(example)")]
  fn apply_to<'gc>(f: Procedure<'gc>, x: Value<'gc>) -> Application<'gc> {
      Application::new(f, [x])
  }

  // Mutator form: runs outside a GC scope with `&mut Mutator` and rooted or
  // plain Rust arguments. Can call back into Scheme or perform blocking/async work,
  // without inhibiting the GC pauses.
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

- Changed `hashtable-update!`: no longer locks the table while its procedure runs. The
  procedure can use the same table, but updates of one key from several threads
  at the same time can be lost. Use a lock around the call to prevent this.
- Changed `ContBarrier` to `Execution`.
- Deleted the params (Rust mutable vars exposed to scheme) previously found in `ContBarrier`,
  due to a conflict with different lifetimes. 

#### Migration guide

- **Runtime calls:** Create `let mut m = Runtime::handle().mutator();` and pass
  `&mut m` to `env.import(&mut m, "(rnrs)")`, `env.eval(&mut m, ...)`, and
  `m.call(&proc, &args)` (replacing `proc.call(&args, &mut ContBarrier::new())`).
- **Stored values:** Use `Value<'gc>` inside scopes and `RootedValue` /
  `Rooted<T>` (e.g. `RootedProcedure`) outside scopes, converting with
  `.root(scope)` and `.read(scope)`.
- **Value construction:** Replace `Value::from(x)` with `Value::new(scope, x)`
  (or `Value::immediate_from(x)` for immediates), and replace custom
  `From<T> for Value` impls with `IntoValue<'gc>`.
- **`#[define]` bridges:** Keep non-reentering bridges in scope form (adding
  `scope: &GcScope<'gc>` only when allocating, or returning `Application<'gc>`
  for tail calls). Switch bridges that call Scheme or block/await to mutator
  form (`m: &mut Mutator` with rooted/plain Rust arguments and return type).
- **`Embeddable` types:** Add `type Scoped<'gc> = Self;` (or implement on
  `MyType<'static>` with `type Scoped<'gc> = MyType<'gc>`, using `Value<'gc>`
  for immutable fields and `ValueSlot<'gc>` or `Cell<'gc>` for mutable GC
  fields), and pass `scope: &GcScope<'gc>` to `rtd(scope)`, `rtd!(scope, ...)`,
  `get_field`, and `set_field`.

## [0.2.0] - 2026-05-06

### Added

- Added import restrictions system via allowlists (thanks @wizzeh!).
- Added automatically importing  `(rnrs (6))` if no imports are present in a 
  scheme program.
- Added Basic threading library `(threads (1))`.
- Added values parameter to `abort-to-prompt` in order to allow calling prompt
  handlers with values.
- Added method for accessing Rust mutable references in Scheme within a 
  static delimited continuation via `ContBarrier`.
- Added `r6rs` enumeration sets.
- Improved exception printing (thanks @xnacly!).
- Added Shinn-Wright pattern matcher accessible via `(lang (1))`.
- Allow for `_` to be a keyword in `syntax-rules` and `syntax-case` macros.

### Changed

- Renamed `DynamicState` to `ContBarrier` to better reflect its new role.
- Attempting to call an escape procedure outside the current continuation 
  barrier now throws a runtime error.

### Fixed

- Fixed `(define ())` panicking.
- Fixed erroneous header formatting in docs.
- Aligned error messages with Rust conventions (thanks @wizzeh!).
- Fixed non-determinism in Gc tests.
- Fixed re-defining of top level items causing a panic.
- Fixed `Gc` not requiring `Send`.
- Various performance improvements to the runtime system and garbage collector.
- Various fixes to reach higher parity in the R6RS test suite (26 of 2445).
