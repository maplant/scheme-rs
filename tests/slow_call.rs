#![cfg(not(feature = "async"))]
//! A known primitive that leaves the scope in some cases, called from JIT code and
//! from the trampoline.

use std::{
    env::temp_dir,
    fs::write,
    process,
    sync::atomic::{AtomicUsize, Ordering},
};

use scheme_rs::{
    env::TopLevelEnvironment,
    exceptions::Exception,
    gc::{GcScope, HeapObject, Mutator, RootedValue, Trace, collect_garbage},
    proc::{Application, BridgePtr, Call, Known, Procedure, RootedProcedure},
    records::Embeddable,
    registry::define,
    runtime::Runtime,
    value::Value,
};

/// `x` if `f` is false, else `(f x)`.
#[define(name = "maybe-call", lib = "(tests slow)")]
fn maybe_call<'gc>(
    scope: &GcScope<'gc>,
    f: Value<'gc>,
    x: Value<'gc>,
) -> Result<Known<'gc, Value<'gc>>, Exception> {
    if f.is_true() {
        let call = Procedure::new(scope, [f], call_outside as BridgePtr);
        return Ok(Known::Slow(Application::new(call, [x])));
    }
    Ok(Known::Done(x))
}

#[define]
fn call_outside(
    m: &mut Mutator,
    #[env] f: RootedProcedure,
    x: RootedValue,
) -> Result<RootedValue, Exception> {
    Ok(m.call(&f, &[x])?.remove(0))
}

/// As `maybe-call`, but without a result.
#[define(name = "maybe-call!", lib = "(tests slow)")]
fn maybe_call_bang<'gc>(
    scope: &GcScope<'gc>,
    f: Value<'gc>,
    x: Value<'gc>,
) -> Result<Known<'gc, ()>, Exception> {
    if f.is_true() {
        let call = Procedure::new(scope, [f], call_outside_bang as BridgePtr);
        return Ok(Known::Slow(Application::new(call, [x])));
    }
    Ok(Known::Done(()))
}

#[define]
fn call_outside_bang(
    m: &mut Mutator,
    #[env] f: RootedProcedure,
    x: RootedValue,
) -> Result<(), Exception> {
    m.call(&f, &[x]).map(drop)
}

/// Has no result, but its application gives the one of `f`.
#[define(name = "ignore-result!", lib = "(tests slow)")]
fn ignore_result<'gc>(f: Procedure<'gc>, x: Value<'gc>) -> Result<Known<'gc, ()>, Exception> {
    Ok(Known::Slow(Application::new(f, [x])))
}

static FREED: AtomicUsize = AtomicUsize::new(0);

#[derive(Embeddable)]
#[scheme(name = "canary", sealed = true, opaque = true)]
struct Canary;

unsafe impl Trace for Canary {
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {
        FREED.fetch_add(1, Ordering::Relaxed);
    }
}

#[define(name = "canary", lib = "(tests slow)")]
fn canary<'gc>(scope: &GcScope<'gc>, _x: Value<'gc>) -> Value<'gc> {
    Value::new(scope, Canary)
}

/// What `code` returns, as text.
fn eval(code: &str) -> String {
    let code = format!("(import (rnrs) (tests slow)) {code}");
    let m = &mut Runtime::handle().mutator();
    let values = TopLevelEnvironment::new_repl()
        .eval(m, true, &code)
        .unwrap();
    m.enter(|scope| values[0].read(scope).to_string())
}

#[test]
fn slow_call_values_and_errors() {
    let code = "(define (f g x) (let ((y (maybe-call g x))) (list y y)))
                (define seen '())
                (define (f! g x) (maybe-call! g x) (cons 'after seen))
                (define (e x) (list (maybe-call (lambda (x) (raise (list 'bad x))) x)))
                (list (f #f 1)
                      (f (lambda (x) (+ x 1)) 1)
                      (f! #f 1)
                      (f! (lambda (x) (set! seen (list x))) 2)
                      (guard (err (#t err)) (e 1)))";
    assert_eq!(eval(code), "((1 1) (2 2) (after) (after 2) (bad 1))");
}

#[test]
fn a_slow_call_without_a_value_ignores_the_one_of_its_application() {
    let code = "(define (f g x) (let ((y (ignore-result! g x))) (list y y)))
                (list (f (lambda (x) (canary x)) 1)
                      (call-with-values (lambda () (apply ignore-result! (list canary 1))) list))";
    assert_eq!(eval(code), "((() ()) ())");
    collect_garbage();
    collect_garbage();
    assert_eq!(FREED.load(Ordering::Relaxed), 2);
}

#[test]
fn a_raised_procedure_is_not_a_request() {
    let code = "(define called #f)
                (define (evil . _) (set! called #t) 1)
                (define (raise-evil x) (raise evil))
                (define (f x) (list (maybe-call raise-evil x)))
                (define (caught thunk) (eq? evil (guard (e (#t e)) (thunk))))
                (list (caught (lambda () (f 1)))
                      (caught (lambda () (apply maybe-call (list raise-evil 1))))
                      called)";
    assert_eq!(eval(code), "(#t #t #f)");
}

#[test]
fn trampoline_runs_slow_calls() {
    let code = "(define (inc x) (+ x 1))
                (define seen #f)
                (define (see x) (set! seen x))
                (apply maybe-call! (list see 5))
                (list (map maybe-call (list #f inc) '(1 1))
                      (call-with-values (lambda () (apply maybe-call! (list see 6))) list)
                      seen)";
    assert_eq!(eval(code), "((1 2) () 6)");
}

#[test]
fn a_known_primitive_without_a_result_gives_one_value() {
    let path = temp_dir().join(format!("scheme-rs-one-value-{}", process::id()));
    let file = format!("{:?}", path.to_str().unwrap());
    let code = format!(
        "(import (threads))
         (define builtin (make-eqv-hashtable))
         (define custom (make-hashtable (lambda (x) 1) (lambda (x y) (= x y))))
         (define pos 0)
         (define port
           (make-custom-binary-input/output-port
             \"port\" (lambda _ 0) (lambda (bv start count) count)
             (lambda () pos) (lambda (new) (set! pos new)) #f))
         (define text (transcoded-port port (native-transcoder)))
         (define (all table)
           (list (hashtable-set! table 1 1) (hashtable-delete! table 1)))
         (define (ports)
           (list (set-port-position! text 0) (flush-output-port text) (put-datum text 1)))
         (define (others)
           (list (delete-file {file}) (sleep 0)))
         (list (all builtin) (all custom) (ports) (others))"
    );
    write(&path, "").unwrap();
    assert_eq!(eval(&code), "((() ()) (() ()) (() () ()) (() ()))");
    assert!(!path.exists());
}
