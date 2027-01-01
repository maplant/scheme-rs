// Bridges that take a `&mut Mutator` run outside of a scope and can call Scheme.
#![cfg(not(feature = "async"))]

use std::{sync::mpsc::channel, thread::spawn, time::Duration};

use scheme_rs::{
    env::TopLevelEnvironment,
    exceptions::Exception,
    gc::{GcScope, Mutator, RootedValue},
    proc::{Call, Procedure, RootedProcedure},
    registry::define,
    runtime::Runtime,
    value::Value,
};
use scheme_rs_gc::stop_the_world;

#[define(name = "apply-and-inc", lib = "(tests mutator)")]
fn apply_and_inc(
    m: &mut Mutator,
    f: RootedProcedure,
    x: RootedValue,
) -> Result<RootedValue, Exception> {
    let r = m.call(&f, &[x])?;
    m.enter(|scope| Ok(Value::new(scope, i64::try_from(r[0].read(scope))? + 1).root(scope)))
}

#[define(name = "mixed", lib = "(tests mutator)")]
#[allow(clippy::too_many_arguments)]
fn mixed(
    a: usize,
    b: bool,
    m: &mut Mutator,
    c: RootedValue,
    d: char,
    e: usize,
    f: Option<RootedProcedure>,
    #[rest_args] rest: RootedValue,
) -> Result<(usize, RootedValue), Exception> {
    assert!(b && d == 'd');
    match f {
        Some(f) => Ok((a + e, m.call(&f, &[c, rest])?.remove(0))),
        None => Ok((a + e, c)),
    }
}

#[define(name = "call-twice", lib = "(tests mutator)")]
fn call_twice(m: &mut Mutator, f: RootedProcedure) -> Result<Vec<RootedValue>, Exception> {
    m.call(&f, &[])?;
    m.call(&f, &[])
}

#[define(name = "no-result", lib = "(tests mutator)")]
fn no_result(_m: &mut Mutator, _n: usize) {}

#[define(name = "in-scope", lib = "(tests mutator)")]
fn in_scope<'gc>(_f: Procedure<'gc>, _n: usize) {}

#[define(name = "outside", lib = "(tests mutator)")]
fn outside(_m: &mut Mutator, _f: RootedProcedure, _n: usize) {}

#[define]
fn captured(
    #[env] x: RootedValue,
    m: &mut Mutator,
    f: RootedProcedure,
) -> Result<RootedValue, Exception> {
    Ok(m.call(&f, &[x])?.remove(0))
}

#[define(name = "make-captured", lib = "(tests mutator)")]
fn make_captured<'gc>(scope: &GcScope<'gc>, x: Value<'gc>) -> Procedure<'gc> {
    Procedure::new(scope, [x], captured as scheme_rs::proc::BridgePtr)
}

#[define(name = "stop-the-world", lib = "(tests mutator)")]
fn stop(_m: &mut Mutator) -> bool {
    let (tx, stopped) = channel();
    spawn(move || {
        drop(stop_the_world());
        tx.send(())
    });
    stopped.recv_timeout(Duration::from_secs(10)).is_ok()
}

/// What `code` returns, as text.
fn eval(code: &str) -> String {
    let code = format!(
        "(import (rnrs) (tests mutator))
         (define-syntax message
           (syntax-rules ()
             ((_ expr) (guard (e (#t (condition-message e))) expr))))
         {code}"
    );
    let env = TopLevelEnvironment::new_repl();
    let values = env.eval(&mut Runtime::handle().mutator(), true, &code);
    format!("{:?}", values.unwrap())
}

#[test]
fn a_bridge_calls_scheme() {
    assert_eq!(eval("(apply-and-inc (lambda (x) (* x 2)) 20)"), "[41]");
    // More than one level.
    assert_eq!(
        eval("(apply-and-inc (lambda (x) (apply-and-inc (lambda (y) y) x)) 1)"),
        "[3]"
    );
    assert_eq!(eval("((make-captured 'x) list)"), "[(x)]");
}

#[test]
fn a_bridge_returns_the_values_of_a_call() {
    for values in ["()", "(1)", "(1 (2))", "(1 2 3 4 5 6)"] {
        let call = format!("(call-twice (lambda () (apply values '{values})))");
        let list = eval(&format!("(call-with-values (lambda () {call}) list)"));
        assert_eq!(list, format!("[{values}]"));
    }
}

#[test]
fn arguments_become_handles_or_rust_types() {
    let values = |call: &str| eval(&format!("(call-with-values (lambda () {call}) list)"));
    assert_eq!(values("(mixed 1 #t 'c #\\d 2)"), "[(3 c)]");
    assert_eq!(values("(mixed 1 #t 'c #\\d 2 list)"), "[(3 (c ()))]");
    assert_eq!(values("(mixed 1 #t 'c #\\d 2 list 6 7)"), "[(3 (c (6 7)))]");
    assert_eq!(values("(no-result 1)"), "[()]");
}

#[test]
fn wrong_arguments_raise_as_in_scope_form() {
    for args in ["1 1", "car car", "", "car", "car 1 1", "car 1 1 1 1 1"] {
        let raised = eval(&format!("(message (outside {args}))"));
        assert_eq!(raised, eval(&format!("(message (in-scope {args}))")));
        assert!(raised.contains("expected"), "{raised}");
    }
}

#[test]
fn an_error_of_a_call_is_an_exception() {
    assert_eq!(
        eval("(message (apply-and-inc (lambda (x) (error 'f \"raised\")) 1))"),
        "[\"raised\"]"
    );
    assert_eq!(
        eval("(call/cc (lambda (k) (message (apply-and-inc k 1))))"),
        "[\"attempt to cross continuation barrier\"]"
    );
}

#[test]
fn a_pause_occurs_while_a_bridge_runs() {
    assert_eq!(eval("(stop-the-world)"), "[#t]");
    // Also in the Scheme code that it calls.
    assert_eq!(
        eval("(apply-and-inc (lambda (x) (if (stop-the-world) x 0)) 1)"),
        "[2]"
    );
}

#[test]
fn a_handle_becomes_a_typed_handle_without_a_scope() {
    let m = &mut Runtime::handle().mutator();
    let env = TopLevelEnvironment::new_repl();
    env.import(m, "(rnrs)").unwrap();
    let values = env.eval(m, true, "(values car 1)").unwrap();

    let car: RootedProcedure = values[0].clone().try_into().unwrap();
    let pair = env.eval(m, true, "'(a . b)").unwrap();
    assert_eq!(format!("{:?}", m.call(&car, &pair).unwrap()), "[a]");

    let without_a_scope = RootedProcedure::try_from(values[1].clone()).unwrap_err();
    let in_a_scope = m.enter(|scope| {
        Procedure::try_from(values[1].read(scope))
            .map(drop)
            .unwrap_err()
    });
    assert_eq!(without_a_scope.to_string(), in_a_scope.to_string());
    // The same in a scope.
    m.enter(|_| assert!(RootedProcedure::try_from(values[1].clone()).is_err()));
}
