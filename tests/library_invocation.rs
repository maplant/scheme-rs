#![cfg(not(feature = "async"))]

use std::{
    sync::{
        atomic::{AtomicBool, AtomicUsize, Ordering},
        mpsc::{Receiver, RecvTimeoutError, channel},
    },
    thread::{spawn, yield_now},
    time::Duration,
};

use scheme_rs::{
    env::{ImportPolicy, TopLevelEnvironment},
    gc::GcScope,
    registry::define,
    runtime::Runtime,
};
use scheme_rs_gc::stop_the_world;

const SOON: Duration = Duration::from_millis(300);
const LONG: Duration = Duration::from_secs(20);

/// The body of a library that waits until the test opens it.
struct Body {
    runs: AtomicUsize,
    open: AtomicBool,
}

impl Body {
    const fn new() -> Self {
        Self {
            runs: AtomicUsize::new(0),
            open: AtomicBool::new(false),
        }
    }

    fn runs(&self) -> usize {
        self.runs.load(Ordering::Relaxed)
    }

    fn open(&self) {
        self.open.store(true, Ordering::Relaxed);
    }
}

static BODIES: [Body; 1] = [const { Body::new() }; 1];

fn wait_until(ready: impl Fn() -> bool) {
    while !ready() {
        yield_now();
    }
}

#[define(name = "run-body", lib = "(tests body)")]
fn run_body(body: usize, scope: &GcScope<'_>) {
    let body = &BODIES[body];
    body.runs.fetch_add(1, Ordering::Relaxed);
    unsafe { scope.outside(&(), |_| wait_until(|| body.open.load(Ordering::Relaxed))) }
}

/// An environment that imports the library `name`, which exports `v`.
fn importer(name: &str) -> TopLevelEnvironment {
    let env = TopLevelEnvironment::new_repl();
    let m = &mut Runtime::handle().mutator();
    env.import(m, &format!("(tests {name})")).unwrap();
    env
}

fn define_library(name: &str, definitions: &str) {
    let lib = format!(
        "(library (tests {name})
           (export v)
           (import (rnrs) (rnrs eval) (tests body))
           {definitions})"
    );
    let rt = Runtime::handle();
    rt.def_lib(&mut rt.mutator(), &lib).unwrap();
}

fn read_v(env: &TopLevelEnvironment) -> i64 {
    let m = &mut Runtime::handle().mutator();
    let v = env.eval(m, ImportPolicy::Allow, "v").unwrap();
    m.enter(|scope| i64::try_from(v[0].read(scope)).unwrap())
}

fn on_a_thread<T: Send + 'static>(f: impl FnOnce() -> T + Send + 'static) -> Receiver<T> {
    let (tx, rx) = channel();
    spawn(move || tx.send(f()));
    rx
}

#[test]
fn waiting_for_library_invocation_runs_once_and_allows_stops() {
    define_library("shared", "(define v (begin (run-body 0) 42))");
    let [first, second] = [importer("shared"), importer("shared")];
    let first = on_a_thread(move || read_v(&first));
    wait_until(|| BODIES[0].runs() > 0);
    let second = on_a_thread(move || read_v(&second));
    assert_eq!(second.recv_timeout(SOON), Err(RecvTimeoutError::Timeout));
    let stop = on_a_thread(|| drop(stop_the_world()));
    let stopped = stop.recv_timeout(LONG);
    BODIES[0].open();
    assert!(stopped.is_ok(), "a thread waits for a library in a scope");
    assert_eq!(first.recv_timeout(LONG), Ok(42));
    assert_eq!(second.recv_timeout(LONG), Ok(42));
    assert_eq!(BODIES[0].runs(), 1);
}
