// A thread that waits must leave its scope first, or a stop waits for it. If one
// test fails, the world stays stopped and the others fail with it: run it alone.
#![cfg(not(feature = "async"))]

use std::{
    any::Any,
    sync::{
        atomic::{AtomicBool, AtomicUsize, Ordering},
        mpsc::{Receiver, channel},
    },
    thread::{sleep, spawn, yield_now},
    time::Duration,
};

use scheme_rs::{
    env::TopLevelEnvironment,
    exceptions::Exception,
    gc::GcScope,
    ports::{BufferMode, CloseFn, GetPosFn, IntoPort, Port, ReadFn, SetPosFn, WriteFn},
    registry::define,
    runtime::Runtime,
};
use scheme_rs_gc::stop_the_world;

const LONG: Duration = Duration::from_secs(20);

/// Where a thread waits until the test opens it.
struct Gate {
    waiting: AtomicUsize,
    open: AtomicBool,
}

impl Gate {
    const fn new() -> Self {
        Self {
            waiting: AtomicUsize::new(0),
            open: AtomicBool::new(false),
        }
    }

    fn wait(&self) {
        self.waiting.fetch_add(1, Ordering::Relaxed);
        wait_until(|| self.open.load(Ordering::Relaxed));
    }

    fn wait_for_arrival(&self) {
        wait_until(|| self.waiting.load(Ordering::Relaxed) > 0);
    }

    fn open(&self) {
        self.open.store(true, Ordering::Relaxed);
    }
}

static GATES: [Gate; 5] = [const { Gate::new() }; 5];

fn wait_until(ready: impl Fn() -> bool) {
    while !ready() {
        yield_now();
    }
}

#[define(name = "wait-at-gate", lib = "(tests gate)")]
fn wait_at_gate(gate: usize, scope: &GcScope<'_>) {
    unsafe { scope.outside(&(), |_| GATES[gate].wait()) }
}

fn on_a_thread<T: Send + 'static>(f: impl FnOnce() -> T + Send + 'static) -> Receiver<T> {
    let (tx, rx) = channel();
    spawn(move || tx.send(f()));
    rx
}

fn environment(definitions: &str) -> TopLevelEnvironment {
    let env = TopLevelEnvironment::new_repl();
    let code = format!("(import (rnrs) (threads) (tests gate)) {definitions} 0");
    env.eval(&mut Runtime::handle().mutator(), true, &code)
        .unwrap();
    env
}

/// Evaluates `code` on another thread. Its result shows that the thread ended.
fn eval(env: &TopLevelEnvironment, code: &str) -> Receiver<Result<(), Exception>> {
    let (env, code) = (env.clone(), code.to_string());
    on_a_thread(move || {
        env.eval(&mut Runtime::handle().mutator(), true, &code)
            .map(drop)
    })
}

/// Whether stops end while other threads wait. Gives those threads time to come
/// to their wait first.
fn stops_end() -> bool {
    sleep(Duration::from_millis(50));
    on_a_thread(|| {
        for _ in 0..20 {
            drop(stop_the_world());
            sleep(Duration::from_millis(1));
        }
    })
    .recv_timeout(Duration::from_secs(10))
    .is_ok()
}

#[test]
fn a_join_does_not_delay_a_stop() {
    let env = environment("");
    let join = eval(&env, "(join (spawn (lambda () (wait-at-gate 0))))");
    GATES[0].wait_for_arrival();
    assert!(stops_end());
    GATES[0].open();
    join.recv_timeout(LONG).unwrap().unwrap();
}

#[test]
fn a_sleep_does_not_delay_a_stop() {
    let env = environment("");
    let _asleep = eval(&env, "(sleep 60000)");
    assert!(stops_end());
}

#[test]
fn a_thread_that_waits_for_a_port_does_not_delay_a_stop() {
    let env = environment(
        "(define (read! bv start count)
           (wait-at-gate 1)
           (bytevector-u8-set! bv start 1)
           1)
         (define port (make-custom-binary-input-port \"port\" read! #f #f #f))",
    );
    let first = eval(&env, "(get-u8 port)");
    GATES[1].wait_for_arrival();
    let second = eval(&env, "(get-u8 port)");
    assert!(stops_end());
    GATES[1].open();
    first.recv_timeout(LONG).unwrap().unwrap();
    second.recv_timeout(LONG).unwrap().unwrap();
}

const TABLE_USES: [&str; 10] = [
    "(hashtable-ref t 1 0)",
    "(hashtable-set! t 1 0)",
    "(hashtable-delete! t 1)",
    "(hashtable-contains? t 1)",
    "(hashtable-update! t 1 (lambda (x) x) 0)",
    "(hashtable-size t)",
    "(hashtable-keys t)",
    "(hashtable-entries t)",
    "(hashtable-copy t)",
    "(hashtable-clear! t)",
];

#[test]
fn a_thread_that_waits_for_a_hashtable_does_not_delay_a_stop() {
    let env = environment(
        "(define t (make-hashtable (lambda (k) 0) =))
         (hashtable-set! t 1 0)",
    );
    let update = eval(
        &env,
        "(hashtable-update! t 1 (lambda (x) (wait-at-gate 2) x) 0)",
    );
    GATES[2].wait_for_arrival();
    let uses: Vec<_> = TABLE_USES.iter().map(|code| eval(&env, code)).collect();
    assert!(stops_end());
    GATES[2].open();
    update.recv_timeout(LONG).unwrap().unwrap();
    for table_use in uses {
        table_use.recv_timeout(LONG).unwrap().unwrap();
    }
}

#[test]
fn a_write_of_a_bytevector_does_not_delay_a_stop() {
    let env = environment(
        "(define (write! bv start count) (wait-at-gate 3) count)
         (define port (make-custom-binary-output-port \"port\" write! #f #f #f))
         (define bytes (make-bytevector 10000 0))",
    );
    let write = eval(&env, "(put-bytevector port bytes)");
    GATES[3].wait_for_arrival();
    let change = eval(&env, "(bytevector-u8-set! bytes 0 1)");
    assert!(stops_end());
    GATES[3].open();
    write.recv_timeout(LONG).unwrap().unwrap();
    change.recv_timeout(LONG).unwrap().unwrap();
}

/// A native port whose operations block.
struct Blocking;

fn block(any: &mut dyn Any) {
    assert!(any.is::<Blocking>());
    GATES[4].wait();
}

impl IntoPort for Blocking {
    fn read_fn() -> Option<ReadFn> {
        Some(Box::new(|any, _| {
            block(any);
            Ok(0)
        }))
    }

    fn write_fn() -> Option<WriteFn> {
        Some(Box::new(|any, _| {
            block(any);
            Ok(())
        }))
    }

    fn seek_fns() -> Option<(GetPosFn, SetPosFn)> {
        let get: GetPosFn = Box::new(|any| {
            block(any);
            Ok(0)
        });
        let set: SetPosFn = Box::new(|any, _| {
            block(any);
            Ok(())
        });
        Some((get, set))
    }

    fn close_fn() -> Option<CloseFn> {
        Some(Box::new(|any| {
            block(any);
            Ok(())
        }))
    }
}

#[define(name = "blocking-port", lib = "(tests gate)")]
fn blocking_port<'gc>(scope: &GcScope<'gc>, writes: bool) -> Port<'gc> {
    let mode = BufferMode::None;
    Port::new_with_flags(
        scope, "blocking", Blocking, !writes, writes, true, true, true, mode, None,
    )
}

#[test]
fn blocking_io_does_not_delay_a_stop() {
    let env = environment("");
    let uses = [
        "(get-u8 (blocking-port #f))",
        "(put-u8 (blocking-port #t) 0)",
        "(port-position (blocking-port #f))",
        "(set-port-position! (blocking-port #f) 0)",
        "(close-port (blocking-port #f))",
    ]
    .map(|code| eval(&env, code));
    wait_until(|| GATES[4].waiting.load(Ordering::Relaxed) == uses.len());
    assert!(stops_end());
    GATES[4].open();
    for port_use in uses {
        port_use.recv_timeout(LONG).unwrap().unwrap();
    }
}
