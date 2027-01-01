// Alone in its binary: a stop from another test would come between the steps of
// this one, and if it fails, the world stays stopped.

use std::{
    sync::{
        atomic::{AtomicBool, Ordering},
        mpsc::channel,
    },
    thread::{spawn, yield_now},
    time::Duration,
};

use scheme_rs::{
    ports::Codec,
    records::{Embedded, StaticEmbedded},
    runtime::Runtime,
};
use scheme_rs_gc::{should_park, stop_the_world};

static STARTED: AtomicBool = AtomicBool::new(false);
static WAITS: AtomicBool = AtomicBool::new(false);
static STATIC: StaticEmbedded<Codec> = StaticEmbedded::new(|scope| {
    STARTED.store(true, Ordering::Relaxed);
    wait_until(|| WAITS.load(Ordering::Relaxed) && should_park());
    Embedded::new(scope, Codec::Utf8)
});

fn wait_until(ready: impl Fn() -> bool) {
    while !ready() {
        yield_now();
    }
}

#[test]
fn a_stop_during_the_first_use_of_a_static_ends() {
    let (done_tx, done) = channel();
    Runtime::handle();
    let run = |f: fn()| {
        let done_tx = done_tx.clone();
        spawn(move || {
            f();
            done_tx.send(()).unwrap();
        });
    };
    run(|| {
        Runtime::handle()
            .mutator()
            .enter(|scope| _ = STATIC.get(scope))
    });
    run(|| {
        wait_until(|| STARTED.load(Ordering::Relaxed));
        Runtime::handle().mutator().enter(|scope| {
            WAITS.store(true, Ordering::Relaxed);
            _ = STATIC.get(scope);
        });
    });
    run(|| {
        wait_until(|| WAITS.load(Ordering::Relaxed));
        drop(stop_the_world());
    });
    for _ in 0..3 {
        done.recv_timeout(Duration::from_secs(10))
            .expect("a thread waits for the static in a scope");
    }
}
