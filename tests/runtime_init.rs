// Alone in its binary: the runtime initializes once, and if the test fails, the
// world stays stopped.

use std::{
    sync::mpsc::channel,
    thread::{sleep, spawn},
    time::Duration,
};

use scheme_rs::{gc::init_gc, runtime::Runtime};
use scheme_rs_gc::stop_the_world;

#[test]
fn a_stop_during_the_first_use_of_the_runtime_ends() {
    init_gc().unwrap();
    let (done_tx, done) = channel();
    let run = |f: fn()| {
        let done_tx = done_tx.clone();
        spawn(move || {
            f();
            done_tx.send(()).unwrap();
        });
        sleep(Duration::from_millis(5));
    };
    run(|| _ = Runtime::handle());
    run(|| Runtime::handle().mutator().enter(|_| _ = Runtime::handle()));
    run(|| drop(stop_the_world()));
    for _ in 0..3 {
        done.recv_timeout(Duration::from_secs(30))
            .expect("a thread waits for the runtime in a scope");
    }
}
