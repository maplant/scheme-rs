// Alone in its binary: the loops run until the process ends.

use std::{
    sync::mpsc::channel,
    thread::{sleep, spawn},
    time::Duration,
};

use scheme_rs::{env::TopLevelEnvironment, runtime::Runtime};
use scheme_rs_gc::stop_the_world;

#[cfg(not(feature = "async"))]
fn block_on<T>(val: T) -> T {
    val
}

#[cfg(feature = "async")]
fn block_on<T>(fut: impl std::future::Future<Output = T>) -> T {
    use std::sync::LazyLock;
    use tokio::runtime::Runtime as TokioRuntime;

    static RT: LazyLock<TokioRuntime> = LazyLock::new(|| TokioRuntime::new().unwrap());
    RT.block_on(fut)
}

#[test]
fn a_loop_in_compiled_code_does_not_delay_a_stop() {
    let (started_tx, started) = channel();
    for code in [
        "(let loop () (loop))",
        "(let loop ((i 0)) (if (= i 1) (loop 0) (loop 1)))",
        "(letrec ((f (lambda (g) (g f))) (h (lambda (g) (g h)))) (f h))",
    ] {
        let started_tx = started_tx.clone();
        spawn(move || {
            let env = TopLevelEnvironment::new_repl();
            let m = &mut Runtime::handle().mutator();
            block_on(env.import(m, "(rnrs)")).unwrap();
            started_tx.send(()).unwrap();
            block_on(env.eval(m, true, code)).map(drop)
        });
    }
    for _ in 0..3 {
        started.recv().unwrap();
    }
    sleep(Duration::from_millis(500));

    let (stopped_tx, stopped) = channel();
    spawn(move || {
        drop(stop_the_world());
        stopped_tx.send(()).unwrap();
    });
    stopped
        .recv_timeout(Duration::from_secs(10))
        .expect("a loop does not reach a safepoint");
}
