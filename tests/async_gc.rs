#![cfg(all(feature = "async", feature = "tokio"))]

use std::{
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    time::Duration,
};

use scheme_rs::{
    env::TopLevelEnvironment,
    gc::{collect_cycles, collect_garbage},
    runtime::Runtime,
};

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn sleep_roots_heap_values_and_call_cc_across_gc() {
    let done = Arc::new(AtomicBool::new(false));
    let done_gc = done.clone();
    let gc_task = tokio::spawn(async move {
        while !done_gc.load(Ordering::Relaxed) {
            collect_garbage().await;
            collect_cycles().await;
            tokio::time::sleep(Duration::from_millis(5)).await;
        }
    });

    let code = "
        (import (rnrs) (async))
        (call/cc
          (lambda (k)
            (let ((nums (list 1 2 3 4 5))
                  (msg (string-append \"hel\" \"lo\"))
                  (pair (cons 'left 'right)))
              (let ((capture (lambda () (list nums msg pair))))
                (sleep 30)
                (k (capture))))))";
    let env = TopLevelEnvironment::new_repl();
    let m = &mut Runtime::handle().mutator();
    let results = env.eval(m, true, code).await.unwrap();
    done.store(true, Ordering::Relaxed);
    gc_task.await.unwrap();

    m.enter(|scope| {
        assert_eq!(results.len(), 1);
        assert_eq!(
            format!("{:?}", results[0].read(scope)),
            "((1 2 3 4 5) \"hello\" (left . right))"
        );
    });
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn async_macro_transformer_expands_and_evaluates() {
    let code = "
        (import (rnrs) (for (async) expand))
        (define-syntax delayed
          (lambda (stx)
            (sleep 10)
            (syntax-case stx ()
              ((_ expr) #'expr))))
        (delayed (+ 20 22))";
    let env = TopLevelEnvironment::new_repl();
    let m = &mut Runtime::handle().mutator();
    let results = env.eval(m, true, code).await.unwrap();
    m.enter(|scope| {
        assert_eq!(results.len(), 1);
        assert_eq!(i64::try_from(results[0].read(scope)).unwrap(), 42);
    });
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn spawn_await_and_concurrent_gc_across_worker_threads() {
    let done = Arc::new(AtomicBool::new(false));
    let done_gc = done.clone();
    let gc_task = tokio::spawn(async move {
        while !done_gc.load(Ordering::Relaxed) {
            collect_garbage().await;
            collect_cycles().await;
            tokio::time::sleep(Duration::from_millis(3)).await;
        }
    });

    let code = "
        (import (rnrs) (async))
        (define (worker n)
          (spawn
            (lambda ()
              (let ((tag (string-append \"task-\" (number->string n)))
                    (payload (list n (* n 2) (* n 3))))
                (sleep (+ 10 (* n 5)))
                (cons tag payload)))))
        (let ((tasks (map worker '(1 2 3 4))))
          (map await tasks))";
    let env = TopLevelEnvironment::new_repl();
    let m = &mut Runtime::handle().mutator();
    let results = env.eval(m, true, code).await.unwrap();
    done.store(true, Ordering::Relaxed);
    gc_task.await.unwrap();

    m.enter(|scope| {
        assert_eq!(results.len(), 1);
        assert_eq!(
            format!("{:?}", results[0].read(scope)),
            "((\"task-1\" 1 2 3) (\"task-2\" 2 4 6) (\"task-3\" 3 6 9) (\"task-4\" 4 8 12))"
        );
    });
}
