// A procedure of the user runs without the lock of its table, so it can use and
// change that table.
#![cfg(not(feature = "async"))]

use std::{
    sync::mpsc::{Receiver, channel},
    thread::spawn,
    time::Duration,
};

use scheme_rs::{env::TopLevelEnvironment, runtime::Runtime};
use scheme_rs_gc::stop_the_world;

const LIMIT: Duration = Duration::from_secs(20);

fn on_a_thread<T: Send + 'static>(f: impl FnOnce() -> T + Send + 'static) -> Receiver<T> {
    let (tx, rx) = channel();
    spawn(move || tx.send(f()));
    rx
}

/// What `code` returns, as text. Another thread runs it, because it can hang.
fn eval(code: &str) -> String {
    let code = format!("(import (rnrs) (threads)) {code}");
    on_a_thread(move || {
        let env = TopLevelEnvironment::new_repl();
        match env.eval(&mut Runtime::handle().mutator(), true, &code) {
            Ok(values) => format!("{values:?}"),
            Err(err) => err.to_string(),
        }
    })
    .recv_timeout(LIMIT)
    .expect("the code hangs")
}

/// Runs its body once, and not while it runs.
const ONCE: &str = "
    (define-syntax once
      (syntax-rules ()
        ((_ body ...)
         (let ((done #f))
           (lambda () (unless done (set! done #t) body ...))))))";

#[test]
fn a_hash_procedure_uses_its_own_table() {
    let code = "
        (define use! (once (hashtable-set! t 2 'two) (hashtable-delete! t 3)))
        (define t (make-hashtable (lambda (k) (use!) k) =))
        (hashtable-set! t 1 'one)
        (list (hashtable-ref t 1 #f) (hashtable-ref t 2 #f) (hashtable-size t))";
    assert_eq!(eval(&format!("{ONCE} {code}")), "[(one two 2)]");
}

#[test]
fn an_equivalence_procedure_uses_its_own_table() {
    for (table_use, result) in [
        (
            "(do ((i 2 (+ i 1))) ((= i 50)) (hashtable-set! t i i))",
            "[(one 49)]",
        ),
        (
            "(hashtable-delete! t 1) (hashtable-set! t 2 2) (hashtable-set! t 1 'new)",
            "[(new 2)]",
        ),
        ("(hashtable-clear! t)", "[(#f 0)]"),
    ] {
        let code = format!(
            "{ONCE}
             (define active #f)
             (define use! (once {table_use}))
             (define t (make-hashtable (lambda (k) 0)
                                       (lambda (x y) (when active (use!)) (= x y))))
             (hashtable-set! t 1 'one)
             (set! active #t)
             (let ((found (hashtable-ref t 1 #f))) (list found (hashtable-size t)))"
        );
        assert_eq!(eval(&code), result, "{table_use}");
    }
}

#[test]
fn an_update_procedure_uses_its_own_table() {
    for make in [
        "(make-eqv-hashtable)",
        "(make-hashtable (lambda (k) (mod k 3)) (lambda (x y) (= x y)))",
    ] {
        for (table_use, result) in [
            ("(hashtable-delete! t 1)", "[(11 1)]"),
            (
                "(do ((i 2 (+ i 1))) ((= i 50)) (hashtable-set! t i i))",
                "[(11 49)]",
            ),
            (
                "(hashtable-update! t 1 (lambda (x) 100) 0) (hashtable-update! t 2 (lambda (x) x) 0)",
                "[(11 2)]",
            ),
        ] {
            let code = format!(
                "(define t {make})
                 (hashtable-set! t 1 10)
                 (hashtable-update! t 1 (lambda (x) {table_use} (+ x 1)) 0)
                 (list (hashtable-ref t 1 #f) (hashtable-size t))"
            );
            assert_eq!(eval(&code), result, "{make} {table_use}");
        }
        // The procedure puts the key that was not there.
        let code = format!(
            "(define t {make})
             (hashtable-update! t 1 (lambda (x) (hashtable-set! t 1 'other) (+ x 1)) 0)
             (list (hashtable-ref t 1 #f) (hashtable-size t))"
        );
        assert_eq!(eval(&code), "[(1 1)]", "{make}");
    }
}

#[test]
fn an_update_procedure_without_values_is_an_error() {
    let raised = eval(
        "(define t (make-eqv-hashtable))
         (hashtable-update! t 1 (lambda (x) (values)) 0)",
    );
    assert!(raised.contains("wrong number of values"), "{raised}");
}

#[test]
fn threads_share_a_table_while_the_world_stops() {
    let stops = on_a_thread(|| {
        for _ in 0..200 {
            drop(stop_the_world());
        }
    });
    let result = eval(
        "(define t (make-hashtable (lambda (k) (mod k 7)) (lambda (x y) (= x y))))
         (define (work id)
           (spawn
             (lambda ()
               (do ((i 0 (+ i 1))) ((= i 200))
                 (let ((own (+ id (* 4 (mod i 20)))))
                   (hashtable-set! t own i)
                   (hashtable-update! t own (lambda (x) (+ x 1)) 0)
                   (unless (= (hashtable-ref t own #f) (+ i 1)) (error 'work \"lost\"))
                   (hashtable-contains? t (mod i 80))
                   (when (even? i) (hashtable-delete! t own)))))))
         (for-each join (map work '(0 1 2 3)))
         (hashtable-size t)",
    );
    // Each thread leaves its 10 keys with an odd index.
    assert_eq!(result, "[40]");
    stops.recv_timeout(LIMIT).expect("a stop hangs");
}
