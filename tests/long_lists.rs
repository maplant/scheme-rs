//! Lists that are longer than the stack of a thread permits to recurse along.

use scheme_rs::{env::TopLevelEnvironment, runtime::Runtime, value::Value};
use scheme_rs_macros::{maybe_async, maybe_await};

/// Checks that each of `cases` gives `#t`.
#[maybe_async]
fn check(cases: &[&str]) {
    let env = TopLevelEnvironment::new_repl();
    let m = &mut Runtime::handle().mutator();
    let setup = "(import (rnrs) (rnrs mutable-pairs))
        (define (list-of n end) (if (= n 0) end (list-of (- n 1) (cons 1 end))))
        (define (nest-vec n x) (if (= n 0) x (nest-vec (- n 1) (vector x))))
        (define (nest-car n x) (if (= n 0) x (nest-car (- n 1) (cons x '()))))
        ;; The elements again and again: the last pair points to the first.
        (define (cycle . elements)
          (let ((copy (append elements '())))
            (let loop ((last copy))
              (if (null? (cdr last)) (set-cdr! last copy) (loop (cdr last))))
            copy))";
    maybe_await!(env.eval(m, true, setup)).unwrap();
    for case in cases {
        let result = maybe_await!(env.eval(m, true, case)).unwrap();
        m.enter(|scope| assert_eq!(result[0].read(scope), Value::immediate_from(true), "{case}"));
    }
}

#[maybe_async]
#[cfg_attr(not(feature = "async"), test)]
#[cfg_attr(feature = "async", tokio::test)]
fn equal_constants_in_compiled_code() {
    let list = format!("'({})", "1 ".repeat(100_000));
    maybe_await!(check(&[&format!("(equal? {list} {list})")]));
}

#[maybe_async]
#[cfg_attr(not(feature = "async"), test)]
#[cfg_attr(feature = "async", tokio::test)]
fn equal_on_long_lists() {
    maybe_await!(check(&[
        "(equal? (list-of 100000 '()) (list-of 100000 '()))",
        "(not (equal? (list-of 100000 '(1)) (list-of 100000 '(2))))",
        "(not (equal? (list-of 100000 '()) (list-of 100001 '())))",
        "(not (equal? (list-of 100000 '()) (list-of 100000 1)))",
    ]));
}

#[maybe_async]
#[cfg_attr(not(feature = "async"), test)]
#[cfg_attr(feature = "async", tokio::test)]
fn equal_on_cyclic_lists() {
    maybe_await!(check(&[
        "(equal? (cycle 1) (cycle 1))",
        "(equal? (cycle 1 2) (cycle 1 2 1 2 1 2))",
        "(equal? (cycle 1 1) (cycle 1 1 1))",
        "(equal? (list-of 100000 (cycle 1)) (cycle 1 1 1))",
        "(not (equal? (cycle 1 2) (cycle 1 2 1)))",
        "(not (equal? (cycle 1) (list-of 100000 '())))",
        "(not (equal? (list-of 100000 (cycle 2)) (cycle 1)))",
        // A cycle through the car, and one through a vector.
        "(let ((a (list 1 2)) (b (list 1 2)))
           (set-car! a a)
           (set-car! b b)
           (equal? a b))",
        "(let ((a (vector 1 2)) (b (vector 1 2)))
           (vector-set! a 0 (list a))
           (vector-set! b 0 (list b))
           (equal? a b))",
    ]));
}

#[maybe_async]
#[cfg_attr(not(feature = "async"), test)]
#[cfg_attr(feature = "async", tokio::test)]
fn equal_hash_of_long_lists() {
    maybe_await!(check(&[
        "(= (equal-hash (list-of 100000 '())) (equal-hash (list-of 100000 '())))",
        "(not (= (equal-hash (list-of 100000 '(1))) (equal-hash (list-of 100000 '(2)))))",
        "(= (equal-hash (cycle 1 2 3)) (equal-hash (cycle 1 2 3)))",
    ]));
}

#[maybe_async]
#[cfg_attr(not(feature = "async"), test)]
#[cfg_attr(feature = "async", tokio::test)]
fn equal_and_equal_hash_on_deeply_nested_values() {
    maybe_await!(check(&[
        "(equal? (nest-vec 50000 1) (nest-vec 50000 1))",
        "(not (equal? (nest-vec 50000 1) (nest-vec 50000 2)))",
        "(equal? (nest-car 50000 1) (nest-car 50000 1))",
        "(not (equal? (nest-car 50000 1) (nest-car 50000 2)))",
        "(= (equal-hash (nest-vec 50000 1)) (equal-hash (nest-vec 50000 1)))",
        "(= (equal-hash (nest-car 50000 1)) (equal-hash (nest-car 50000 1)))",
    ]));
}
