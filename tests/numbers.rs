//! The heap sees the memory of numbers and gets it back. The tests count objects of
//! the heap, so they run one at a time in a program of their own.
#![cfg(not(feature = "async"))]

use malachite::{Integer, base::num::arithmetic::traits::Pow};
use parking_lot::Mutex;
use scheme_rs::{
    env::TopLevelEnvironment,
    gc::{Mutator, collect_garbage, set_heap_size},
    proc::{Call, RootedProcedure},
    runtime::Runtime,
    value::Value,
};
use scheme_rs_gc::{ArenaStats, LOS_MAX_SIZE, PAGE_SIZE};

static SERIAL: Mutex<()> = Mutex::new(());

const HEAP_SIZE: usize = 64 << 20;

/// Runs `f` with a new environment in which `code` was evaluated.
fn with_program(code: &str, f: impl FnOnce(&mut Mutator, &TopLevelEnvironment)) {
    let _serial = SERIAL.lock();
    // An error says that an earlier test set it.
    let _ = set_heap_size(HEAP_SIZE);
    let m = &mut Runtime::handle().mutator();
    let env = TopLevelEnvironment::new_repl();
    env.eval(m, true, &format!("(import (rnrs)) {code}"))
        .unwrap();
    f(m, &env);
}

fn global(m: &mut Mutator, env: &TopLevelEnvironment, name: &str) -> RootedProcedure {
    let mut values = env.eval(m, false, name).unwrap();
    values.pop().unwrap().try_into().unwrap()
}

fn stats_after_collection(m: &mut Mutator) -> ArenaStats {
    (0..4).for_each(|_| collect_garbage());
    m.enter(|scope| scope.arena().stats())
}

/// One large object.
fn large_integer() -> Integer {
    -Integer::from(7).pow(40_000)
}

#[test]
fn dead_integers_make_room_for_new_ones() {
    let code = "(define (churn n x) (if (= n 0) 0 (begin (+ x n) (churn (- n 1) x))))";
    with_program(code, |m, env| {
        let churn = global(m, env, "churn");
        for (base, count) in [
            (large_integer(), 20_000),
            (Integer::from(3).pow(5_000), 250_000),
        ] {
            let bytes = base.unsigned_abs_ref().limb_count() as usize * size_of::<u64>();
            assert!(bytes * count > 3 * HEAP_SIZE);
            let before = stats_after_collection(m).budget_used;
            let args = m.enter(|scope| {
                [Value::new(scope, count), Value::new(scope, base)].map(|v| v.root(scope))
            });
            m.call(&churn, &args).unwrap();
            drop(args);
            let after = stats_after_collection(m).budget_used;
            assert!(after < before + (1 << 20), "{before} bytes, then {after}");
        }
    });
}

#[test]
fn the_memory_of_dead_small_numbers_comes_back() {
    let code = "(define (multiples unit n l)
           (if (= n 0) l (multiples unit (- n 1) (cons (* n unit) l))))
         (define g #f)
         (define (take unit) (set! g (multiples unit 100000 '())))
         (define (check unit) (= (apply + g) (* 5000050000 unit)))
         (define (release) (set! g #f))";
    with_program(code, |m, env| {
        let [take, check, release] = ["take", "check", "release"].map(|name| global(m, env, name));
        for unit in ["(expt 2. 400)", "(- (expt 2. 400))", "(expt 10 30)"] {
            let unit = env.eval(m, false, unit).unwrap();
            let before = stats_after_collection(m).budget_used;
            m.call(&take, &unit).unwrap();
            let held = stats_after_collection(m).budget_used;
            // A pair has at least 32 bytes and a number 16, without the headers.
            assert!(held > before + 100_000 * 48, "{before} bytes, then {held}");
            let is_right = m.call(&check, &unit).unwrap().pop().unwrap();
            assert!(m.enter(|scope| is_right.read(scope).is_true()));
            m.call(&release, &[]).unwrap();
            let after = stats_after_collection(m).budget_used;
            assert!(after < before + (1 << 20), "{before} bytes, then {after}");
        }
    });
}

#[test]
fn an_integer_of_each_size_class_is_kept_by_a_frame() {
    let code = "(import (runtime (1)))
         (define (f x) (let ((y (- x))) (collect-garbage) (+ x 1) (collect-garbage) y))";
    with_program(code, |m, env| {
        let f = global(m, env, "f");
        // A line, a medium object, both sides of the large space, more than a block.
        for bytes in [
            300,
            4_000,
            LOS_MAX_SIZE - 64,
            LOS_MAX_SIZE,
            PAGE_SIZE + 8,
            5 << 20,
        ] {
            let number = (Integer::from(1) << (8 * bytes - 1)) + Integer::from(12_345);
            let arg = m.enter(|scope| Value::new(scope, number.clone()).root(scope));
            let result = m.call(&f, &[arg]).unwrap().pop().unwrap();
            let result: Integer = m.enter(|scope| result.read(scope).try_into().unwrap());
            assert!(result == -number, "{bytes} bytes");
        }
    });
}
