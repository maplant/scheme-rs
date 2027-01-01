//! Pauses with uncounted values. Each test makes a canary that only one root keeps,
//! forces a pause and asks if the canary was finalized.
#![cfg(not(feature = "async"))]

use std::{
    sync::atomic::{AtomicUsize, Ordering},
    thread::spawn,
};

use parking_lot::Mutex;
use scheme_rs::{
    env::TopLevelEnvironment,
    exceptions::Exception,
    gc::{GcScope, HeapObject, Mutator, RootedValue, Trace, collect_cycles, collect_garbage},
    proc::{Application, Args, Call, Known, Procedure, RootedProcedure},
    records::{Embeddable, Embedded},
    registry::define,
    runtime::Runtime,
    value::Value,
};
use scheme_rs_gc::should_park;

// A test counts the canaries that it makes, so the tests run one at a time.
static SERIAL: Mutex<()> = Mutex::new(());
static MADE: AtomicUsize = AtomicUsize::new(0);
static FREED: [AtomicUsize; 1 << 14] = [const { AtomicUsize::new(0) }; 1 << 14];

#[derive(Embeddable)]
#[scheme(name = "canary", sealed = true, opaque = true)]
struct Canary(usize);

unsafe impl Trace for Canary {
    unsafe fn visit_children(&self, _visitor: &mut dyn FnMut(HeapObject)) {}

    unsafe fn finalize(&mut self) {
        FREED[self.0].fetch_add(1, Ordering::Relaxed);
    }
}

#[define(name = "next-id", lib = "(tests lxr)")]
fn next_id(#[rest_args] _args: Value<'_>) -> usize {
    MADE.fetch_add(1, Ordering::Relaxed)
}

#[define(name = "canary", lib = "(tests lxr)")]
fn canary<'gc>(scope: &GcScope<'gc>, id: usize) -> Value<'gc> {
    Value::new(scope, Canary(id))
}

/// Whether the canary `id` was not finalized. Looks at the object only then.
#[define(name = "alive?", lib = "(tests lxr)")]
fn is_alive(id: usize, canary: Value<'_>) -> bool {
    FREED[id].load(Ordering::Relaxed) == 0
        && canary
            .cast::<Embedded<Canary>>()
            .is_some_and(|canary| canary.0 == id)
}

/// Whether the canary `id` was finalized exactly once.
#[define(name = "freed?", lib = "(tests lxr)")]
fn is_freed(id: usize) -> bool {
    FREED[id].load(Ordering::Relaxed) == 1
}

/// Applies `f` to `args` after a pause in the trampoline.
#[define(name = "pause-then", lib = "(tests lxr)")]
fn pause_then<'gc>(f: Procedure<'gc>, #[rest_args] args: Value<'gc>) -> Application<'gc> {
    spawn(collect_garbage);
    while !should_park() {}
    Application::new(f, Args::from_list(args))
}

/// `x`. The next safepoint pauses.
#[define(name = "stop-soon", lib = "(tests lxr)")]
fn stop_soon(x: Value<'_>) -> Value<'_> {
    spawn(collect_garbage);
    while !should_park() {}
    x
}

/// The value of `f`, which runs while the frame of the caller waits.
#[define(name = "slow-call", lib = "(tests lxr)")]
fn slow_call<'gc>(f: Procedure<'gc>) -> Result<Known<'gc, Value<'gc>>, Exception> {
    Ok(Known::Slow(Application::new(f, [])))
}

/// Applies `f` in another run.
#[define(name = "call-nested", lib = "(tests lxr)")]
fn call_nested(m: &mut Mutator, f: RootedProcedure) -> Result<Vec<RootedValue>, Exception> {
    m.call(&f, &[])
}

/// `code` gives #t if no canary was freed while it was in use. Then each is freed
/// one time.
fn check(code: &str) {
    check_with(code, collect_garbage);
}

fn check_cycles(code: &str) {
    check_with(code, collect_cycles);
}

fn check_with(code: &str, collect: fn()) {
    let _serial = SERIAL.lock();
    MADE.store(0, Ordering::Relaxed);
    FREED.iter().for_each(|n| n.store(0, Ordering::Relaxed));

    let m = &mut Runtime::handle().mutator();
    let code = format!(
        "(import (rnrs) (rnrs mutable-pairs) (prompts) (runtime (1)) (tests lxr))
         (define (churn n) (if (= n 0) 0 (begin (vector n n n) (churn (- n 1)))))
         ;; New objects then use the memory of what was freed.
         (define (pause)
           (collect-garbage)
           (call-nested (lambda () (churn 10000)))
           (collect-garbage))
         (define-syntax let-canary
           (syntax-rules ()
             ((_ (ok? c) body ...)
              (let* ((id (next-id)) (c (canary id)))
                (define-syntax ok? (syntax-rules () ((_ x) (alive? id x))))
                body ...))))
         {code}"
    );
    let values = TopLevelEnvironment::new_repl()
        .eval(m, true, &code)
        .unwrap();
    assert_eq!(m.enter(|scope| values[0].read(scope).to_string()), "#t");
    drop(values);
    collect();
    collect();
    let made = MADE.load(Ordering::Relaxed);
    assert!(made > 0);
    for (id, freed) in FREED[..made].iter().enumerate() {
        assert_eq!(freed.load(Ordering::Relaxed), 1, "canary {id} of {made}");
    }
}

#[test]
fn application_and_stack_frames_keep_values() {
    check(
        "(define (app-args)
           (let ((id (next-id)))
             (pause-then (lambda (a b c d e) (alive? id e)) 1 2 3 4 (canary id))))
         (define (app-arg1)
           (let ((id (next-id)))
             (pause-then (lambda (c) (alive? id c)) (canary id))))
         (define (app-proc) (let-canary (ok? c) (pause-then (lambda () (ok? c)))))
         (define (stack-frame) (let-canary (ok? c) (pause) (ok? c)))
         (define (stack-frame-tramp) (let-canary (ok? c) (pause-then values) (ok? c)))
         (define (sealed-frame)
           (let-canary (ok? c)
             (call/cc (lambda (k) (pause)))
             (ok? c)))
         (define (seal thunk) (call/cc (lambda (k) (thunk))))
         (define (sealed-after-pause)
           (let-canary (ok? c)
             (seal pause)
             (let-canary (ok2? d)
               (seal pause)
               (and (ok? c) (ok2? d)))))
         (define (outer-run)
           (let-canary (ok? c)
             (let ((inner (call-nested (lambda () (let-canary (ok? c) (pause) (ok? c))))))
               (and inner (ok? c)))))
         (and (app-args) (app-arg1) (app-proc) (stack-frame)
              (stack-frame-tramp) (sealed-frame) (sealed-after-pause) (outer-run))",
    );
}

#[test]
fn dynamic_handlers_and_continuations_are_kept() {
    check(
        "(define (exc-handler)
           (with-exception-handler
             (let-canary (ok? c) (lambda (e) (ok? c)))
             (lambda ()
               (pause)
               (let ((x (raise-continuable 1))) x))))
         (define (prompt-handler)
           (call-with-prompt 'tag
             (lambda () (pause) (abort-to-prompt 'tag 1))
             (let-canary (ok? c) (lambda (k x) (ok? c)))))
         (define saved #f)
         (define (captured-cont)
           (define (inner)
             (let-canary (ok? c)
               (let ((n (call/cc (lambda (k) (set! saved k) 0))))
                 (cons n (ok? c)))))
           (let ((r (inner)))
             (pause)
             (if (= (car r) 3)
                 (begin (set! saved #f) (cdr r))
                 (saved (+ (car r) 1)))))
         (and (exc-handler) (prompt-handler) (captured-cont))",
    );
}

#[test]
fn a_stack_of_several_blocks_keeps_its_values() {
    check(
        "(define (f n)
           (if (= n 0)
               (begin (pause) 0)
               (let-canary (ok? c)
                 (let ((r (f (- n 1))))
                   (if (ok? c) (+ r 1) -10000)))))
         (let ((x (f 3000))) (= x 3000))",
    );
}

#[test]
fn a_frame_keeps_a_number_of_each_kind() {
    check(
        "(define (churn-numbers n)
           (if (= n 0)
               0
               (begin (* 1e200 (+ n 1e99)) (expt 3 (+ n 100)) (/ n 7) (churn-numbers (- n 1)))))
         (define (f a b)
           (let-canary (ok? c)
             (let* ((x (- (* a a))) (y (* b b)) (z (/ a 7)) (w (expt a 2000)))
               (pause)
               (churn-numbers 1000)
               (stop-soon 0)
               (churn-numbers 1000)
               (and (ok? c)
                    (= x (- (expt 2 120)))
                    (= y (* 1e150 1e150))
                    (= (* z 7) (expt 2 60))
                    (= w (expt 2 120000))))))
         (let ((x (f (expt 2 60) 1e150))) x)",
    );
}

#[test]
fn safepoint_keeps_arguments_closures_and_stack() {
    check(
        "(define (direct-arg)
           (let* ((id (next-id)) (c (canary id)))
             (stop-soon 0)
             ((lambda (x id) (alive? id x)) c id)))
         (define (extra-arg)
           (let* ((id (next-id)) (c (canary id)))
             (stop-soon 0)
             ((lambda (a b c d e id) (alive? id e)) 1 2 3 4 c id)))
         (define (rest-args)
           (define (g id . rest) (alive? id (car rest)))
           (define (h id a b c . rest) (alive? id (cadr rest)))
           (and (let* ((id (next-id)) (c (canary id))) (stop-soon 0) (g id c))
                (let* ((id (next-id)) (c (canary id))) (stop-soon 0) (h id 1 2 3 4 c))))
         (define (closure-env)
           (let* ((id (next-id)) (g ((lambda (c id) (lambda () (alive? id c))) (canary id) id)))
             (stop-soon 0)
             (g)))
         (define (closure-assigned)
           (define (noop) 0)
           (define (make1 c id) (lambda () (set! c (stop-soon c)) (noop) (alive? id c)))
           (define (make2 c id) (set! c (vector c)) (lambda () (alive? id (vector-ref c 0))))
           (and (let* ((id (next-id)) (g (make1 (canary id) id))) (g))
                (let* ((id (next-id)) (g (make2 (canary id) id))) (stop-soon 0) (g))))
         (define (control-stack)
           (define (h) 0)
           (define (g) (h) 0)
           (let-canary (ok? c) (stop-soon 0) (g) (ok? c)))
         (and (direct-arg) (extra-arg) (rest-args) (closure-env) (closure-assigned) (control-stack))",
    );
}

#[test]
fn safepoint_keeps_loop_state() {
    check(
        "(define (loop-arg)
           (let ((id (next-id)))
             (let loop ((i 0) (c (canary id)))
               (if (= i 1) (alive? id c) (begin (stop-soon 0) (loop 1 c))))))
         (define (loop-dup-arg)
           (let ((id (next-id)))
             (let loop ((i 0) (a (canary id)) (b 0))
               (if (= i 2)
                   (and (alive? id a) (alive? id b))
                   (begin (stop-soon 0) (loop (+ i 1) a a))))))
         (define (loop-outer)
           (let-canary (ok? c)
             (let loop ((i 0))
               (if (= i 1) (ok? c) (begin (stop-soon 0) (loop 1))))))
         (define (loop-outer-assigned)
           (let ((id (next-id)) (c 0))
             (set! c (canary id))
             (let loop ((i 0))
               (if (= i 1) (alive? id c) (begin (stop-soon 0) (loop 1))))))
         (and (loop-arg) (loop-dup-arg) (loop-outer) (loop-outer-assigned))",
    );
}

#[test]
fn slow_calls_keep_frames_and_handle_raises() {
    check(
        "(define (basic) (let-canary (ok? c) (slow-call pause) (ok? c)))
         (define (raising)
           (define (g) (slow-call (lambda () (let-canary (ok? c) (pause) (raise (ok? c))))))
           (let-canary (ok? c)
             (let ((x (guard (e (#t e)) (list (g)))))
               (and (eq? x #t) (ok? c)))))
         (define (control-stack)
           (define (g) (slow-call pause) 0)
           (let-canary (ok? c) (g) (ok? c)))
         (define (nested)
           (define (g) (let-canary (ok? c) (slow-call pause) (ok? c)))
           (define (h) (let-canary (ok? c) (let ((x (g))) (and x (ok? c)))))
           (define (f) (let-canary (ok? c) (let ((x (slow-call h))) (and x (ok? c)))))
           (let-canary (ok? c) (let ((x (f))) (and x (ok? c)))))
         (and (basic) (raising) (control-stack) (nested))",
    );
}

#[test]
fn collect_cycles_reclaims_cyclic_pairs_and_recursive_closures() {
    check_cycles(
        "(define (make-pair-cycle id)
           (let ((p (cons (canary id) '())))
             (set-cdr! p p)
             p))
         (define (make-closure-cycle id)
           (let ((c (canary id)))
             (letrec ((self (lambda (n) (if (= n 0) c (self (- n 1))))))
               self)))
         (let ((id1 (next-id)) (id2 (next-id)))
           (let ((p (make-pair-cycle id1))
                 (f (make-closure-cycle id2)))
             (collect-cycles)
             (and (alive? id1 (car p))
                  (alive? id2 (f 1)))))",
    );
    check_cycles(
        "(let ((id (next-id)))
           ((lambda ()
              (let ((p (cons (canary id) '())))
                (set-cdr! p p)
                ;; Promote the cycle to old while `p` is live, then drop it.
                (collect-cycles)
                (car p))))
           (collect-cycles)
           (freed? id))",
    );
    check_cycles(
        "(let ((id (next-id)))
           ((lambda ()
              (let ((f (let ((c (canary id)))
                         (letrec ((self (lambda (n) (if (= n 0) c (self (- n 1))))))
                           self))))
                ;; Promote the recursive closure cycle to old while `f` is live.
                (collect-cycles)
                (f 1))))
           (collect-cycles)
           (freed? id))",
    );
}

#[test]
fn collect_cycles_reclaims_generative_rtd_and_preserves_live_one() {
    check_cycles(
        "(define (make-cyclic-record c)
           (let* ((rtd (make-record-type-descriptor
                        'gen-cycle #f #f #f #f '#((mutable self) (immutable payload))))
                  (ctor (record-constructor (make-record-constructor-descriptor rtd #f #f)))
                  (set-self! (record-mutator rtd 0))
                  (rec (ctor #f c)))
             (set-self! rec rec)
             rec))
         (let* ((id1 (next-id))
                (id2 (next-id))
                (live (make-cyclic-record (canary id1))))
           ((lambda ()
              (let ((dead (make-cyclic-record (canary id2))))
                ;; Promote the dead cyclic record + its generative RTD to old.
                (collect-cycles)
                (record? dead))))
           (collect-cycles)
           (and (record? live)
                (eq? (record-type-name (record-rtd live)) 'gen-cycle)
                (alive? id1 ((record-accessor (record-rtd live) 1) live))
                (freed? id2)))",
    );
}

#[test]
fn yinyang_reclaims_continuation_cycles() {
    let _serial = SERIAL.lock();
    MADE.store(0, Ordering::Relaxed);
    FREED.iter().for_each(|n| n.store(0, Ordering::Relaxed));

    let m = &mut Runtime::handle().mutator();
    let code = "(import (rnrs) (runtime (1)) (tests lxr))
                (define (run-once)
                  (let ((c (canary (next-id))))
                    (call/cc
                     (lambda (exit)
                       (define iters-limit 30)
                       (define iters 0)
                       (let* ((yin
                               ((lambda (cc)
                                  (set! iters (+ iters 1))
                                  (if (= iters iters-limit)
                                      (begin
                                        ;; Promote live continuation cycle to old before exiting.
                                        (collect-cycles)
                                        (exit c))
                                      cc))
                                (call/cc (lambda (k) k))))
                              (yang
                               ((lambda (cc) cc)
                                (call/cc (lambda (k) k)))))
                         (yin yang))))))
                (let loop ((k 0))
                  (if (= k 30)
                      'done
                      (begin
                        (run-once)
                        (collect-cycles)
                        (loop (+ k 1)))))";
    let env = TopLevelEnvironment::new_repl();
    let values = env.eval(m, true, code).unwrap();
    assert_eq!(m.enter(|scope| values[0].read(scope).to_string()), "done");
    drop(values);
    scheme_rs::gc::collect_cycles();
    let made = MADE.load(Ordering::Relaxed);
    assert_eq!(made, 30);
    for (id, freed) in FREED[..made].iter().enumerate() {
        assert_eq!(
            freed.load(Ordering::Relaxed),
            1,
            "yinyang canary {id} of {made}"
        );
    }
}

#[test]
fn collect_cycles_reclaims_syntax_wrapped_cycle() {
    check_cycles(
        "(define-record-type box (fields (mutable val) payload))
         (define (make-wrapped-cycle id)
           (let ((b (make-box #f (canary id))))
             (box-val-set! b (datum->syntax #'x b))
             b))
         (define (make-list-cycle id)
           (let ((b (make-box #f (canary id))))
             (box-val-set! b (datum->syntax #'x (list b)))
             b))
         (let* ((id-live (next-id))
                (id-wrapped (next-id))
                (id-list (next-id))
                (live (make-wrapped-cycle id-live)))
           ((lambda ()
              (let ((dead-wrapped (make-wrapped-cycle id-wrapped))
                    (dead-list (make-list-cycle id-list)))
                ;; Promote both dead cycles to old before dropping them.
                (collect-cycles)
                (and (box? dead-wrapped) (box? dead-list)))))
           (collect-cycles)
           (and (alive? id-live (box-payload live))
                (freed? id-wrapped)
                (freed? id-list)))",
    );
}
