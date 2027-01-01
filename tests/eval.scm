;; `eval` and expander macro transformers each execute in their own run.
(import (rnrs) (rnrs eval) (test))

(define env (environment '(rnrs) '(rnrs eval)))

(define-syntax message
  (syntax-rules ()
    [(_ expr)
     (guard (e [#t (condition-message e)])
       expr)]))

(define barrier "attempt to cross continuation barrier")

(define (expand transformer)
  (eval `(let-syntax ((m (lambda (x) (,transformer x)))) (m 1 2)) env))

(define (expand-set transformer)
  (eval `(let-syntax ((m (make-variable-transformer (lambda (x) (,transformer x)))))
           (set! m 1))
        env))

(define (expand-definition transformer)
  (eval (list 'let '()
              (list 'define-syntax 'm (list 'begin (list transformer 0) '(lambda (x) 'x)))
              ''used)
        env))

(define (eval-in-transformer expr)
  (expand (lambda (x) (eval expr env))))

;; The expander wraps raised objects in a compound condition.
(define (raised e)
  (if (condition? e)
      (find symbol? (simple-conditions e))
      e))

(define log '())

(define (note x)
  (set! log (cons x log)))

(define (check run)
  (define winds 0)

  (define (wound thunk)
    (dynamic-wind (lambda () (set! winds (+ winds 1)))
                  thunk
                  (lambda () (set! winds (- winds 1)))))

  (define (wound-run f)
    (wound (lambda () (run f))))

  (assert-equal? (call/cc
                  (lambda (k)
                    (message (wound-run (lambda (x) (k 'escaped))))))
                 barrier)
  (assert-equal? winds 0)

  (assert-equal? (message (wound-run (lambda (x) (error 'who "raised"))))
                 "raised")
  (assert-equal? (guard (e [#t (raised e)])
                   (wound-run (lambda (x) (raise 'object))))
                 'object)
  (assert-equal? winds 0)

  ;; The caller's handler runs after the nested run returns, so it cannot continue it.
  (assert-equal? (guard (e [#t (list (raised (car log)) (non-continuable-violation? e))])
                   (with-exception-handler
                    (lambda (e) (note e) 10)
                    (lambda () (run (lambda (x) (raise-continuable 'continuable))))))
                 '(continuable #t))

  (run (lambda (x) (call/cc (lambda (k) (k 7) 8)))))

(define (call-in-eval f)
  (eval `(,f 0) env))

(define (call-in-eval-in-transformer f)
  (eval-in-transformer `(,f 0)))

(assert-equal? (check expand) 7)
(assert-equal? (check expand-set) 7)
(assert-equal? (check expand-definition) 'used)
(assert-equal? (check call-in-eval) 7)
(assert-equal? (check call-in-eval-in-transformer) 7)

(define-syntax values-of
  (syntax-rules ()
    [(_ expr) (call-with-values (lambda () expr) list)]))

(assert-equal? (values-of (eval '(values) env)) '())
(assert-equal? (values-of (eval '(values 1 '(2)) env)) '(1 (2)))
(assert-equal? (values-of (eval '(values 1 2 3 4 5 6) env)) '(1 2 3 4 5 6))
(assert-equal? (message (eval-in-transformer '(values 1 2))) "wrong number of values")

(define (sum-of-values)
  (call-with-values (lambda () (eval '(values 1 2) env)) +))

(assert-equal? (eval `(,sum-of-values) env) 3)

(define (nested n)
  (if (= n 0)
      '(+ 1 1)
      (list 'eval (list 'quote (nested (- n 1))) '(environment '(rnrs) '(rnrs eval)))))

(assert-equal? (eval (nested 5) env) 2)
(assert-equal? (expand (lambda (x) (eval (nested 3) env))) 2)

(assert-equal? (message (eval '(let () (import (rnrs)) (+ 1 2)) env))
               "import of (rnrs) is not permitted")
(assert-equal? (message (eval '(import (rnrs)) env)) "illegal import")
(assert-equal? (eval '(fold-left + 0 '(1 2))
                     (environment '(only (rnrs lists) fold-left) '(rnrs base)))
               3)
(assert-equal? (eval '(eval '(let-values (((q r) (div-and-mod 7 2))) (list q r))
                            (environment '(for (rnrs) run)))
                     env)
               '(3 1))
