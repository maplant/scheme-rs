;; Checks the R6RS condition objects that Scheme sees when Rust raises an exception.

(import (rnrs)
        (rnrs eval)
        (test))

(define (describe condition)
  (cons (record-type-name (record-rtd condition))
        (cond
          [(message-condition? condition) (list (condition-message condition))]
          [(irritants-condition? condition) (condition-irritants condition)]
          [(who-condition? condition) (list (condition-who condition))]
          [(i/o-filename-error? condition) (list (i/o-error-filename condition))]
          [else '()])))

(define (caught thunk)
  (call/cc
   (lambda (k)
     (with-exception-handler k thunk))))

(define (conditions thunk)
  (map describe (simple-conditions (caught thunk))))

(assert-equal? (conditions (lambda () (car 1)))
               '((&assertion)
                 (&message "expected value of type pair, provided number")))

(assert-equal? (conditions (lambda () (hashtable-size 'a)))
               '((&assertion)
                 (&message "expected value of type hash-table, provided symbol")))

(assert-equal? (conditions (lambda () (vector-ref (vector 1 2) 5)))
               '((&assertion)
                 (&message "index 5 out of bounds for collection of size 2")))

(assert-equal? (conditions (lambda () ((lambda (x) x))))
               '((&assertion)
                 (&message "expected 1 arguments, provided 0")))

(assert-equal? (conditions (lambda () (vector-length)))
               '((&assertion)
                 (&message "expected 1 arguments, provided 0")))

(assert-equal? (conditions (lambda () (5 5)))
               '((&assertion)
                 (&message "invalid operator: expected procedure, provided number")))

(assert-equal? (conditions (lambda () (/ 1 0)))
               '((&assertion) (&message "division by zero")))

(assert-equal? (conditions (lambda () (error 'who "message" 1 "two" 'three)))
               '((&who who) (&message "message") (&irritants 1 "two" three)))

(assert-equal? (conditions (lambda () (assertion-violation 'who "message" 1)))
               '((&assertion) (&who who) (&message "message") (&irritants 1)))

(assert-equal? (conditions (lambda () (open-file-input-port "no such file")))
               '((&assertion) (&i/o-file-does-not-exist "no such file")))

(assert-equal? (conditions (lambda () (eval '(if) (environment '(rnrs)))))
               '((&syntax) (&message "expected more arguments")))

(assert-equal? (conditions (lambda () (eval '(let-syntax ((m (syntax-rules () ((_ a) a)))) (m))
                                            (environment '(rnrs)))))
               '((&assertion) (&message "no patterns match") (&syntax)))

(assert-equal? (conditions (lambda () (eval 'x (environment '(no such library)))))
               '((&i/o) (&message "library not found") (&import)))

;; A single condition should not be wrapped in a compound condition.
(assert-equal? (record-type-name
                (record-rtd
                 (call/cc
                  (lambda (k)
                    (with-exception-handler
                     k
                     (lambda ()
                       (with-exception-handler (lambda (e) 'returns)
                                               (lambda () (raise 'x)))))))))
               '&non-continuable)

;; Every handler along a re-raise chain should see the same condition object.
(define seen '())

(define (see! e)
  (set! seen (cons e seen)))

(define (nested thunk)
  (set! seen '())

  (see!
   (caught
    (lambda ()
      (with-exception-handler
       (lambda (e) (see! e) (raise e))
       (lambda ()
         (with-exception-handler
          (lambda (e) (see! e) (raise-continuable e))
          thunk))))))

  (assert-equal? (> (length seen) 2) #t)
  (assert-equal? (for-all (lambda (e) (eq? e (car seen))) seen) #t))

(nested (lambda () (car 1)))
(nested (lambda () (vector-ref (vector) 0)))
(nested (lambda () ((lambda (x) x))))
(nested (lambda () (error 'who "message" 1)))
(nested (lambda () (eval '(if) (environment '(rnrs)))))

;; Check identity across a callback invoked from Rust.
(define raised #f)

(define table
  (make-hashtable (lambda (key)
                    (with-exception-handler
                     (lambda (e) (set! raised e) (raise e))
                     (lambda () (car key))))
                  equal?))

(let ([e (caught (lambda () (hashtable-set! table 1 1)))])
  (assert-equal? (eq? e raised) #t))
