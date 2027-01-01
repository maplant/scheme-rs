;; Callbacks invoked from Rust each execute in their own run.
(import (rnrs) (match) (test))

(define-syntax message
  (syntax-rules ()
    [(_ expr)
     (guard (e [#t (condition-message e)])
       expr)]))

(define barrier "attempt to cross continuation barrier")

;; Exercise escapes, errors, and continuable raises inside a callback run by `use`.
(define (check make use . restore)
  (define action (lambda () #f))
  (define x (make (lambda () (action))))

  (define (with new-action)
    (define result #f)

    (set! action new-action)
    (set! result (message (use x)))
    (set! action (lambda () #f))
    result)

  (assert-equal? (call/cc (lambda (k) (with (lambda () (k 'escaped))))) barrier)
  (assert-equal? (with (lambda () (error 'who "raised"))) "raised")
  (assert-equal? (with (lambda ()
                         (raise-continuable (make-message-condition "continuable"))))
                 "continuable")
  (assert-equal? (with (lambda () (guard (e [#t #f]) (raise 'inside)))) 'used)

  ;; Ensure the object is neither left locked nor corrupted after failed calls.
  (assert-equal? (with (lambda () (call/cc (lambda (k) (k #f))))) 'used)
  (for-each (lambda (restore) (restore x)) restore))

(define (table-with hash! equiv!)
  (define t
    (make-hashtable (lambda (k) (hash!) 0)
                    (lambda (x y) (equiv!) (= x y))))

  (hashtable-set! t 1 'one)
  t)

(define table-uses
  (list (lambda (t) (assert-equal? (hashtable-ref t 1 #f) 'one))
        (lambda (t) (hashtable-set! t 1 'one))
        (lambda (t) (assert-equal? (hashtable-contains? t 1) #t))
        (lambda (t) (hashtable-update! t 1 (lambda (x) x) #f))
        (lambda (t) (hashtable-delete! t 1) (hashtable-set! t 1 'one))))

(define (one-entry t)
  (assert-equal? (hashtable-size t) 1)
  (assert-equal? (hashtable-ref t 1 #f) 'one))

(for-each
 (lambda (table-use)
   (define (use t) (table-use t) 'used)

   (check (lambda (action) (table-with action (lambda () #f))) use one-entry)
   (check (lambda (action) (table-with (lambda () #f) action)) use one-entry))
 table-uses)

;; Check hashtable-update! for both present and missing keys across built-in and custom tables.
(for-each
 (lambda (make-table)
   (define (update key)
     (lambda (t+action)
       (match t+action
         [(t . action)
          (hashtable-update! t key (lambda (x) (action) (+ x 1)) 0)
          'used])))

   (define (updated key count)
     (lambda (t+action)
       (match t+action
         [(t . _)
          (assert-equal? (hashtable-ref t key #f) count)])))

   (define (make action)
     (define t (make-table))

     (hashtable-set! t 1 10)
     (cons t action))

   (check make (update 1) (updated 1 12) (updated 2 #f))
   (check make (update 2) (updated 1 10) (updated 2 2)))
 (list make-eqv-hashtable
       (lambda () (table-with (lambda () #f) (lambda () #f)))))

(let ()
  (define t (make-eqv-hashtable))

  (hashtable-update! t 1 (lambda (x) (values (+ x 1) 'more)) 0)
  (assert-equal? (hashtable-ref t 1 #f) 1)
  (assert-equal? (message (hashtable-update! t 1 (lambda () 0) 0))
                 "expected 0 arguments, provided 1")
  (assert-equal? (message (hashtable-update! (hashtable-copy t) 1 (lambda (x) x) 0))
                 "hashtable is immutable"))

(define (input-port read!)
  (make-custom-binary-input-port "in" read! #f #f #f))

(define (output-port write! get set close)
  (make-custom-binary-output-port "out" write! get set close))

(define (write-all bv start count) count)

(check (lambda (action)
         (input-port (lambda (bv start count)
                       (action)
                       (bytevector-u8-set! bv start 65)
                       1)))
       (lambda (port) (assert-equal? (get-u8 port) 65) 'used))

(check (lambda (action)
         (transcoded-port
          (input-port (lambda (bv start count)
                        (action)
                        (bytevector-u8-set! bv start 65)
                        (bytevector-u8-set! bv (+ start 1) 32)
                        2))
          (make-transcoder (utf-8-codec))))
       (lambda (port)
         (assert-equal? (lookahead-char port) #\A)
         (get-char port)
         (get-char port)
         'used))

(check (lambda (action)
         (output-port (lambda (bv start count) (action) count) #f #f #f))
       (lambda (port) (put-u8 port 1) (flush-output-port port) 'used))

(check (lambda (action)
         (output-port write-all (lambda () (action) 7) #f #f))
       (lambda (port) (assert-equal? (port-position port) 7) 'used))

(check (lambda (action)
         (output-port write-all #f (lambda (pos) (action)) #f))
       (lambda (port) (set-port-position! port 7) 'used))

;; A failing close still closes the port, so each call creates a fresh port.
(check (lambda (action) action)
       (lambda (action)
         (close-port (output-port write-all #f #f action))
         'used))

(let ()
  (define port (input-port (lambda (bv start count) (raise 'no-condition))))

  (guard (e [#t (assert-equal? (i/o-read-error? e) #t)])
    (get-u8 port)
    (assert #f)))
