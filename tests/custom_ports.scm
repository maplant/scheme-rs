(import (rnrs) (runtime (1)) (test))

(define (custom-port written)
  (define (read! bv start count)
    (collect-garbage)
    (bytevector-u8-set! bv start 65)
    1)

  (define (write! bv start count)
    (define end (+ start count))

    (define (loop i)
      (when (< i end)
        (written (bytevector-u8-ref bv i))
        (loop (+ i 1))))

    (collect-garbage)
    (loop start)
    count)

  (make-custom-binary-input/output-port
   "custom"
   read!
   write!
   (lambda () 7)
   (lambda (pos) (written pos))
   (lambda () (written 'closed))))

(define (utf8-port binary . eol)
  (define transcoder
    (if (null? eol)
        (make-transcoder (utf-8-codec))
        (make-transcoder (utf-8-codec) (car eol))))

  (transcoded-port binary transcoder))

(define (recorder)
  (define all '())

  (case-lambda
    [() (reverse all)]
    [(x) (set! all (cons x all))]))

(define-syntax message
  (syntax-rules ()
    [(_ expr)
     (guard (e [#t (condition-message e)])
       expr)]))

;; Keep callbacks and both buffers alive when GC runs inside port procedures.
(let ()
  (define written (recorder))
  (define port (custom-port written))

  (assert-equal? (get-u8 port) 65)
  (assert-equal? (port-position port) 7)
  (set-port-position! port 3)
  (put-u8 port 66)
  (flush-output-port port)
  (put-u8 port 67)
  (close-port port)
  (assert-equal? (written) '(3 66 67 closed))

  (close-port port)
  (assert-equal? (message (get-u8 port)) "port is closed")
  (assert-equal? (message (put-u8 port 0)) "port is closed")
  (assert-equal? (message (flush-output-port port)) "port is closed")
  (assert-equal? (message (port-position port)) "port is closed")
  (assert-equal? (message (set-port-position! port 0)) "port is closed")
  (assert-equal? (written) '(3 66 67 closed)))

;; transcoded-port takes ownership of the callbacks and buffered bytes.
(let ()
  (define written (recorder))
  (define binary (custom-port written))
  (define text #f)

  (put-u8 binary 66)
  (set! text (utf8-port binary))

  (assert-equal? (message (get-u8 binary)) "not an input port")
  (assert-equal? (message (put-u8 binary 0)) "not an output port")
  (assert-equal? (message (flush-output-port binary)) "not an output port")
  (assert-equal? (message (port-position binary))
                 "port does not support port-position")
  (assert-equal? (message (set-port-position! binary 0))
                 "port does not support set-port-position!")

  (close-port binary)
  (assert-equal? (written) '())

  (put-char text #\C)
  (flush-output-port text)
  (assert-equal? (written) '(66 67))
  (assert-equal? (get-char text) #\A)
  (close-port text)
  (assert-equal? (written) '(66 67 closed))
  (assert-equal? (message (get-char text)) "port is closed")

  (let ([again (utf8-port binary)])
    (assert-equal? (message (get-char again)) "not an input port")))

;; Errors raised by a port callback keep their original conditions.
(let ()
  (define port
    (make-custom-binary-input-port
     "fails"
     (lambda (bv start count) (error 'read! "no"))
     #f #f #f))

  (guard (e [#t
             (assert-equal? (i/o-read-error? e) #t)
             (assert-equal? (condition-message e) "no")])
    (get-u8 port)
    (assert #f)))

;; Delivers at most `size` bytes per call and fails if read past EOF.
(define (slow-port bytes size reads)
  (define rest bytes)

  (define (read! bv start count)
    (define (loop i)
      (cond
        [(or (= i size) (null? rest)) i]
        [else
         (bytevector-u8-set! bv (+ start i) (car rest))
         (set! rest (cdr rest))
         (loop (+ i 1))]))

    (reads)
    (when (null? rest)
      (error 'read! "too many reads"))
    (loop 0))

  (make-custom-binary-input-port "slow" read! #f #f #f))

(define (counter)
  (define n 0)

  (case-lambda
    [() (set! n (+ n 1))]
    [(_)
     (define count n)

     (set! n 0)
     count]))

(define (reads-of use n port reads)
  (cond
    [(= n 0) '()]
    [else
     (let* ([result (use port)]
            [count (reads 'reset)])
       (cons (list result count)
             (reads-of use (- n 1) port reads)))]))

(define (text-reads-of use n bytes size eol)
  (define reads (counter))
  (define port (utf8-port (slow-port bytes size reads) eol))

  (reads-of use n port reads))

;; Each character should read only the bytes it needs.
(define text '(97 195 169 226 130 172 240 157 132 158 98))

(assert-equal? (text-reads-of get-char 5 text 1 'lf)
               '((#\a 1) (#\xe9 2) (#\x20ac 3) (#\x1d11e 4) (#\b 1)))

(assert-equal? (text-reads-of get-char 5 text 2 'lf)
               '((#\a 1) (#\xe9 1) (#\x20ac 1) (#\x1d11e 2) (#\b 1)))

(assert-equal? (text-reads-of
                (lambda (port)
                  (define next (lookahead-char port))

                  (assert-equal? (get-char port) next)
                  next)
                5 text 1 'lf)
               '((#\a 1) (#\xe9 2) (#\x20ac 3) (#\x1d11e 4) (#\b 1)))

;; Under CRLF decoding, a carriage return also needs the following character.
(assert-equal? (text-reads-of get-char 5 '(97 13 10 98 13 99) 1 'crlf)
               '((#\a 1) (#\newline 2) (#\b 1) (#\return 2) (#\c 0)))

(let ()
  (define reads (counter))

  (assert-equal? (reads-of get-u8 3 (slow-port '(1 2 3) 2 reads) reads)
                 '((1 1) (2 0) (3 1))))

(let ()
  (define port (utf8-port (slow-port '(97 13 10 98 13 10) 1 (counter)) 'crlf))

  (assert-equal? (get-line port) "a")
  (assert-equal? (get-line port) "b"))

(let ()
  (define port (utf8-port (slow-port '(40 49 32 50 41) 1 (counter))))

  (assert-equal? (read port) '(1 2)))
