(import (rnrs) (threads (1)) (test))

;; `join` waits for a slow thread, and gives the same values each time.
(let ((thread (spawn (lambda () (sleep 200) (values 1 2)))))
  (define (joined) (call-with-values (lambda () (join thread)) list))
  (assert-equal? (joined) '(1 2))
  (assert-equal? (joined) '(1 2)))

;; An error in the thread is an error in each `join`.
(let ((thread (spawn (lambda () (sleep 200) (error 'thread "no")))))
  (define (joined)
    (guard (e (#t (condition-message e))) (join thread) "joined"))
  (assert-equal? (joined) "no")
  (assert-equal? (joined) "no"))

;; `join` also waits if the thread has not started yet.
(do ((i 0 (+ i 1)))
    ((= i 50))
  (assert-equal? (join (spawn (lambda () (sleep 1) i))) i))
