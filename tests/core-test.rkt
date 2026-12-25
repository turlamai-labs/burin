#lang racket/base
;; Behavior tests for the spike core: the buffer and the statistics live
;; in Racket, so they are tested without a window.

(require rackunit
         "../main.rkt")

(define (reset!) (clear!))

(test-case
 "insert appends and backspace removes one character"
 (reset!)
 (insert! "ab")
 (insert! "c")
 (check-equal? (unbox buf) "abc")
 (backspace!)
 (check-equal? (unbox buf) "ab"))

(test-case
 "backspace on an empty buffer is a no-op"
 (reset!)
 (backspace!)
 (check-equal? (unbox buf) ""))

(test-case
 "clear empties the buffer"
 (reset!)
 (insert! "x")
 (clear!)
 (check-equal? (unbox buf) ""))

(test-case
 "summarize reports percentiles over sorted samples"
 (define s (summarize '(5 1 3 2 4)))
 (check-equal? (hash-ref s 'count) 5)
 (check-equal? (hash-ref s 'min) 1)
 (check-equal? (hash-ref s 'max) 5)
 (check-equal? (hash-ref s 'p50) 3)
 (check-equal? (hash-ref s 'mean) 3))

(test-case
 "summarize ignores non-numbers and handles no samples"
 (check-equal? (hash-ref (summarize '("a")) 'count) 0)
 (check-equal? (hash-ref (summarize '(1 "x" 2)) 'count) 2))
