#lang racket/base
;; The outline is a reader, not an expander: names and the lines they start on.
(require rackunit
         racket/string
         "../../core/outline.rkt")

(define (lines . parts) (string-join parts "\n"))

(test-case
 "definitions are listed in order, with the line they start on"
 (check-equal? (outline-rows (lines "#lang racket/base"
                                    "(define x 1)"
                                    ""
                                    "(define (f a)"
                                    "  a)"))
               '((2 define "x") (4 define "f"))))

(test-case
 "structures, modules and several values at once are named the same way"
 (check-equal? (outline-rows (lines "(struct pt (x y) #:transparent)"
                                    "(module+ test (define z 2))"
                                    "(define-values (a b) (values 1 2))"
                                    "(define-syntax-rule (twice e) e)"))
               '((1 struct "pt") (2 module "test") (3 define "a") (4 syntax "twice"))))

(test-case
 "requirements and body forms are not part of the shape"
 (check-equal? (outline-rows (lines "#lang racket/base"
                                    "(require racket/list)"
                                    "(provide f)"
                                    "(displayln \"hi\")"
                                    "(f 1)"))
               '()))

(test-case
 "a directive with no name is still a line, not a failure"
 (check-equal? (outline-rows (lines "#lang racket/base"
                                    "(define x 1)"
                                    "(#%module-begin (define y 2))"))
               '((2 define "x"))))

(test-case
 "a file that stops being Racket keeps what it had read"
 ;; Half a form at the end is a person mid-sentence, not an error to report.
 (check-equal? (outline-rows (lines "(define x 1)" "(define (bad"))
               '((1 define "x"))))

(test-case
 "prose answers with nothing at all"
 (check-equal? (outline-rows "This is not Racket, it is a note.\n") '())
 (check-equal? (outline-rows "") '()))

(test-case
 "a datum is only a definition when it names something"
 (check-false (outline-datum '(displayln "hi") 1))
 (check-false (outline-datum 'define 1))
 (check-false (outline-datum '(define) 1))
 (check-equal? (outline-datum '(define (f) 1) 3) '(3 define "f")))


