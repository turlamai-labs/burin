#lang racket/base
;; Highlighting is a pure function from a line to spans, so it is tested without
;; a window, a file or a mode.
(require rackunit
         racket/list
         racket/string
         "../../core/highlight.rkt")

(define (texts line lang spans)
  (for/list ([s (in-list spans)]) (substring line (car s) (cadr s))))

(define (attrs spans) (map (lambda (s) (caddr s)) spans))

(define (covered? line spans)
  ;; Spans must be inside the line and never overlap or run backwards.
  (define sorted (sort (map (lambda (s) (list (car s) (cadr s))) spans) < #:key car))
  (andmap (lambda (s) (and (<= 0 (car s)) (< (car s) (cadr s)) (<= (cadr s) (string-length line))))
          sorted)
  (for/and ([a (in-list sorted)] [b (in-list (cdr sorted))])
    (<= (cadr a) (car b))))

(test-case
 "a semicolon comments the rest of a lisp line"
 (define line "(define x 1) ; the point")
 (define spans (highlight-line line 'racket))
 (check-not-false (member (list 13 (string-length line) 'comment) spans))
 (check-true (covered? line spans)))

(test-case
 "strings, keywords, numbers and parens each get an attribute"
 (define line "(define x \"hi\")")
 (define spans (highlight-line line 'racket))
 (check-equal? (texts line 'racket spans) '("(" "define" "\"hi\"" ")"))
 (check-equal? (attrs spans) '(paren keyword string paren)))

(test-case
 "a keyword inside a string is not a keyword"
 (define line "\"define\"")
 (check-equal? (attrs (highlight-line line 'racket)) '(string)))

(test-case
 "an unterminated string stops at the end of the line"
 (define line "(print \"oops")
 (define spans (highlight-line line 'racket))
 (check-equal? (attrs spans) '(paren keyword string))
 (check-equal? (car (last spans)) 7)
 (check-equal? (cadr (last spans)) (string-length line)))

(test-case
 "the comment prefix depends on the dialect"
 (check-equal? (attrs (highlight-line "x = 1 # note" 'python)) '(number comment))
 (check-equal? (attrs (highlight-line "x = 1 // note" 'c)) '(number comment))
 ;; In C a hash is not a comment, and the header name is not a string.
 (check-equal? (highlight-line "#include <stdio.h>" 'c) '())
 (check-not-false (member (list 0 11 'comment) (highlight-line "/* block */ x" 'c))))

(test-case
 "escaping does not end a string early"
 (define line "\"a\\\"b\"")
 (check-equal? (attrs (highlight-line line 'python)) '(string)))

(test-case
 "the language comes from the file name"
 (check-equal? (language-for-path "a.rkt") 'racket)
 (check-equal? (language-for-path "a.RKT") 'racket)
 (check-equal? (language-for-path "a.py") 'python)
 (check-equal? (language-for-path "a.ts") 'typescript)
 (check-equal? (language-for-path "Makefile") 'text)
 (check-equal? (language-for-path #f) 'text))

(test-case
 "plain prose has nothing to colour"
 (check-equal? (highlight-line "just words here") '()))

