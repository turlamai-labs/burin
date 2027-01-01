#lang racket/base
;; Running a command, and reading the places it named. The parser is a pure
;; function, so the interesting cases need no compiler at all.

(require rackunit
         racket/file
         racket/string
         "../../core/run.rkt")

(test-case
 "a command line splits on whitespace, and quotes group"
 (check-equal? (split-command-line "make all") '("make" "all"))
 (check-equal? (split-command-line "  raco   make  ") '("raco" "make"))
 (check-equal? (split-command-line "git commit -m \"two words\"") '("git" "commit" "-m" "two words"))
 (check-equal? (split-command-line "a\tb") '("a" "b"))
 (check-equal? (split-command-line "") '()))

(test-case
 "a diagnostic needs a number and a file that is there"
 (define dir (make-temporary-file "burin-run-~a" 'directory))
 (define (spill name) (call-with-output-file (build-path dir name) #:exists 'truncate (lambda (o) (void))))
 (spill "a.c")
 (parameterize ([current-directory dir])
   (check-equal? (parse-diagnostics "a.c:12:5: expected a ;\n")
                 (list (list "a.c" 12 5 "expected a ;")))
   (check-equal? (parse-diagnostics "a.c:7: no column here\n")
                 (list (list "a.c" 7 0 "no column here")))
   ;; A line about a file that does not exist is not a place to go.
   (check-equal? (parse-diagnostics "missing.c:1:1: nope\n") '())
   ;; Prose that happens to contain a number is not a diagnostic either.
   (check-equal? (parse-diagnostics "note: 3 warnings\n") '())
   (check-equal? (parse-diagnostics "") '())))

(test-case
 "diagnostics keep the order the tool printed them"
 (define dir (make-temporary-file "burin-run-order-~a" 'directory))
 (define (spill name) (call-with-output-file (build-path dir name) #:exists 'truncate (lambda (o) (void))))
 (spill "b.c")
 (spill "a.c")
 (parameterize ([current-directory dir])
   (check-equal? (map car (parse-diagnostics "b.c:2:1: first\na.c:9:1: second\n"))
                 '("b.c" "a.c"))))

(test-case
 "the default build command follows the project"
 (define dir (make-temporary-file "burin-run-build-~a" 'directory))
 (check-false (default-build-command dir))
 (call-with-output-file (build-path dir "Makefile") #:exists 'truncate (lambda (o) (display "all:\n" o)))
 (check-equal? (default-build-command dir) "make"))

(test-case
 "a real command is captured, with its exit code and both streams"
 (define ok (run-capture "racket -e \"(display 42)\""))
 (check-equal? (hash-ref ok 'exit) 0)
 (check-equal? (hash-ref ok 'stdout) "42")
 (define bad (run-capture "racket -e \"(exit 3)\""))
 (check-equal? (hash-ref bad 'exit) 3)
 (define missing (run-capture "burin-no-such-program-anywhere"))
 (check-true (and (hash-ref missing 'error #f) #t)))

(test-case
 "an empty command is an error, not a crash"
 (check-true (and (hash-ref (run-capture "") 'error #f) #t)))
