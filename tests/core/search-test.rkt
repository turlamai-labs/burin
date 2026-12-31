#lang racket/base

(module+ test
  (require rackunit
           racket/list
           racket/string
           "../../core/search.rkt")

  (test-case
   "rg output is one match per line, path line text"
   (define text (string-join '("core/editor.rkt:12:(define x 1)"
                               "tests/a.rkt:3:(define y 2)"
                               "")
                             "\n"))
   (check-equal? (parse-rg-output text)
                 '(("core/editor.rkt" 12 "(define x 1)")
                   ("tests/a.rkt" 3 "(define y 2)"))))

  (test-case
   "a path with colons keeps them, the line number is the last one"
   (check-equal? (parse-rg-output "dir/a:b.rkt:7:hello")
                 '(("dir/a:b.rkt" 7 "hello"))))

  (test-case
     "a match with no text on the line is still a match"
     (check-equal? (parse-rg-output "a.rkt:9:")
                   '(("a.rkt" 9 ""))))

  (test-case
   "point goes to the start of the matching line, one-based to zero-based"
   (check-equal? (match-position '("a.rkt" 1 "x")) (cons 0 0))
   (check-equal? (match-position '("a.rkt" 9 "x")) (cons 8 0)))

  (test-case
   "a match line names the file, the line and the text"
   (check-equal? (format-match-line '("a.rkt" 9 "needle"))
                 "a.rkt:9: needle"))

  (test-case
   "the rg command line is stable"
   (check-equal? (rg-command-line "foo" '())
                 '("-n" "--no-heading" "--color" "never" "-e" "foo" "."))
   (check-equal? (rg-command-line "-bar" '("-i"))
                 '("-n" "--no-heading" "--color" "never" "-i" "-e" "-bar" "."))))
