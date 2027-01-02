#lang racket/base
;; What a comment looks like on a line: where it goes and what it takes away.
(require rackunit
         racket/list
         racket/string
         "../../core/comment.rkt")

(test-case
 "the marker goes where the code starts, so indentation survives"
 (check-equal? (comment-lines '("(define (f x)" "  (g x)") ";")
               '("; (define (f x)" "  ; (g x)"))
 (check-equal? (comment-lines '("  ") ";") '("  "))     ; a blank line is left blank
 (check-equal? (comment-lines '("") ";") '("")))

(test-case
 "each language gets the marker it already had for colouring"
 (check-equal? (comment-lines '("x = 1") "#") '("# x = 1"))
 (check-equal? (comment-lines '("int x;") "//") '("// int x;")))

(test-case
 "uncommenting takes the marker and the one space after it"
 (check-equal? (uncomment-lines '("; (f)" "  ; (g)") ";") '("(f)" "  (g)"))
 ;; A hand-typed marker with no space comes off too, without eating a character.
 (check-equal? (uncomment-lines '(";(f)") ";") '("(f)"))
 ;; A line that is not a comment is not touched.
 (check-equal? (uncomment-lines '("(f)") ";") '("(f)")))

(test-case
 "commenting and uncommenting are inverse for code that had no marker"
 (define original '("(define (f x)" "  (if x" "      (g x))))"))
 (check-equal? (uncomment-lines (comment-lines original ";") ";") original))

(test-case
 "a marker with a longer prefix is matched as a whole"
 ;; ";;" only matches lines that really start with two semicolons.
 (check-equal? (uncomment-lines '(";; a" ";b") ";;") '("a" ";b")))
