#lang racket/base
;; What a parenthesis is worth: the scanner reads strings, comments, character
;; literals and datum comments, and only then counts brackets.
(require rackunit
         racket/string
         "../../core/sexp.rkt")

(define (fwd t i)
  ;; The first form at or after i: leading blanks and comments are not it.
  (substring t (skip-blanks t i) (sexp-forward t i)))
(define (bwd t i) (substring t (sexp-backward t i) i))

(test-case
 "a healthy file has no bracket problem, whatever the strings say"
 (check-false (bracket-problem "(define (f x) (g \"(\" x))"))
 (check-false (bracket-problem "(a ; )\n b)"))
 (check-false (bracket-problem "(a #| ) |# b)"))
 (check-false (bracket-problem "(write #\\( )"))
 (check-false (bracket-problem "#;(hidden (x)) (kept)")))

(test-case
 "the first problem is the one reported, with its index"
 (check-equal? (bracket-problem "(a) )") (list 'unmatched-close 4 #f))
 (check-equal? (bracket-problem "(a) (b") (list 'unclosed 4 #f))
 ;; A close of the wrong kind names the bracket it tried to close.
 (check-equal? (bracket-problem "(a]") (list 'mismatched 2 0))
 ;; Brackets of different kinds that do pair up are fine.
 (check-false (bracket-problem "(a [b {c}])")))

(test-case
 "a form runs to its matching bracket, and nesting is depth"
 (check-equal? (sexp-forward "(a (b c) d)" 0) 11)
 (check-equal? (sexp-forward "(a (b c) d)" 0) (string-length "(a (b c) d)"))
 (check-equal? (fwd "(a) x" 0) "(a)")
 ;; Square and curly brackets are brackets too, whatever they contain.
 (check-equal? (fwd "[a (b)]" 0) "[a (b)]")
 (check-equal? (fwd "{a [b] c}" 0) "{a [b] c}")
 ;; From inside a form, the next form is the one after it starts.
 (check-equal? (fwd "(a (b c) d)" 3) "(b c)")
 ;; A form that is never closed ends where the text does.
 (check-equal? (sexp-forward "(a (b" 0) 5))

(test-case
 "an atom is a form, and its end is the next separator"
 (check-equal? (fwd "one two" 0) "one")
 (check-equal? (fwd "one two" 4) "two")
 (check-equal? (fwd "buffer-point-set! x" 0) "buffer-point-set!")
 (check-equal? (fwd "a(b" 0) "a")
 (check-equal? (fwd "x; note" 0) "x"))

(test-case
 "a bracket inside a string or a comment is not a bracket"
 (check-equal? (fwd "\"(a) (b)\" x" 0) "\"(a) (b)\"")
 (check-equal? (fwd "(display \"(\") " 0) "(display \"(\")")
 (check-equal? (fwd "; (a)\n(b)" 0) "(b)")
 (check-equal? (fwd "#| (a) |# (b)" 0) "(b)")
 (check-equal? (fwd "(a #| (b) |# c)" 0) "(a #| (b) |# c)")
 ;; Block comments nest, so the first "|#" does not end the outer one.
 (check-equal? (fwd "#| a #| b |# c |# (d)" 0) "(d)")
 ;; A comment inside a form does not end the form.
 (check-equal? (fwd "(a ; )\n b)" 0) "(a ; )\n b)"))

(test-case
 "character literals are neither brackets nor atoms"
 (check-equal? (sexp-forward "#\\( x" 0) 3)            ; #\( is one character
 (check-equal? (fwd "#\\space x" 0) "#\\space")
 (check-equal? (fwd "(#\\) #\\)) " 0) "(#\\) #\\))")
 (check-equal? (fwd "(display #\\)) " 0) "(display #\\))"))

(test-case
 "a datum comment hides the form after it"
 (check-equal? (fwd "#;(a) (b)" 0) "(b)")
 (check-equal? (fwd "(x #;(a) b)" 0) "(x #;(a) b)")
 ;; "#;" hides the next *form*, and a block comment is not one, so here the
 ;; hidden thing is (b) and nothing is left to point at.
 (check-equal? (fwd "#;#| (a) |# (b)" 0) "")
 (check-equal? (fwd "#;\"(a)\" (b)" 0) "(b)"))

(test-case
 "a reader prefix belongs to the form it prefixes"
 (check-equal? (fwd "'(a b) c" 0) "'(a b)")
 (check-equal? (fwd "`(a) c" 0) "`(a)")
 (check-equal? (fwd ",@(a) c" 0) ",@(a)")
 (check-equal? (fwd ",(a) c" 0) ",(a)")
 (check-equal? (fwd "#'x y" 0) "#'x"))

(test-case
 "going back lands on the start of the form before the point, at any depth"
 (check-equal? (sexp-backward "(a (b c) d)" 11) 0)     ; the whole form
 (check-equal? (sexp-backward "(a (b c) d)" 10) 9)     ; the atom d
 (check-equal? (sexp-backward "(a (b c) d)" 9) 3)      ; past the space: the list before it
 (check-equal? (sexp-backward "(a (b c) d)" 8) 3)      ; the closing of (b c)
 (check-equal? (bwd "(a (b c) d)" 5) "b")              ; after an atom: its start
 ;; On the atom's first character there is still a form before the point: the
 ;; bracket that opens the list.
 (check-equal? (bwd "(a (b c) d)" 1) "(")
 (check-equal? (sexp-backward "abc" 0) 0)
 ;; A string is a form, so going back from after it lands on its quote.
 (check-equal? (bwd "\"str\" x" 5) "\"str\""))

(test-case
 "the enclosing list is the innermost one that contains the point"
 (define text "(a (b (c)) d)")
 (check-equal? (enclosing-list-start text 7) 6)       ; inside (c)
 (check-equal? (enclosing-list-start text 5) 3)       ; inside (b (c))
 (check-equal? (enclosing-list-start text 1) 0)       ; inside the outer list
 (check-false (enclosing-list-start text 0))          ; on the bracket itself
 ;; A bracket in a string does not enclose anything.
 (check-false (enclosing-list-start "\"(\" x" 1)))

(test-case
 "forward and back are inverse at the edges of a form"
 (define text "(one (two three) four)")
 (define end (sexp-forward text 0))
 (check-equal? (sexp-backward text end) 0)
 ;; Around the atom in the middle.
 (check-equal? (sexp-backward text (sexp-forward text 5)) 5))

