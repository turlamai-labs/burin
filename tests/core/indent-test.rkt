#lang racket/base
;; What indentation is allowed to look at: the text, and nothing else.
(require rackunit
         racket/string
         "../../core/indent.rkt")

(define (indent-of text line) (lisp-indent-for-line text line))

(test-case
 "a top-level form starts at column zero"
 (check-equal? (indent-of "(define x 1)\n(define y 2)\n" 1) 0)
 (check-equal? (indent-of "(define x 1)\n(define y 2)\n" 0) 0))

(test-case
 "each open bracket adds one step, and the step is two spaces"
 (define text (string-join '("(define (f x)"
                             "  (if x"
                             "      (g x)"
                             "      (h x)))")
                           "\n"))
 (check-equal? (indent-of text 0) 0)
 (check-equal? (indent-of text 1) 2)
 (check-equal? (indent-of text 2) 4)
 (check-equal? (indent-of text 3) 4)
 ;; A line of closers steps out as far as the closers it starts with.
 (check-equal? (indent-of "(define (f x)\n  (g x)\n  )\n" 2) 0))

(test-case
 "a line that begins with a closing bracket steps out once"
 ;; "c))" begins with an atom, so it sits inside (b: two levels.
 (check-equal? (indent-of "(a\n  (b\n    c))\n" 2) 4)
 ;; Standing on the closers themselves is one level out.
 (check-equal? (indent-of "(a\n  (b\n    c\n    ))\n" 3) 2)
 (check-equal? (indent-of "(a\n  )\n" 1) 0)
 (check-false (indent-of "(a\n  )\n" 3)))               ; no such line

(test-case
 "a bracket in a string or a comment is not a bracket"
 (check-equal? (indent-of "(display \"(\")\n" 1) 0)
 ;; The list is still open on the next line; neither comment's ( counts.
 (check-equal? (indent-of "(a ; (\n" 1) 2)
 (check-equal? (indent-of "(a #| ( |#\n" 1) 2)
 ;; A balanced form leaves nothing open, whatever the comment said.
 (check-equal? (indent-of "(a #| ( |# b)\n" 1) 0)
 ;; A character literal named with a bracket is three characters, not a form.
 (check-equal? (indent-of "(write #\\( )\n" 1) 2))

(test-case
 "a line inside a string or a block comment is left alone"
 (check-false (indent-of "(display \"one\n     two\")\n" 1))
 (check-false (indent-of "(a #| one\n   two |# b)\n" 1)))

(test-case
 "a commented-out form hides its brackets"
 ;; #; hides (bracket (c)), so the (c) inside does not add a level.
 (check-equal? (indent-of "(a\n#;(bracket (c))\n(b)\n" 2) 2)
 (check-equal? (indent-of "(a\n#;(bracket (c))\n(b)\n" 1) 2))

(test-case
 "reindenting one line leaves the others and the newlines alone"
 (define text "(a\n x\n  y\n")
 (check-equal? (reindent-line-text text 1) "(a\n  x\n  y\n")
 (check-equal? (reindent-line-text text 2) "(a\n x\n  y\n")   ; already right
 (check-equal? (reindent-line-text text 0) "(a\n x\n  y\n"))

(test-case
 "a tab counts as indentation, and it is replaced by the spaces it earned"
 (check-equal? (reindent-line-text "(a\n\tb\n" 1) "(a\n  b\n")
 (check-equal? (reindent-line-text "(a\n\t\tb\n" 1) "(a\n  b\n"))

(test-case
 "a string line is not rewritten"
 (define text "(display \"one\n     two\")\n")
 (check-equal? (reindent-line-text text 1) text))

(test-case
 "the whole text is reindented in one pass"
 (define text (string-append "(define (f x)\n"
                            "\t(if x\n"
                            "(g x)\n"
                            " (h x)))\n"))
 (check-equal? (reindent-text text)
               (string-append "(define (f x)\n"
                              "  (if x\n"
                              "    (g x)\n"
                              "    (h x)))\n")))

(test-case
 "a blank line inside a form is brought to the depth of the form"
 (check-equal? (reindent-text "(a\n\n  b)\n") "(a\n  \n  b)\n"))

(test-case
 "the width is a parameter, not a constant"
 (check-equal? (lisp-indent-for-line "(a\n b)\n" 1 4) 4)
 (check-equal? (reindent-text "(a\n b)\n" 4) "(a\n    b)\n"))
