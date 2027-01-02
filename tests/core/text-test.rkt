#lang racket/base
;; The rules of a word, and how a region's lines go back together.
(require rackunit
         racket/string
         "../../core/text.rkt")

(define (forward text i) (substring text i (word-forward text i)))
(define (backward text i) (substring text (word-backward text i) i))

(test-case
 "a word ends where the next thing that is not one starts"
 (check-equal? (word-forward "one two" 0) 3)
 (check-equal? (word-forward "one two" 1) 3)   ; from inside a word, its end
 (check-equal? (word-forward "one two" 3) 7)
 (check-equal? (word-forward "one two" 7) 7)   ; at the end, stay
 (check-equal? (word-forward "  two" 0) 5)     ; leading space is skipped first
 (check-equal? (word-forward "one   " 0) 3))   ; trailing space is not a word

(test-case
 "a word starts where the previous thing that is not one ends"
 (check-equal? (word-backward "one two" 7) 4)
 (check-equal? (word-backward "one two" 5) 4)  ; from inside a word, its start
 (check-equal? (word-backward "one two" 4) 0)
 (check-equal? (word-backward "one two" 0) 0)
 (check-equal? (word-backward "  two" 5) 2))

(test-case
 "the names this editor is written in are one word, not several"
 ;; "?" and "!" belong to a Racket name, so a command takes all of it.
 (check-equal? (forward "even? x" 0) "even?")
 (check-equal? (forward "set! x" 0) "set!")
 (check-equal? (forward "buffer-point-set!" 0) "buffer-point-set!")
 (check-equal? (forward "it's here" 0) "it's")
 ;; Prose pays for that rule: the exclamation mark is part of the word.
 (check-equal? (forward "hello! there" 0) "hello!"))

(test-case
 "a word may run over the end of one line and into the next"
 (check-equal? (forward "one\ntwo" 0) "one")
 (check-equal? (word-forward "one\ntwo" 0) 3)
 ;; Standing on the newline, the next word is the one below it.
 (check-equal? (word-forward "one\ntwo" 3) 7)
 (check-equal? (word-forward "one\ntwo" 4) 7)
 ;; And back again: inside "two" the word starts just below the newline.
 (check-equal? (word-backward "one\ntwo" 5) 4)
 (check-equal? (word-backward "one\ntwo" 4) 0))

(test-case
 "lines keep the newline that ended them, and only that one"
 (define-values (two done?) (split-lines "a\nb\n"))
 (check-equal? two '("a" "b"))
 (check-true done?)
 (check-equal? (join-lines (reverse two) done?) "b\na\n")
 (define-values (open _) (split-lines "a\nb"))
 (check-equal? open '("a" "b"))
 (check-equal? (join-lines (reverse open) #f) "b\na")
 ;; An empty region and a region that is one newline are different things.
 (define-values (none no-line?) (split-lines ""))
 (check-equal? none '())
 (check-false no-line?)
 (check-equal? (join-lines '() #t) "\n")
 (check-equal? (join-lines '() #f) ""))

(test-case
 "a capitalised word is one capital and the rest down, whatever it was"
 (check-equal? (capitalize-string "foo") "Foo")
 (check-equal? (capitalize-string "FOO") "Foo")
 (check-equal? (capitalize-string "even?") "Even?")
 (check-equal? (capitalize-string "") ""))
