#lang racket/base
;; Words and lines, as text.
;;
;; Nothing here knows about a buffer, a point or a window: a command that moves
;; over words asks this module where the next word ends, and a command that
;; rewrites a region asks it to split the region into lines and put them back
;; together. Keeping it separate is what makes the rules of a word testable on
;; their own, and it is the place to change when a mode wants different syntax.

(provide name-char?
         word-forward
         word-backward
         capitalize-string
         split-lines
         join-lines)

(require racket/list
         racket/string)

;; ---- words ----

;; What counts as part of a word. Letters, digits and the three characters that
;; join a name together, plus "?" and "!" because they end a Racket name: with
;; this rule `even?` and `set!` are one word, and `M-d` takes the whole name
;; rather than the half of it before the punctuation. Prose pays for it: in
;; "hello!" the exclamation mark belongs to the word. That is the trade a code
;; editor makes, and it is the same trade Emacs makes in a Lisp buffer.
(define (name-char? ch)
  (or (char-alphabetic? ch)
      (char-numeric? ch)
      (memv ch '(#\_ #\- #\' #\? #\!))))

(define (word-forward text start)
  ;; The index just past the end of the word at or after `start`: first skip
  ;; what is not a word, then take the word. From inside a word this is the end
  ;; of that word, which is what a reader expects of M-f.
  (define n (string-length text))
  (define (skip j)
    (if (and (< j n) (not (name-char? (string-ref text j)))) (skip (add1 j)) j))
  (define (take-word j)
    (if (and (< j n) (name-char? (string-ref text j))) (take-word (add1 j)) j))
  (take-word (skip (min start n))))

(define (word-backward text start)
  ;; The index of the first character of the word before `start`. From inside a
  ;; word this is the start of that word, so M-b twice goes back two words
  ;; rather than one and a half.
  (define n (string-length text))
  (define (skip j)
    (if (and (> j 0) (not (name-char? (string-ref text (sub1 j))))) (skip (sub1 j)) j))
  (define (take-word j)
    (if (and (> j 0) (name-char? (string-ref text (sub1 j)))) (take-word (sub1 j)) j))
  (take-word (skip (min start n))))

;; ---- case ----

(define (capitalize-string s)
  ;; The first character up, the rest down: `foo-bar` becomes `Foo-bar`, which is
  ;; what a capitalised word looks like in a language where a name is one token.
  (cond
    [(zero? (string-length s)) s]
    [else (string-append (string-upcase (substring s 0 1))
                         (string-downcase (substring s 1)))]))

;; ---- lines ----

;; A region is a piece of text, not a list of lines, and the last newline of one
;; belongs to the text: "a\nb\n" is two lines and a terminator. Sorting has to
;; put the terminator back where it was, or a region that ended in a newline
;; ends up glued to the line below it.
(define (split-lines text)
  ;; -> (values (listof string) boolean?) : ?the lines, and whether the text
  ;; ended with a newline.
  (define n (string-length text))
  (define terminated? (and (> n 0) (char=? (string-ref text (sub1 n)) #\newline)))
  (define body (if terminated? (substring text 0 (sub1 n)) text))
  (values (if (string=? body "") '() (string-split body "\n")) terminated?))

(define (join-lines lines terminated?)
  (string-append (string-join lines "\n") (if terminated? "\n" "")))

