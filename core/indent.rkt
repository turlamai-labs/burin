#lang racket/base
;; Indentation for the Lisp family, decided from the text alone.
;;
;; The question a TAB answers is "how many spaces does this line start with",
;; and in a Lisp file the answer is the number of brackets still open above it,
;; two spaces each, unless the line begins with a closing bracket, in which case
;; that bracket belongs to the form the line is leaving. Nothing else is
;; consulted: not the previous line's indentation, not a parser, not a mode
;; object. That is what makes it cheap to test and what makes it agree with
;; itself after a paste.
;;
;; The one thing it does look up is the lexical state: a line that begins inside
;; a string or a block comment has no indentation to speak of, so it is left
;; exactly as it is. `#f` says so, and the editor echoes nothing.

(provide lisp-indent-for-line
         reindent-line-text
         reindent-text
         leading-space-count)

(require "sexp.rkt")

(define default-width 2)

;; ---- where lines begin ----

(define (line-start-indices text)
  ;; The index of the first character of each line, in a vector.
  (define n (string-length text))
  (define starts (list 0))
  (for ([i (in-range n)])
    (when (char=? (string-ref text i) #\newline)
      (set! starts (cons (add1 i) starts))))
  (list->vector (reverse starts)))

(define (line-end text start)
  (define n (string-length text))
  (let loop ([i start])
    (cond
      [(>= i n) n]
      [(char=? (string-ref text i) #\newline) i]
      [else (loop (add1 i))])))

(define (leading-space-count str)
  ;; Spaces and tabs in front of the first thing worth reading.
  (let loop ([i 0])
    (cond
      [(>= i (string-length str)) i]
      [(let ([c (string-ref str i)]) (or (char=? c #\space) (char=? c #\tab))) (loop (add1 i))]
      [else i])))

;; ---- how deep is this index ----

(define (scan-depth text end)
  ;; -> (values depth inside?)
  ;; depth is the number of brackets open at `end`; inside? is true when `end`
  ;; falls inside a string or a block comment, where indentation means nothing.
  (define n (string-length text))
  (let loop ([k 0] [depth 0])
    (cond
      [(>= k end) (values depth #f)]
      [(>= k n) (values depth #f)]
      [else
       (define c (string-ref text k))
       (define two? (< (+ k 1) n))
       (define next (and two? (string-ref text (+ k 1))))
       (cond
         [(char=? c #\;)
          ;; A line comment cannot contain a line start.
          (loop (skip-line-comment text k) depth)]
         [(and two? (char=? c #\#) (char=? next #\|))
          (define stop (skip-block-comment text k))
          (if (> stop end) (values depth #t) (loop stop depth))]
         [(and two? (char=? c #\#) (char=? next #\;))
          ;; A datum comment hides a whole form, brackets and all.
          (loop (sexp-forward text (+ k 2)) depth)]
         [(and two? (char=? c #\#) (char=? next #\\))
          (loop (+ k (char-literal-width text k)) depth)]
         [(char=? c #\")
          (define stop (skip-string text k))
          (if (> stop end) (values depth #t) (loop stop depth))]
         [(bracket-open? c) (loop (add1 k) (add1 depth))]
         [(bracket-close? c) (loop (add1 k) (max 0 (sub1 depth)))]
         [else (loop (add1 k) depth)])])))

(define (char-literal-width text k)
  ;; The width of the character literal starting at k, so that `#\(` is three
  ;; characters and not a bracket that opens a form.
  (define n (string-length text))
  (define j (+ k 2))
  (cond
    [(>= j n) (- n k)]
    [(char-alphabetic? (string-ref text j))
     (let loop ([i j])
       (cond
         [(>= i n) (- n k)]
         [(let ([c (string-ref text i)])
            (or (char-alphabetic? c) (char-numeric? c) (char=? c #\-))) (loop (add1 i))]
         [else (- i k)]))]
    [else 2]))

(define (trim-blanks str)
  ;; str without spaces and tabs at either end.
  (define n (string-length str))
  (define left (leading-space-count str))
  (define right
    (let loop ([i n])
      (cond
        [(<= i left) left]
        [(let ([c (string-ref str (sub1 i))]) (or (char=? c #\space) (char=? c #\tab))) (loop (sub1 i))]
        [else i])))
  (substring str left right))

;; ---- the answer ----

(define (lisp-indent-for-line text line [width default-width])
  ;; The number of spaces line should start with, or #f when the line begins
  ;; inside a string or a comment and should be left alone.
  (define starts (line-start-indices text))
  (cond
    [(not (and (exact-nonnegative-integer? line) (< line (vector-length starts)))) #f]
    [else
     (define start (vector-ref starts line))
     (define-values (depth inside?) (scan-depth text start))
     (cond
       [inside? #f]
       [else
        (define content (substring text start (line-end text start)))
        (define trimmed (trim-blanks content))
        (define out (and (positive? (string-length trimmed))
                         (bracket-close? (string-ref trimmed 0))))
        (* width (max 0 (- depth (if out 1 0))))])]))

(define (reindent-line-text text line [width default-width])
  ;; The same text with line's leading whitespace replaced. A line that cannot be
  ;; indented comes back unchanged.
  (define want (lisp-indent-for-line text line width))
  (cond
    [(not want) text]
    [else
     (define starts (line-start-indices text))
     (define start (vector-ref starts line))
     (define stop (line-end text start))
     (define have (leading-space-count (substring text start stop)))
     (string-append (substring text 0 start)
                    (make-string want #\space)
                    (substring text (+ start have) (string-length text)))]))

(define (reindent-text text [width default-width])
  ;; Every line, from the top, so that each answer sees the depth the text really
  ;; has. Lines that are inside a string or a comment are copied as they are.
  (define starts (line-start-indices text))
  (define n (vector-length starts))
  (let loop ([i 0] [out '()])
    (cond
      [(= i n) (apply string-append (reverse out))]
      [else
       (define start (vector-ref starts i))
       (define stop (line-end text start))
       (define want (lisp-indent-for-line text i width))
       (define line-text
         (cond
           [(not want) (substring text start stop)]
           [else (string-append (make-string want #\space)
                                (substring text (+ start (leading-space-count
                                                           (substring text start stop)))
                                           stop))]))
       (define terminator (if (< stop (string-length text)) "\n" ""))
       (loop (add1 i) (cons (string-append line-text terminator) out))])))
