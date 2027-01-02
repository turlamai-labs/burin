#lang racket/base
;; Balanced forms, found by reading the text the way the reader would.
;;
;; A parenthesis means nothing if it is inside a string, inside a comment, or the
;; second character of `#\(`. Emacs solves this with a syntax table per mode; this
;; editor has no syntax tables, so the job is done here instead: one scanner that
;; knows the lexical shapes of Racket (strings with escapes, `;` line comments,
;; nested `#| |#`, `#;` datum comments, character literals, reader prefixes) and
;; answers two questions: where does the form at this index end, and where does the
;; form before this index begin.
;;
;; Nothing here touches a buffer. The functions take a string and an index, which
;; is why the awkward cases are cheap to pin down in tests.

(provide bracket-open?
         bracket-close?
         skip-blanks
         skip-back-space
         skip-line-comment
         skip-block-comment
         skip-string
         sexp-forward
         sexp-backward
         bracket-problem
         enclosing-list-start
         form-end)

;; ---- brackets ----

(define (bracket-open? ch) (and (memv ch '(#\( #\[ #\{)) #t))
(define (bracket-close? ch) (and (memv ch '(#\) #\] #\})) #t))
(define (bracket-any? ch) (or (bracket-open? ch) (bracket-close? ch)))

;; ---- the awkward parts ----
;;
;; Each of these takes the index of the construct's first character and returns
;; the index just past its last one.

(define (skip-line-comment t i)
  (define n (string-length t))
  (let loop ([j i])
    (cond
      [(>= j n) n]
      [(char=? (string-ref t j) #\newline) (add1 j)]
      [else (loop (add1 j))])))

(define (skip-block-comment t i)
  ;; From "#|" to just past the "|#" that closes it. These nest, so they need a
  ;; depth rather than a search.
  (define n (string-length t))
  (let loop ([j (+ i 2)] [depth 1])
    (define two? (< (+ j 1) n))
    (cond
      [(>= j n) n]
      [(and two?
            (char=? (string-ref t j) #\|)
            (char=? (string-ref t (+ j 1)) #\#))
       (define depth* (sub1 depth))
       (if (zero? depth*) (+ j 2) (loop (+ j 2) depth*))]
      [(and two?
            (char=? (string-ref t j) #\#)
            (char=? (string-ref t (+ j 1)) #\|))
       (loop (+ j 2) (add1 depth))]
      [else (loop (add1 j) depth)])))

(define (skip-string t i)
  ;; From the opening quote to just past the closing one. A backslash takes
  ;; whatever comes next, which is how "\"" stays inside the string.
  (define n (string-length t))
  (let loop ([j (add1 i)])
    (cond
      [(>= j n) n]
      [(char=? (string-ref t j) #\\) (loop (min n (+ j 2)))]
      [(char=? (string-ref t j) #\") (add1 j)]
      [else (loop (add1 j))])))

(define (skip-char-literal t i)
  ;; From "#\" to past the character it names: #\( is three characters,
  ;; #\space is seven.
  (define n (string-length t))
  (define j (+ i 2))
  (cond
    [(>= j n) n]
    [(char-alphabetic? (string-ref t j))
     (let loop ([k j])
       (cond
         [(>= k n) n]
         [(let ([c (string-ref t k)])
            (or (char-alphabetic? c) (char-numeric? c) (char=? c #\-))) (loop (add1 k))]
         [else k]))]
    [else (add1 j)]))

;; A reader prefix is part of the form it prefixes: 'x, `x, ,x, ,@x, #'x.
(define (prefix-width t j)
  (define n (string-length t))
  (define (ch k) (and (< k n) (string-ref t k)))
  (define c (ch j))
  (cond
    [(not c) 0]
    [(memv c '(#\' #\` #\,)) (if (and (char=? c #\,) (eqv? (ch (add1 j)) #\@)) 2 1)]
    [(and (char=? c #\#) (memv (ch (add1 j)) '(#\' #\`))) 2]
    [else 0]))

(define (prefix-char? ch) (and (memv ch '(#\' #\` #\,)) #t))

;; ---- skipping what is not a form ----

(define (skip-blanks t i)
  ;; Whitespace, comments and commented-out data: where a reader looks for the
  ;; next thing worth pointing at.
  (define n (string-length t))
  (let loop ([j (min i n)])
    (cond
      [(>= j n) n]
      [(char-whitespace? (string-ref t j)) (loop (add1 j))]
      [(char=? (string-ref t j) #\;) (loop (skip-line-comment t j))]
      [(and (< (+ j 1) n)
            (char=? (string-ref t j) #\#)
            (char=? (string-ref t (add1 j)) #\|))
       (loop (skip-block-comment t j))]
      [(and (< (+ j 1) n)
            (char=? (string-ref t j) #\#)
            (char=? (string-ref t (add1 j)) #\;))
       ;; "#; form" hides that form, so skipping the comment means skipping it.
       (loop (sexp-forward t (+ j 2)))]
      [else j])))

;; ---- forms ----

(define (token-end t j)
  ;; The end of an atom: up to whitespace, a bracket, a string, a comment, or the
  ;; prefix character that starts the next form.
  (define n (string-length t))
  (let loop ([k j])
    (cond
      [(>= k n) n]
      [(let ([c (string-ref t k)])
         (or (char-whitespace? c) (bracket-any? c) (char=? c #\") (char=? c #\;)
             (prefix-char? c)))
       k]
      [else (loop (add1 k))])))

(define (matching-end t j)
  ;; From an opening bracket to just past its partner. Bracket kinds are not
  ;; matched against each other: depth is depth, and a mismatched pair is the
  ;; reader's problem, not the scanner's.
  (define n (string-length t))
  (let loop ([k (add1 j)] [depth 1])
    (cond
      [(>= k n) n]
      [else
       (define c (string-ref t k))
       (define two? (< (+ k 1) n))
       (define next (and two? (string-ref t (+ k 1))))
       (cond
         [(char=? c #\;) (loop (skip-line-comment t k) depth)]
         [(and two? (char=? c #\#) (char=? next #\|)) (loop (skip-block-comment t k) depth)]
         [(and two? (char=? c #\#) (char=? next #\;)) (loop (sexp-forward t (+ k 2)) depth)]
         [(and two? (char=? c #\#) (char=? next #\\)) (loop (skip-char-literal t k) depth)]
         [(char=? c #\") (loop (skip-string t k) depth)]
         [(bracket-open? c) (loop (add1 k) (add1 depth))]
         [(bracket-close? c)
          (define d (sub1 depth))
          (if (zero? d) (add1 k) (loop (add1 k) d))]
         [else (loop (add1 k) depth)])])))

(define (form-end t j)
  ;; Just past the form that starts at j.
  (define n (string-length t))
  (cond
    [(>= j n) n]
    [else
     (define c (string-ref t j))
     (define two? (< (+ j 1) n))
     (cond
       [(bracket-open? c) (matching-end t j)]
       [(bracket-close? c) (add1 j)]      ; a stray close is its own form
       [(char=? c #\") (skip-string t j)]
       [(char=? c #\;) (skip-line-comment t j)]
       [(and two? (char=? c #\#) (char=? (string-ref t (add1 j)) #\\)) (skip-char-literal t j)]
       [(and two? (char=? c #\#) (char=? (string-ref t (add1 j)) #\;)) (sexp-forward t (+ j 2))]
       [else (token-end t j)])]))

(define (sexp-forward t i)
  ;; The index just past the next form at or after i, its prefixes included.
  (define n (string-length t))
  (define j (skip-blanks t i))
  (cond
    [(>= j n) n]
    [else
     (define w (prefix-width t j))
     (cond
       [(positive? w) (sexp-forward t (+ j w))]
       [else (form-end t j)])]))

;; ---- going back ----
;;
;; Backwards motion reads the text forwards once and asks where things are,
;; because a backwards search cannot tell a closing bracket that ends a list from
;; one inside a string or after an escaped quote. The pass is linear and the text
;; of a buffer is small; being wrong is what would be expensive.

(define (scan-text t)
  ;; -> (values open-of-close string-start-of-end)
  (define n (string-length t))
  (define opens (make-hash))      ; close index -> open index
  (define strings (make-hash))    ; index just past the closing quote -> opening quote
  (define stack '())
  (let loop ([k 0])
    (cond
      [(>= k n) (values opens strings)]
      [else
       (define c (string-ref t k))
       (define two? (< (+ k 1) n))
       (define next (and two? (string-ref t (+ k 1))))
       (cond
         [(char=? c #\;) (loop (skip-line-comment t k))]
         [(and two? (char=? c #\#) (char=? next #\|)) (loop (skip-block-comment t k))]
         [(and two? (char=? c #\#) (char=? next #\;)) (loop (sexp-forward t (+ k 2)))]
         [(and two? (char=? c #\#) (char=? next #\\)) (loop (skip-char-literal t k))]
         [(char=? c #\")
          (define end (skip-string t k))
          (hash-set! strings end k)
          (loop end)]
         [(bracket-open? c) (set! stack (cons k stack)) (loop (add1 k))]
         [(bracket-close? c)
          (when (pair? stack)
            (hash-set! opens k (car stack))
            (set! stack (cdr stack)))
          (loop (add1 k))]
         [else (loop (add1 k))])])))

(define (skip-back-space t i)
  ;; Whitespace, looking backwards. Comments are not skipped: landing inside one
  ;; would be worse than stopping at its edge.
  (let loop ([j i])
    (cond
      [(<= j 0) 0]
      [(char-whitespace? (string-ref t (sub1 j))) (loop (sub1 j))]
      [else j])))

(define (prefix-left t k)
  ;; Include the reader prefixes that belong to the form starting at k: 'x is one
  ;; form, and so are ,@x and #'x.
  (cond
    [(<= k 0) k]
    [else
     (define c (string-ref t (sub1 k)))
     (cond
       [(memv c '(#\' #\` #\,)) (prefix-left t (sub1 k))]
       [(and (char=? c #\#) (>= k 2) (memv (string-ref t (- k 2)) '(#\' #\`))) (prefix-left t (- k 2))]
       [(and (char=? c #\@) (>= k 2) (char=? (string-ref t (- k 2)) #\,)) (prefix-left t (- k 2))]
       [else k])]))

(define (atom-start t j)
  ;; Back over the characters of one atom, to where it begins, prefixes included.
  ;; Standing on the atom's first character counts as being before the atom, so
  ;; there the answer is the bracket that opens the list it sits in.
  (define start
    (let loop ([k (sub1 j)])
      (cond
        [(< k 0) 0]
        [(let ([c (string-ref t k)])
           (or (char-whitespace? c) (bracket-any? c) (char=? c #\")))
         (add1 k)]
        [else (loop (sub1 k))])))
  (cond
    [(and (= start j) (> j 0) (bracket-open? (string-ref t (sub1 j)))) (sub1 j)]
    [else (prefix-left t start)]))

(define (bracket-problem text [limit #f])
  ;; The first bracket problem in the text, or #f when every bracket is closed by
  ;; one of its own kind. The reading rules are the scanner's, so a `(` inside a
  ;; string or a comment is not a bracket and `#\(` is not an opening paren.
  ;;
  ;; -> (list kind index other-index) where kind is
  ;;    'unmatched-close  a `)` with nothing open      other-index is #f
  ;;    'mismatched       a `)` closed by the wrong kind other-index is its `(`
  ;;    'unclosed         a `(` still open at the end  other-index is #f
  (define n (string-length text))
  (define stack '())                     ; (listof (cons char index))
  (define problem
    (let loop ([k 0])
      (cond
        [(>= k (or limit n)) #f]
        [else
         (define c (string-ref text k))
         (define two? (< (+ k 1) n))
         (define next (and two? (string-ref text (+ k 1))))
         (cond
           [(char=? c #\;) (loop (skip-line-comment text k))]
           [(and two? (char=? c #\#) (char=? next #\|)) (loop (skip-block-comment text k))]
           [(and two? (char=? c #\#) (char=? next #\;)) (loop (sexp-forward text (+ k 2)))]
           [(and two? (char=? c #\#) (char=? next #\\)) (loop (skip-char-literal text k))]
           [(char=? c #\") (loop (skip-string text k))]
           [(bracket-open? c) (set! stack (cons (cons c k) stack)) (loop (add1 k))]
           [(bracket-close? c)
            (cond
              [(null? stack) (list 'unmatched-close k #f)]
              [else
               (define top (car stack))
               (set! stack (cdr stack))
               (cond
                 [(char=? (partner-of (car top)) c) (loop (add1 k))]
                 [else (list 'mismatched k (cdr top))])])]
           [else (loop (add1 k))])])))
  (or problem
      (and (pair? stack) (list 'unclosed (cdr (car stack)) #f))))

(define (partner-of open)
  (case open
    [(#\() #\)]
    [(#\[) #\]]
    [(#\{) #\}]
    [else #f]))

(define (enclosing-list-start t i)
  ;; The opening bracket of the innermost list that contains i, or #f at top
  ;; level. This is what makes "go to the start of the form I am inside" possible
  ;; without counting parentheses from the beginning again by hand.
  (define n (min i (string-length t)))
  (define-values (opens _strings) (scan-text t))
  (for/fold ([best #f]) ([(close open) (in-hash opens)])
    (if (and (< open n) (<= n close))
        ;; The innermost one: the largest opening index that still contains i.
        (if (or (not best) (> open best)) open best)
        best)))

(define (sexp-backward t i)
  ;; The index where the form before i begins. At the end of a form that is the
  ;; form's own start (a list, a string, an atom), which is what makes M-b at the
  ;; end of a list go to its opening bracket and not to the last atom inside it.
  (define n (min i (string-length t)))
  (define-values (opens strings) (scan-text t))
  (define j (skip-back-space t n))
  (cond
    [(<= j 0) 0]
    [(and (bracket-close? (string-ref t (sub1 j)))
          (hash-has-key? opens (sub1 j)))
     (hash-ref opens (sub1 j))]
    [(hash-has-key? strings j) (hash-ref strings j)]
    [else
     ;; Inside a string there is no form before the point, only the string.
     (define printable (for/first ([(end start) (in-hash strings)]
                                    #:when (and (< start j) (<= j end))
                                    #:do [(void)])
                         start))
     (or printable (atom-start t j))]))

