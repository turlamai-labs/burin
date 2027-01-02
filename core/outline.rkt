#lang racket/base
;; The shape of a Racket file: what it defines, in the order it defines it.
;;
;; This is the reader's view, not an expander's: one `read-syntax` per datum is
;; enough to name a definition and point at the line it starts on, which is what
;; a list you can jump from needs. Macro-generated definitions are the expander's
;; business and arrive with the language integration, not here.

(provide outline-rows
         outline-datum)

;; Kinds worth listing at the top level: the forms that name something. A
;; `require` or a `displayln` is part of the file but not part of its shape.
(define (kind-of head)
  (hash-ref (hash 'define 'define
                  'define-values 'define
                  'define-syntax 'syntax
                  'define-syntaxes 'syntax
                  'define-syntax-rule 'syntax
                  'struct 'struct
                  'struct* 'struct
                  'module 'module
                  'module+ 'module
                  'class 'class)
            head
            #f))

(define (datum-name d)
  ;; A definition's name, whichever of the shapes it was written in.
  (cond
    [(symbol? d) (symbol->string d)]
    [(pair? d) (datum-name (car d))]
    [(string? d) d]
    [else #f]))

(define (outline-datum d line)
  ;; -> (list line kind name) or #f. `line` is 1-based, as a person counts lines.
  (cond
    [(not (pair? d)) #f]
    [(not (symbol? (car d))) #f]
    [else
     (define kind (kind-of (car d)))
     (define rest (cdr d))
     (define name
       (cond
         [(member (car d) '(define define-syntax define-syntax-rule class))
          (and (pair? rest) (datum-name (car rest)))]
         [(eq? (car d) 'define-values) (and (pair? rest) (datum-name (car rest)))]
         [(member (car d) '(struct struct* module module+)) (and (pair? rest) (datum-name (car rest)))]
         [else #f]))
     (and kind name (list line kind name))]))

(define (blank-lang text)
  ;; `read-syntax` reads a whole file as one module when it meets `#lang`, so the
  ;; directive is blanked out first , ?same characters, same line numbers , ?and
  ;; the forms after it are read one at a time, which is what an outline needs.
  (define m (regexp-match #rx"^(#(?:lang|!)[^\r\n]*)" text))
  (cond
    [(not m) text]
    [else (string-append (make-string (string-length (car m)) #\space)
                         (substring text (string-length (car m))))]))

(define (outline-rows text)
  ;; Every top-level form that names something, with the line it starts on. A
  ;; buffer that is not Racket answers with the forms that did read and then
  ;; stops: an outline is a convenience, not a compiler.
  (define in (open-input-string (blank-lang text)))
  (port-count-lines! in)
  (let loop ([rows '()])
    (define stx (with-handlers ([exn:fail? (lambda (e) eof)]) (read-syntax 'outline in)))
    (cond
      [(eof-object? stx) (reverse rows)]
      [else
       ;; The syntax object knows the line it starts on, which is more honest
       ;; than asking the port where the next read will happen.
       (define row (outline-datum (syntax->datum stx) (syntax-line stx)))
       (loop (if row (cons row rows) rows))])))
