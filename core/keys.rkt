#lang racket/base
;; Key events.

(require racket/string
         racket/list)
;;
;; The page turns a browser KeyboardEvent into a spec string ("C-x", "M-f",
;; "escape", "中") and the raw text it would insert. The core never sees
;; platform key codes; every keymap is written in specs, so the same binding
;; works on all three platforms.
;;
;; Modifier order is fixed: C- M- S- then the base name. A printable key is
;; its own character; a named key is lowercase.

(provide (struct-out key-event)
         parse-key
         parse-key-sequence
         key->string
         named-keys
         key-printable?
         key-modifiers
         key-base)

(struct key-event (spec text)
  ;; spec: symbol such as 'a 'C-a 'M-x 'escape
  ;; text: the string the key would insert, "" for non-printing keys
  #:transparent)

(define (parse-key-sequence str)
  ;; "C-x C-f" -> '(C-x C-f). Space separates keys; write "space" for a space
  ;; key, so a binding never depends on accidental whitespace.
  (for/list ([piece (in-list (string-split str))])
    (key-event-spec (parse-key piece))))

(define named-keys
  '(escape return tab space backspace delete insert
    up down left right home end pageup pagedown))

(define (key->string spec)
  (define s (symbol->string spec))
  (cond
    [(member spec named-keys) s]
    [else
     (define parts (string-split s "-"))
     (string-join parts "-")]))

(define (key-base spec)
  (define s (symbol->string spec))
  (define parts (string-split s "-"))
  (last parts))

(define (key-modifiers spec)
  (define s (symbol->string spec))
  (define parts (string-split s "-"))
  (filter (lambda (p) (member p '("C" "M" "S"))) (drop-right parts 1)))

;; A key whose text is non-empty and has no control/meta modifier inserts
;; itself.
(define (key-printable? k)
  (and (not (string=? (key-event-text k) ""))
       (let ([spec (key-event-spec k)])
         (and (not (memq spec '(return tab space escape backspace delete)))
              (not (regexp-match? #rx"^(C|M)-" (symbol->string spec)))))))

(define (normalize-modifiers mods)
  (append (if (member "C" mods) '("C") '())
          (if (member "M" mods) '("M") '())
          (if (member "S" mods) '("S") '())))

(define (parse-key str)
  ;; "C-x" -> 'C-x, "M-x" -> 'M-x, "C-S-f" -> 'C-S-f, "中" -> '中 with text.
  ;; A bare space or named key has no text except space itself.
  (define (norm s)
    (cond
      [(string=? s "Esc") "escape"]
      [(string=? s "Enter" ) "return"]
      [(string=? s "Tab") "tab"]
      [(string=? s "Space") "space"]
      [(string=? s "BS") "backspace"]
      [(string=? s "DEL") "delete"]
      [(string=? s "Up") "up"]
      [(string=? s "Down") "down"]
      [(string=? s "Left") "left"]
      [(string=? s "Right") "right"]
      [(string=? s "Home") "home"]
      [(string=? s "End") "end"]
      ;; Symbolic names of punctuation keys still stand for their character.
      [(string=? s "colon") ":"]
      [(string=? s "question") "?"]
      [(string=? s "slash") "/"]
      [(string=? s "doublequote") "\""]
      [(string=? s "singlequote") "'"]
      [(string=? s "backtick") "`"]
      [(string=? s "bar") "|"]
      [(string=? s "langle") "<"]
      [(string=? s "rangle") ">"]
      [(string=? s "lparen") "("]
      [(string=? s "rparen") ")"]
      [(string=? s "lbracket") "["]
      [(string=? s "rbracket") "]"]
      [(string=? s "lbrace") "{"]
      [(string=? s "rbrace") "}"]
      [(string=? s "backslash") "\\"]
      [(string=? s "caret") "^"]
      [(string=? s "dollar") "$"]
      [else s]))
  (define pieces (string-split str "-"))
  ;; "-" is a key, not an empty modifier list with an empty base.
  (define parts (if (null? pieces) (list "-") pieces))
  (define mods (take parts (sub1 (length parts))))
  (define base-raw (last parts))
  (define base (norm base-raw))
  (define aliases
    (hash ":" 'colon "?" 'question "/" 'slash "\"" 'doublequote
          "'" 'singlequote "`" 'backtick "|" 'bar "<" 'langle ">" 'rangle
          "(" 'lparen ")" 'rparen "[" 'lbracket "]" 'rbracket
          "{" 'lbrace "}" 'rbrace "\\" 'backslash
          "^" 'caret "$" 'dollar))
  (define ordered (normalize-modifiers mods))
  (define aliased? (and (null? mods) (hash-has-key? aliases base)))
  (define spec (if aliased?
                   (hash-ref aliases base)
                   (string->symbol (string-join (append ordered (list base)) "-"))))
  (define text
    (cond
      ;; A symbol-named key still stands for its character text.
      [aliased? base]
      [(member (string->symbol base) named-keys)
       (if (string=? base "space") " " "")]
      [(and (null? mods) (not (regexp-match? #rx"^[A-Za-z]$" base)))
       ;; A multi-character base without modifiers is literal text ("中").
       base]
      [(and (null? mods) (= 1 (string-length base))) base]
      [(and (equal? ordered '("S")) (= 1 (string-length base))) (string-upcase base)]
      [else ""]))
  (key-event spec text))
