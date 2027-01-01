#lang racket/base
;; Keymaps.
;;
;; A keymap maps a key spec to either a command name or another keymap, so a
;; prefix such as `g` is a keymap of its own. Major and minor modes contribute
;; their own keymaps; the editor consults them in order and the first one that
;; has something to say wins.

(provide (struct-out keymap)
         make-keymap
         keymap-bind!
         keymap-unbind!
         keymap-lookup
         keymaps-lookup
         keymap-bindings
         empty-keymap?)

(require racket/list)

(struct keymap (name table) #:mutable #:transparent)

(define (make-keymap name [bindings '()])
  (define km (keymap name (make-hasheq)))
  (for ([b (in-list bindings)])
    (keymap-bind! km (car b) (cdr b)))
  km)

;; A key spec has to be a symbol, but `'2` in source reads as the number 2, so
;; bindings written by hand end up keyed by a number while the page reports the
;; symbol |2|. Normalizing here means both spellings work.
(define (spec->key s) (if (number? s) (string->symbol (number->string s)) s))

(define (keymap-bind! km seq target)
  ;; seq is a list of key specs, or a single spec.
  (define specs (map spec->key (if (list? seq) seq (list seq))))
  (define (walk km specs)
    (cond
      [(null? (cdr specs))
       (hash-set! (keymap-table km) (car specs) target)]
      [else
       (define next (hash-ref (keymap-table km) (car specs) #f))
       (define sub (if (keymap? next) next (keymap (car specs) (make-hasheq))))
       (hash-set! (keymap-table km) (car specs) sub)
       (walk sub (cdr specs))]))
  (walk km specs)
  km)

(define (keymap-unbind! km seq)
  (define specs (map spec->key (if (list? seq) seq (list seq))))
  (define (walk km specs)
    (cond
      [(null? (cdr specs)) (hash-remove! (keymap-table km) (car specs))]
      [else
       (define next (hash-ref (keymap-table km) (car specs) #f))
       (when (keymap? next) (walk next (cdr specs)))]))
  (walk km specs)
  km)

(define (keymap-lookup km seq)
  ;; #f (no binding), 'prefix, or a command name.
  (cond
    [(null? seq) 'prefix]
    [else
     (define v (hash-ref (keymap-table km) (spec->key (car seq)) #f))
     (cond
       [(keymap? v) (if (null? (cdr seq)) 'prefix (keymap-lookup v (cdr seq)))]
       [(symbol? v) (if (null? (cdr seq)) v #f)]
       [else #f])]))

(define (keymaps-lookup keymaps seq)
  ;; First keymap in order decides; a prefix anywhere keeps the sequence open.
  (define results (for/list ([km (in-list keymaps)]) (keymap-lookup km seq)))
  (cond
    [(member 'prefix results) 'prefix]
    [(findf symbol? results) => values]
    [else #f]))

(define (keymap-bindings km)
  (for/list ([spec (in-hash-keys (keymap-table km))])
    (define v (hash-ref (keymap-table km) spec))
    (cons spec (if (keymap? v) (keymap-bindings v) v))))

(define (empty-keymap? km) (zero? (hash-count (keymap-table km))))

