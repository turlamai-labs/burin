#lang racket/base
;; Major modes.
;;
;; A major mode names a buffer's language: its keymap, the file extensions it
;; claims, its comment syntax and (later) indentation. Racket files get their
;; colouring suggestions from the `#lang` `get-info` hooks, which is how
;; DrRacket's language integration is reused instead of reimplemented.

(provide (struct-out major-mode)
         register-major-mode!
         find-major-mode
         all-major-modes
         mode-for-path
         fundamental-mode)

(require racket/list
         racket/path
         racket/string)

(struct major-mode (name            ; symbol
                    label           ; string for the mode line
                    keymap          ; keymap or #f
                    extensions      ; (listof string) without the dot
                    comment-prefix) ; string or #f
  #:transparent)

(define modes (make-hash))

(define fundamental-mode
  (major-mode 'fundamental "Fundamental" #f '() #f))

(define (register-major-mode! m)
  (hash-set! modes (major-mode-name m) m)
  (unless (hash-has-key? modes 'fundamental)
    (hash-set! modes 'fundamental fundamental-mode))
  m)

(void (register-major-mode! fundamental-mode))

(define (find-major-mode name) (hash-ref modes name fundamental-mode))
(define (all-major-modes) (sort (hash-values modes) symbol<? #:key major-mode-name))

(define (mode-for-path path)
  ;; path-get-extension returns bytes on current Racket, so normalise first.
  (define ext
    (and path
         (let ([e (path-get-extension (if (path? path) path (string->path path)))])
           (and e (string-trim (cond [(path? e) (path->string e)]
                                     [(bytes? e) (bytes->string/utf-8 e)]
                                     [else e])
                               ".")))))
  (or (for/first ([m (in-list (hash-values modes))]
                  #:when (and ext (member ext (major-mode-extensions m))))
        m)
      fundamental-mode))


