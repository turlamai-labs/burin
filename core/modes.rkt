#lang racket/base
;; Major modes.
;;
;; A major mode names a buffer's language: its keymap, the file extensions it
;; claims, its comment syntax and (later) indentation. Racket files get their
;; colouring suggestions from the `#lang` `get-info` hooks, which is how
;; DrRacket's language integration is reused instead of reimplemented.

(provide (struct-out major-mode)
         register-major-mode!
         unregister-major-mode!
         find-major-mode
         all-major-modes
         mode-for-path
         fundamental-mode
         (struct-out minor-mode)
         register-minor-mode!
         unregister-minor-mode!
         find-minor-mode
         all-minor-modes)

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

(define (unregister-major-mode! name)
  ;; Fundamental is the mode a buffer falls back to, so it never goes.
  (unless (eq? name 'fundamental) (hash-remove! modes name))
  (void))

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

;; ---- minor modes ----
;;
;; A minor mode is a switch, not a language: it is off until someone turns it
;; on, it can be on beside any major mode, and each on one costs its keymap and
;; its lighter. That is the shape a plugin needs — `word-count-mode` is on in a
;; Racket file and in a Markdown file, without either mode knowing about it.

(struct minor-mode (name            ; symbol
                    label           ; string, what the mode line and M-x show
                    keymap          ; keymap or #f, consulted before the major mode's
                    lighter)        ; string or #f, what the mode line adds when on
  #:transparent)

(define minor-modes (make-hash))

(define (register-minor-mode! m)
  (hash-set! minor-modes (minor-mode-name m) m)
  m)

(define (unregister-minor-mode! name)
  (hash-remove! minor-modes name)
  (void))

(define (find-minor-mode name) (hash-ref minor-modes name #f))
(define (all-minor-modes) (sort (hash-values minor-modes) symbol<? #:key minor-mode-name))


