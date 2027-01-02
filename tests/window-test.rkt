#lang racket/base
;; What the page actually receives: the frame protocol, tested without a
;; window. The window adds nothing of its own — these calls are the bridge —
;; so this is where the JSON contract is pinned.

(module+ test
  (require rackunit
           json
           "../main.rkt"
           "../core/buffer.rkt"
           "../core/editor.rkt"
           "../core/state.rkt")

  (define (ed) (the-editor))
  (define (runs f) (hash-ref f 'runs))

  (test-case
   "the first frame is complete and carries the whole screen"
   (define f (frame-payload #:full? #t))
   (check-true (hash-ref f 'full))
   (check-equal? (hash-ref f 'width) (editor-width (ed)))
   (check-equal? (hash-ref f 'height) (editor-height (ed)))
   (check-true (> (length (runs f)) 0))
   ;; The frame has to survive the trip as JSON; the page parses exactly this.
   (define back (string->jsexpr (jsexpr->string f)))
   (check-true (list? (hash-ref back 'runs)))
   (check-true (hash? (hash-ref back 'cursor))))

  (test-case
   "every frame names a cursor and a mode"
   (define c (hash-ref (frame-payload #:full? #t) 'cursor))
   (check-true (exact-nonnegative-integer? (hash-ref c 'line)))
   (check-true (exact-nonnegative-integer? (hash-ref c 'col)))
   (check-equal? (hash-ref c 'mode) (symbol->string (vim-state-mode (editor-vim (ed))))))

  (test-case
   "a key comes back as a diff, not as the whole screen"
   (define full (length (runs (frame-payload #:full? #t))))
   (editor-key-string! (ed) "i")
   (define f (frame-payload))
   (check-false (hash-ref f 'full))
   (check-true (< (length (runs f)) full)))

  (test-case
   "typed text reaches the buffer and the cursor follows it"
   ;; Independent of whatever the earlier cases left behind: go to the last
   ;; line, open a new one, and type there.
   (define e (ed))
   (editor-key-string! e "escape")
   (editor-key-string! e "G")
   (editor-key-string! e "o")
   (check-equal? (vim-state-mode (editor-vim e)) 'insert)
   (editor-key-string! e "hello")
   (define b (editor-current-buffer e))
   (check-equal? (buffer-line b (sub1 (buffer-line-count b))) "hello")
   (check-equal? (cdr (buffer-point b)) 5)
   (editor-key-string! e "escape")
   (check-equal? (vim-state-mode (editor-vim e)) 'normal))

  (test-case
   "a resize re-sends everything, because every old run is the wrong shape"
   (define e (ed))
   (set-editor-width! e 40)
   (set-editor-height! e 12)
   (define f (frame-payload #:full? #t))
   (check-true (hash-ref f 'full))
   (check-equal? (hash-ref f 'width) 40)
   (check-equal? (hash-ref f 'height) 12)
   (check-true (for/and ([r (in-list (runs f))])
                  (and (< (hash-ref r 'y) 12) (< (hash-ref r 'x) 40))))
   ;; Put the window back the way the other cases expect it.
   (set-editor-width! e 100)
   (set-editor-height! e 30)))
