#lang racket/base
;; An init file is the user's code: it must take effect, and a broken one must
;; not take the editor down with it.

(module+ test
  (require rackunit
           racket/file
           racket/port
           racket/string
           "../../core/buffer.rkt"
           "../../core/editor.rkt"
           "../../core/keymap.rkt"
           "../../core/keys.rkt"
           "../../core/settings.rkt"
           "../../core/state.rkt")

  ;; A fresh file per case: a rewritten init must not be shadowed by the
  ;; compiled form of the one before it.
  (define (init-file! body)
    (define path (make-temporary-file "burin-init-~a.rkt"))
    (call-with-output-file path #:exists 'truncate
      (lambda (out) (display body out)))
    path)

  (define (new-ed)
    (make-burin-editor (make-buffer "one\ntwo" #:name "*test*") #:width 40 #:height 10))

  (test-case
   "an init file sets options and binds keys"
   (define ed (new-ed))
   (define path
     (init-file!
      (string-join
       '("#lang racket/base"
         "(provide init)"
         "(define (init ctx)"
         "  ((hash-ref ctx 'set-option!) 'line-numbers? #t)"
         "  ((hash-ref ctx 'bind-key!) \"C-c t\" \"toggle-line-numbers\"))")
       "\n")))
   (load-init! ed #:path path)
   (check-true (editor-option-ref ed 'line-numbers? #f))
   (check-equal? (keymap-lookup global-keymap '(C-c t)) 'toggle-line-numbers)
   ;; The binding really dispatches: the command flips the option back.
   (editor-key-string! ed "C-c")
   (editor-key-string! ed "t")
   (check-false (editor-option-ref ed 'line-numbers? #t))
   (keymap-unbind! global-keymap '(C-c t))
   (void))

  (test-case
   "a broken init file is reported, and the editor keeps working"
   (define ed (new-ed))
   (define path (init-file! "#lang racket/base\n(provide init)\n(define (init ctx) (car 1))\n"))
   (check-not-exn (lambda () (load-init! ed #:path path)))
   (check-true (string-contains? (editor-last-message ed) "init:")))

  (test-case
   "an init file that will not even compile is reported the same way"
   (define ed (new-ed))
   (define path (init-file! "#lang racket/base\n(define (init ctx) \n"))
   (check-not-exn (lambda () (load-init! ed #:path path)))
   (check-true (string-contains? (editor-last-message ed) "init:")))

  (test-case
   "no init file is not an error"
   (define ed (new-ed))
   (define missing (build-path (find-system-path 'temp-dir)
                               (format "burin-not-here-~a.rkt" (random 1000000))))
   (check-not-exn (lambda () (load-init! ed #:path missing)))
   (check-equal? (editor-last-message ed) "")))

