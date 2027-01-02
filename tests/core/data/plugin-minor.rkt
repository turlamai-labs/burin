#lang racket/base
;; A fixture plugin that offers a switch: a minor mode with its own keymap, so
;; the editor tests can see a minor mode arrive through the context alone.
(provide activate)

(define (activate ctx)
  (define register (hash-ref ctx 'register))
  (register 'command 'fixture-beep
            ((hash-ref ctx 'command) 'fixture-beep (lambda (ed arg) (void)) "Unused."))
  (register 'minor-mode 'fixture-mode
            ((hash-ref ctx 'minor-mode)
             'fixture-mode
             "Fixture"
             ((hash-ref ctx 'keymap) "fixture-mode" (list (cons "C-c f" 'fixture-beep)))))
  (void))
