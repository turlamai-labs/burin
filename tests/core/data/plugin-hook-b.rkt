#lang racket/base
;; A fixture plugin whose hook raises: the editor is supposed to disable this
;; plugin, keep its reason, and keep running the hooks behind it.
(provide activate)

(define (activate ctx)
  ((hash-ref ctx 'register) 'hook 'before-save
   (lambda (ed b) (error 'hook-b "the b hook is broken")))
  (void))
