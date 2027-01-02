#lang racket/base
;; A fixture plugin that only registers a hook: it puts "A" in the buffer
;; through the context, so the order the editor runs hooks in is visible.
(provide activate)

(define (activate ctx)
  ((hash-ref ctx 'register) 'hook 'before-save
   (lambda (ed b) ((hash-ref ctx 'insert-text) ed "A")))
  (void))
