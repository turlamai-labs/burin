#lang racket/base
;; A fixture plugin that writes: it inserts at point and it replaces the buffer,
;; through the context hash and nothing else. The context's `command` takes a
;; name, a procedure and a documentation string; the owner is the plugin itself,
;; which the editor adds.
(provide activate)

(define (activate ctx)
  (define register (hash-ref ctx 'register))
  (define command (hash-ref ctx 'command))
  (register 'command
            'writer-insert
            (command 'writer-insert
                     (lambda (ed arg) ((hash-ref ctx 'insert-text) ed "!"))
                     "Insert a mark at point."))
  (register 'command
            'writer-replace
            (command 'writer-replace
                     (lambda (ed arg) ((hash-ref ctx 'replace-buffer-text) ed "REPLACED"))
                     "Replace the whole buffer."))
  (void))
