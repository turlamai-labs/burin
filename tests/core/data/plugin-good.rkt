#lang racket/base
;; A fixture plugin: registers the things the manifest advertises.
(provide activate)

(require "../../../core/commands.rkt")

(define (activate ctx)
  (define register (hash-ref ctx 'register))
  (define who (hash-ref ctx 'name))
  ((hash-ref ctx 'require-permission!) 'buffer-write)
  (register 'command
            'plugin-greet
            (command 'plugin-greet (lambda (ed arg) (void)) "Greet from a plugin." who))
  (register 'hook 'plugin-greet-hook (cons 'after-init void))
  (void))
