#lang racket/base
;; The smallest plugin that does something visible: one command, registered
;; through the same registry the core uses, built only from the context hash.
;;
;; Run the editor with BURIN_PLUGINS=<checkout>/plugins and type M-x hello.

(provide activate)

(define (activate ctx)
  (define name (hash-ref ctx 'name))
  ;; A plugin declares what it needs, then asks before it uses it.
  ((hash-ref ctx 'require-permission!) 'editor-state)
  ((hash-ref ctx 'register)
   'command 'hello
   ((hash-ref ctx 'command)
    'hello
    (lambda (ed arg)
      ((hash-ref ctx 'echo) ed (format "Hello from ~a." name)))
    "Say hello, from a plugin.")))
