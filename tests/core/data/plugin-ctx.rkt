#lang racket/base
;; A fixture plugin that asks the editor questions rather than drawing: where the
;; buffer came from, where the project starts, and where a panel goes.
(provide activate)

(require "../../../core/commands.rkt")

(define (activate ctx)
  (define register (hash-ref ctx 'register))
  (define who (hash-ref ctx 'name))
  ((hash-ref ctx 'register) 'command 'ctx-ask
   (command 'ctx-ask
            (lambda (ed arg)
              (hasheq 'path ((hash-ref ctx 'buffer-path) ed)
                      'root ((hash-ref ctx 'project-root) ed)
                      'panel ((hash-ref ctx 'show-panel) ed 'demo)))
            "Ask the editor where things are."
            who))
  ;; The slot exists so the panel service has something to paint.
  ((hash-ref ctx 'slot) 'demo (lambda (ed) "demo panel"))
  (void))
