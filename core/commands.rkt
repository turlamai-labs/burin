#lang racket/base
;; Commands: the unit everything in Burin is expressed in.
;;
;; A command has a name, a procedure (editor arg -> any), a doc string for
;; the command palette and `C-h`, and an owner (core, a major mode, or a
;; plugin). Keymaps bind key sequences to command names, never to closures,
;; so a rebinding survives a plugin reload and `where-is` can answer.

(provide (struct-out command)
         define-command
         register-command!
         unregister-command!
         find-command
         all-commands
         command-exists?
         command-activate-hook
         run-command
         command-doc
         commands-by-owner
         command-table)

(require racket/list)

(struct command (name proc documentation owner) #:transparent)

(define command-table (make-hasheq))

;; A command may belong to a plugin that has not run yet: the registry asks the
;; loader to make its owner live before the call. Core commands have no owner
;; to wake, so the hook stays quiet unless a plugin claims the name.
(define command-activate-hook (make-parameter #f))

(define (register-command! c)
  (hash-set! command-table (command-name c) c)
  c)

(define (unregister-command! name)
  ;; Forgetting is what a plugin reload needs: the name goes, and a keymap that
  ;; still binds it finds nothing rather than a stale closure.
  (hash-remove! command-table name)
  (void))

(define-syntax-rule (define-command name (ed arg) doc body ...)
  (define name
    (begin
      (register-command! (command 'name (lambda (ed arg) body ...) doc 'core))
      (void))))

(define (find-command name) (hash-ref command-table name #f))
(define (command-exists? name) (and (find-command name) #t))

(define (command-doc name)
  (define c (find-command name))
  (and c (command-documentation c)))

(define (all-commands)
  (sort (hash-values command-table) symbol<? #:key command-name))

(define (commands-by-owner owner)
  (filter (lambda (c) (eq? (command-owner c) owner)) (all-commands)))

(define (run-command ed name [arg #f])
  (define hook (command-activate-hook))
  (when (and hook (not (find-command name))) (hook name))
  (define c (find-command name))
  (cond
    [c ((command-proc c) ed arg)]
    [else (raise-arguments-error 'run-command "no such command" "name" name)]))

