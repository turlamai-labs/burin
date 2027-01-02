#lang info
;; A manifest is a literal: the loader reads it as data and never instantiates
;; this file, so this package cannot run code until someone asks for it.
(define burin-plugin
  (hash 'name "task-list"
        'version "0.1.0"
        'api 1
        'permissions '(buffer-read)
        'extensions (list (cons 'ui-slot 'tasks) (cons 'command 'tasks))
        'entry "main.rkt"))
