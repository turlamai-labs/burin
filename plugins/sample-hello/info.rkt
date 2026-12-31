#lang info
;; A manifest is a literal: the loader reads it as data and never instantiates
;; this file, so this package cannot run code until someone asks for it.
(define burin-plugin
  (hash 'name "sample-hello"
        'version "0.1.0"
        'api 1
        'permissions '(editor-state)
        'extensions (list (cons 'command 'hello))
        'entry "main.rkt"))
