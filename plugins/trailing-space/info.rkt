#lang info
;; A manifest is a literal: the loader reads it as data and never instantiates
;; this file, so this package cannot run code until someone asks for it.
(define burin-plugin
  (hash 'name "trailing-space"
        'version "0.1.0"
        'api 1
        ;; This one writes, so it declares the write permission and nothing else.
        'permissions '(buffer-read buffer-write)
        'extensions (list (cons 'command 'strip-trailing-space))
        'entry "main.rkt"))
