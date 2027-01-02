#lang info
;; A plugin that is a switch: a minor mode the user turns on, which brings its
;; own key with it.

(define burin-plugin
  (hasheq 'name "word-count"
          'version "0.1"
          'api 1
          'permissions '(buffer-read)
          'extensions '((command . word-count) (minor-mode . word-count-mode))
          'entry "main.rkt"))
