#lang info
;; A plugin that runs on a hook rather than a command: it registers for
;; `before-save` and cleans the text up on the way to disk.

(define burin-plugin
  (hasheq 'name "save-cleanup"
          'version "0.1"
          'api 1
          'permissions '(buffer-read buffer-write)
          'extensions '((hook . before-save))
          'entry "main.rkt"))
