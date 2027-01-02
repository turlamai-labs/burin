#lang racket/base
;; word-count: a plugin that is a switch.
;;
;; The command answers a question; the minor mode is what makes the question one
;; keypress away. Turning the mode on brings its keymap, turning it off takes the
;; key away again, and the mode line says when it is on — that is the whole
;; contract between a minor mode and the editor.
;;
;; Nothing here requires a core module: the context hash is the API.

(provide activate)

(require racket/list
         racket/string)

(define (count-text text)
  (define lines (string-split text "\n" #:trim? #f))
  (define words (filter (lambda (w) (not (string=? w "")))
                        (string-split text)))
  (values (length words) (length lines)))

(define (activate ctx)
  (define register (hash-ref ctx 'register))
  (define echo (hash-ref ctx 'echo))
  (define read-buffer (hash-ref ctx 'read-buffer))
  (register 'command
            'word-count
            ((hash-ref ctx 'command)
             'word-count
             (lambda (ed arg)
               (define-values (words lines) (count-text (read-buffer ed)))
               (echo ed (format "~a word~a, ~a line~a"
                                words (if (= words 1) "" "s")
                                lines (if (= lines 1) "" "s"))))
             "Count the words and lines in this buffer."))
  (register 'minor-mode
            'word-count-mode
            ((hash-ref ctx 'minor-mode)
             'word-count-mode
             "Word count"
             ((hash-ref ctx 'keymap)
              "word-count-mode"
              (list (cons "C-c w" 'word-count)))))
  (void))
