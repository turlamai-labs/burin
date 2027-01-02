#lang racket/base
;; A worked plugin that writes: strip the trailing spaces of every line.
;;
;; Where task-list only reads, this one changes the buffer, and the difference is
;; visible in the manifest (buffer-write) and in the context it uses
;; (`replace-buffer-text`). The plugin still requires no `core/` module and never
;; touches a buffer: it asks the editor for the text, decides what the new text
;; is, and hands it back. One undo step, because the editor's own write path is
;; the only one there is.
;;
;;   BURIN_PLUGINS=<checkout>/plugins raco run main.rkt
;;   M-x strip-trailing-space
;;
;; The command says how many lines it changed, and says so through the editor, so
;; a run on a clean file is not a silent one.

(provide activate)

(require racket/list
         racket/string)

(define (strip-line line)
  ;; A line without its trailing spaces and tabs.
  (let loop ([i (string-length line)])
    (cond
      [(zero? i) ""]
      [(let ([c (string-ref line (sub1 i))]) (or (char=? c #\space) (char=? c #\tab)))
       (loop (sub1 i))]
      [else (substring line 0 i)])))

(define (strip-text text)
  ;; -> (values new-text changed-lines)
  (define lines (string-split text "\n" #:trim? #f))
  (define new (map strip-line lines))
  (define changed (for/sum ([old (in-list lines)] [now (in-list new)])
                    (if (string=? old now) 0 1)))
  (values (string-join new "\n") changed))

(define (activate ctx)
  (define require-permission! (hash-ref ctx 'require-permission!))
  (define register (hash-ref ctx 'register))
  (define command (hash-ref ctx 'command))
  (require-permission! 'buffer-read)
  (require-permission! 'buffer-write)
  (register 'command 'strip-trailing-space
            (command 'strip-trailing-space
                     (lambda (ed arg)
                       (define-values (new changed) (strip-text ((hash-ref ctx 'read-buffer) ed)))
                       (cond
                         [(zero? changed)
                          ((hash-ref ctx 'echo) ed "No trailing space to strip")]
                         [else
                          ((hash-ref ctx 'replace-buffer-text) ed new)
                          ((hash-ref ctx 'echo) ed
                           (format "Stripped trailing space from ~a line~a"
                                   changed (if (= changed 1) "" "s")))]))
                     "Remove trailing spaces and tabs from every line."))
  (void))
