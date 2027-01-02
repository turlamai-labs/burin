#lang racket/base
;; save-cleanup: a plugin whose only work is a hook.
;;
;; It registers for `before-save` and tidies the text on the way to disk, which
;; is the reason the editor fires that hook before it writes: what a hook leaves
;; in the buffer is what lands in the file.
;;
;; Nothing here requires a core module. The whole API is the context hash.

(provide activate)

(require racket/list
         racket/string)

(define (strip-line line)
  ;; Trailing spaces and tabs only: indentation is the author's business.
  (string-trim line #:left? #f))

(define (tidy text)
  ;; Returns the tidied text and how many lines it changed. A file ends in
  ;; exactly one newline, which is what every tool downstream assumes and what a
  ;; hand-typed save gets wrong.
  (define lines (string-split text "\n" #:trim? #f))
  (define stripped (map strip-line lines))
  ;; A trailing newline shows up as a last empty element: keep it, do not count
  ;; it as a line that lost its blank.
  (define body (if (and (pair? stripped) (string=? (last stripped) ""))
                   (drop-right stripped 1)
                   stripped))
  (define cleaned (string-join body "\n"))
  (define changed (for/sum ([a (in-list lines)] [b (in-list stripped)])
                    (if (string=? a b) 0 1)))
  (values (if (string=? cleaned "") cleaned (string-append cleaned "\n"))
          changed))

(define (activate ctx)
  (define echo (hash-ref ctx 'echo))
  (define read-buffer (hash-ref ctx 'read-buffer))
  (define replace-buffer-text (hash-ref ctx 'replace-buffer-text))
  ((hash-ref ctx 'hook)
   'before-save
   (lambda (ed b)
     (define-values (tidied changed) (tidy (read-buffer ed)))
     (when (> changed 0)
       (replace-buffer-text ed tidied)
       (echo ed (format "save-cleanup: cleaned ~a line~a"
                        changed (if (= changed 1) "" "s"))))))
  (void))
