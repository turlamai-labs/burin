#lang racket/base
;; Searching a project: ripgrep finds the matches, this module turns them into
;; the lines the editor shows and the positions it can jump to. Keeping the
;; parsing here means the jump logic is tested without a filesystem or rg.

(provide rg-executable
         rg-command-line
         parse-rg-output
         format-match-line
         match-line-text
         match-position)

(require racket/list
         racket/string
         racket/system)

(define (rg-executable)
  (find-executable-path "rg"))

(define (rg-command-line pattern extra)
  ;; --line-number and --no-heading make one match per line, "path:line:text";
  ;; -e keeps a pattern that starts with "-" a pattern. `extra` carries the
  ;; include glob or the case switch from the caller.
  (append (list "-n" "--no-heading" "--color" "never")
          extra
          (list "-e" pattern ".")))

;; A path may itself contain colons, so the greedy path takes as much as it can
;; and still leave ":<number>:" behind it.
(define result-rx #rx"^(.*):([0-9]+):(.*)$")

(define (parse-rg-output text)
  ;; -> (list (list path line-number line-text) ...)
  (for/list ([line (in-list (string-split text "\n"))]
             #:unless (string=? (string-trim line) ""))
    (define m (regexp-match result-rx (string-trim line #:right? #t)))
    (if m
        (list (cadr m) (string->number (caddr m)) (cadddr m))
        (list (string-trim line) 1 ""))))

(define (format-match-line m)
  (format "~a:~a: ~a" (car m) (cadr m) (caddr m)))

(define (match-line-text m) (caddr m))

(define (match-position m)
  ;; Where to put point: the start of the line the match is on.
  (cons (sub1 (cadr m)) 0))
