#lang racket/base
;; Git, as much as an editor needs: where the repository is, what is modified,
;; and what changed in one file. Everything runs through the `git` executable,
;; which is honest — the editor is not a git implementation and should not try
;; to be one.

(provide git-executable
         git-root
         git-status
         git-diff
         parse-status
         status-line)

(require racket/list
         racket/path
         racket/port
         racket/string
         racket/system)

(define (git-executable)
  (find-executable-path "git"))

(define (git-root [dir (current-directory)])
  ;; The nearest directory that has a .git entry, then up to the filesystem
  ;; root. #f when this is not a repository at all.
  (let loop ([d (path->complete-path dir)])
    (cond
      [(file-exists? (build-path d ".git")) d]
      [(directory-exists? (build-path d ".git")) d]
      [(equal? d (path-only d)) #f]
      [else (loop (path-only d))])))

(define (git-status root)
  ;; porcelain keeps the format stable for scripts: two status letters, then
  ;; the path, one entry per line.
  (define text
    (parameterize ([current-directory root])
      (with-output-to-string
        (lambda () (apply system*/exit-code (git-executable) '("status" "--porcelain" "--untracked-files=all"))))))
  (parse-status text))

(define (parse-status text)
  ;; -> (list (list code path) ...) with code as a two-letter string
  (for/list ([line (in-list (string-split text "\n"))]
             #:unless (string=? (string-trim line) ""))
    (define code (substring line 0 2))
    (define path (string-trim (substring line 2 (string-length line))))
    (list code path)))

(define (status-line entry)
  (format "~a  ~a" (car entry) (cadr entry)))

(define (git-diff root path)
  ;; The working-tree diff for one file against HEAD; an untracked file has no
  ;; diff, so the caller shows nothing rather than an error.
  (parameterize ([current-directory root])
    (with-output-to-string
      (lambda ()
        (apply system*/exit-code (git-executable)
               (list "diff" "--no-color" "--" path))))))
