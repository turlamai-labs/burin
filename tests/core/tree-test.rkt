#lang racket/base
;; The tree module is pure: a directory in, lines out.
(require rackunit
         racket/file
         racket/list
         racket/path
         racket/string
         "../../core/tree.rkt")

(define (make-project)
  (define dir (make-temporary-file "burin-tree-~a" 'directory))
  (for ([rel (in-list '("main.rkt" "core/editor.rkt" "core/buffer.rkt" "core/deep/leaf.rkt"))])
    (define p (build-path dir rel))
    (make-directory* (path-only p))
    (call-with-output-file p #:exists 'truncate (lambda (out) (display "x" out))))
  ;; Things a tree must not show.
  (make-directory* (build-path dir ".git"))
  (call-with-output-file (build-path dir ".git" "HEAD") #:exists 'truncate
    (lambda (out) (display "ref: refs/heads/main" out)))
  (make-directory* (build-path dir "node_modules" "left-pad"))
  (call-with-output-file (build-path dir "node_modules" "left-pad" "index.js") #:exists 'truncate
    (lambda (out) (display "x" out)))
  dir)

(define (basenames rows) (map (lambda (r) (last (string-split (car r) "/"))) rows))

(test-case
 "project-files lists files with forward slashes and skips the usual noise"
 (define dir (make-project))
 (check-equal? (project-files dir) '("core/buffer.rkt" "core/deep/leaf.rkt" "core/editor.rkt" "main.rkt")))

(test-case
 "tree-rows include directories, before their contents"
 (define dir (make-project))
 (define rows (tree-rows dir))
 (check-equal? (map car rows)
               '("core" "core/buffer.rkt" "core/deep" "core/deep/leaf.rkt" "core/editor.rkt" "main.rkt"))
 (check-equal? (map (lambda (r) (list-ref r 1)) rows) '(0 1 1 2 1 0))
 (check-true (list-ref (car rows) 2))          ; core is a directory
 (check-false (list-ref (cadr rows) 2)))

(test-case
 "tree-text indents by depth and marks directories"
 (define dir (make-project))
 (define lines (string-split (tree-text (tree-rows dir)) "\n"))
 (check-equal? (list-ref lines 0) "core/")
 (check-equal? (list-ref lines 1) "  buffer.rkt")
 (check-equal? (list-ref lines 3) "    leaf.rkt"))

(test-case
 "a cap keeps a huge tree from flooding the buffer"
 (define dir (make-project))
 (check-equal? (length (project-files dir 2)) 2))

(test-case
 "a directory with no files still answers"
 (define dir (make-temporary-file "burin-tree-empty-~a" 'directory))
 (check-equal? (tree-rows dir) '())
 (check-equal? (tree-text '()) ""))
