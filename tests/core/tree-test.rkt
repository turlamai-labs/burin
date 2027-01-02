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

;; ---- editing the tree ----

(test-case
 "a new file appears in the tree, and making it twice is refused"
 (define dir (make-project))
 (define made (tree-new-file! dir "core/notes.txt"))
 (check-true (path? made))
 (check-true (file-exists? made))
 (check-not-false (member "core/notes.txt" (project-files dir)))
 (define again (tree-new-file! dir "core/notes.txt"))
 (check-true (error-result? again))
 (check-equal? (cdr again) "core/notes.txt is already there"))

(test-case
 "a new file makes its parent directory"
 (define dir (make-project))
 (define made (tree-new-file! dir "docs/design/one.md"))
 (check-true (file-exists? made))
 (check-true (directory-exists? (build-path dir "docs" "design"))))

(test-case
 "a new file cannot take a directory's name"
 (define dir (make-project))
 (define result (tree-new-file! dir "core"))
 (check-true (error-result? result))
 (check-equal? (cdr result) "core is a directory")
 (check-true (error-result? (tree-new-file! dir "   "))))

(test-case
 "a new directory appears as a row"
 (define dir (make-project))
 (check-not-false (path? (tree-new-directory! dir "core/sub")))
 (check-not-false (member "core/sub" (map car (tree-rows dir))))
 (define clash (tree-new-directory! dir "main.rkt"))
 (check-true (error-result? clash))
 (check-equal? (cdr clash) "main.rkt is a file"))

(test-case
 "renaming moves the contents and refuses to overwrite"
 (define dir (make-project))
 (define new (tree-rename! dir "core/deep" "core/shallow"))
 (check-true (path? new))
 (check-true (file-exists? (build-path dir "core" "shallow" "leaf.rkt")))
 (check-false (directory-exists? (build-path dir "core" "deep")))
 (define clash (tree-rename! dir "main.rkt" "core/buffer.rkt"))
 (check-true (error-result? clash))
 (check-equal? (cdr clash) "core/buffer.rkt is already there")
 (check-true (error-result? (tree-rename! dir "nope.rkt" "other.rkt")))
 (check-equal? (cdr (tree-rename! dir "main.rkt" "main.rkt")) "The name is unchanged"))

(test-case
 "deleting a file removes it, deleting a directory removes what is in it"
 (define dir (make-project))
 (check-true (path? (tree-delete! dir "main.rkt")))
 (check-false (file-exists? (build-path dir "main.rkt")))
 (check-true (path? (tree-delete! dir "core/deep")))
 (check-false (directory-exists? (build-path dir "core" "deep")))
 (define gone (tree-delete! dir "nope.rkt"))
 (check-true (error-result? gone))
 (check-equal? (cdr gone) "nope.rkt is not there"))

(test-case
 "deleting the project root is refused, however it is spelled"
 (define dir (make-project))
 (check-true (error-result? (tree-delete! dir "")))
 (check-equal? (cdr (tree-delete! dir ".")) "That is the project root")
 (check-true (directory-exists? dir)))

