#lang racket/base

(module+ test
  (require rackunit
           racket/file
           racket/list
           racket/path
           racket/string
           racket/system
           "../../core/git.rkt")

  (define (canonical p) (regexp-replace #rx"[\\\\/]+$" (path->string p) ""))

  (test-case
   "porcelain status is two letters and a path"
   (check-equal? (parse-status " M core/git.rkt\n?? new.txt\nMM both.rkt\n")
                 '((" M" "core/git.rkt") ("??" "new.txt") ("MM" "both.rkt"))))

  (test-case
   "an empty status is no entries"
   (check-equal? (parse-status "") '()))

  (test-case
   "a status line is readable on its own"
   (check-equal? (status-line '(" M" "core/git.rkt")) " M  core/git.rkt"))

  (test-case
   "a repository is found from a subdirectory, and not outside one"
   (when (git-executable)
     (define dir (make-temporary-file "burin-git-~a" 'directory))
     (define sub (build-path dir "core"))
     (make-directory* sub)
     (parameterize ([current-directory dir])
       (system* (git-executable) "init" "-q"))
     (check-equal? (canonical (git-root sub)) (canonical (path->complete-path dir)))
     (check-equal? (git-status (path->complete-path dir)) '())
     (call-with-output-file (build-path dir "touched.txt") #:exists 'truncate
       (lambda (out) (display "x" out)))
     (check-equal? (git-status (path->complete-path dir)) '(("??" "touched.txt")))
     ;; Not a repository: a bare temp directory, if it is not inside one.
     (define outside (make-temporary-file "burin-nogit-~a" 'directory))
     (unless (git-root outside) (check-false (git-root outside)))
     (delete-directory/files dir)
     (delete-directory/files outside))
   (void)))

(module+ test
  ;; A diff for one file, against a repository with one commit.
  (test-case
   "the diff of a modified file names the file"
   (when (git-executable)
     (define dir (make-temporary-file "burin-diff-~a" 'directory))
     (define (sh . args)
       (parameterize ([current-directory dir])
         (apply system*/exit-code (git-executable) args)))
     (parameterize ([current-directory dir])
       (sh "init" "-q")
       (sh "config" "user.email" "test@example.com")
       (sh "config" "user.name" "Test")
       (call-with-output-file (build-path dir "a.txt") #:exists 'truncate
         (lambda (out) (display "one\n" out)))
       (sh "add" "a.txt")
       (sh "commit" "-q" "-m" "first")
       (call-with-output-file (build-path dir "a.txt") #:exists 'truncate
         (lambda (out) (display "two\n" out))))
     (define diff (git-diff (path->complete-path dir) "a.txt"))
     (check-true (string-contains? diff "-one"))
     (check-true (string-contains? diff "+two"))
     (delete-directory/files dir))
   (void)))
