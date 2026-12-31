#lang racket/base

(module+ test
  (require rackunit
           racket/file
           racket/path
           racket/string
           "../../core/completion.rkt")

  (test-case
   "matching is case-insensitive and keeps the candidate's own spelling"
   (check-equal? (matching-candidates "SAV" '("save-buffer" "search" "SAVe-as"))
                 '("save-buffer" "SAVe-as"))
   (check-equal? (matching-candidates "zzz" '("a" "b")) '()))

  (test-case
   "the common prefix of one candidate is the candidate"
   (check-equal? (common-prefix '("save-buffer")) "save-buffer")
   (check-equal? (common-prefix '("save-buffer" "save-as")) "save-")
   (check-equal? (common-prefix '("save" "search")) "s")
   (check-equal? (common-prefix '("ab" "abc")) "ab")
   (check-equal? (common-prefix '()) ""))

  (test-case
   "one candidate completes the whole word"
   (define-values (text done n) (complete-text "sav" '("save-buffer" "search")))
   (check-equal? text "save-buffer")
   (check-true done)
   (check-equal? n 1))

  (test-case
   "several candidates complete only the shared part and report the count"
   (define-values (text done n) (complete-text "s" '("save-buffer" "save-as" "search")))
   (check-equal? text "s")
   (check-false done)
   (check-equal? n 3)
   ;; Two candidates that share more of the word do move the caret.
   (define-values (t2 d2 n2) (complete-text "s" '("save-buffer" "save-as")))
   (check-equal? t2 "save-")
   (check-false d2)
   (check-equal? n2 2))

  (test-case
   "no candidate leaves the text alone"
   (define-values (text done n) (complete-text "qq" '("a" "b")))
   (check-equal? text "qq")
   (check-false done)
   (check-equal? n 0))

  (test-case
   "an already complete word is still a single match, and stays put"
   (define-values (text done n) (complete-text "search" '("search")))
   (check-equal? text "search")
   (check-true done)
   (check-equal? n 1))

  (test-case
   "path candidates list the directory the user typed"
   (define dir (make-temporary-file "burin-complete-~a" 'directory))
   (for ([n (in-list '("alpha.rkt" "beta.rkt" "sub"))])
     (if (string=? n "sub")
         (make-directory* (build-path dir n))
         (close-output-port (open-output-file (build-path dir n) #:exists 'truncate))))
   (define typed (string-append (path->string dir) "/al"))
   (check-equal? (path-candidates typed) (list (string-append (path->string dir) "/alpha.rkt")))
   ;; A directory gets a trailing separator, so the next TAB descends.
   (define typed-dir (string-append (path->string dir) "/su"))
   (check-equal? (path-candidates typed-dir) (list (string-append (path->string dir) "/sub/")))
   ;; Nothing in the directory, nothing offered.
   (check-equal? (path-candidates (string-append (path->string dir) "/zz")) '())
   (delete-directory/files dir)

   (void))

  (test-case
   "the directory part is what precedes the last separator"
   (check-equal? (path-directory-part "/tmp/a.rkt") "/tmp/")
   (check-equal? (path-directory-part "a.rkt") #f)
   (check-equal? (path-directory-part "") #f)))
