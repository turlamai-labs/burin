#lang racket/base
;; The session file is data: these tests check it round-trips, that a corrupt
;; file is an empty session, and that the recent list behaves like a list.
(require rackunit
         racket/file
         racket/string
         "../../core/session.rkt")

;; One directory per test, pointed at through BURIN_STATE. session-dir reads the
;; variable on every call, so setting it here is enough.
(define (state-dir!)
  (define dir (make-temporary-file "burin-state-~a" 'directory))
  (putenv "BURIN_STATE" (path->string dir))
  dir)

(test-case
 "the session file lives under BURIN_STATE"
 (define dir (state-dir!))
 (check-equal? (session-dir) (path->string dir))
 (check-equal? (session-file) (build-path dir "session.rktd")))

(test-case
 "a saved session comes back"
 (state-dir!)
 (session-save! (list "a.rkt" "b.rkt"))
 (check-equal? (session-load) '("a.rkt" "b.rkt")))

(test-case
 "an empty directory has no session"
 (state-dir!)
 (check-equal? (session-load) '())
 (check-equal? (recent-load) '()))

(test-case
 "saving the session keeps the recent list, and the other way round"
 (state-dir!)
 (recent-save! (list "recent.rkt"))
 (session-save! (list "now.rkt"))
 (check-equal? (recent-load) '("recent.rkt"))
 (recent-save! (list "newer.rkt"))
 (check-equal? (session-load) '("now.rkt")))

(test-case
 "a corrupt session file is an empty session, not a crash"
 (define dir (state-dir!))
 (call-with-output-file (build-path dir "session.rktd") #:exists 'truncate
   (lambda (out) (display "(this is not (a hash" out)))
 (check-equal? (session-load) '())
 (check-equal? (recent-load) '()))

(test-case
 "the recent list puts the newest first, without duplicates, and caps itself"
 (check-equal? (recent-add '() "a") '("a"))
 (check-equal? (recent-add '("a" "b") "c") '("c" "a" "b"))
 (check-equal? (recent-add '("a" "b") "b") '("a" "b"))
 (define many (for/list ([i (in-range 25)]) (format "f~a" i)))
 (check-equal? (length (recent-add many "new" 20)) 20)
 (check-equal? (car (recent-add many "new" 20)) "new"))
