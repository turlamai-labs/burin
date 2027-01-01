#lang racket/base
;; What survives a restart: the files that were open and the ones opened lately.
;;
;; The file is data, not code, so a corrupt or half-written state cannot run
;; anything; anything unexpected is treated as an empty session.

(provide session-dir
         session-file
         session-save!
         session-load
         recent-save!
         recent-load
         recent-add)

(require racket/file
         racket/list
         racket/string)

(define (session-dir)
  ;; BURIN_STATE keeps tests and throwaway profiles out of the real preference
  ;; directory, next to BURIN_INIT and BURIN_PLUGINS.
  (or (getenv "BURIN_STATE")
      (build-path (find-system-path 'pref-dir) "burin")))

(define (session-file) (build-path (session-dir) "session.rktd"))

(define (read-datum)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (and (file-exists? (session-file))
         (with-input-from-file (session-file) read))))

(define (write-datum h)
  (make-directory* (session-dir))
  (with-output-to-file (session-file) (lambda () (write h)) #:exists 'replace))

(define (paths-of v)
  (if (and (list? v) (andmap string? v)) v '()))

(define (session-save! paths)
  (define old (read-datum))
  (write-datum (hash 'session (paths-of paths)
                     'recent (if (hash? old) (hash-ref old 'recent '()) '()))))

(define (session-load)
  (define old (read-datum))
  (if (hash? old) (paths-of (hash-ref old 'session '())) '()))

(define (recent-save! paths) (write-datum (hash 'session (session-load) 'recent (paths-of paths))))

(define (recent-load)
  (define old (read-datum))
  (if (hash? old) (paths-of (hash-ref old 'recent '())) '()))

(define (recent-add paths path [limit 20])
  ;; Most recent first, no duplicates, capped. Paths are compared as text, which
  ;; is what the editor stores anyway.
  (define clean (if (member path paths) paths (cons path paths)))
  (take clean (min limit (length clean))))
