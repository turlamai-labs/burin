#lang racket/base
;; A terminal is a program on the other end of pipes. The tests run a real one —
;; a Racket script that greets and then echoes — so the polling, the input and
;; the end of the program are all exercised, not simulated.

(require rackunit
         racket/file
         racket/path
         racket/string
         "../../core/terminal.rkt")

(define (write-echo! dir)
  ;; Flushes after every line, the way an interactive program does.
  (define prog (build-path dir "echo.rkt"))
  (call-with-output-file prog #:exists 'truncate
    (lambda (out)
      (display (string-join
                (list "#lang racket/base"
                      "(define (say t) (displayln t) (flush-output))"
                      "(say \"ready\")"
                      "(let loop ()"
                      "  (define l (read-line))"
                      "  (unless (eof-object? l)"
                      "    (say (string-append \"got \" l))"
                      "    (loop)))")
                "\n")
               out)))
  prog)

(define (wait-for t needle [tries 100])
  ;; Poll like the frame path does: never block on the program.
  (let loop ([i 0] [acc ""])
    (define all (string-append acc (terminal-poll! t)))
    (cond
      [(string-contains? all needle) all]
      [(>= i tries) (error 'wait-for "no ~a after ~a polls, saw ~s" needle tries all)]
      [else (sleep 0.03) (loop (add1 i) all)])))

(test-case
 "the default shell is something you can start"
 (define shell (terminal-default-shell))
 (check-not-false (pair? shell))
 (check-not-false (find-executable-path (car shell))))

(test-case
 "a program that cannot be started is an error, not a hang"
 (check-exn exn:fail? (lambda () (terminal-spawn (list "burin-no-such-shell-anywhere")))))

(test-case
 "output arrives through polls, and input comes back"
 (define dir (make-temporary-file "burin-term-~a" 'directory))
 (define prog (write-echo! dir))
 (define t (terminal-spawn (list "racket" (path->string prog)) dir))
 (check-equal? (wait-for t "ready") "ready\n")
 ;; Nothing new yet: an empty string, not a wait.
 (check-equal? (terminal-poll! t) "")
 (terminal-send! t "ping")
 (check-equal? (wait-for t "got ping") "got ping\n")
 (check-true (terminal-alive? t))
 (check-equal? (terminal-exit t) #f)
 (terminal-close! t)
 ;; After the program is gone its status is kept, and polling stops being useful.
 (let loop ([i 0])
   (when (and (terminal-alive? t) (< i 100)) (sleep 0.03) (loop (add1 i))))
 (check-false (terminal-alive? t))
 (check-equal? (terminal-exit t) 0))

(test-case
 "closing twice is harmless"
 (define dir (make-temporary-file "burin-term-close-~a" 'directory))
 (define prog (write-echo! dir))
 (define t (terminal-spawn (list "racket" (path->string prog)) dir))
 (terminal-close! t)
 (terminal-close! t)
 (check-not-false #t))
