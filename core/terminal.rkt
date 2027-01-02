#lang racket/base
;; A terminal: one program on the other end of two pipes, read without blocking.
;;
;; The editor is not an event loop ; ?it renders when a request arrives ; ?so a
;; terminal must never wait for output. Reading is a poll: `terminal-poll!` takes
;; whatever is ready and returns it, and an empty string means "nothing yet".
;; A slow program therefore cannot freeze the editor, and rendering stays a
;; function of state.

(provide terminal?
         terminal-spawn
         terminal-poll!
         terminal-send!
         terminal-alive?
         terminal-close!
         terminal-exit
         terminal-default-shell)

(require racket/list
         racket/port
         racket/string
         racket/system)

;; proc    the subprocess
;; stdout  input port, what the program wrote
;; stdin   output port, what the program reads
;; stderr  input port, its complaints
;; pending bytes that arrived but are not a whole line yet (one list each)
(struct terminal (proc stdout stdin stderr pending-out pending-err code) #:mutable)

(define (terminal-exit t)
  ;; -> the exit code once the program is done, #f while it runs.
  (cond
    [(terminal-code t) => values]
    [(eq? 'running (subprocess-status (terminal-proc t))) #f]
    [else
     (define status (subprocess-status (terminal-proc t)))
     (set-terminal-code! t status)
     status]))

(define (terminal-alive? t) (not (terminal-exit t)))

(define (terminal-default-shell)
  ;; What a terminal means here: the user's shell if the environment names one,
  ;; otherwise the platform's usual interactive shell.
  (define (exists? p) (and p (file-exists? p)))
  (define from-env (or (getenv "BURIN_SHELL") (getenv "SHELL")))
  (cond
    [(exists? from-env) (list from-env)]
    [(eq? 'windows (system-type 'os))
     (define pwsh (find-executable-path "pwsh"))
     (cond
       [(exists? pwsh) (list pwsh "-NoLogo")]
       [(exists? (getenv "COMSPEC")) (list (getenv "COMSPEC"))]
       [else (list "cmd.exe")])]
    [else (list "/bin/sh" "-i")]))

(define (terminal-spawn command [dir (current-directory)])
  ;; -> terminal. Raises when the program cannot be started, so the caller can
  ;; say so in the echo area instead of hanging.
  (define words (if (string? command) (list command) command))
  (define exe (find-executable-path (car words)))
  (unless exe (raise-arguments-error 'terminal-spawn "command not found" 'command (car words)))
  ;; `#f` for the three streams asks for pipes: the program's input and output
  ;; are ours, and nothing it prints can reach the editor's own console.
  (define-values (proc stdout stdin stderr)
    (parameterize ([current-directory dir])
      (apply subprocess #f #f #f exe (cdr words))))
  (terminal proc stdout stdin stderr '() '() #f))

(define (find-last-newline b)
  (for/fold ([pos #f]) ([i (in-range (bytes-length b))])
    (if (= (bytes-ref b i) 10) i pos)))

(define (drain-port! port pending)
  ;; -> (values text rest). Only whole lines are decoded, so a multi-byte
  ;; character split across two reads is never mangled.
  (define buf (make-bytes 4096))
  (define chunks
    (let loop ([acc '()])
      (define n (read-bytes-avail!* buf port))
      (cond
        [(eof-object? n) acc]
        [(zero? n) acc]
        [else (loop (cons (subbytes buf 0 n) acc))])))
  (define all (apply bytes-append (append (list (apply bytes-append pending)) (reverse chunks))))
  (define cut (find-last-newline all))
  (cond
    [(not cut) (values "" (list all))]
    [else (values (bytes->string/utf-8 (subbytes all 0 (add1 cut)) #\?)
                  (list (subbytes all (add1 cut))))]))

(define (terminal-poll! t)
  ;; -> string, whatever the program wrote since the last poll. Output and error
  ;; are one stream: a terminal shows one thing, not two.
  (define-values (out-text out-rest) (drain-port! (terminal-stdout t) (terminal-pending-out t)))
  (define-values (err-text err-rest) (drain-port! (terminal-stderr t) (terminal-pending-err t)))
  (set-terminal-pending-out! t out-rest)
  (set-terminal-pending-err! t err-rest)
  (string-append out-text err-text))

(define (terminal-send! t text)
  ;; Enter ends a line for the program, the way a terminal would.
  (define line (if (regexp-match? #rx"\n$" text) text (string-append text "\n")))
  (write-bytes (string->bytes/utf-8 line) (terminal-stdin t))
  (flush-output (terminal-stdin t))
  (void))

(define (terminal-close! t)
  ;; End of input first: a program that reads its input exits on its own, which
  ;; is what a shell does when you close a terminal. Only a program that ignores
  ;; the end of input is killed, and only after a moment.
  (with-handlers ([exn:fail? void]) (close-output-port (terminal-stdin t)))
  (let loop ([i 0])
    (when (and (eq? 'running (subprocess-status (terminal-proc t))) (< i 50))
      (sleep 0.01)
      (loop (add1 i))))
  (with-handlers ([exn:fail? void])
    (when (eq? 'running (subprocess-status (terminal-proc t)))
      (subprocess-kill (terminal-proc t) #f)))
  (void))

