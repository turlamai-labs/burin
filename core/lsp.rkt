#lang racket/base
;; Language servers: a JSON-RPC client over a program's stdin and stdout.
;;
;; The protocol is small enough to be honest about. A message is a
;; `Content-Length` header, a blank line, then that many bytes of JSON; requests
;; carry an id and are answered in order or not at all; notifications carry no id
;; and are collected rather than answered. Nothing here interprets a language:
;; the server does, and the editor only asks where things are and what they mean.

(provide lsp-encode
         lsp-decode
         lsp-start
         lsp-request!
         lsp-notify!
         lsp-send-json!
         lsp-drain!
         lsp-stop!
         lsp-alive?
         uri->path
         path->uri
         location-of
         hover-text
         diagnostics-of
         lsp-take-diagnostics!
         lsp-error-log)

(require json
         racket/list
         racket/match
         racket/path
         racket/port
         racket/string
         racket/system)

;; ---- framing ----

(define (lsp-encode message)
  ;; -> bytes: header, blank line, JSON body.
  (define body (string->bytes/utf-8 (jsexpr->string message)))
  (bytes-append (string->bytes/utf-8 (format "Content-Length: ~a\r\n\r\n" (bytes-length body)))
                body))

(define separator #"\r\n\r\n")

(define (lsp-decode bytes)
  ;; -> (values (list message ...) leftover-bytes). A partial message stays in
  ;; the leftover, so a read that split a frame is not a protocol error.
  (let loop ([acc '()] [b bytes])
    (define sep (regexp-match-positions separator b))
    (cond
      [(not sep) (values (reverse acc) b)]
      [else
       (define header (bytes->string/utf-8 (subbytes b 0 (car (car sep)))))
       (define length-match (regexp-match #rx"Content-Length:[ \t]*([0-9]+)" header))
       (define start (cdr (car sep)))
       (cond
         [(not length-match) (values (reverse acc) b)]   ; unreadable header: keep it
         [else
          (define n (string->number (cadr length-match)))
          (define end (+ start n))
          (cond
            [(> end (bytes-length b)) (values (reverse acc) b)]
            [else
             (define body (bytes->string/utf-8 (subbytes b start end)))
             (define message (with-handlers ([exn:fail? (lambda (e) #f)]) (string->jsexpr body)))
             (loop (if message (cons message acc) acc) (subbytes b end (bytes-length b)))])])])))

;; ---- client ----

(struct lsp (proc stdout stdin pending notifications next-id server stderr errors) #:mutable)

(define (lsp-alive? l) (eq? 'running (subprocess-status (lsp-proc l))))

(define (lsp-error-log l)
  ;; -> string: the last things the server said on its error stream. A server
  ;; that dies without a word is the hardest kind to debug, so its words are kept.
  (lsp-errors l))

(define (lsp-watch-stderr! l)
  ;; Read the error stream to the end in a thread of its own. Nobody else reads
  ;; it, and a full pipe would stop the server, so this is not optional; keeping
  ;; only the tail keeps memory bounded.
  (define (loop)
    (define line (read-line (lsp-stderr l) 'any))
    (cond
      [(eof-object? line) (void)]
      [else
       (define text (string-append (lsp-errors l) line "\n"))
       (set-lsp-errors! l (if (> (string-length text) 4000)
                              (substring text (- (string-length text) 4000) (string-length text))
                              text))
       (loop)]))
  (thread (lambda () (with-handlers ([exn:fail? void]) (loop)))))

(define (lsp-start command [dir (current-directory)])
  ;; command is a list of words, already resolved by the caller.
  (define exe (find-executable-path (car command)))
  (unless exe (error 'lsp-start "no program named ~a" (car command)))
  (define-values (proc stdout stdin stderr)
    (parameterize ([current-directory dir])
      (apply subprocess #f #f #f exe (cdr command))))
  (define l (lsp proc stdout stdin #"" '() 0 (car command) stderr ""))
  (lsp-watch-stderr! l)
  l)

(define (lsp-said l)
  ;; -> string: what the server last said about itself, for an error message.
  (define log (string-trim (lsp-errors l)))
  (if (string=? log "") "nothing" log))

(define (lsp-send-json! l message)
  (with-handlers ([exn:fail?
                   (lambda (e)
                     (error 'lsp-send-json! "the server stopped reading: ~a" (lsp-said l)))])
    (write-bytes (lsp-encode message) (lsp-stdin l))
    (flush-output (lsp-stdin l))
    (void)))

(define (lsp-read-available l)
  ;; -> (list message ...). Reads what is there and keeps a partial frame.
  (define buf (make-bytes 8192))
  (define chunks
    (let loop ([acc '()])
      (define n (read-bytes-avail!* buf (lsp-stdout l)))
      (cond
        [(eof-object? n) acc]
        [(zero? n) acc]
        [else (loop (cons (subbytes buf 0 n) acc))])))
  (define all (bytes-append (lsp-pending l) (apply bytes-append (reverse chunks))))
  (define-values (messages rest) (lsp-decode all))
  (set-lsp-pending! l rest)
  messages)

(define (lsp-drain! l)
  ;; -> (list message ...): everything that arrived, notifications included.
  (define messages (lsp-read-available l))
  (for ([m (in-list messages)])
    (unless (hash-ref m 'id #f)
      (set-lsp-notifications! l (cons m (lsp-notifications l)))))
  messages)

(define (lsp-notify! l method params)
  (lsp-send-json! l (hasheq 'jsonrpc "2.0" 'method method 'params params))
  (void))

(define (lsp-request! l method params [timeout-seconds 10])
  ;; -> the result field of the answer. Raises on a server error or a timeout,
  ;; so the command layer has one failure mode to report.
  (define id (lsp-next-id l))
  (set-lsp-next-id! l (add1 id))
  (lsp-send-json! l (hasheq 'jsonrpc "2.0" 'id id 'method method 'params params))
  (define deadline (+ (current-inexact-milliseconds) (* 1000 timeout-seconds)))
  (let loop ()
    (define answer
      (for/first ([m (in-list (lsp-drain! l))]
                  #:when (and (hash-ref m 'id #f) (equal? (hash-ref m 'id #f) id)))
        m))
    (cond
      [answer
       (define error (hash-ref answer 'error #f))
       (cond
         [error (error 'lsp-request! "~a answered ~a with an error: ~a" (lsp-server l) method (jsexpr->string error))]
         [else (hash-ref answer 'result #f)])]
      [(> (current-inexact-milliseconds) deadline)
       (error 'lsp-request! "~a did not answer ~a in ~a seconds" (lsp-server l) method timeout-seconds)]
      [(not (lsp-alive? l))
       (error 'lsp-request! "~a exited while answering ~a: ~a" (lsp-server l) method (lsp-said l))]
      [else (sleep 0.01) (loop)])))

(define (lsp-stop! l)
  (with-handlers ([exn:fail? void])
    (lsp-notify! l "exit" (hash)))
  (with-handlers ([exn:fail? void]) (close-output-port (lsp-stdin l)))
  (let loop ([i 0])
    (when (and (lsp-alive? l) (< i 50)) (sleep 0.01) (loop (add1 i))))
  (with-handlers ([exn:fail? void])
    (when (lsp-alive? l) (subprocess-kill (lsp-proc l) #f)))
  (void))

;; ---- URIs and answers ----

(define (percent-encode s)
  ;; Percent-encoding works on bytes, so a Chinese file name survives the trip.
  (apply string-append
         (for/list ([b (in-bytes (string->bytes/utf-8 s))])
           (define c (integer->char b))
           (if (and (< b 128)
                    (or (char-alphabetic? c)
                        (char-numeric? c)
                        (memv c '(#\/ #\. #\_ #\~ #\- #\:))))
               (string c)
               (format "%~a" (string-upcase (if (< b 16) (format "0~x" b) (format "~x" b))))))))

(define (percent-decode s)
  ;; -> bytes, with %XX sequences undone.
  (define out (make-bytes (string-length s)))
  (let loop ([i 0] [n 0])
    (cond
      [(>= i (string-length s)) (subbytes out 0 n)]
      [(and (char=? (string-ref s i) #\%) (< (+ i 2) (string-length s)))
       (define hex (substring s (add1 i) (+ i 3)))
       (define value (with-handlers ([exn:fail? (lambda (e) #f)]) (string->number hex 16)))
       (if value
           (begin (bytes-set! out n value) (loop (+ i 3) (add1 n)))
           (begin (bytes-set! out n (char->integer #\%)) (loop (add1 i) (add1 n))))]
      [else
       (define b (bytes-ref (string->bytes/utf-8 (string (string-ref s i))) 0))
       (bytes-set! out n b)
       (loop (add1 i) (add1 n))])))

(define (path->uri path)
  ;; file:///C:/x/a.rkt on Windows, file:///x/a.rkt elsewhere. The server talks
  ;; in these, so the conversion is done once, here.
  (define full (path->complete-path path))
  (define s (string-replace (path->string full) "\\" "/"))
  (string-append "file:///" (percent-encode s)))

(define (uri->path uri)
  ;; -> path, or #f when it is not a file URI. URIs use forward slashes; a path
  ;; here uses the platform's, so callers can compare and open it directly.
  (define m (regexp-match #rx"^file:///(.*)$" uri))
  (and m
       (let ([s (path->string (bytes->path (percent-decode (cadr m))))])
         (string->path (if (eq? 'windows (system-type 'os))
                           (string-replace s "/" "\\")
                           s)))))

(define (location-of result)
  ;; -> (list path line column) or #f. Accepts a Location, a list of them, or a
  ;; LocationLink (which uses targetUri).
  (define one
    (cond
      [(list? result) (and (pair? result) (car result))]
      [(hash? result) result]
      [else #f]))
  (and one
       (hash? one)
       (let* ([uri (or (hash-ref one 'uri #f) (hash-ref one 'targetUri #f))]
              [range (or (hash-ref one 'range #f) (hash-ref one 'targetSelectionRange #f))])
         (and uri range
              (let ([start (hash-ref range 'start #f)])
                (and start
                     (let ([path (uri->path uri)])
                       (and path
                            (list path
                                  (hash-ref start 'line 0)
                                  (hash-ref start 'character 0))))))))))

(define (hover-text result)
  ;; -> string, the hover contents flattened. Markup is left as it came: the
  ;; editor shows text, and the server decided the text.
  (define contents (and (hash? result) (hash-ref result 'contents #f)))
  (define (piece c)
    (cond
      [(string? c) c]
      [(hash? c) (or (hash-ref c 'value #f) "")]
      [else ""]))
  (cond
    [(not contents) ""]
    [(string? contents) contents]
    [(list? contents) (string-join (map piece contents) "\n")]
    [else (piece contents)]))

(define (diagnostics-of notification)
  ;; -> (list (list path line column message) ...) from a publishDiagnostics
  ;; notification, flattened to the same shape the build parser produces.
  (define params (and (hash? notification) (hash-ref notification 'params #f)))
  (define uri (and params (hash-ref params 'uri #f)))
  (define path (and uri (uri->path uri)))
  (define items (and params (hash-ref params 'diagnostics '())))
  (if (and path (list? items))
      (for/list ([d (in-list items)])
        (define start (hash-ref (hash-ref d 'range (hash)) 'start (hash)))
        (list path
              (hash-ref start 'line 0)
              (hash-ref start 'character 0)
              (hash-ref d 'message "")))
      '()))

(define (lsp-take-diagnostics! l)
  ;; -> (list diagnostic ...). Whatever the server published since the last call,
  ;; in the order it arrived, and forgotten so the list does not grow forever.
  (define all (reverse (lsp-notifications l)))
  (define published
    (for/list ([n (in-list all)]
               #:when (equal? (hash-ref n 'method #f) "textDocument/publishDiagnostics"))
      n))
  (when (pair? published)
    (set-lsp-notifications! l (for/list ([n (in-list all)] #:unless (memq n published)) n)))
  (append* (map diagnostics-of published)))



