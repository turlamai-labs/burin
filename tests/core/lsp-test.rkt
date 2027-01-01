#lang racket/base
;; The language-server client: framing as a pure function, then a real exchange
;; with a real program over pipes (tests/core/data/fake-lsp.rkt).

(require rackunit
         json
         racket/file
         racket/path
         racket/runtime-path
         racket/string
         "../../core/lsp.rkt")

(define-runtime-path here "data")

(test-case
 "a message is a length header, a blank line, and that many bytes"
 (define encoded (lsp-encode (hasheq 'jsonrpc "2.0" 'id 7 'method "m")))
 (define text (bytes->string/utf-8 encoded))
 (check-true (regexp-match? #rx"^Content-Length: [0-9]+\r\n\r\n\\{" text))
 (define body (cadr (regexp-match #rx"\r\n\r\n(.*)$" text)))
 (check-equal? (string->number (cadr (regexp-match #rx"Content-Length: ([0-9]+)" text)))
               (bytes-length (string->bytes/utf-8 body))))

(test-case
 "decoding keeps a partial frame for the next read"
 (define one (lsp-encode (hasheq 'id 1 'result "a")))
 (define two (lsp-encode (hasheq 'id 2 'result "b")))
 (define-values (both rest) (lsp-decode (bytes-append one two)))
 (check-equal? (map (lambda (m) (hash-ref m 'id)) both) '(1 2))
 (check-equal? (bytes-length rest) 0)
   ;; Cut the second frame in the middle of its body.
 (define cut (+ (bytes-length one) 20))
 (define-values (first-only leftover) (lsp-decode (subbytes (bytes-append one two) 0 cut)))
 (check-equal? (map (lambda (m) (hash-ref m 'id)) first-only) '(1))
 (check-true (> (bytes-length leftover) 0)))

(test-case
 "a file URI survives a round trip, spaces and all"
 (define dir (make-temporary-file "burin-lsp-uri-~a" 'directory))
 (define path (build-path dir "a file.rkt"))
 (check-equal? (uri->path (path->uri path)) (path->complete-path path))
 (check-false (uri->path "https://example.com/x")))

(test-case
 "location and hover answers are read, not guessed"
 (define where (location-of (hasheq 'uri "file:///tmp/x/a.rkt"
                                    'range (hasheq 'start (hasheq 'line 3 'character 1)))))
 ;; The exact path spelling is the platform's business (see the round-trip test);
 ;; what matters here is that a path and a position came out of the answer.
 (check-true (path? (car where)))
 (check-equal? (path->string (file-name-from-path (car where))) "a.rkt")
 (check-equal? (cdr where) '(3 1))
 (check-false (location-of (hasheq 'unexpected #t)))
 (check-equal? (hover-text (hasheq 'contents (hasheq 'kind "markdown" 'value "int"))) "int")
 (check-equal? (hover-text (hasheq 'contents (list "a" (hasheq 'value "b")))) "a\nb")
 (check-equal? (hover-text #f) ""))

(test-case
 "what the server publishes becomes diagnostics, once"
 (define dir (make-temporary-file "burin-lsp-diag-~a" 'directory))
 (define l (lsp-start (list "racket" (path->string (build-path here "fake-lsp.rkt")) (path->string dir)) dir))
 (lsp-request! l "initialize" (hasheq 'capabilities (hasheq)))
 (define uri (path->uri (build-path dir "a.rkt")))
 (lsp-notify! l "textDocument/didOpen"
              (hasheq 'textDocument (hasheq 'uri uri 'languageId "racket" 'version 1 'text "")))
 (define ds
   (let loop ([i 0])
     (define found (lsp-take-diagnostics! l))
     (cond [(pair? found) found]
           [(>= i 200) '()]
           [else (sleep 0.01) (lsp-drain! l) (loop (add1 i))])))
 (check-equal? (length ds) 1)
 (check-equal? (car ds) (list (build-path dir "a.rkt") 1 0 "this name means nothing"))
 ;; Taken means taken: asking again does not repeat them.
 (check-equal? (lsp-take-diagnostics! l) '())
 (lsp-stop! l))

(test-case
 "a real server answers a request, and stops when told to"
 (define dir (make-temporary-file "burin-lsp-~a" 'directory))
 (define l (lsp-start (list "racket" (path->string (build-path here "fake-lsp.rkt")) (path->string dir)) dir))
 (check-true (lsp-alive? l))
 (define init (lsp-request! l "initialize" (hasheq 'processId #f 'capabilities (hasheq))))
 (check-true (hash? init))
 (lsp-notify! l "initialized" (hasheq))
 (define where (location-of (lsp-request! l "textDocument/definition"
                                          (hasheq 'textDocument (hasheq 'uri (path->uri (build-path dir "a.rkt")))
                                                  'position (hasheq 'line 0 'character 0)))))
 (check-equal? (car where) (build-path dir "target.rkt"))
 (check-equal? (cadr where) 2)
 (define hover (hover-text (lsp-request! l "textDocument/hover"
                                         (hasheq 'textDocument (hasheq 'uri (path->uri (build-path dir "a.rkt")))
                                                 'position (hasheq 'line 0 'character 0)))))
 (check-equal? hover "a value")
 (lsp-stop! l)
 (let loop ([i 0]) (when (and (lsp-alive? l) (< i 100)) (sleep 0.02) (loop (add1 i))))
 (check-false (lsp-alive? l)))


