#lang racket/base
;; A language server small enough to read: it answers initialize, definition and
;; hover, and nothing else. Its purpose is to test the client against a real
;; program on real pipes, not to be useful.

(require json
         racket/port
         racket/string
         racket/system
         "../../../core/lsp.rkt")

;; `raco test tests` runs every file here, this one included, without arguments.
;; With no directory to answer for, there is nothing to fake: leave quietly.
(define args (current-command-line-arguments))
(unless (> (vector-length args) 0) (exit 0))

(define root (path->complete-path (vector-ref args 0)))
(define in (current-input-port))

(define (answer id result)
  (write-bytes (lsp-encode (hasheq 'jsonrpc "2.0" 'id id 'result result)) (current-output-port))
  (flush-output))

(define (publish params)
  ;; A server says what is wrong without being asked, so this one does too.
  (define uri (hash-ref (hash-ref params 'textDocument) 'uri))
  (write-bytes (lsp-encode (hasheq 'jsonrpc "2.0"
                                   'method "textDocument/publishDiagnostics"
                                   'params (hasheq 'uri uri
                                                   'diagnostics
                                                   (list (hasheq 'range (hasheq 'start (hasheq 'line 1 'character 0)
                                                                                'end (hasheq 'line 1 'character 5))
                                                                 'severity 1
                                                                 'message "this name means nothing")))))
              (current-output-port))
  (flush-output))

(define (target-uri)
  (path->uri (build-path root "target.rkt")))

(define (handle m)
  (define id (hash-ref m 'id #f))
  (define method (hash-ref m 'method #f))
  (case (and method (string->symbol method))
    [(initialize) (answer id (hasheq 'capabilities (hasheq)))]
    [(textDocument/definition)
     (answer id (list (hasheq 'uri (target-uri)
                              'range (hasheq 'start (hasheq 'line 2 'character 0)
                                             'end (hasheq 'line 2 'character 5)))))]
    [(textDocument/hover)
     (answer id (hasheq 'contents (hasheq 'kind "markdown" 'value "a value")))]
    [(textDocument/didOpen) (publish (hash-ref m 'params (hash)))]
    [(exit) (exit 0)]
    [else (when (and id (not method)) (void))]))

(let loop ()
  (define header (read-bytes-line in 'any))
  (cond
    [(eof-object? header) (exit 0)]
    [else
     (define text (bytes->string/utf-8 header))
     (define m (regexp-match #rx"Content-Length:[ \t]*([0-9]+)" text))
     (unless m (exit 1))
     (read-bytes-line in 'any)          ; the blank line
     (define body (read-bytes (string->number (cadr m)) in))
     (handle (string->jsexpr (bytes->string/utf-8 body)))
     (loop)]))
