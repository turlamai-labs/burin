#lang racket/base
;; The wire, as a client sees it: the same routes the window's page calls,
;; over plain HTTP with JSON bodies. It pins the two things that are easy to
;; break without noticing — parameter binding and full-versus-diff — and it
;; runs headless, so CI can hold it.
;;
;; The page has already proven the browser half (a real WebView calls
;; api/config and api/resize on load); this covers the Racket half.

(module+ test
  (require rackunit
           json
           racket/port
           net/url
           "../main.rkt"
           (only-in glaze start-server))

  (define requested-port (+ 8400 (random 400)))
  (define-values (listen-port shutdown)
    (start-server #:port requested-port
                  #:public-dir (build-path (current-directory) "public")
                  #:api api))

  (define (url path) (string->url (format "http://127.0.0.1:~a/~a" listen-port path)))
  (define (post path body)
    (string->jsexpr
     (port->string
      (post-pure-port (url path)
                      (string->bytes/utf-8 (jsexpr->string body))
                      (list "Content-Type: application/json")))))
  (define (get path)
    (string->jsexpr (port->string (get-pure-port (url path)))))

  (dynamic-wind
   void
   (lambda ()
     (test-case
      "the page's bootstrap calls answer with the grid it must ask for"
      (define config (get "api/config"))
      (check-true (exact-positive-integer? (hash-ref config 'width)))
      (check-true (exact-positive-integer? (hash-ref config 'height)))
      (check-equal? (hash-ref config 'mode) "normal")
      (check-true (and (member (format "~a" (hash-ref config 'transport)) '("http" "native")) #t)))

     (test-case
      "a resize sets the grid size and answers with a full frame"
      (define f (post "api/resize" (hasheq 'width 40 'height 12)))
      (check-true (hash-ref f 'full))
      (check-equal? (hash-ref f 'width) 40)
      (check-equal? (hash-ref f 'height) 12)
      (check-true (list? (hash-ref f 'runs)))
      ;; Every run has to land inside the grid it just asked for.
      (check-true (for/and ([r (in-list (hash-ref f 'runs))])
                     (and (< (hash-ref r 'y) 12) (< (hash-ref r 'x) 40)))))

     (test-case
      "a key is bound from the JSON body and answers with a diff"
      (post "api/resize" (hasheq 'width 60 'height 16))
      (define f (post "api/key" (hasheq 'spec "i")))
      (check-false (hash-ref f 'full))
      (check-true (list? (hash-ref f 'runs)))
      (check-true (< (length (hash-ref f 'runs)) 60))
      (check-equal? (hash-ref (hash-ref f 'cursor) 'mode) "insert"))

     (test-case
      "committed IME text lands in the buffer"
      (define f (post "api/text" (hasheq 's "中a")))
      (check-equal? (hash-ref (hash-ref f 'cursor) 'mode) "insert")
      (check-true (for/or ([r (in-list (hash-ref f 'runs))])
                    (equal? (hash-ref r 'text) "中a"))))

     (test-case
      "a whole frame can be asked for again"
      (define f (get "api/frame"))
      (check-true (hash-ref f 'full))
      (check-equal? (hash-ref f 'width) 60)
      (check-true (> (length (hash-ref f 'runs)) 0)))

     (test-case
      "opening a path that does not exist is a new buffer, not an error"
      (define f (post "api/open" (hasheq 'path "no-such-file.txt")))
      (check-true (hash-ref f 'full))
      (check-equal? (hash-ref f 'width) 60)))
   (lambda () (shutdown))))
