#lang racket/base
;; Latency spike for the Burin architecture. The editing core lives in
;; Racket and the page only renders what Racket returns, so every keystroke
;; travels WebView -> Racket -> WebView. Nothing else is built until that
;; round trip is measured on each platform.
;;
;;   racket main.rkt                        open the window, type manually
;;   BURIN_TRANSPORT=http racket main.rkt   same page over the HTTP adapter
;;   BURIN_BENCH_AUTO=1 racket main.rkt     run the scripted benchmark and exit
;;   BURIN_BENCH_OUT=<file>                 also write the summary there as JSON

(require racket/file
         racket/format
         json
         racket/runtime-path
         glaze)

(define-runtime-path public "public")

(define (env= name value) (equal? (getenv name) value))

;; The bridge under test: native GLZ1 by default, the HTTP adapter when
;; BURIN_TRANSPORT=http, so the two can be compared with one page.
(define transport (if (env= "BURIN_TRANSPORT" "http") 'http 'native))

;; ---- spike editing core: buffer state belongs to Racket ----

(define buf (box ""))

(define (edit-result)
  (hasheq 'text (unbox buf) 'length (string-length (unbox buf))))

(define (insert! s)
  (set-box! buf (string-append (unbox buf) s)))

(define (backspace!)
  (define s (unbox buf))
  (unless (zero? (string-length s))
    (set-box! buf (substring s 0 (sub1 (string-length s))))))

(define (clear!) (set-box! buf ""))

;; ---- statistics ----

(define (numbers v) (filter real? v))

(define (percentile sorted q)
  (if (null? sorted)
      #f
      (list-ref sorted (min (sub1 (length sorted)) (inexact->exact (floor (* q (length sorted))))))))

(define (summarize samples)
  ;; JSON decimals arrive as exact rationals (16.3 is 163/10); a mean over
  ;; them is a fraction, which the JSON writer rejects. Everything here is
  ;; a duration, so floats are the right representation.
  (define s (sort (map exact->inexact (numbers samples)) <))
  (define n (length s))
  (if (zero? n)
      (hasheq 'count 0)
      (hasheq 'count n
              'min (car s)
              'p50 (percentile s 0.50)
              'p95 (percentile s 0.95)
              'p99 (percentile s 0.99)
              'max (list-ref s (sub1 n))
              'mean (/ (apply + s) n))))

(define (summary-of report)
  (hasheq 'kind (hash-ref report 'kind "?")
          'transport (hash-ref report 'transport "?")
          'platform (hash-ref report 'platform "?")
          'ping (summarize (hash-ref report 'ping '()))
          'key (summarize (hash-ref report 'key '()))
          'keyToPaint (summarize (hash-ref report 'keyToPaint '()))
          'localKey (summarize (hash-ref report 'localKey '()))
          'localKeyToPaint (summarize (hash-ref report 'localKeyToPaint '()))
          'ime (hash-ref report 'ime '())
          ;; #f when the window was not visible and no frame arrived: the
          ;; paint numbers are then absent by design, not by failure.
          'frames (hash-ref report 'frames #t)))

(define (print-summary! summary)
  (unless (hash-ref summary 'frames #t)
    (printf "[bench] window not visible: no frames arrived, paint numbers left out\n"))
  (define (row label key)
    (define s (hash-ref summary key))
    (when (> (hash-ref s 'count 0) 0)
      (printf "[bench] ~a ~a ms: p50=~a p95=~a p99=~a max=~a (n=~a)\n"
              (hash-ref summary 'transport)
              label
              (~r (hash-ref s 'p50) #:precision 2)
              (~r (hash-ref s 'p95) #:precision 2)
              (~r (hash-ref s 'p99) #:precision 2)
              (~r (hash-ref s 'max) #:precision 2)
              (hash-ref s 'count))))
  (row "ping" 'ping)
  (row "key" 'key)
  (row "key-to-paint" 'keyToPaint)
  (row "local-key" 'localKey)
  (row "local-key-to-paint" 'localKeyToPaint))

;; ---- routes ----

(define-api-routes api
  [(GET "api/config")
   (config)
   (hasheq 'auto (env= "BURIN_BENCH_AUTO" "1"))]
  [(GET "api/ping")
   (ping)
   (hasheq 'n (current-inexact-milliseconds))]
  [(POST "api/edit/insert")
   (insert [ch GString ""])
   (begin (insert! ch) (edit-result))]
  [(POST "api/edit/backspace")
   (backspace)
   (begin (backspace!) (edit-result))]
  [(POST "api/edit/clear")
   (clear)
   (begin (clear!) (edit-result))]
  [(POST "api/bench/report")
   (benchReport [report GValue])
   (let ([summary (summary-of (if (hash? report) report (hasheq)))])
     (print-summary! summary)
     (define out (getenv "BURIN_BENCH_OUT"))
     (when out
       (make-parent-directory* out)
       (with-output-to-file out
         (lambda ()
           (write-json (hasheq 'summary summary 'report (if (hash? report) report (hasheq)))))
         #:exists 'truncate))
     ;; Route handlers do not run inside the app's parameterization, so the
     ;; quit request is handed to a thread that was started in on-ready.
     (when (env= "BURIN_BENCH_AUTO" "1")
       (semaphore-post quit-sema))
     summary)])

(define quit-sema (make-semaphore 0))

(module+ main
  (run-app #:public-dir public
           #:api api
           #:transport transport
           #:width 900
           #:height 640
           #:title "Burin"
           #:on-ready
           (lambda (_wv _url)
             (thread
              (lambda ()
                (define app (current-app))
                (semaphore-wait quit-sema)
                ;; Let the page finish rendering the summary before the window goes away.
                (sleep 1)
                (app-quit! app))))))

(provide api
         buf
         insert!
         backspace!
         clear!
         summarize)
