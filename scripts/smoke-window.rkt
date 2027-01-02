#lang racket/base
;; Hand-run smoke test for the window: boot the real app, photograph the grid,
;; type into it through the OS keyboard path, photograph again. It needs a
;; Windows desktop session that owns the keyboard, so it never runs in CI.
;;
;;   racket scripts/smoke-window.rkt
;;
;; The keystroke half can only work when the app window is on the desktop this
;; process can type into; otherwise the report says the keystrokes did not
;; arrive, which is about the session, not about the editor.

(require racket/file
         racket/system
         "../main.rkt"
         "../core/buffer.rkt"
         "../core/editor.rkt"
         (only-in glaze run-app webview-title webview-capture! webview-close webview-url))

(define public (build-path (current-directory) "public"))
(define shots '())
(define verdicts '())

(define (wait-for-title wv)
  (define deadline (+ (current-inexact-milliseconds) 15000))
  (let loop ()
    (cond
      [(equal? (webview-title wv) "Burin") #t]
      [(>= (current-inexact-milliseconds) deadline) #f]
      [else (sleep 0.1) (loop)])))

(define (type-into-window text)
  ;; The window is brought forward and the characters are typed through the
  ;; real keyboard path, the way a user would.
  (system* "powershell" "-NoProfile" "-Command"
           (format "Add-Type -AssemblyName System.Windows.Forms; $w = New-Object -ComObject wscript.shell; $null = $w.AppActivate('Burin'); Start-Sleep -Milliseconds 400; [System.Windows.Forms.SendKeys]::SendWait('~a')"
                   text)))

(define-values (_kind stop)
  (run-app
   #:public-dir public
   #:api api
   #:title "Burin"
   #:width 1000
   #:height 680
   #:on-ready
   (lambda (wv url)
     (define loaded? (wait-for-title wv))
     (sleep 0.6)
     (when loaded?
       (set! shots (cons (cons 'boot (webview-capture! wv)) shots))
       (type-into-window "ihello")
       (sleep 0.8)
       (set! shots (cons (cons 'typed (webview-capture! wv)) shots))
       ;; Whether the keystrokes reached the buffer depends on this session
       ;; owning the desktop, so it is reported, not asserted.
       (set! verdicts (list (cons 'typed-arrived
                                  (not (equal? (buffer-line (editor-current-buffer (the-editor)) 0)
                                               ";; Burin"))))))
     (set! verdicts (cons (cons 'loaded loaded?)
                          (cons (cons 'url (equal? (webview-url wv) url)) verdicts)))
     (webview-close wv))))

(stop)
(for ([p (in-list (reverse shots))])
  (printf "[smoke] ~a = ~a\n" (car p) (cdr p)))
(for ([p (in-list (reverse verdicts))])
  (printf "[smoke] ~a = ~a\n" (car p) (cdr p)))
(unless (and (= (length shots) 2)
             (assq 'loaded verdicts)
             (cdr (assq 'loaded verdicts))
             (cdr (assq 'url verdicts)))
  (eprintf "[smoke] the window did not load\n")
  (exit 1))
(displayln "[smoke] screenshots ready")
