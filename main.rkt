#lang racket/base
;; Burin's window entry.
;;
;; The core owns the screen: this module only turns bridge calls into core
;; calls and hands back the frame the core rendered. There is no editing logic
;; here, and the page has none either: it paints runs and forwards keys.
;;
;;   racket main.rkt                        open the window and type
;;   BURIN_TRANSPORT=http racket main.rkt   same page over the HTTP adapter
;;   BURIN_FILE=<path> racket main.rkt      open a file instead of *scratch*
;;
;; Routes:
;;   GET  api/config   size, mode and transport, so the page can size its grid
;;   GET  api/frame    the whole frame, for the first paint or a forced repaint
;;   POST api/key      { spec } one key event, returns the frame diff
;;   POST api/text     { s }    committed IME text, returns the frame diff
;;   POST api/resize   { width height } in cells, returns the whole frame
;;   POST api/open     { path } opens a file, returns the whole frame
;;   GET  api/ping     latency probe

(require json
         racket/format
         racket/string
         racket/runtime-path
         glaze
         "core/buffer.rkt"
         "core/editor.rkt"
         "core/frame.rkt"
         "core/plugin.rkt"
         "core/plugin-loader.rkt"
         "core/session.rkt"
         "core/settings.rkt"
         "core/state.rkt")

(define-runtime-path public "public")

(define (env= name value) (equal? (getenv name) value))

(define transport (if (env= "BURIN_TRANSPORT" "http") 'http 'native))

(define welcome
  (string-join
   '(";; Burin"
     ";;"
     ";; The editing core is Racket; this window only paints what it returns."
     ";; Vim grammar is the default language. C-x C-s saves, C-x C-c quits,"
     ";; M-x runs a command by name. Press i, type, then Escape.")
   "\n"))

;; ---- state ----
;;
;; One editor for the window's lifetime. Bridge calls can arrive on different
;; threads, so every mutation goes through a lock; the frame cache lives here
;; too, because only this module knows which cells the page already has.

(define lock (make-semaphore 1))
(define editor-box (box #f))
(define prev-screen (box #f))

(define (the-editor)
  (unless (unbox editor-box)
    (define ed (make-burin-editor (make-buffer welcome #:name "*scratch*")
                                  #:width 100 #:height 30))
    ;; Settings first, so an init file can add plugin directories; discovery
    ;; after, since it only reads manifests; then the lazy-command hook, so a
    ;; plugin command works the first time someone asks for it.
    (load-init! ed)
    (discover-plugins! (plugin-dirs))
    (plugin-install-hooks!)
    (define file (getenv "BURIN_FILE"))
    (cond
      [(and file (not (string=? file "")))
       (with-handlers ([exn:fail? (lambda (e) (editor-echo ed (exn-message e)))])
         (editor-open-file! ed (path->complete-path file)))]
      ;; No file asked for: come back to what was open last time, if the user
      ;; has not turned that off in their init file.
      [(editor-option-ref ed 'restore-session? #t)
       (for ([p (in-list (session-load))])
         (when (file-exists? p)
           (with-handlers ([exn:fail? (lambda (e) (void))])
             (editor-open-file! ed p))))]
      [else (void)])
    ;; A plugin that failed to arrive is worth one line in the echo area, not a
    ;; dialog: the editor works either way.
    (define errors (plugin-load-errors))
    (unless (null? errors)
      (editor-echo ed (format "~a plugin error~a: ~a"
                              (length errors) (if (= 1 (length errors)) "" "s")
                              (string-join (map cdr errors) "; "))))
    (set-box! editor-box ed))
  (unbox editor-box))

(define (with-editor thunk)
  (call-with-semaphore lock thunk))

(define (frame-payload #:full? [full? #f])
  ;; full? re-sends every run, which is what a first paint or a resize needs.
  (define ed (the-editor))
  ;; A terminal prints while nobody types, so its output is collected here: the
  ;; frame is the one moment the editor is looking anyway.
  (editor-poll-terminal! ed)
  (editor-ensure-visible! ed)
  (define prev (if full? #f (unbox prev-screen)))
  (define frame (render-frame ed prev))
  (define screen (render-screen ed))
  (set-box! prev-screen screen)
  (define stale? (or full?
                     (not prev)
                     (not (= (editor-width ed) (screen-width prev)))
                     (not (= (editor-height ed) (screen-height prev)))))
  (hash-set (hash-set frame 'full stale?) 'live (editor-terminal-live? ed)))

;; ---- routes ----

(define-api-routes api
  [(GET "api/config")
   (config)
   (with-editor
    (lambda ()
      (define ed (the-editor))
      (hasheq 'width (editor-width ed)
              'height (editor-height ed)
              'mode (symbol->string (vim-state-mode (editor-vim ed)))
              'transport (symbol->string transport))))]

  [(GET "api/frame")
   (frame)
   (with-editor (lambda () (frame-payload #:full? #t)))]

  [(POST "api/key")
   (key [spec GString ""])
   (with-editor
    (lambda ()
      (define ed (the-editor))
      (editor-key-string! ed spec)
      (frame-payload)))]

  [(POST "api/text")
   (text [s GString ""])
   (with-editor
    (lambda ()
      (define ed (the-editor))
      (when (and (not (string=? s ""))
                 (eq? (vim-state-mode (editor-vim ed)) 'insert))
        (editor-key-string! ed s))
      (frame-payload)))]

  [(POST "api/resize")
   (resize [width GInt64 0] [height GInt64 0])
   (with-editor
    (lambda ()
      (define ed (the-editor))
      (when (> width 0) (set-editor-width! ed width))
      (when (> height 0) (set-editor-height! ed height))
      ;; Every previously sent run is suspect at a new size.
      (set-box! prev-screen #f)
      (frame-payload #:full? #t)))]

  [(POST "api/open")
   (open [path GString ""])
   (with-editor
    (lambda ()
      (define ed (the-editor))
      (cond
        [(string=? path "") (editor-echo ed "No file name")]
        [else
         (with-handlers ([exn:fail? (lambda (e) (editor-echo ed (exn-message e)))])
           (editor-open-file! ed (path->complete-path path)))])
      (set-box! prev-screen #f)
      (frame-payload #:full? #t)))]

  [(GET "api/ping")
   (ping)
   (hasheq 'n (current-inexact-milliseconds))])

(module+ main
  (run-app #:public-dir public
           #:api api
           #:transport transport
           #:width 1000
           #:height 680
           #:title "Burin"
           #:on-ready void))

(provide api
         frame-payload
         the-editor
         welcome)

