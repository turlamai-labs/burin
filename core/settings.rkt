#lang racket/base
;; User settings: one init file, run once when the editor starts.
;;
;; Same idea as an init file in Emacs: Racket code, not a configuration
;; language, because every choice the editor offers is already a command, an
;; option or a key binding, and code can express all three without a schema.
;;
;;   ~/.config/burin/init.rkt    ; (find-system-path 'pref-dir)/burin/init.rkt
;;   BURIN_INIT=/path/to/init.rkt
;;
;;   #lang racket/base
;;   (provide init)
;;   (define (init ctx)
;;     ((hash-ref ctx 'set-option!) 'line-numbers? #t)
;;     ((hash-ref ctx 'bind-key!) "C-x C-t" "toggle-line-numbers")
;;     ((hash-ref ctx 'discover-plugins!) (list "/home/me/burin-plugins")))
;;
;; A broken init is reported in the echo area and skipped: the editor starts
;; either way, which is the difference between a bad config and a dead editor.

(provide init-file-path
         load-init!
         make-init-context)

(require racket/path
         racket/string
         "commands.rkt"
         "editor.rkt"
         "keys.rkt"
         "keymap.rkt"
         "plugin.rkt"
         "plugin-loader.rkt"
         "state.rkt")

(define (init-file-path)
  (or (and (getenv "BURIN_INIT") (string->path (getenv "BURIN_INIT")))
      (build-path (find-system-path 'pref-dir) "burin" "init.rkt")))

(define (make-init-context ed)
  ;; The whole surface a user's init file gets. Small on purpose: options, key
  ;; bindings, plugins, and the editor itself for anyone who needs more.
  (hasheq 'editor ed
          'set-option! (lambda (key value) (editor-option-set! ed key value))
          'bind-key! (lambda (sequence command)
                       (keymap-bind! global-keymap
                                     (parse-key-sequence sequence)
                                     (string->symbol command)))
          'register-plugin! register-plugin!
          'discover-plugins! discover-plugins!
          'plugin-dirs plugin-dirs
          'command (lambda (name) (find-command (string->symbol name)))))

(define (load-init! ed #:path [path (init-file-path)])
  ;; Absent is normal; broken is reported. Never raises: a startup that dies
  ;; because of a config typo is a worse editor than one that says so.
  (cond
    [(not (file-exists? path)) (void)]
    [else
     (with-handlers ([exn:fail?
                     (lambda (e)
                       (editor-echo ed (format "init: ~a" (exn-message e)))
                       (void))])
       (define init-proc (load-module-value path 'init))
       (init-proc (make-init-context ed))
       (void))]))
