#lang racket/base
;; Discovery and lazy activation: a plugin directory is read, nothing runs, and
;; a plugin's command works the first time it is called.

(module+ test
  (require rackunit
           racket/file
           racket/list
           racket/path
           racket/port
           racket/string
           "../../core/buffer.rkt"
           "../../core/commands.rkt"
           "../../core/editor.rkt"
           "../../core/plugin.rkt"
           "../../core/plugin-loader.rkt"
           "../../core/state.rkt")

  (define (temp-dir)
    (make-temporary-file "burin-plugins-~a" 'directory))

  (define (write-package! root name info body)
    (define dir (build-path root name))
    (make-directory* dir)
    (call-with-output-file (build-path dir "info.rkt") #:exists 'truncate
      (lambda (out) (display info out)))
    (call-with-output-file (build-path dir "main.rkt") #:exists 'truncate
      (lambda (out) (display body out)))
    (void))

  (define (manifest-text name)
    (string-join
     (list "#lang info"
           "(define burin-plugin"
           (format "  (hash 'name \"~a\" 'version \"0.1\" 'api 1" name)
           "        'permissions '(editor-state)"
           "        'extensions (list (cons 'command 'greet))"
           "        'entry \"main.rkt\"))")
     "\n"))

  ;; A plugin needs nothing from the editor's internals: the context hash is
  ;; the API, and it carries the constructors.
  (define entry-text
    (string-join
     '("#lang racket/base"
       "(provide activate)"
       "(define (activate ctx)"
       "  (define cmd ((hash-ref ctx 'command) 'greet"
       "               (lambda (ed arg) ((hash-ref ctx 'echo) ed \"hello there\"))"
       "               \"Say hello.\"))"
       "  ((hash-ref ctx 'register) 'command 'greet cmd))")
     "\n"))

  (define (new-ed)
    (make-burin-editor (make-buffer "body" #:name "*test*") #:width 40 #:height 10))

  (test-case
   "discovery registers the manifest without running the plugin"
   (reset-plugins!)
   (define root (temp-dir))
   (write-package! root "hello" (manifest-text "hello") entry-text)
   (check-equal? (length (discover-plugins! (list root))) 1)
   (check-true (plugin-enabled? "hello"))
   (check-false (plugin-active? "hello"))
   ;; The entry module never ran, so its command is not registered yet.
   (check-false (command-exists? 'greet))
   (void))

  (test-case
   "a plugin command activates its plugin on first use"
   (reset-plugins!)
   (define root (temp-dir))
   (write-package! root "hello" (manifest-text "hello") entry-text)
   (discover-plugins! (list root))
   (plugin-install-hooks!)
   (define ed (new-ed))
   (run-command ed 'greet)
   (check-true (plugin-active? "hello"))
   (check-equal? (editor-last-message ed) "hello there")
   (void))

  (test-case
   "a plugin that throws on activation is disabled, and says why"
   (reset-plugins!)
   (define root (temp-dir))
   (write-package! root "bad" (manifest-text "bad")
                   "#lang racket/base\n(provide activate)\n(define (activate ctx) (car 1))\n")
   (discover-plugins! (list root))
   (define p (plugin-activate! "bad"))
   (check-false (plugin-active? "bad"))
   (check-false (plugin-enabled? "bad"))
   (check-equal? (plugin-state p) 'disabled)
   (check-true (and (assoc "bad" (plugin-load-errors)) #t))
   (check-true (string-contains? (cdr (assoc "bad" (plugin-load-errors))) "car"))
   (void))

  (test-case
   "a directory without a manifest is ignored"
   (reset-plugins!)
   (define root (temp-dir))
   (make-directory* (build-path root "not-a-plugin"))
   (check-equal? (discover-plugins! (list root)) '())

   (void))

  (test-case
   "an info.rkt that is not #lang info is not even instantiated"
   (reset-plugins!)
   (define root (temp-dir))
   (write-package! root "sneaky"
                   "#lang racket/base\n(define burin-plugin (hash 'name \"sneaky\"))\n"
                   "#lang racket/base\n(provide activate)\n(define (activate ctx) (void))\n")
   (check-false (plugin-manifest-file? (build-path root "sneaky")))
   (check-equal? (discover-plugins! (list root)) '())
   (void))

  (test-case
   "the shipped sample plugin works from the command line"
   (reset-plugins!)
   ;; The example in docs/plugins.md is a test: if it stops loading, the docs
   ;; are lying. Skipped when the checkout is not the working directory.
   (define root
     (for/first ([dir (in-list (let loop ([d (current-directory)])
                                 (if (equal? d (path-only d))
                                     (list d)
                                     (cons d (loop (path-only d))))))]
                 #:when (file-exists? (build-path dir "plugins" "sample-hello" "info.rkt")))
       (build-path dir "plugins")))
   (when root
     (check-equal? (length (discover-plugins! (list root))) 1)
     (plugin-install-hooks!)
     (define ed (new-ed))
     (run-command ed 'hello)
     (check-true (plugin-active? "sample-hello"))
     (check-true (string-contains? (editor-last-message ed) "sample-hello")))
   (void))

  (reset-plugins!))
