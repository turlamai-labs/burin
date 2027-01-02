#lang racket/base
;; Plugin loader tests: the whitelist, the schema version, permissions and the
;; failure path. No plugin package is installed; the fixtures stand in for one.

(require rackunit
         racket/file
         racket/runtime-path
         racket/string
         "../../core/commands.rkt"
         "../../core/keymap.rkt"
         "../../core/modes.rkt"
         "../../core/plugin.rkt"
         "../../core/state.rkt"
         "../../core/buffer.rkt")

(define-runtime-path here "data")

(define (manifest-hash #:name [name "good"] #:api [api 1] #:permissions [perms '(buffer-write)])
  (hasheq 'name name
          'version "0.1"
          'api api
          'permissions perms
          'extensions '((command . plugin-greet))
          'entry (build-path here "plugin-good.rkt")))

(define (fresh!) (reset-plugins!))

(test-case
 "the extension points are a fixed list with schema versions"
 (check-true (known-point? 'command))
 (check-true (known-point? 'hook))
 (check-false (known-point? 'god-mode))
 (check-equal? (extension-point-schema 'command) 1))

(test-case
 "registering into an unknown point is refused"
 (fresh!)
 (check-exn exn:fail?
            (lambda () (register-extension! 'god-mode 'x 'me 1))))

(test-case
 "the same id replaces rather than duplicates"
 (fresh!)
 (register-extension! 'command 'a 'core (command 'a (lambda (ed arg) 1) "one" 'core))
 (register-extension! 'command 'a 'core (command 'a (lambda (ed arg) 2) "two" 'core))
 (check-equal? (command-doc 'a) "two")
 (check-equal? (length (extensions-of 'command)) 1))

(test-case
 "a manifest is read without running the plugin"
 (fresh!)
 (define m (manifest-from-info (manifest-hash)))
 (check-equal? (manifest-name m) "good")
 (check-equal? (manifest-api m) 1)
 (check-true (plugin-permitted? m 'buffer-write))
 (check-false (plugin-permitted? m 'process)))

(test-case
 "a permission the manifest did not declare is refused"
 (fresh!)
 (define m (manifest-from-info (manifest-hash)))
 (check-equal? (check-permission! m 'buffer-write) #t)
 (check-exn exn:fail? (lambda () (check-permission! m 'process)))
 (check-exn exn:fail? (lambda () (check-permission! m 'telepathy))))

(test-case
 "an API mismatch disables the plugin instead of loading it"
 (fresh!)
 (define p (register-plugin! (manifest-from-info (manifest-hash #:api 2))))
 (check-equal? (plugin-state p) 'disabled)
 (check-true (string-contains? (plugin-reason p) "API"))
 (check-equal? (length (plugin-load-errors)) 1))

(test-case
 "activating a plugin registers what it advertised"
 (fresh!)
 (register-plugin! (manifest-from-info (manifest-hash)))
 (plugin-activate! "good")
 (check-true (plugin-active? "good"))
 (define c (extension-ref 'command 'plugin-greet))
 (check-true (command? c))
 (check-equal? (command-name c) 'plugin-greet)
 (check-equal? (command-owner c) "good")
 (check-true (command-exists? 'plugin-greet))
 ;; A hook is keyed by the name the editor fires, and holds the function.
 (check-true (procedure? (extension-ref 'hook 'after-init))))

(test-case
 "a plugin that throws is disabled, with the reason kept"
 (fresh!)
 (register-plugin! (manifest-from-info (hasheq 'name "bad"
                                               'version "0.1"
                                               'api 1
                                               'permissions '()
                                               'entry (build-path here "plugin-bad.rkt"))))
 (plugin-activate! "bad")
 (check-equal? (plugin-state (plugin-find "bad")) 'disabled)
 (check-true (string-contains? (plugin-reason (plugin-find "bad")) "always fails"))
 (check-equal? (length (plugin-load-errors)) 1))

(test-case
 "two plugins cannot share a name"
 (fresh!)
 (register-plugin! (manifest-from-info (manifest-hash)))
 (check-exn exn:fail?
            (lambda () (register-plugin! (manifest-from-info (manifest-hash))))))

(test-case
 "a deactivated plugin stops claiming to be active"
 (fresh!)
 (register-plugin! (manifest-from-info (manifest-hash)))
 (plugin-activate! "good")
 (plugin-deactivate! "good")
 (check-false (plugin-active? "good"))
 (check-true (plugin-enabled? "good")))

(test-case
 "a disabled plugin is not activated on demand"
 (fresh!)
 (define p (register-plugin! (manifest-from-info (manifest-hash #:api 2))))
 (check-false (plugin-ensure-active! "good"))
 (check-equal? (plugin-state p) 'disabled))

(test-case
 "a slot registered by a plugin is listed with its owner and found by name"
 (fresh!)
 (check-equal? (plugin-slots) '())
 (register-plugin! (manifest-from-info (manifest-hash)))
 (plugin-activate! "good")
 (check-equal? (plugin-slots) '((greeting "good")))
 (check-equal? ((plugin-slot-renderer 'greeting) #f) "hello from the fixture")
 (check-false (plugin-slot-renderer 'nope)))

(test-case
 "a slot needs a symbol name and a procedure"
 (fresh!)
 (check-exn exn:fail? (lambda () (plugin-register-slot! "me" "stats" void)))
 (check-exn exn:fail? (lambda () (plugin-register-slot! "me" 'stats "text"))))

(test-case
 "resetting the plugins forgets their slots too"
 (fresh!)
 (plugin-register-slot! "me" 'stats void)
 (check-equal? (length (plugin-slots)) 1)
 (fresh!)
 (check-equal? (plugin-slots) '()))

;; ---- what only the editor can answer ----
;;
;; The context hash carries three ways to point at things. They are ordinary
;; function calls, so they can be tested against an editor built by hand.

(define (ctx-hash path #:permissions [perms '(buffer-read)])
  (register-plugin!
   (manifest-from-info
    (hasheq 'name "ctx"
            'version "0.1"
            'api 1
            'permissions perms
            'extensions '((command . ctx-ask))
            'entry (build-path here "plugin-ctx.rkt"))))
  (plugin-activate! "ctx")
  (find-command 'ctx-ask))

(define (ask path #:permissions [perms '(buffer-read)])
  (define c (ctx-hash path #:permissions perms))
  ;; The fixture asks all three questions at once, so the two editor services
  ;; are installed here even when only the path is under test.
  (parameterize ([plugin-services
                  (hasheq 'project-root (lambda (ed) 'root)
                          'show-panel (lambda (ed name) 'shown))])
    ((command-proc c) (make-editor (make-buffer "text" #:path path)) 1)))

(test-case
 "buffer-path answers where the text came from, and #f when there is no file"
 (fresh!)
 (define path (build-path (make-temporary-file "burin-ctx-~a" 'directory) "one.rkt"))
 (check-equal? (hash-ref (ask path) 'path) (path->complete-path path))
 (fresh!)
 (check-false (hash-ref (ask #f) 'path)))

(test-case
 "buffer-path is behind the buffer-read permission"
 (fresh!)
 (check-exn exn:fail? (lambda () (ask #f #:permissions '()))))

(test-case
 "a service the editor did not install is an error that names it"
 (fresh!)
 (parameterize ([plugin-services (hasheq)])
   (define c (ctx-hash #f))
   (define e (with-handlers ([exn:fail? values])
               ((command-proc c) (make-editor (make-buffer "")) 1)
               #f))
   (check-true (exn? e))
   (check-true (string-contains? (exn-message e) "project-root"))))

(test-case
 "the editor's services are what the plugin talks to"
 (fresh!)
 (define asked '())
 (define c (ctx-hash #f))
 (parameterize ([plugin-services
                 (hasheq 'project-root (lambda (ed) 'the-project-root)
                         'show-panel (lambda (ed name) (set! asked (cons name asked)) 'shown))])
   (define answer ((command-proc c) (make-editor (make-buffer "")) 1))
   (check-equal? (hash-ref answer 'root) 'the-project-root)
   (check-equal? (hash-ref answer 'panel) 'shown)
   (check-equal? asked '(demo))))





;; ---- writing ----
;;
;; Reading is a permission and so is writing; the check lives in the context, so
;; a plugin cannot forget it by calling a buffer function directly, because there
;; is no buffer function in its reach.

(define (write-fixture #:permissions [perms '(buffer-read)])
  ;; A fixture that writes: one command inserts at point, one replaces all.
  (register-plugin!
   (manifest-from-info
    (hasheq 'name "writer"
            'version "0.1"
            'api 1
            'permissions perms
            'extensions '((command . writer-insert) (command . writer-replace))
            'entry (build-path here "plugin-writer.rkt"))))
  (plugin-activate! "writer"))

(test-case
 "a plugin without buffer-write cannot insert text"
 (fresh!)
 (define b (make-buffer "abc"))
 (define ed (make-editor b))
 (write-fixture)
 (parameterize ([plugin-services (hasheq 'insert-text (lambda (ed text) (error "not reached"))
                                         'replace-buffer-text (lambda (ed text) (error "not reached")))])
   (define e (with-handlers ([exn:fail? values])
               ((command-proc (find-command 'writer-insert)) ed 1)
               #f))
   (check-true (exn? e))
   (check-true (string-contains? (exn-message e) "buffer-write"))
   (check-equal? (buffer-text b) "abc")))

(test-case
 "with buffer-write the same plugin hands its text to the editor"
 (fresh!)
 (define seen '())
 (write-fixture #:permissions '(buffer-read buffer-write))
 (parameterize ([plugin-services
                 (hasheq 'insert-text (lambda (ed text) (set! seen (cons (list 'insert text) seen)))
                         'replace-buffer-text (lambda (ed text) (set! seen (cons (list 'replace text) seen))))])
   (define ed (make-editor (make-buffer "abc")))
   ((command-proc (find-command 'writer-insert)) ed 1)
   ((command-proc (find-command 'writer-replace)) ed 1)
   (check-equal? (reverse seen) '((insert "!") (replace "REPLACED")))))

;; ---- hooks ----
;;
;; A hook stacks: two plugins on one name both run, in the order they
;; registered, and a plugin whose hook raises is disabled without taking the
;; others down. A plugin that only declares a hook is still asleep, so firing
;; the hook wakes it — the same lazy path commands use.

(define (hook-fixture name file extension)
  (register-plugin!
   (manifest-from-info
    (hasheq 'name name
            'version "0.1"
            'api 1
            'permissions '(buffer-write)
            'extensions (list (cons 'hook extension))
            'entry (build-path here file)))))

(define (fake-writes)
  ;; The context's write goes to a service; record what a hook asked for so the
  ;; order it ran in is visible without an editor window.
  (define seen '())
  (values (lambda () (reverse seen))
          (hasheq 'insert-text (lambda (ed text) (set! seen (cons text seen))))))

(test-case
 "hooks stack in registration order, and firing one wakes a plugin that declared it"
 (fresh!)
 (define-values (log services) (fake-writes))
 (hook-fixture "a" "plugin-hook-a.rkt" 'before-save)
 (hook-fixture "c" "plugin-hook-c.rkt" 'before-save)
 ;; Neither has run yet: discovery is not activation.
 (check-false (plugin-active? "a"))
 (parameterize ([plugin-services services])
   (plugin-run-hook! (make-editor (make-buffer "")) 'before-save (make-buffer "")))
 (check-equal? (log) '("A" "C"))
 (check-true (plugin-active? "a"))
 (check-true (plugin-active? "c"))
 (check-equal? (plugin-hooks) '(before-save)))

(test-case
 "a hook that raises disables its own plugin and leaves the rest running"
 (fresh!)
 (define-values (log services) (fake-writes))
 (hook-fixture "b" "plugin-hook-b.rkt" 'before-save)
 (hook-fixture "a" "plugin-hook-a.rkt" 'before-save)
 (parameterize ([plugin-services services])
   (plugin-run-hook! (make-editor (make-buffer "")) 'before-save (make-buffer "")))
 (check-equal? (log) '("A"))
 (check-false (plugin-enabled? "b"))
 (check-true (plugin-active? "a"))
 (define reason (for/first ([e (in-list (plugin-load-errors))] #:when (eq? (car e) "b")) (cdr e)))
 (check-true (string-contains? reason "the b hook is broken")))

(test-case
 "a hook name has to be a symbol, and a hook has to be a procedure"
 (fresh!)
 (check-exn exn:fail?
            (lambda () (register-extension! 'hook "before-save" 'me (lambda (ed) (void)))))
 (check-exn exn:fail?
            (lambda () (register-extension! 'hook 'before-save 'me 42))))

(test-case
 "a hook nobody registered for is a no-op"
 (fresh!)
 (define-values (log services) (fake-writes))
 (parameterize ([plugin-services services])
   (plugin-run-hook! (make-editor (make-buffer "")) 'after-save (make-buffer "")))
 (check-equal? (log) '()))

;; ---- minor modes ----
;;
;; A minor mode is the plugin shape most features take: a switch, a key it brings
;; with it, and a word in the mode line. It arrives through the context like
;; everything else, and its keymap is built from the context too, so a plugin
;; still requires no core module.

(test-case
 "a plugin offers a minor mode, with a keymap built from the context"
 (fresh!)
 (register-plugin!
  (manifest-from-info
   (hasheq 'name "minor"
           'version "0.1"
           'api 1
           'permissions '()
           'extensions '((command . fixture-beep) (minor-mode . fixture-mode))
           'entry (build-path here "plugin-minor.rkt"))))
 (plugin-activate! "minor")
 (define m (find-minor-mode 'fixture-mode))
 (check-true (minor-mode? m))
 (check-equal? (minor-mode-label m) "Fixture")
 (check-equal? (minor-mode-lighter m) "Fixture")
 ;; The key spec was written as one string and is a two-key sequence of symbols.
 (check-equal? (keymap-lookup (minor-mode-keymap m) '(C-c f)) 'fixture-beep)
 (check-equal? (extension-ref 'minor-mode 'fixture-mode) m)
 ;; The mode registry is global, like the command table: it is what M-x offers.
 (check-true (for/or ([x (in-list (all-minor-modes))]) (eq? (minor-mode-name x) 'fixture-mode))))

;; ---- forgetting ----
;;
;; A registry that can only add cannot reload: the second activate would stack a
;; second hook, a second command, a second slot. Forgetting is by owner, and it
;; is what reload, disable and enable are built on.

(test-case
 "reloading a plugin forgets what it registered and registers it once again"
 (fresh!)
 (define-values (log services) (fake-writes))
 (hook-fixture "a" "plugin-hook-a.rkt" 'before-save)
 (plugin-activate! "a")
 (define ed (make-editor (make-buffer "")))
 (parameterize ([plugin-services services])
   (plugin-run-hook! ed 'before-save (make-buffer "")))
 (check-equal? (log) '("A"))
 ;; Reload twice: the hook must not stack, or a save would run the same plugin
 ;; twice for ever after.
 (plugin-reload! "a")
 (plugin-reload! "a")
 (parameterize ([plugin-services services])
   (plugin-run-hook! ed 'before-save (make-buffer "")))
 (check-equal? (log) '("A" "A"))   ; one run per fire, not two
 (check-true (plugin-active? "a")))

(test-case
 "forgetting a plugin takes its command away, and only its own"
 (fresh!)
 (register-plugin! (manifest-from-info (manifest-hash #:name "good")))
 (register-plugin!
  (manifest-from-info
   (hasheq 'name "minor"
           'version "0.1"
           'api 1
           'permissions '()
           'extensions '((command . fixture-beep) (minor-mode . fixture-mode))
           'entry (build-path here "plugin-minor.rkt"))))
 (plugin-activate! "good")
 (plugin-activate! "minor")
 (check-true (command-exists? 'plugin-greet))
 (check-true (command-exists? 'fixture-beep))
 (plugin-forget! "minor")
 (check-false (command-exists? 'fixture-beep))
 (check-false (find-minor-mode 'fixture-mode))
 ;; The other plugin's command is not this plugin's to lose.
 (check-true (command-exists? 'plugin-greet))
 (check-equal? (commands-by-owner "minor") '()))

(test-case
 "a disabled plugin can be enabled again, and says why when it cannot"
 (fresh!)
 (hook-fixture "a" "plugin-hook-a.rkt" 'before-save)
 (plugin-activate! "a")
 (plugin-forget! "a")
 (plugin-disable! "a" "disabled by request")
 (check-false (plugin-enabled? "a"))
 (check-false (plugin-active? "a"))
 (plugin-enable! "a")
 (check-true (plugin-active? "a"))
 (check-equal? (plugin-hooks) '(before-save)))
