#lang racket/base
;; Plugin loader tests: the whitelist, the schema version, permissions and the
;; failure path. No plugin package is installed; the fixtures stand in for one.

(require rackunit
         racket/runtime-path
         racket/string
         "../../core/commands.rkt"
         "../../core/plugin.rkt")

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
 (check-equal? (car (extension-ref 'hook 'plugin-greet-hook)) 'after-init))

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


