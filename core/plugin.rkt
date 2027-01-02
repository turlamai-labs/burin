#lang racket/base
;; Plugins: a Racket package is a plugin, and the extension points are a
;; whitelist with schema versions.
;;
;; The point of this module is that nothing is special: the core registers its
;; own commands, modes and keymaps through the same registry a plugin uses, so
;; a plugin can do exactly what the editor does. What protects the editor is
;; not a different API, it is the list of extension points, the schema version
;; each one carries, and the permissions a package declares up front.

(provide current-plugin-api
         extension-points
         extension-point-schema
         known-point?
         register-extension!
         extensions-of
         extension-ref

         (struct-out manifest)
         plugin?
         manifest-from-info
         plugin-permitted?
         check-permission!

         (struct-out plugin)
         register-plugin!
         plugin-find
         plugin-active?
         plugin-activate!
         plugin-deactivate!
         plugin-ensure-active!
         plugin-disable!
         plugin-enable!
         plugin-forget!
         plugin-reload!
         plugin-names
         plugin-enabled?
         plugin-for-extension
         plugin-owning
         plugin-install-hooks!
         plugin-hook-add!
         plugin-hooks
         plugin-hook-functions
         plugin-run-hook!
         plugin-note-error!
         load-module-value
         plugins
         plugin-load-errors
         plugin-register-slot!
         plugin-slots
         plugin-slot-renderer
         plugin-services
         reset-plugins!)

(require racket/hash
         racket/list
         racket/match
         racket/string
         "buffer.rkt"
         "commands.rkt"
         "keymap.rkt"
         "modes.rkt"
         "state.rkt")

;; ---- extension points ----
;;
;; Every point carries a schema version. A breaking change bumps the version
;; and the loader refuses manifests written for the old one, so a plugin never
;; half-works against an API it was not written for.

(define current-plugin-api 1)

(define (extension-points)
  ;; point -> schema version
  (hasheq 'command 1       ; (command ...) in the shared command table
          'keymap 1        ; (keymap ...) bound as a named keymap
          'mode 1          ; (major-mode ...) registered for file extensions
          'minor-mode 1    ; (minor-mode ...) a switch the user turns on
          'hook 1          ; (cons hook-symbol procedure)
          'ui-slot 1       ; (cons slot-symbol renderer)
          'service 1))     ; (cons service-symbol handler)

(define (extension-point-schema point)
  (hash-ref (extension-points) point #f))

(define (known-point? point) (and (extension-point-schema point) #t))

(define registry (make-hash))       ; point -> (hash id -> (cons owner value))

(define (extension-key point id) (cons point id))

(define (register-extension! point id owner value)
  ;; One id per point. A second registration replaces the first, which is what
  ;; re-evaluation in the REPL should do, and what a plugin reload relies on.
  (unless (known-point? point)
    (raise-arguments-error 'register-extension! "unknown extension point" "point" point))
  (define table (hash-ref! registry point make-hash))
  (hash-set! table id (cons owner value))
  ;; A command or a mode extension is live the moment it is registered: the
  ;; registry is the plugin API, not a staging area.
  (case point
    [(command) (register-command! value)]
    [(mode) (register-major-mode! value)]
    [(minor-mode) (register-minor-mode! value)]
    [(hook) (plugin-hook-add! owner id value)]
    [else (void)])
  value)

(define (extensions-of point)
  (define table (hash-ref registry point make-hash))
  (for/list ([(id entry) (in-hash table)]) (cons id (cdr entry))))

(define (extension-ref point id)
  (define table (hash-ref registry point make-hash))
  (define entry (hash-ref table id #f))
  (and entry (cdr entry)))

;; ---- manifests ----
;;
;; A manifest is the `burin-plugin` hash in a package's info.rkt. It is read
;; without running any plugin code, so the editor can list, check permissions
;; and refuse a plugin before a single line of it executes.

(struct manifest (name version api permissions extensions entry) #:transparent)

(define (manifest-from-info info)
  (unless (hash? info) (raise-argument-error 'manifest-from-info "hash?" info))
  (define (need key)
    (or (hash-ref info key #f)
        (raise-arguments-error 'manifest-from-info "missing manifest key" "key" key)))
  (manifest (need 'name)
            (need 'version)
            (need 'api)
            (hash-ref info 'permissions '())
            (hash-ref info 'extensions '())
            (hash-ref info 'entry #f)))

;; Permissions are declared, never granted silently. The editor answers these
;; questions itself: a package that did not ask cannot do the thing.
(define permissions
  (hasheq 'buffer-read 'buffer-read
          'buffer-write 'buffer-write
          'filesystem 'filesystem
          'process 'process
          'network 'network
          'editor-state 'editor-state))

(define (plugin-permitted? m permission)
  (and (member permission (manifest-permissions m)) #t))

(define (check-permission! m permission)
  (unless (hash-has-key? permissions permission)
    (raise-arguments-error 'check-permission! "unknown permission" "permission" permission))
  (unless (plugin-permitted? m permission)
    (raise-arguments-error 'check-permission!
                           "plugin did not declare this permission"
                           "plugin" (manifest-name m)
                           "permission" permission))
  #t)

;; ---- loading ----
;;
;; Loading is lazy: register-plugin! records the manifest, plugin-activate!
;; resolves the entry module. A plugin that throws is disabled with its reason
;; kept, so the editor stays up and the user can see what happened.

(struct plugin (manifest state reason) #:mutable)

;; `dynamic-require` takes a module path, and an absolute file name is not one;
;; a `(file ...)` path is. One helper, used for plugin entries and for init.
(define (load-module-value path name)
  (dynamic-require
   (if (relative-path? path)
       path
       (list 'file (string-replace (path->string (simplify-path path)) "\\" "/")))
   name))

(define plugins-table (make-hash))  ; name -> plugin
(define load-errors '())

;; ---- ui slots ----
;;
;; A slot is a panel a plugin can paint: the plugin supplies a function from the
;; editor to text, and the editor decides where the text goes. Slots live in the
;; registry like every other extension, so the owner is known and resetting the
;; plugins forgets them together with everything else.

(define (plugin-register-slot! owner name renderer)
  (unless (symbol? name)
    (raise-arguments-error 'slot! "a slot name is a symbol" "name" name))
  (unless (procedure? renderer)
    (raise-arguments-error 'slot! "a slot renderer is a procedure of the editor" "name" name))
  (register-extension! 'ui-slot name owner renderer))

(define (slot-table) (hash-ref registry 'ui-slot make-hash))

(define (plugin-slots)
  ;; Sorted by name, each entry (list name owner): what `M-x panels` shows and
  ;; what TAB completes against.
  (sort (for/list ([(id entry) (in-hash (slot-table))]) (list id (car entry)))
        string<? #:key (lambda (e) (symbol->string (car e)))))

(define (plugin-slot-renderer name)
  (define entry (hash-ref (slot-table) name #f))
  (and entry (cdr entry)))

;; ---- hooks ----
;;
;; A hook is a name the editor fires at a point that matters (after a file is
;; opened, before it is written, after it is written) and a list of functions
;; that run there. Unlike a command, a hook stacks: two plugins on one name both
;; run, in the order they registered, which is why hooks keep their own table
;; instead of the one-value-per-id registry.
;;
;; A hook that raises is its own plugin's failure. It is disabled with the
;; reason kept, and the hooks behind it still run: a plugin that cannot save
;; must not cost the save.

(define hooks-table (make-hash))    ; hook name -> (listof (cons owner proc))

(define (plugin-hook-add! owner name proc)
  (unless (symbol? name)
    (raise-arguments-error 'register! "a hook name is a symbol" "name" name))
  (unless (procedure? proc)
    (raise-arguments-error 'register! "a hook is a procedure of the editor" "hook" name))
  (hash-update! hooks-table name (lambda (old) (append old (list (cons owner proc)))) '())
  proc)

(define (plugin-hooks)
  ;; The names that have anything on them, sorted: what a plugin author can ask
  ;; for and what the editor is documented to fire.
  (sort (hash-keys hooks-table) string<? #:key symbol->string))

(define (plugin-hook-functions name)
  (hash-ref hooks-table name '()))

(define (plugin-declares-hook? name)
  (for/list ([p (in-list (plugins))]
             #:when (member (cons 'hook name) (manifest-extensions (plugin-manifest p))))
    (manifest-name (plugin-manifest p))))

(define (plugin-run-hook! ed name . args)
  (for ([owner (in-list (plugin-declares-hook? name))])
    (plugin-ensure-active! owner))
  (for ([entry (in-list (plugin-hook-functions name))])
    (define owner (car entry))
    (define proc (cdr entry))
    (with-handlers ([exn:fail?
                     (lambda (e)
                       (plugin-disable! owner (format "hook ~a: ~a" name (exn-message e))))])
      (apply proc ed args)))
  (void))

(define (plugins) (sort (hash-values plugins-table) string<? #:key (lambda (p) (manifest-name (plugin-manifest p)))))

(define (plugin-find name) (hash-ref plugins-table name #f))

(define (plugin-enabled? name)
  (define p (plugin-find name))
  (and p (eq? (plugin-state p) 'enabled)))

(define (plugin-active? name)
  (define p (plugin-find name))
  (and p (eq? (plugin-state p) 'active)))

(define (plugin-load-errors) (reverse load-errors))

(define (register-plugin! m)
  (define name (manifest-name m))
  (when (plugin-find name)
    (raise-arguments-error 'register-plugin! "a plugin with this name is already registered" "name" name))
  (cond
    [(not (= (manifest-api m) current-plugin-api))
     (define p (plugin m 'disabled
                       (format "plugin targets API ~a, editor is at ~a"
                               (manifest-api m) current-plugin-api)))
     (hash-set! plugins-table name p)
     (set! load-errors (cons (cons name (plugin-reason p)) load-errors))
     p]
    [else
     (define p (plugin m 'enabled #f))
     (hash-set! plugins-table name p)
     p]))

(define (plugin-disable! name reason)
  (define p (plugin-find name))
  (when p
    (set-plugin-state! p 'disabled)
    (set-plugin-reason! p reason)
    (set! load-errors (cons (cons name reason) load-errors))
    (void)))

(define (plugin-note-error! name reason)
  ;; A manifest that cannot even be read has no plugin record yet; the report
  ;; is where it belongs.
  (set! load-errors (cons (cons name reason) load-errors))
  (void))

(define (plugin-deactivate! name)
  (define p (plugin-find name))
  (when (and p (eq? (plugin-state p) 'active))
    (set-plugin-state! p 'enabled)))

(define (plugin-names)
  (map (lambda (p) (manifest-name (plugin-manifest p))) (plugins)))

(define (plugin-enable! name)
  ;; The way back from a disable: the record is kept either way, because the
  ;; reason it was disabled is what the user needs to see before retrying.
  (define p (plugin-find name))
  (cond
    [(not p) (raise-arguments-error 'plugin-enable! "no such plugin" "name" name)]
    [else
     (set-plugin-state! p 'enabled)
     (set-plugin-reason! p #f)
     (plugin-activate! name)
     p]))

(define (plugin-forget! name)
  ;; What a plugin registered goes with it. A registry that can only add is a
  ;; registry that cannot reload: the second activate would stack a second hook,
  ;; a second slot, a second command. So forgetting is by owner, and it is what
  ;; deactivate and reload are built on.
  (define p (plugin-find name))
  (when p
    (for ([c (in-list (commands-by-owner name))])
      (unregister-command! (command-name c)))
    (for ([(point table) (in-hash registry)])
      (for ([id (in-list (for/list ([(id entry) (in-hash table)]
                                    #:when (eq? (car entry) name))
                           id))])
        (case point
          [(mode) (unregister-major-mode! id)]
          [(minor-mode) (unregister-minor-mode! id)]
          [else (void)])
        (hash-remove! table id)))
    (for ([(hook entries) (in-hash hooks-table)])
      (hash-set! hooks-table hook (filter (lambda (e) (not (eq? (car e) name))) entries)))
    (when (eq? (plugin-state p) 'active) (set-plugin-state! p 'enabled))
    #t))

(define (plugin-reload! name)
  ;; Reread the package and run it again: a plugin author's loop, and the proof
  ;; that the registry can forget an owner without forgetting anyone else.
  (define p (plugin-find name))
  (cond
    [(not p) (raise-arguments-error 'plugin-reload! "no such plugin" "name" name)]
    [else
     (plugin-forget! name)
     (set-plugin-state! p 'enabled)
     (set-plugin-reason! p #f)
     (plugin-activate! name)
     p]))

(define (plugin-activate! name)
  ;; Runs the plugin's activate function. Anything it registers goes through
  ;; register-extension!, so the registry knows the owner and can name it later.
  (define p (plugin-find name))
  (cond
    [(not p) (raise-arguments-error 'plugin-activate! "no such plugin" "name" name)]
    [(not (eq? (plugin-state p) 'enabled)) p]
    [else
     (define m (plugin-manifest p))
     (define entry (manifest-entry m))
     (cond
       [(not entry)
        (plugin-disable! name "manifest has no entry module")
        p]
       [else
        (with-handlers ([exn:fail? (lambda (e)
                                     (plugin-disable! name (exn-message e))
                                     p)])
          (define ns (load-module-value entry 'activate))
          (define ctx (make-context m))
          (ns ctx)
          (set-plugin-state! p 'active)
          (set-plugin-reason! p #f)
          p)])]))

(define (plugin-ensure-active! name)
  ;; The lazy path: a hook, keymap or command lookup activates on first use.
  (define p (plugin-find name))
  (and p (eq? (plugin-state p) 'enabled) (plugin-activate! name))
  (plugin-active? name))

(define (plugin-for-extension point id)
  ;; Which plugin put this id in the registry. The registry knows owners, so a
  ;; failure can name the plugin instead of the editor.
  (define entry (hash-ref (hash-ref registry point make-hash) id #f))
  (and entry (car entry)))

(define (plugin-owning point id)
  ;; Which plugin *declared* this id in its manifest. That is what the lazy
  ;; path needs: a command nobody registered yet still has a declared owner.
  (for/first ([p (in-list (plugins))]
              #:when (member (cons point id) (manifest-extensions (plugin-manifest p))))
    (manifest-name (plugin-manifest p))))

(define (plugin-install-hooks!)
  ;; A command named by a manifest but not yet registered is a plugin that has
  ;; not run: wake it, then let dispatch find the command it just registered.
  (command-activate-hook
   (lambda (name)
     (define owner (plugin-owning 'command name))
     (when owner (plugin-ensure-active! owner))))
  (void))

(define (reset-plugins!)
  (hash-clear! plugins-table)
  (hash-clear! registry)
  (hash-clear! hooks-table)
  (command-activate-hook #f)
  (set! load-errors '()))

;; ---- editor services ----
;;
;; A few things a plugin needs cannot be answered from the registry: where the
;; project starts, and where a panel goes. Asking the editor is the honest way to
;; get them, and the editor is what installs the answers — a parameter, because
;; this module must not require the editor that requires it. A service the editor
;; did not install is an error with a name, not a silent #f.

(define plugin-services (make-parameter (hasheq)))

(define (service who key)
  (define found (hash-ref (plugin-services) key #f))
  (unless found
    (error 'plugin "~a asked for the ~a service, which this editor does not offer" who key))
  found)

;; The context a plugin receives. It is deliberately small: the constructors it
;; needs to build an extension, registration, a permission check and one way to
;; report. A plugin therefore requires nothing from the editor's internals — it
;; talks to this hash, which is the versioned API. New keys are additive: a
;; plugin written against API 1 keeps working when one appears.
(define (make-context m)
  (hasheq 'api current-plugin-api
          'name (manifest-name m)
          'register (lambda (point id value)
                      (register-extension! point id (manifest-name m) value))
          'command (lambda (name proc documentation)
                     (command name proc documentation (manifest-name m)))
          'mode (lambda (name label extensions)
                  (major-mode name label #f extensions #f))
          ;; A minor mode is a switch the user turns on, so a plugin offers the
          ;; switch and, optionally, the keymap that comes with it. The keymap is
          ;; built here rather than required from core/: the whole point of the
          ;; context is that a plugin needs nothing else.
          'minor-mode (lambda (name label [keymap #f])
                        (register-minor-mode! (minor-mode name label keymap label)))
          'keymap (lambda (name bindings)
                    ;; A key spec may be written as one string ("C-c w") or as a
                    ;; list of specs; both mean the same sequence. Specs are
                    ;; symbols everywhere else in the editor, so this is where the
                    ;; friendlier spelling is turned into one.
                    (define (spec k)
                      (define parts (cond [(string? k) (string-split k)]
                                          [(list? k) k]
                                          [else (list k)]))
                      (for/list ([p (in-list parts)])
                        (cond [(string? p) (string->symbol p)]
                              [(number? p) (string->symbol (number->string p))]
                              [else p])))
                    (make-keymap name (for/list ([b (in-list bindings)])
                                        (cons (spec (car b)) (cdr b)))))
          'slot (lambda (name renderer)
                  (plugin-register-slot! (manifest-name m) name renderer))
          'hook (lambda (name proc)
                  (plugin-hook-add! (manifest-name m) name proc))
          ;; Reading is a permission, not a convenience: a plugin that did not
          ;; declare buffer-read gets an error, not text.
          'read-buffer (lambda (ed)
                         (check-permission! m 'buffer-read)
                         (buffer-text (editor-current-buffer ed)))
          'buffer-names (lambda (ed)
                          (check-permission! m 'buffer-read)
                          (map buffer-name (editor-buffers ed)))
          ;; Where the text came from, so a plugin can point at it. A buffer with
          ;; no file answers #f, which is the truth.
          'buffer-path (lambda (ed)
                         (check-permission! m 'buffer-read)
                         (buffer-path (editor-current-buffer ed)))
          'project-root (lambda (ed) ((service (manifest-name m) 'project-root) ed))
          'show-panel (lambda (ed name) ((service (manifest-name m) 'show-panel) ed name))
          ;; Writing is a permission too, and the permission is checked here so a
          ;; plugin cannot forget: the editor's own edits go through the same
          ;; buffer functions, which means one undo step and no special path.
          'insert-text (lambda (ed text)
                         (check-permission! m 'buffer-write)
                         ((service (manifest-name m) 'insert-text) ed text))
          'replace-buffer-text (lambda (ed text)
                                 (check-permission! m 'buffer-write)
                                 ((service (manifest-name m) 'replace-buffer-text) ed text))
          'goto (lambda (ed line col)
                  ((service (manifest-name m) 'goto) ed line col))
          'point (lambda (ed) ((service (manifest-name m) 'point) ed))
          'echo (lambda (ed text) (editor-echo ed text))
          'permitted? (lambda (perm) (plugin-permitted? m perm))
          'require-permission! (lambda (perm) (check-permission! m perm))))

