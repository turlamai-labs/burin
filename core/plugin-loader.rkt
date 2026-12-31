#lang racket/base
;; Finding plugins: a directory of packages, each with an info.rkt that
;; declares a `burin-plugin` hash.
;;
;; Discovery reads the manifest as *data*. It is never instantiated, so nothing
;; a plugin wrote runs until something asks for one of its commands or hooks; a
;; broken package costs a line in `plugin-load-errors`, not a broken editor.
;;
;;   plugins/<name>/info.rkt    #lang info, (define burin-plugin (hash ...))
;;   plugins/<name>/main.rkt    the entry module, (provide activate)

(provide plugin-dir
         plugin-dirs
         discover-plugins!
         plugin-manifest-file?
         manifest-datum)

(require racket/file
         racket/list
         racket/path
         racket/string
         "plugin.rkt")

(define (plugin-dir)
  ;; One place for both platforms: the editor's own preferences directory,
  ;; beside init.rkt. BURIN_PLUGINS overrides it for tests and for a checkout.
  (or (getenv "BURIN_PLUGINS")
      (build-path (find-system-path 'pref-dir) "burin" "plugins")))

(define (plugin-dirs) (list (plugin-dir)))

(define (declares-plugin? info-file)
  ;; Read the file before believing it is a manifest: a #lang module whose
  ;; language is not `info` is not a descriptor, and instantiating it would run
  ;; code during discovery, which is exactly what discovery must not do.
  (define first-line
    (with-handlers ([exn:fail? (lambda (e) #f)])
      (call-with-input-file info-file
        (lambda (in) (read-line in)))))
  (and first-line
       (regexp-match? #rx"^#lang +info *$" (string-trim first-line))))

(define (plugin-manifest-file? dir)
  (define info (build-path dir "info.rkt"))
  (and (file-exists? info) (declares-plugin? info) #t))

;; A manifest is a literal, so it can be read without evaluation. The whitelist
;; below is the whole vocabulary: it is what keeps `(define burin-plugin ...)`
;; declarative, and it means a manifest cannot run code even by accident.
(define (manifest-datum path)
  (define expr
    (call-with-input-file path
      (lambda (in)
        ;; Skip the reader line: `read` refuses a second `#lang`.
        (read-line in)
        (let loop ([form (read in)])
          (cond
            [(eof-object? form)
             (raise-arguments-error 'manifest-datum
                                    "info.rkt has no (define burin-plugin ...)"
                                    'file (path->string path))]
            [(and (pair? form) (eq? (car form) 'define) (equal? (cadr form) 'burin-plugin))
             (caddr form)]
            [else (loop (read in))])))))
  (datum-value expr))

(define (datum-value d)
  (cond
    [(or (string? d) (number? d) (boolean? d) (keyword? d) (char? d)) d]
    [(symbol? d) d]
    [(pair? d)
     (case (car d)
       [(quote) (cadr d)]
       [(hash hasheq hash-eq hash-eqv) (apply hasheq (map datum-value (cdr d)))]
       [(list) (map datum-value (cdr d))]
       [(list*) (apply list* (map datum-value (cdr d)))]
       [(cons) (cons (datum-value (cadr d)) (datum-value (caddr d)))]
       [(append) (apply append (map datum-value (cdr d)))]
       [else (raise-arguments-error 'manifest-datum
                                    "a manifest may only contain literals"
                                    'form d)])]
    [else (raise-arguments-error 'manifest-datum
                                 "a manifest may only contain literals"
                                 'form d)]))

(define (manifest-of dir)
  (define m (manifest-from-info (manifest-datum (build-path dir "info.rkt"))))
  ;; The entry in a manifest is relative to the package, like a #lang reader's
  ;; module path; make it absolute so it loads from anywhere.
  (define entry (manifest-entry m))
  (if (and entry (relative-path? entry))
      (struct-copy manifest m [entry (path->string (simplify-path (build-path dir entry)))])
      m))

(define (discover-plugins! [dirs (plugin-dirs)])
  ;; Returns the registered plugins; a directory that fails to load is kept as
  ;; an error and the rest still load.
  (filter values
          (for*/list ([dir (in-list dirs)]
                      #:when (directory-exists? dir)
                      [sub (in-list (sort (map path->string (directory-list dir)) string<?))]
                      #:when (plugin-manifest-file? (build-path dir sub)))
            (with-handlers ([exn:fail?
                             (lambda (e)
                               (record-discovery-error! sub (exn-message e))
                               #f)])
              (register-plugin! (manifest-of (build-path dir sub)))))))

(define (record-discovery-error! name message)
  ;; A manifest that cannot even be read is the same class of failure as one
  ;; that throws on activation: it belongs in the same report.
  (plugin-note-error! name message)
  (void))
