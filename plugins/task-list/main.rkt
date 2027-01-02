#lang racket/base
;; A worked plugin: the TODO markers in the current buffer, listed so that
;; `open-at-point` on a line goes to the marker.
;;
;; Everything it does, it does through the context hash: it reads the buffer, it
;; asks the editor where the project and the file are, it paints a slot, it
;; registers a command, and that command asks the editor to show the panel. It
;; requires no `core/` module and touches no window, buffer or renderer.
;;
;;   BURIN_PLUGINS=<checkout>/plugins raco run main.rkt
;;   M-x tasks            (or M-x show-panel tasks)
;;
;; The line format is the one `open-at-point` already follows, "path:line: text",
;; so the list is navigable without the plugin knowing how a jump works.

(provide activate)

(require racket/list
         racket/path
         racket/string)

;; The words a note starts with, and what to call them in the list.
(define markers '("TODO" "FIXME" "XXX" "NOTE"))

(define (marker-line line)
  ;; -> (list marker text) when the line carries a marker, #f otherwise.
  (for/first ([m (in-list markers)]
              #:do [(define rx (pregexp (format "(^|[^A-Za-z0-9_])(~a)(:|\\(| |$)" m)))]
              #:when (regexp-match? rx line))
    (list m (string-trim line))))

(define (note-rows text)
  ;; One row per marker, in the order they appear. A row is (list line marker text).
  (define lines (string-split text "\n"))
  (for/list ([line (in-list lines)]
             [i (in-naturals 1)]
             #:when (marker-line line))
    (define m (marker-line line))
    (list i (car m) (cadr m))))

(define (relative root path)
  ;; The project's own way of naming a file, so the panel reads like the tree.
    (define rel (with-handlers ([exn:fail? (lambda (e) #f)])
                (find-relative-path root path)))
  (define text (and rel (string-replace (path->string rel) "\\" "/")))
  (if (and text (not (string-prefix? text ".."))) text (path->string path)))

(define (render ed ctx)
  (define read-buffer (hash-ref ctx 'read-buffer))
  (define buffer-path (hash-ref ctx 'buffer-path))
  (define project-root (hash-ref ctx 'project-root))
  (define rows (note-rows (read-buffer ed)))
  (cond
    [(null? rows) (list "No TODO, FIXME or NOTE in this buffer")]
    [else
     (define path (buffer-path ed))
     (define label (and path (relative (project-root ed) path)))
     (for/list ([r (in-list rows)])
       (define-values (line marker text) (apply values r))
       (if label
           (format "~a:~a: ~a  ~a" label line marker text)
           (format "  ~a  ~a  ~a" line marker text)))]))

(define (activate ctx)
  (define require-permission! (hash-ref ctx 'require-permission!))
  (define register (hash-ref ctx 'register))
  (define command (hash-ref ctx 'command))
  (define show-panel (hash-ref ctx 'show-panel))
  (require-permission! 'buffer-read)
  ((hash-ref ctx 'slot) 'tasks (lambda (ed) (render ed ctx)))
  (register 'command 'tasks
            (command 'tasks
                     (lambda (ed arg) (show-panel ed 'tasks))
                     "List the TODO markers in this buffer."))
  (void))


