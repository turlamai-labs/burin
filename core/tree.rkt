#lang racket/base
;; The project tree: which files a project has, indented by depth.
;;
;; The editor renders the result as a buffer and does nothing else with it, so
;; the whole thing is a pure function from a directory to lines.

(provide project-files
         tree-rows
         tree-text
         tree-new-file!
         tree-new-directory!
         tree-rename!
         tree-delete!
         tree-relative
         same-path?
         error-result?)

(require racket/file
         racket/list
         racket/path
         racket/string)

;; Directories nobody wants in a tree. Matched against each path component.
(define skipped
  '(".git" ".hg" ".svn" "node_modules" ".build" "compiled" ".cache" "dist"
    ".venv" "__pycache__" "target"))

(define (skipped? name) (and (member name skipped) #t))

(define (slashed p)
  ;; Windows reports backslashes; the tree speaks one separator on every
  ;; platform so tests and the buffer text do not fork.
  (string-replace (path->string p) "\\" "/"))

(define (relative-name root path)
  (slashed (find-relative-path (path->complete-path root) path)))

(define (tree-relative root path)
  ;; Text for messages: relative to the root, always with forward slashes.
  (slashed (find-relative-path (path->complete-path root) (path->complete-path path))))

(define (any-part-skipped? rel)
  (ormap skipped? (string-split rel "/")))

(define (project-files root [limit 800])
  ;; Sorted, relative, forward slashes, capped: a tree is a map, not a search.
  (define root* (path->complete-path root))
  (define found
    (with-handlers ([exn:fail? (lambda (e) '())])
      (find-files (lambda (p)
                    (define r (relative-name root* p))
                    (and (not (any-part-skipped? r))
                         (not (string-prefix? r "../"))))
                  root*)))
  (define names (sort (for/list ([p (in-list found)] #:when (file-exists? p))
                        (relative-name root* p))
                      string<?))
  (if (<= (length names) limit) names (take names limit)))

(define (project-dirs root [limit 800])
  ;; Directories, including the empty ones. A tree that only showed directories
  ;; something lives in would hide a directory the moment it was made.
  (define root* (path->complete-path root))
  (define (walk dir acc)
    (define kids (with-handlers ([exn:fail? (lambda (e) '())]) (directory-list dir)))
    (for/fold ([acc acc]) ([p (in-list kids)])
      ;; directory-list can hand back names relative to the directory, so every
      ;; child is re-built against it before being looked at.
      (define child (build-path dir (file-name-from-path p)))
      (define name (path->string (file-name-from-path child)))
      (cond
        [(and (not (skipped? name))
              (with-handlers ([exn:fail? (lambda (e) #f)]) (directory-exists? child)))
         (walk child (cons (relative-name root* child) acc))]
        [else acc])))
  (define dirs (sort (with-handlers ([exn:fail? (lambda (e) '())]) (walk root* '())) string<?))
  (if (<= (length dirs) limit) dirs (take dirs limit)))

(define (tree-rows root [limit 800])
  ;; Files plus the directories that contain them, and the empty directories
  ;; too. Each row is (list path depth directory?), ordered so a directory
  ;; precedes its contents.
  (define files (project-files root limit))
  (define dirs (project-dirs root limit))
  (define all (sort (remove-duplicates (append dirs files) string=?) string<?))
  (for/list ([p (in-list all)])
    (list p (max 0 (sub1 (length (string-split p "/")))) (and (member p dirs) #t))))

(define (tree-text rows)
  (string-join
   (for/list ([r (in-list rows)])
     (define-values (p depth dir?) (apply values r))
     (define name (last (string-split p "/")))
     (string-append (make-string (* 2 depth) #\space)
                    name
                    (if dir? "/" "")))
   "\n"))

;; ---- changing the tree ----
;;
;; A tree is worth editing only if it can be edited safely. Every operation
;; either happens or says why not, and the ones that remove something are told
;; to remove it in words before they do: the caller passes the confirmation, so
;; no keystroke can delete a file by accident.

(define (tree-absolute root relative)
  ;; A tree path is relative to the project root and uses forward slashes; a
  ;; path like "core/one.rkt" has to survive both. Absolute input is taken as
  ;; given, which is what makes `tree-rename` usable from anywhere.
  (define given (string->path relative))
  (path->complete-path (if (absolute-path? given) given (build-path root given))))

(define (same-path? a b)
  ;; Path equality has to survive "." and a trailing separator, or "the root"
  ;; and "the root" would look different and a delete would go ahead.
  (define (flat p)
    (define s (path->string (simplify-path (path->complete-path p))))
    (cond
      [(regexp-match? #rx"^[A-Za-z]:$" s) (string-append s "\\")]
      [else (string-trim s #rx"[/\\\\]+$")]))
  (string-ci=? (flat a) (flat b)))

(define (tree-new-file! root relative)
  ;; -> path, or (cons 'error message). Parents are made, because a tree with a
  ;; new file in it usually needs the directory first.
  (cond
    [(string=? (string-trim relative) "") (cons 'error "Empty name")]
    [else
     (define path (tree-absolute root relative))
     (cond
       [(file-exists? path) (cons 'error (format "~a is already there" relative))]
       [(directory-exists? path) (cons 'error (format "~a is a directory" relative))]
       [else
        (define parent (path-only path))
        (when (and parent (not (directory-exists? parent))) (make-directory* parent))
        (call-with-output-file path #:exists 'error (lambda (out) (void)))
        path])]))

(define (tree-new-directory! root relative)
  (cond
    [(string=? (string-trim relative) "") (cons 'error "Empty name")]
    [else
     (define path (tree-absolute root relative))
     (cond
       [(file-exists? path) (cons 'error (format "~a is a file" relative))]
       [(directory-exists? path) (cons 'error (format "~a is already there" relative))]
       [else (make-directory* path) path])]))

(define (tree-rename! root from to)
  ;; -> new path, or (cons 'error message). Refusing to overwrite is the point:
  ;; a rename that silently replaces a file is data loss with a friendly name.
  (cond
    [(string=? (string-trim to) "") (cons 'error "Empty name")]
    [else
     (define old (tree-absolute root from))
     (define new (tree-absolute root to))
     (cond
       [(not (or (file-exists? old) (directory-exists? old)))
        (cons 'error (format "~a is not there" from))]
       [(same-path? old new)
        (cons 'error "The name is unchanged")]
       [(or (file-exists? new) (directory-exists? new))
        (cons 'error (format "~a is already there" to))]
       [else
        (define parent (path-only new))
        (when (and parent (not (directory-exists? parent))) (make-directory* parent))
        (rename-file-or-directory old new)
        new])]))

(define (tree-delete! root relative)
  ;; -> path, or (cons 'error message). Only a tree row can be deleted, never the
  ;; project root itself, and a directory goes with everything in it: that is
  ;; what deleting a directory means, so it is said out loud before it happens.
  (cond
    [(string=? (string-trim relative) "") (cons 'error "Empty name")]
    [else
     (define path (tree-absolute root relative))
     (define root* (path->complete-path root))
     (cond
       [(same-path? path root*) (cons 'error "That is the project root")]
       [(file-exists? path) (delete-file path) path]
       [(directory-exists? path) (delete-directory/files path) path]
       [else (cons 'error (format "~a is not there" relative))])]))

(define (error-result? x) (and (pair? x) (eq? (car x) 'error)))
(provide error-result?)





