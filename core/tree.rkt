#lang racket/base
;; The project tree: which files a project has, indented by depth.
;;
;; The editor renders the result as a buffer and does nothing else with it, so
;; the whole thing is a pure function from a directory to lines.

(provide project-files
         tree-rows
         tree-text)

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

(define (tree-rows root [limit 800])
  ;; Files plus the directories that contain them. Each row is
  ;; (list path depth directory?), ordered so a directory precedes its contents.
  (define files (project-files root limit))
  (define dirs
    (sort (remove-duplicates
           (for/list ([f (in-list files)]
                      #:when (> (length (string-split f "/")) 1))
             (string-join (drop-right (string-split f "/") 1) "/")))
          string<?))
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
