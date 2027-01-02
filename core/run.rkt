#lang racket/base
;; Running a command the user asked for: one helper, and one parser for the
;; "file:line: message" lines that compilers, linters and test runners print.
;;
;; The editor does not invent a shell. A command line is split the way a person
;; would read it — whitespace, double quotes grouping — and the program is run
;; directly, so what runs here is what runs in a terminal, and nothing else.

(provide split-command-line
         run-capture
         parse-diagnostics
         default-build-command
         diagnostic-line)

(require racket/list
         racket/path
         racket/port
         racket/string
         racket/system)
(define (split-command-line line)
  ;; -> (list word ...) or '() for an empty line.
  (define words (make-vector 8 '()))
  (define n 0)
  (define current (open-output-string))
  (define have? #f)
  (define (flush!)
    (when have?
      (vector-set! words n (get-output-string current))
      (set! n (add1 n))
      (set! current (open-output-string))
      (set! have? #f)))
  (define quoted? #f)
  (for ([c (in-string line)])
    (cond
      [(char=? c #\") (set! quoted? (not quoted?)) (set! have? #t)]
      [(and (not quoted?) (or (char=? c #\space) (char=? c #\tab))) (flush!)]
      [else (write-char c current) (set! have? #t)]))
  (flush!)
  (for/list ([i (in-range n)]) (vector-ref words i)))

(define (run-capture command [dir (current-directory)])
  ;; -> (hash 'exit code 'stdout text 'stderr text) or (hash 'error message).
  ;; The child inherits the current ports, so the two streams are collected into
  ;; string ports and never interleave with the editor's own console.
  (define words (if (string? command) (split-command-line command) command))
  (cond
    [(null? words) (hasheq 'error "No command")]
    [else
     (define exe (find-executable-path (car words)))
     (cond
       [(not exe) (hasheq 'error (format "Command not found: ~a" (car words)))]
       [else
        (define out (open-output-string))
        (define err (open-output-string))
        (define code
          (parameterize ([current-directory dir]
                         [current-output-port out]
                         [current-error-port err])
            (apply system*/exit-code exe (cdr words))))
        (hasheq 'exit code
                'stdout (get-output-string out)
                'stderr (get-output-string err))])]))

;; A path may hold colons (a drive letter, a URL-ish name), so the path is the
;; greedy group and the numbers after it are the position.
(define with-column-rx #rx"^(.+):([0-9]+):([0-9]+):(.*)$")
(define line-only-rx #rx"^(.+):([0-9]+):(.*)$")

(define (parse-diagnostics text [dir (current-directory)])
  ;; -> (list (list path line column message) ...), in the order printed.
  ;; A line only counts when it names a file that is there: "note: 3: ..." is not
  ;; a place you can go, and pretending otherwise would make M-g n useless.
  (define (exists? p) (file-exists? (if (absolute-path? p) p (build-path dir p))))
  (filter values
          (for/list ([line (in-list (string-split text "\n"))]
                     #:unless (string=? (string-trim line) ""))
    (define trimmed (string-trim line))
    (define with-col (regexp-match with-column-rx trimmed))
    (define no-col (and (not with-col) (regexp-match line-only-rx trimmed)))
    (cond
      [(and with-col (exists? (cadr with-col)))
       (list (cadr with-col) (string->number (caddr with-col))
             (string->number (cadddr with-col)) (string-trim (list-ref with-col 4)))]
      [(and no-col (exists? (cadr no-col)))
       (list (cadr no-col) (string->number (caddr no-col)) 0 (string-trim (cadddr no-col)))]
      [else #f]))))

(define (diagnostic-line d)
  (format "~a:~a:~a: ~a" (car d) (cadr d) (caddr d) (cadddr d)))

(define (default-build-command [dir (current-directory)])
  ;; What to offer in the minibuffer: the project's own answer, if it has one.
  (define (has? name) (file-exists? (build-path dir name)))
  (cond
    [(has? "Makefile") "make"]
    [(has? "makefile") "make"]
    [(has? "package.json") "npm test"]
    [(has? "main.rkt") "raco make main.rkt"]
    [else #f]))
