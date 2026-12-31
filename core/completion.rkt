#lang racket/base
;; Completion: the part that can be tested without an editor.
;;
;; A minibuffer completion is two questions — does this prefix have one
;; obvious answer, or several? — and one filesystem question. Nothing else
;; about it is stateful, so it lives here and the editor only supplies the
;; candidate list.

(provide sort-strings
         matching-candidates
         common-prefix
         complete-text
         path-candidates
         path-directory-part)

(require racket/file
         racket/list
         racket/path
         racket/string)

(define (sort-strings strs)
  (sort (remove-duplicates strs) string<?))

(define (matching-candidates prefix candidates)
  ;; Case-insensitive prefix match: M-x SAV<TAB> completes save-buffer.
  (define p (string-foldcase prefix))
  (for/list ([c (in-list candidates)]
             #:when (string-prefix? (string-foldcase c) p))
    c))

(define (common-prefix strs)
  (cond
    [(null? strs) ""]
    [else
     (let loop ([i 0])
       (define (char-at s)
         (and (< i (string-length s)) (string-ref s i)))
       (define first-char (char-at (car strs)))
       (cond
         [(or (not first-char)
              (for/or ([s (in-list (cdr strs))]) (not (char=? first-char (or (char-at s) #\nul)))))
          (substring (car strs) 0 i)]
         [else (loop (add1 i))]))]))

;; How much of the completion to accept. Three answers: the text the caret
;; should now hold, whether that finished the word, and how many candidates
;; were in play so the caller can say so.
(define (complete-text text candidates)
  (define hits (matching-candidates text candidates))
  (cond
    [(null? hits) (values text #f 0)]
    [(and (= 1 (length hits)) (not (string=? text (car hits))))
     (values (car hits) #t 1)]
    [else
     (define shared (common-prefix hits))
     (values (if (> (string-length shared) (string-length text)) shared text)
             (and (= 1 (length hits)) #t)
             (length hits))]))

;; ---- paths ----
;;
;; A path completion completes the file name, keeping the directory the user
;; already typed. `~` is expanded for the listing and put back in the answer.

(define (tilde-expand s)
  (define home (find-system-path 'home-dir))
  (cond
    [(string=? s "~") (path->string home)]
    [(string-prefix? s "~/") (path->string (build-path home (substring s 2)))]
    [else s]))

(define (tilde-contract s text)
  ;; If the user typed `~`, keep the answer in that form.
  (define home (path->string (find-system-path 'home-dir)))
  (cond
    [(string-prefix? text "~")
     (if (string-prefix? s home) (string-append "~" (substring s (string-length home))) s)]
    [else s]))

(define (path-directory-part s)
  ;; The part of `s` up to and including the last separator; "" if none.
  (define i (let loop ([i (sub1 (string-length s))])
              (cond [(< i 0) #f]
                    [(memv (string-ref s i) '(#\/ #\\)) i]
                    [else (loop (sub1 i))])))
  (and i (substring s 0 (add1 i))))

(define (path-candidates typed)
  (define expanded (tilde-expand typed))
  (define dir (or (path-directory-part expanded) ""))
  (define stem (if (string=? dir "") expanded (substring expanded (string-length dir))))
  (define listing-dir (if (string=? dir "") (current-directory) (string->path dir)))
  (cond
    [(not (directory-exists? listing-dir)) '()]
    [else
     (define names
       (for/list ([p (in-list (sort (map path->string (directory-list listing-dir)) string<?))])
         (define full (build-path listing-dir p))
         (define shown (if (directory-exists? full) (string-append p "/") p))
         (tilde-contract (string-append dir shown) typed)))
     (matching-candidates (tilde-contract expanded typed) names)]))
