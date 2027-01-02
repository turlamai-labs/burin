#lang racket/base
;; The buffer: the text a user edits, and the only place the text lives.
;;
;; A buffer is a vector of lines (never empty: an empty file is one empty
;; line), a point, a mark, and undo history. Columns count characters inside
;; a line, so a CJK character is one column for editing and two cells only
;; when rendered (see core/width.rkt).
;;
;; Lines are immutable strings, so an undo snapshot is a vector copy of
;; pointers and costs one machine word per line.

(provide
 (struct-out buffer)
 make-buffer
 buffer-line-count buffer-line buffer-line-length
 buffer-point buffer-point-line buffer-point-col buffer-point-set! buffer-point-clamp!
 buffer-mark buffer-mark-set! buffer-mark-clear!
 buffer-region pos<=? pos<?
 buffer-modified? buffer-modified-set!
 buffer-name buffer-path buffer-path-set!
 buffer-text buffer-text-range buffer-length
 buffer-position->index buffer-index->position buffer-line-start-index
 buffer-insert! buffer-delete! buffer-delete-region! buffer-replace-region!
 buffer-insert-lines! buffer-join-lines!
 buffer-goto! buffer-goto-line! buffer-goto-line-end! buffer-goto-buffer-end!
 buffer-snapshot buffer-restore!
 buffer-undo! buffer-redo! buffer-undoable? buffer-redoable?
 buffer-group buffer-group-begin! buffer-group-end! buffer-grouping?
 buffer-narrow? buffer-narrow-set! buffer-bounds
 buffer-line-number-width
 char-class word-char?)

(require racket/list
         racket/string
         racket/vector)

;; ---- structure ----

(struct buffer (lines      ; (vectorof string), mutable
                pnt        ; (cons line col)
                mrk        ; (cons line col) or #f
                modified?  ; boolean
                path       ; path or #f
                name       ; string shown in the mode line
                undo       ; (listof snapshot)
                redo       ; (listof snapshot)
                grp        ; #f or (cons key (listof snapshot)) while grouping
                narrow     ; #f or (cons first-line last-line)
                line-numbers?) ; cached by the line-numbers minor mode
  #:mutable
  #:transparent)

;; A snapshot is everything undo has to put back. Lines are shared.
(struct snapshot (lines pnt mrk modified?))

;; ---- construction ----

(define (split-lines text)
  ;; Split on newlines, keeping empty segments (an empty file is one empty
  ;; line, a trailing newline opens a new line) and folding CRLF.
  (define n (string-length text))
  (let loop ([start 0] [i 0] [acc '()])
    (cond
      [(= i n) (reverse (cons (substring text start i) acc))]
      [(char=? (string-ref text i) #\newline)
       (loop (add1 i) (add1 i) (cons (substring text start i) acc))]
      [(and (char=? (string-ref text i) #\return)
            (< (add1 i) n)
            (char=? (string-ref text (add1 i)) #\newline))
       (loop (+ i 2) (+ i 2) (cons (substring text start i) acc))]
      [else (loop start (add1 i) acc)])))

(define (make-buffer [text ""] #:name [name "*scratch*"] #:path [path #f])
  (buffer (list->vector (split-lines text))
          (cons 0 0)
          #f
          #f
          path
          name
          '()
          '()
          #f
          #f
          #f))

(define (buffer-line-count b) (vector-length (buffer-lines b)))

(define (check-line b line)
  (define n (buffer-line-count b))
  (unless (and (exact-nonnegative-integer? line) (< line n))
    (raise-arguments-error 'buffer "line out of range" 'line line 'count n))
  line)

(define (buffer-line b line) (vector-ref (buffer-lines b) (check-line b line)))
(define (buffer-line-length b line) (string-length (buffer-line b line)))

(define (buffer-point b) (buffer-pnt b))
(define (buffer-modified-set! b v) (set-buffer-modified?! b v))
(define (buffer-path-set! b v) (set-buffer-path! b v))
(define (buffer-point-line b) (car (buffer-pnt b)))
(define (buffer-point-col b) (cdr (buffer-pnt b)))
(define (buffer-mark b) (buffer-mrk b))

(define (buffer-point-set! b line col)
  ;; A narrowed buffer is a buffer whose point may not leave the range: that is
  ;; what narrowing means, and it is why the clamp lives here rather than in
  ;; every command. Edits set point through `set-buffer-pnt!` and are unaffected.
  (define bounds (buffer-bounds b))
  (define line* (min (max line (car bounds)) (cdr bounds)))
  (check-line b line*)
  (set-buffer-pnt! b (cons line* (min (max 0 col) (buffer-line-length b line*)))))

(define (buffer-point-clamp! b)
  (define p (buffer-pnt b))
  (buffer-point-set! b (min (car p) (sub1 (buffer-line-count b))) (cdr p)))

(define (buffer-goto! b line col) (buffer-point-set! b line col))
(define (buffer-goto-line! b line) (buffer-point-set! b line 0))
(define (buffer-goto-line-end! b line) (buffer-point-set! b line (buffer-line-length b line)))

(define (buffer-goto-buffer-end! b)
  (define line (sub1 (buffer-line-count b)))
  (buffer-point-set! b line (buffer-line-length b line)))

;; ---- marks and region ----

(define (buffer-mark-set! b line col)
  (check-line b line)
  (set-buffer-mrk! b (cons line (min (max 0 col) (buffer-line-length b line)))))

(define (buffer-mark-clear! b) (set-buffer-mrk! b #f))

(define (pos<=? a b)
  (or (< (car a) (car b)) (and (= (car a) (car b)) (<= (cdr a) (cdr b)))))

(define (pos<? a b)
  (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))

(define (buffer-region b)
  ;; Ordered (start . end) of the active region, or #f.
  (define m (buffer-mrk b))
  (and m
       (if (pos<=? m (buffer-pnt b))
           (cons m (buffer-pnt b))
           (cons (buffer-pnt b) m))))

;; ---- index conversions ----

(define (buffer-line-start-index b line)
  (for/sum ([i (in-range line)])
    (add1 (string-length (buffer-line b i)))))

(define (buffer-position->index b pos)
  (+ (buffer-line-start-index b (car pos)) (cdr pos)))

(define (buffer-length b)
  (define last (sub1 (buffer-line-count b)))
  (+ (buffer-line-start-index b last) (buffer-line-length b last)))

(define (buffer-index->position b index)
  (define limit (max 0 (min index (buffer-length b))))
  (let loop ([line 0] [rest limit])
    (define len (buffer-line-length b line))
    (cond
      [(<= rest len) (cons line rest)]
      [(= line (sub1 (buffer-line-count b))) (cons line len)]
      [else (loop (add1 line) (sub1 (- rest len)))])))

(define (buffer-text b)
  (string-join (vector->list (buffer-lines b)) "\n"))

(define (buffer-text-range b start end)
  (define text (buffer-text b))
  (substring text (min start (string-length text)) (min end (string-length text))))

;; ---- undo ----

(define undo-limit 500)

(define (buffer-snapshot b)
  (snapshot (vector-copy (buffer-lines b)) (buffer-pnt b) (buffer-mrk b) (buffer-modified? b)))

(define (buffer-restore! b s)
  (set-buffer-lines! b (vector-copy (snapshot-lines s)))
  (set-buffer-pnt! b (snapshot-pnt s))
  (set-buffer-mrk! b (snapshot-mrk s))
  (set-buffer-modified?! b (snapshot-modified? s)))

(define (record! b key)
  ;; One undo unit. Edits inside buffer-group share the group's key so a run
  ;; of typing undoes as one step.
  (define g (buffer-grp b))
  (cond
    [g
     ;; Inside an undo unit the only snapshot that matters is the state before
     ;; the unit's first edit. Later edits join it whatever key they carry —
     ;; a delete followed by an insert is one change to the reader — and none of
     ;; them may replace that first snapshot with a half-done state.
     (when (null? (cdr g))
       (set-buffer-grp! b (cons (car g) (list (buffer-snapshot b)))))]
    [else
     (define u (buffer-undo b))
     (set-buffer-undo! b (cons (buffer-snapshot b)
                               (if (>= (length u) undo-limit) (drop-right u 1) u)))
     (set-buffer-redo! b '())
     (set-buffer-modified?! b #t)]))

(define (buffer-group-begin! b key)
  ;; Open an undo unit. Later edits at the same key join it.
  (unless (buffer-grp b)
    (set-buffer-grp! b (cons key '()))))

(define (buffer-grouping? b) (and (buffer-grp b) #t))

(define (buffer-group-end! b)
  ;; Close the open unit, keeping the oldest snapshot (the state before the
  ;; first edit) so the whole run undoes in one step.
  (define g (buffer-grp b))
  (when g
    (set-buffer-grp! b #f)
    (define snaps (cdr g))
    (unless (null? snaps)
      (define u (buffer-undo b))
      (set-buffer-undo! b (cons (last snaps)
                                (if (>= (length u) undo-limit) (drop-right u 1) u)))
      (set-buffer-redo! b '())
      (set-buffer-modified?! b #t))))

(define (buffer-group b key thunk)
  ;; Coalesce every edit thunk makes into one undo entry.
  (define outer (buffer-grp b))
  (unless outer (buffer-group-begin! b key))
  (dynamic-wind
    void
    thunk
    (lambda () (unless outer (buffer-group-end! b)))))

(define (buffer-undoable? b) (and (pair? (buffer-undo b)) #t))
(define (buffer-redoable? b) (and (pair? (buffer-redo b)) #t))

(define (buffer-undo! b)
  (define u (buffer-undo b))
  (and (pair? u)
       (begin
         (set-buffer-redo! b (cons (buffer-snapshot b) (buffer-redo b)))
         (buffer-restore! b (car u))
         (set-buffer-undo! b (cdr u))
         (set-buffer-grp! b #f)
         (set-buffer-modified?! b #t)
         #t)))

(define (buffer-redo! b)
  (define r (buffer-redo b))
  (and (pair? r)
       (begin
         (set-buffer-undo! b (cons (buffer-snapshot b) (buffer-undo b)))
         (buffer-restore! b (car r))
         (set-buffer-redo! b (cdr r))
         (set-buffer-grp! b #f)
         (set-buffer-modified?! b #t)
         #t)))

;; ---- editing ----

(define (buffer-insert! b line col text)
  ;; Insert text at (line . col); newlines split lines. Returns the position
  ;; just after the inserted text.
  (record! b 'insert)
  (define parts (split-lines text))
  (define lines (buffer-lines b))
  (cond
    [(= (length parts) 1)
     (define old (vector-ref lines line))
     (define c (min (max 0 col) (string-length old)))
     (vector-set! lines line (string-append (substring old 0 c) text (substring old c)))
     (define p (cons line (+ c (string-length text))))
     (set-buffer-pnt! b p)
     p]
    [else
     (define old (vector-ref lines line))
     (define c (min (max 0 col) (string-length old)))
     (define head (substring old 0 c))
     (define tail (substring old c))
     (define first-part (car parts))
     (define last-part (last parts))
     (define middle (take (cdr parts) (- (length parts) 2)))
     (set-buffer-lines!
      b (list->vector
         (append (for/list ([l (in-range 0 line)]) (vector-ref lines l))
                 (list (string-append head first-part))
                 middle
                 (list (string-append last-part tail))
                 (for/list ([l (in-range (add1 line) (vector-length lines))]) (vector-ref lines l)))))
     (define end-line (+ line (sub1 (length parts))))
     (define end-col (string-length last-part))
     (set-buffer-pnt! b (cons end-line end-col))
     (cons end-line end-col)]))

(define (buffer-insert-lines! b line lines-to-add)
  ;; Insert whole lines after `line`, leaving point alone.
  (record! b 'insert)
  (define lines (buffer-lines b))
  (set-buffer-lines!
   b (list->vector
      (append (for/list ([i (in-range 0 (add1 line))]) (vector-ref lines i))
              lines-to-add
              (for/list ([i (in-range (add1 line) (vector-length lines))]) (vector-ref lines i)))))
  (void))

(define (buffer-delete! b line col count)
  ;; Delete count characters from (line . col) inside that line only.
  (when (positive? count)
    (record! b 'delete)
    (define lines (buffer-lines b))
    (define old (vector-ref lines line))
    (define c (min (max 0 col) (string-length old)))
    (define n (min count (- (string-length old) c)))
    (vector-set! lines line (string-append (substring old 0 c) (substring old (+ c n))))
    (set-buffer-pnt! b (cons line c))
    #t))

(define (buffer-delete-region! b start end)
  ;; Delete everything between two positions; joint lines merge.
  (when (pos<? start end)
    (record! b 'delete)
    (define lines (buffer-lines b))
    (define sl (car start)) (define sc (cdr start))
    (define el (car end)) (define ec (cdr end))
    (cond
      [(= sl el)
       (define old (vector-ref lines sl))
       (vector-set! lines sl
                    (string-append (substring old 0 (min sc (string-length old)))
                                   (substring old (min ec (string-length old)))))
       (set-buffer-pnt! b (cons sl sc))]
      [else
       (define head (substring (vector-ref lines sl) 0 (min sc (string-length (vector-ref lines sl)))))
       (define tail (substring (vector-ref lines el) (min ec (string-length (vector-ref lines el)))))
       (set-buffer-lines!
        b (list->vector
           (append (for/list ([i (in-range 0 sl)]) (vector-ref lines i))
                   (list (string-append head tail))
                   (for/list ([i (in-range (add1 el) (vector-length lines))]) (vector-ref lines i)))))
       (set-buffer-pnt! b (cons sl sc))])
    #t))

(define (buffer-replace-region! b start end text)
  (buffer-delete-region! b start end)
  (buffer-insert! b (car start) (cdr start) text))

(define (buffer-join-lines! b line)
  ;; Join `line` with the next line (backspace at column 0).
  (when (< line (sub1 (buffer-line-count b)))
    (record! b 'delete)
    (define lines (buffer-lines b))
    (define col (string-length (vector-ref lines line)))
    (vector-set! lines line (string-append (vector-ref lines line) (vector-ref lines (add1 line))))
    (set-buffer-lines!
     b (list->vector
        (append (for/list ([i (in-range 0 (add1 line))]) (vector-ref lines i))
                (for/list ([i (in-range (+ line 2) (vector-length lines))]) (vector-ref lines i)))))
    (set-buffer-pnt! b (cons line col))
    #t))

;; ---- narrowing ----

(define (buffer-narrow? b) (and (buffer-narrow b) #t))
(define (buffer-narrow-set! b range) (set-buffer-narrow! b range))

(define (buffer-bounds b)
  ;; The lines this buffer will let point be on: the whole file, or the narrow
  ;; range, made safe against an edit that took lines away underneath it.
  (define last-line (sub1 (buffer-line-count b)))
  (define narrow (buffer-narrow b))
  (cond
    [(not narrow) (cons 0 last-line)]
    [else
     (define first (min (max 0 (car narrow)) last-line))
     (define last (min (max first (cdr narrow)) last-line))
     (cons first last)]))

(define (buffer-line-number-width b)
  (string-length (number->string (max 1 (buffer-line-count b)))))

;; ---- character classes, shared by motions and word ops ----

(define (char-class ch)
  (cond
    [(char-whitespace? ch) 'space]
    [(or (char-alphabetic? ch) (char-numeric? ch) (eqv? ch #\_)) 'word]
    [else 'punct]))

(define (word-char? ch) (eq? (char-class ch) 'word))



