#lang racket/base
;; The frame: a grid of cells the page renders and nothing else.
;;
;; The core owns the screen the way a terminal program does. Each keystroke
;; renders a full grid here and the diff against the previous grid goes over
;; the bridge, so the page never decides layout, scrolling or widths. That is
;; what keeps the three platforms identical and what makes CJK and emoji
;; widths the core's problem instead of the browser's.

(provide make-screen
         screen-width
         screen-height
         screen-clear!
         screen-put! 
         screen-put-text!
         screen-cell
         screen-runs
         screen-diff
         (struct-out run)
         render-screen
         render-frame
         run->jsexpr)

(require racket/list
         racket/string
         racket/vector
         "buffer.rkt"
         "highlight.rkt"
         "modes.rkt"
         "state.rkt"
         "width.rkt")

;; ---- grid ----

(struct screen (width height rows) #:mutable)

(define (make-screen w h)
  (define rows (for/vector ([i (in-range h)]) (make-vector w (cons #\space 'default))))
  (screen w h rows))

(define (screen-clear! s [attr 'default])
  (define w (screen-width s))
  (for ([row (in-vector (screen-rows s))])
    (vector-fill! row (cons #\space attr))))

(define (screen-put! s y x ch attr)
  ;; A double-width character occupies two cells; the second is a filler so
  ;; later writes cannot land in the middle of it.
  (define w (screen-width s))
  (when (and (>= y 0) (< y (screen-height s)) (>= x 0) (< x w))
    (define row (vector-ref (screen-rows s) y))
    (vector-set! row x (cons ch attr))
    (define cw (char-width ch))
    (when (and (= cw 2) (< (add1 x) w))
      (vector-set! row (add1 x) (cons #\nul attr)))))

(define (screen-cell s y x)
  (cond
    [(or (< y 0) (>= y (screen-height s)) (< x 0) (>= x (screen-width s))) (cons #\space 'default)]
    [else (vector-ref (vector-ref (screen-rows s) y) x)]))

(define (screen-put-text! s y x text attr)
  ;; Writes text cell by cell and returns the next free column.
  (let loop ([i 0] [col x])
    (cond
      [(>= i (string-length text)) col]
      [(char=? (string-ref text i) #\tab)
       (define stop (* 8 (add1 (quotient col 8))))
       (let tab ([c col])
         (if (< c stop)
             (begin (screen-put! s y c #\space attr) (tab (add1 c)))
             (loop (add1 i) stop)))]
      [else
       (define ch (string-ref text i))
       (screen-put! s y col ch attr)
       (loop (add1 i) (+ col (char-width ch)))])))

;; ---- runs ----
;;
;; A run is a horizontal stretch of cells with one attribute. The page gets
;; runs, not cells: a line of plain text is one run, not eighty.

(struct run (y x text attr)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc r port mode)
     (fprintf port "#<run ~a:~a ~s>" (run-y r) (run-x r) (run-text r)))])

(define (screen-runs s)
  (define w (screen-width s))
  (define out '())
  (for ([y (in-range (screen-height s))])
    (define row (vector-ref (screen-rows s) y))
    (define start #f)
    (define text "")
    (define attr #f)
    (define (flush!)
      (when start
        (set! out (cons (run y start text attr) out))))
    (let loop ([x 0])
      (cond
        [(>= x w) (flush!)]
        [else
         (define ch (car (vector-ref row x)))
         (define a (cdr (vector-ref row x)))
         (cond
           [(char=? ch #\nul) (loop (add1 x))]
           [(and start (eq? a attr))
            (set! text (string-append text (string ch)))
            (loop (+ x (max 1 (char-width ch))))]
           [else
            (flush!)
            (set! start x)
            (set! text (string ch))
            (set! attr a)
            (loop (+ x (max 1 (char-width ch))))])])))
  (reverse out))

(define (screen-diff prev cur)
  ;; Runs that changed, ordered by row then column. A cell that only moved its
  ;; attribute changes text too, because the page repaints the whole run.
  (define before (make-hash))
  (for ([r (in-list (screen-runs prev))])
    (hash-set! before (cons (run-y r) (run-x r)) r))
  (for/list ([r (in-list (screen-runs cur))]
             #:unless (equal? (hash-ref before (cons (run-y r) (run-x r)) #f)
                              (run-cons (run-y r) (run-x r) (run-text r) (run-attr r))))
    r))

(define (run-cons y x text attr) (run y x text attr))

;; ---- rendering the editor state ----

(define (digit-count n) (string-length (number->string (max 1 n))))

(define (visual-columns text start)
  ;; Column of every character index in `text`, plus one past the end, so a
  ;; highlighted span can be painted where the tabs actually put it.
  (define out (make-vector (add1 (string-length text)) start))
  (for ([i (in-range (string-length text))])
    (define c (vector-ref out i))
    (vector-set! out (add1 i)
                 (if (char=? (string-ref text i) #\tab)
                     (* 8 (add1 (quotient c 8)))
                     (+ c (char-width (string-ref text i))))))
  out)

(define (render-pane! s rect ed active?)
  (define-values (win x y w h) (apply values rect))
  (define b (window-buffer win))
  (define text-h (max 0 (- h 1)))           ; the last row is this pane's mode line
  (define numbers? (and (editor-option-ref ed 'line-numbers? #f) #t))
  (define digits (digit-count (buffer-line-count b)))
  (define gutter (if numbers? (+ digits 1) 0))
  (define top (window-top win))
  ;; What is on screen is the narrowed range, not the whole buffer: the rows are
  ;; absolute line numbers, so a narrow range is a window onto part of them.
  (define bounds (buffer-bounds b))
  (define first-line (car bounds))
  (define last-line (cdr bounds))
  (define cursor (buffer-point b))
  (define cur-line (car cursor))
  (define cur-col (cdr cursor))

  (for ([row (in-range text-h)])
    (define gy (+ y row))
    (define line (+ top row))
    (cond
      [(and (>= line first-line) (<= line last-line))
       (define raw (buffer-line b line))
       (when numbers?
         (define label (number->string (add1 line)))
         (screen-put-text! s gy (+ x (- digits (string-length label))) label 'gutter))
       (screen-put-text! s gy (+ x gutter) raw 'default)
       ;; Colour is applied over the plain paint, so tabs and wide characters
       ;; are already in place and only the attribute of a span changes.
       (define cols (visual-columns raw (+ x gutter)))
       (define lang (language-for-path (buffer-path b)))
       (for ([span (in-list (highlight-line raw lang))])
         (define-values (from to attr) (apply values span))
         (screen-put-text! s gy (vector-ref cols from) (substring raw from to) attr))
       (define visual-col (vector-ref cols (min cur-col (string-length raw))))
       (when (and active? (= line cur-line))
         (define ch (if (< cur-col (string-length raw)) (string-ref raw cur-col) #\space))
         ;; A tab is already painted as spaces; the cursor must not repaint it
         ;; as a control character.
         (screen-put! s gy visual-col (if (char=? ch #\tab) #\space ch) 'cursor))]
      [else
       ;; Vim's end-of-buffer marker sits at the first text column.
       (screen-put-text! s gy (+ x gutter) "~" 'gutter)]))

  ;; Mode line: name, mode, modified marker, position.
  (define name (buffer-display-name* b))
  (define mode (let ([m (editor-option-ref ed 'major-mode #f)])
                 (if m (major-mode-label* m) "Fundamental")))
  ;; What is on beside the major mode: a minor mode that is on says so, because
  ;; a key that suddenly means something else has to be visible.
  (define lighters
    (for/list ([m (in-list (editor-option-ref ed 'active-minor-modes '()))]
               #:when (minor-mode-lighter m))
      (minor-mode-lighter m)))
  (define mode+ (if (null? lighters) mode (string-append mode " " (string-join lighters " "))))
  (define mod (if (buffer-modified? b) " *" " -"))
  ;; A narrowed buffer says so, because a reader who cannot see the rest of the
  ;; file needs to know why.
  (define narrow (if (buffer-narrow? b) " Narrow" ""))
  (define pos (format " ~a:~a " (add1 cur-line) (add1 cur-col)))
  ;; With several panes the active one is marked, because the cursor alone is
  ;; not enough when two panes show the same file.
  (define mark (if (eq? (length (editor-windows ed)) 1) " " (if active? "* " "  ")))
  (define status (string-append mark name "  " mode+ mod narrow " " (if (buffer-path b) (path->string (buffer-path b)) "[no file]") pos))
  (define my (- (+ y h) 1))
  (screen-put-text! s my x status 'mode-line)
  (for ([cx (in-range (+ x (string-length status)) (+ x w))])
    (screen-put! s my cx #\space 'mode-line))
  (void))

(define (render-screen ed [prev #f])
  ;; Builds the full grid for the current editor state. `prev` only decides
  ;; the size, so a resize repaints everything.
  (define w (editor-width ed))
  (define h (editor-height ed))
  (define s (make-screen w h))
  (define active (editor-cur-window ed))
  ;; The bottom row is the echo area for the whole frame; everything above it
  ;; is divided between the panes.
  (for ([rect (in-list (pane-rects (editor-layout ed) 0 0 w (max 2 (- h 1))))])
    (render-pane! s rect ed (eq? (car rect) active)))

  ;; Echo area or minibuffer.
  (define echo
    (cond
      [(editor-mini-active? ed) (string-append (or (and (editor-mini ed) (minibuffer-prompt (editor-mini ed))) "") (editor-mini-text ed))]
      [(and (editor-msg ed) (not (string=? (editor-msg ed) ""))) (editor-msg ed)]
      [else ""]))
  (screen-put-text! s (sub1 h) 0 echo 'echo)
  s)

;; Small shims so frame.rkt does not need editor.rkt (which requires it for
;; the CLI): the caller passes the accessors it already has.
(define (buffer-display-name* b)
  (or (and (buffer-path b) (path->string (buffer-path b))) (buffer-name b)))

(define (major-mode-label* m) (major-mode-label m))

(define (render-frame ed [prev #f])
  (hasheq 'width (editor-width ed)
          'height (editor-height ed)
          'cursor (hasheq 'line (car (buffer-point (editor-current-buffer ed)))
                          'col (cdr (buffer-point (editor-current-buffer ed)))
                          'mode (symbol->string (vim-state-mode (editor-vim ed))))
          ;; The page draws runs and nothing else, so panes are reported for
          ;; tests and for anything that wants to know where the split is, not
          ;; because the page needs to lay them out.
          'panes (for/list ([rect (in-list (pane-rects (editor-layout ed) 0 0 (editor-width ed)
                                                       (max 2 (- (editor-height ed) 1))))])
                   (hasheq 'x (list-ref rect 1)
                           'y (list-ref rect 2)
                           'width (list-ref rect 3)
                           'height (list-ref rect 4)
                           'active (eq? (car rect) (editor-cur-window ed))
                           'buffer (buffer-name (window-buffer (car rect)))))
          'runs (for/list ([r (in-list (frame-runs prev (render-screen ed)))])
                  (run->jsexpr r))))

(define (frame-runs prev cur)
  ;; The first frame has nothing to compare against.
  (if prev (screen-diff prev cur) (screen-runs cur)))

(define (run->jsexpr r)
  (hasheq 'y (run-y r) 'x (run-x r) 'text (run-text r) 'attr (symbol->string (run-attr r))))






