#lang racket/base
;; Editor state, kept in one place so the modal engine, the command layer and
;; the renderer can all reach it without depending on each other.

(provide (struct-out editor)
         (struct-out vim-state)
         (struct-out minibuffer)
         (struct-out window)
         make-editor
         editor-current-buffer
         editor-cur
         set-editor-cur!
         editor-top
         set-editor-top!
         editor-windows
         pane-rects
         editor-panes
         editor-active-pane
         editor-split-window!
         editor-other-window!
         editor-delete-window!
         editor-delete-other-windows!
         editor-resize-window!
         editor-echo
         editor-kill!
         editor-kill-ring-head
         editor-kill-ring-ref
         editor-kill-ring-length
         editor-register-ref
         editor-register-set!
         editor-option-ref
         editor-option-set!
         editor-hook-add!
         editor-hook-remove!
         editor-run-hook!
         editor-keymaps
         editor-clear-pending!
         editor-minibuffer-start!
         editor-minibuffer-cancel!
         editor-minibuffer-accept!
         editor-mini-active?
         minibuffer-complete-hook
         minibuffer-change-hook
         minibuffer-cancel-hook
         editor-scratch-name)

(require racket/list
         "buffer.rkt"
         "keymap.rkt"
         "modes.rkt")

;; ---- modal state ----

(struct vim-state (mode          ; 'normal 'insert 'visual 'visual-line
                   count         ; #f or exact positive number
                   op            ; #f or 'delete 'change 'yank 'indent ...
                   op-count      ; count saved when the operator was typed
                   pending       ; #f or 'g 'f 't 'F 'T '"' 'i 'a 'r 'm
                   pending-char  ; #f or character for f/t/r
                   register      ; #f or character
                   textobj       ; #f or 'inner 'around
                   last-find     ; #f or (cons char 'forward/'backward/'till/'till-back)
                   insert-start  ; point where insert mode began, for repeat
                   visual-anchor) ; position where the selection began
  #:mutable
  #:transparent)

;; ---- minibuffer ----

(struct minibuffer (prompt handler kind initial) #:transparent)
;; kind: 'ex for ":" commands, 'search for "/", 'command for M-x, 'buffer for
;; switch-buffer, 'file for find-file and write-file, 'read for anything else.
;; It is what TAB completes against, so the kind is part of the interface.

;; Completion needs the editor's candidate lists, which live above this module;
;; the key handler calls this hook and the command layer installs it.
(define minibuffer-complete-hook (make-parameter #f))

;; Two more hooks for the same reason: incremental search has to react to every
;; keystroke and to a cancel, and both happen here, below the command layer.
(define minibuffer-change-hook (make-parameter #f))
(define minibuffer-cancel-hook (make-parameter #f))

;; ---- editor ----

;; A window is what a pane shows: a buffer and the first line scrolled into
;; view. Point lives in the buffer, not here, because every command in the
;; editor moves point through the buffer interface.
(struct window (buffer top) #:mutable #:transparent)

;; Windows form a tree: a leaf is a window, ('h kid ...) puts children side by
;; side, ('v kid ...) stacks them. A kid is a weight and a node, so a split can
;; be resized without rebuilding the tree; equal weights divide their rectangle
;; evenly, which is what a fresh split gets.
(define (window-kid node [weight 1]) (cons weight node))
(define (kid-weight kid) (car kid))
(define (kid-node kid) (cdr kid))

(define (window-tree? x)
  (or (window? x)
      (and (pair? x)
           (memq (car x) '(h v))
           (andmap (lambda (kid)
                     (and (pair? kid) (real? (car kid)) (window-tree? (cdr kid))))
                   (cdr x)))))

(define (window-tree-windows t)
  (cond [(window? t) (list t)]
        [else (append* (map (lambda (kid) (window-tree-windows (kid-node kid))) (cdr t)))]))

(struct editor (buffers        ; (listof buffer), most recent first
                layout         ; window tree
                cur-window     ; the active window
                kill           ; kill ring, (listof string)
                registers      ; hash char -> string
                msg            ; echo area text, #f to clear
                mini           ; #f or minibuffer
                mini-text      ; string being typed in the minibuffer
                mini-pt        ; caret index into mini-text
                width          ; cells
                height         ; rows, including mode line and echo area
                keys           ; pending key specs, reversed
                vim            ; vim-state
                options        ; hash symbol -> value
                hooks          ; hash symbol -> (listof procedure)
                last-cmd       ; symbol or #f
                scratch-count) ; for *scratch* naming
  #:mutable
  #:transparent)

(define (make-editor [buf (make-buffer "")] #:width [w 100] #:height [h 30])
  (define win (window buf 0))
  (editor (list buf)
          win
          win
          '()
          (make-hasheq)
          #f
          #f
          ""
          0
          w
          h
          '()
          (vim-state 'normal #f #f #f #f #f #f #f #f #f #f)
          (make-hasheq (list (cons 'tab-width 4)
                             (cons 'indent-width 2)
                             (cons 'scroll-margin 3)
                             (cons 'line-numbers? #f)
                             (cons 'cursor-line? #t)))
          (make-hasheq)
          #f
          0))

(define (editor-current-buffer ed) (window-buffer (editor-cur-window ed)))

;; These four read and write the active window, so the rest of the editor never
;; has to know that windows exist.
(define (editor-cur ed) (editor-current-buffer ed))
(define (set-editor-cur! ed b) (set-window-buffer! (editor-cur-window ed) b))
(define (editor-top ed) (window-top (editor-cur-window ed)))
(define (set-editor-top! ed n) (set-window-top! (editor-cur-window ed) n))

(define (editor-windows ed) (window-tree-windows (editor-layout ed)))

;; ---- panes ----
;;
;; A pane is the rectangle one window occupies. Splits divide their rectangle in
;; proportion to their kids' weights, keeping one blank column between side-by-
;; side panes so the boundary is visible without a border glyph. Vertical
;; neighbours are already separated by their mode lines.

(define (share total weights)
  ;; -> (listof exact-nonnegative-integer), at least 1 each, summing to total.
  ;; Largest remainder, so equal weights give exactly the even split: the extra
  ;; cell of an odd rectangle goes to the first pane.
  (define n (length weights))
  (cond
    [(zero? n) '()]
    [(<= total n) (for/list ([i (in-range n)]) (if (< i total) 1 0))]
    [else
     (define sum (apply + weights))
     (define exact (for/list ([wt (in-list weights)]) (* total (/ wt sum))))
     (define base (for/list ([x (in-list exact)]) (max 1 (inexact->exact (floor x)))))
     (define target (- total (apply + base)))
     (cond
       [(< target 0)
        ;; Every pane claimed at least one cell and there are more claims than
        ;; cells: take cells back from the widest claims first.
        (define order (sort (for/list ([i (in-range n)]) i)
                            > #:key (lambda (i) (list-ref base i))))
        (for/fold ([sizes base]) ([i (in-list order)])
          (if (and (> (apply + sizes) total) (> (list-ref sizes i) 1))
              (list-set sizes i (sub1 (list-ref sizes i)))
              sizes))]
       [else
        ;; The remainder goes to the largest fractions.
        (define order (sort (for/list ([i (in-naturals)] [x (in-list exact)])
                              (cons i (- x (floor x))))
                            > #:key cdr))
        (for/fold ([sizes base]) ([k (in-range target)])
          (define i (car (list-ref order (modulo k n))))
          (list-set sizes i (add1 (list-ref sizes i))))])]))

(define (pane-rects tree x y w h)
  (cond
    [(window? tree) (list (list tree x y (max 1 w) (max 2 h)))]
    [else
     (define dir (car tree))
     (define kids (cdr tree))
     (define n (length kids))
     (define gap (if (eq? dir 'h) 1 0))
     (cond
       [(zero? n) '()]
       [else
        (define total (max 0 (if (eq? dir 'h) (- w (* (sub1 n) gap)) h)))
        (define sizes (share total (map kid-weight kids)))
        (let loop ([ks kids] [ss sizes] [pos (if (eq? dir 'h) x y)] [out '()])
          (cond
            [(empty? ks) (reverse out)]
            [else
             (define size (car ss))
             (define sub (if (eq? dir 'h)
                             (pane-rects (kid-node (car ks)) pos y size h)
                             (pane-rects (kid-node (car ks)) x pos w size)))
             (loop (cdr ks)
                   (cdr ss)
                   (+ pos size (if (eq? dir 'h) gap 0))
                   (append (reverse sub) out))]))])]))

(define (editor-panes ed)
  (pane-rects (editor-layout ed) 0 0 (editor-width ed)
              (max 2 (- (editor-height ed) 1))))

(define (editor-active-pane ed)
  (define w (editor-cur-window ed))
  (or (findf (lambda (r) (eq? (car r) w)) (editor-panes ed))
      (list w 0 0 (editor-width ed) (max 2 (- (editor-height ed) 1)))))

;; ---- window commands ----
;;
;; Splitting duplicates the current window rather than making an empty one:
;; showing the same buffer twice is what makes a split immediately useful, and
;; the new window can be pointed somewhere else with the usual commands.

(define (editor-split-window! ed direction)
  (define w (editor-cur-window ed))
  (define twin (window (window-buffer w) (window-top w)))
  (define tag (if (eq? direction 'h) 'h 'v))
  (define (walk node)
    ;; -> a node: the same rectangle with w replaced by w and its twin.
    (cond
      [(eq? node w) (list tag (window-kid w) (window-kid twin))]
      [(window? node) node]
      [else
       ;; A kid that is a split of the same direction is spread into this one
       ;; instead of nesting, and the weights multiply so the shares survive.
       (define (rewrite kid)
         (define inner (walk (kid-node kid)))
         (if (and (pair? inner) (eq? (car inner) tag))
             (for/list ([k (in-list (cdr inner))])
               (window-kid (kid-node k) (* (kid-weight kid) (kid-weight k))))
             (list (window-kid inner (kid-weight kid)))))
       (cons (car node) (append* (map rewrite (cdr node))))]))
  (set-editor-layout! ed (walk (editor-layout ed)))
  (set-editor-cur-window! ed twin)
  (void))

(define (editor-other-window! ed)
  (define all (editor-windows ed))
  (when (> (length all) 1)
    (define i (index-of all (editor-cur-window ed) eq?))
    (set-editor-cur-window! ed (list-ref all (modulo (add1 i) (length all)))))
  (void))

(define (editor-delete-window! ed)
  ;; The last window cannot be deleted; Emacs keeps it and complains.
  (define w (editor-cur-window ed))
  (define all (editor-windows ed))
  (cond
    [(<= (length all) 1) #f]
    [else
     (define (walk node)
       ;; -> the kids that survive, carrying their weights; an empty list means
       ;; nothing is left of this node.
       (cond
         [(window? node) (if (eq? node w) '() (list (window-kid node)))]
         [else
          (define kids
            (append* (for/list ([kid (in-list (cdr node))])
                       (for/list ([inner (in-list (walk (kid-node kid)))])
                         (window-kid (kid-node inner)
                                     (* (kid-weight kid) (kid-weight inner)))))))
          (cond
            [(null? kids) '()]
            [(null? (cdr kids)) kids]   ; a split with one child is that child
            [else (list (cons (car node) kids))])]))
     (define result (walk (editor-layout ed)))
     (cond
       [(null? result) #f]
       [else
        (set-editor-layout! ed (if (null? (cdr result)) (kid-node (car result)) (cons 'v result)))
        (define rest (filter (lambda (x) (not (eq? x w))) all))
        (set-editor-cur-window! ed (car rest))
        #t])]))

(define (editor-delete-other-windows! ed)
  (define w (editor-cur-window ed))
  (when (> (length (editor-windows ed)) 1)
    (set-editor-layout! ed w)
    (void)))

;; ---- resizing ----
;;
;; A resize is a change of one kid's weight, solved so that kid occupies exactly
;; the cells asked for while its neighbours keep theirs. Refusing is a real
;; answer: a pane cannot be grown out of a neighbour that has nothing to give.

(define (editor-replace-node tree target replacement)
  (cond
    [(eq? tree target) replacement]
    [(window? tree) tree]
    [else (cons (car tree)
                (for/list ([kid (in-list (cdr tree))])
                  (window-kid (editor-replace-node (kid-node kid) target replacement)
                              (kid-weight kid))))]))

(define (editor-resize-window! ed delta direction)
  ;; direction 'v changes the height, 'h the width. -> #t when cells moved.
  (define w (editor-cur-window ed))
  (define (holds? node) (and (memq w (window-tree-windows node)) #t))
  (define (find node)
    ;; -> (list split index) for the nearest ancestor split in `direction`.
    (cond
      [(window? node) #f]
      [(eq? (car node) direction)
       (define i (for/first ([kid (in-list (cdr node))] [i (in-naturals)]
                             #:when (holds? (kid-node kid)))
                   i))
       (and i (list node i))]
      [else
       (define kid (for/first ([kid (in-list (cdr node))] #:when (holds? (kid-node kid))) kid))
       (and kid (find (kid-node kid)))]))
  (define found (find (editor-layout ed)))
  (cond
    [(not found) #f]
    [else
     (define split (car found))
     (define i (cadr found))
     (define kids (cdr split))
     (define extent (if (eq? direction 'h)
                        (editor-width ed)
                        (max 2 (- (editor-height ed) 1))))
     (define total (- extent (if (eq? direction 'h) (sub1 (length kids)) 0)))
     (define sizes (share total (map kid-weight kids)))
     (define here (list-ref sizes i))
     (define j (if (< i (sub1 (length kids))) (add1 i) (sub1 i)))
     (define there (list-ref sizes j))
     (define wanted (+ here delta))
     (cond
       [(or (< wanted 1) (< (- there delta) 1)) #f]
       [else
        (define sum (apply + (map kid-weight kids)))
        (define old-weight (kid-weight (list-ref kids i)))
        ;; The weight that makes this kid occupy `wanted` of `total`, its
        ;; neighbours unchanged: wanted / (total - wanted) = w' / (sum - w).
        (define new-weight (* (/ (* wanted 1.0) (- total wanted)) (- sum old-weight)))
        (define updated
          (cons (car split)
                (for/list ([kid (in-list kids)] [k (in-naturals)])
                  (window-kid (kid-node kid) (if (= k i) new-weight (kid-weight kid))))))
        (set-editor-layout! ed (editor-replace-node (editor-layout ed) split updated))
        #t])]))

;; ---- echo ----

(define (editor-echo ed text) (set-editor-msg! ed text))

;; ---- kill ring ----

(define (editor-kill! ed text)
  (unless (string=? text "")
    (set-editor-kill! ed (cons text (if (> (length (editor-kill ed)) 19) (take (editor-kill ed) 19) (editor-kill ed))))))

(define (editor-kill-ring-head ed)
  (and (pair? (editor-kill ed)) (car (editor-kill ed))))

(define (editor-kill-ring-ref ed i)
  ;; 0 is the most recent kill. `yank-pop` walks the ring with this.
  (define k (editor-kill ed))
  (and (>= i 0) (< i (length k)) (list-ref k i)))

(define (editor-kill-ring-length ed) (length (editor-kill ed)))

;; ---- registers ----

(define (editor-register-ref ed ch) (hash-ref (editor-registers ed) ch #f))
(define (editor-register-set! ed ch text) (hash-set! (editor-registers ed) ch text))

;; ---- options ----

(define (editor-option-ref ed key [default #f])
  (hash-ref (editor-options ed) key default))
(define (editor-option-set! ed key value)
  (hash-set! (editor-options ed) key value))

;; ---- hooks ----

(define (editor-hook-add! ed name proc)
  (hash-update! (editor-hooks ed) name (lambda (l) (append l (list proc))) '()))

(define (editor-hook-remove! ed name proc)
  (hash-update! (editor-hooks ed) name (lambda (l) (remove proc l)) '()))

(define (editor-run-hook! ed name . args)
  (for ([p (in-list (hash-ref (editor-hooks ed) name '()))])
    (apply p ed args)))

;; ---- keymaps ----

(define (editor-keymaps ed)
  ;; In order of precedence: transient layers, active minor modes, the major
  ;; mode, the global map. First one with something to say wins, so a minor
  ;; mode can add a key without taking one away.
  (define buf (editor-cur ed))
  (define major (hash-ref (editor-options ed) 'major-keymap #f))
  (define transient (hash-ref (editor-options ed) 'minor-keymaps '()))
  (define minor
    ;; A mode the registry no longer has contributes nothing: a forgotten plugin
    ;; must not leave its key behind in a buffer's switch list.
    (for/list ([m (in-list (hash-ref (editor-options ed) 'active-minor-modes '()))]
               #:when (and (minor-mode? m)
                           (minor-mode-keymap m)
                           (find-minor-mode (minor-mode-name m))))
      (minor-mode-keymap m)))
  (append transient minor (if major (list major) '())))

(define (editor-clear-pending! ed)
  (set-editor-keys! ed '()))

;; ---- minibuffer ----

(define (editor-mini-active? ed) (and (editor-mini ed) #t))

(define (editor-minibuffer-start! ed prompt handler [kind 'read] [initial ""])
  (set-editor-mini! ed (minibuffer prompt handler kind initial))
  (set-editor-mini-text! ed initial)
  (set-editor-mini-pt! ed (string-length initial))
  (void))

(define (editor-minibuffer-cancel! ed)
  (define cancel (minibuffer-cancel-hook))
  (when cancel (cancel ed))
  (set-editor-mini! ed #f)
  (set-editor-mini-text! ed "")
  (editor-echo ed "Quit"))

(define (editor-minibuffer-accept! ed)
  (define m (editor-mini ed))
  (when m
    (define text (editor-mini-text ed))
    (set-editor-mini! ed #f)
    (set-editor-mini-text! ed "")
    ((minibuffer-handler m) ed text)))

;; ---- scratch buffer naming ----

(define (editor-scratch-name ed)
  (define n (add1 (editor-scratch-count ed)))
  (set-editor-scratch-count! ed n)
  (if (= n 1) "*scratch*" (format "*scratch*<~a>" n)))


