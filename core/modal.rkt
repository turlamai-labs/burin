#lang racket/base
;; The modal engine: Vim grammar over the command set.
;;
;; Vim is the default editing language. An Emacs-style keymap is a second
;; grammar over the same commands, so nothing here is a special case an
;; Emacs keymap could not reach.
;;
;; The grammar is operator + count + motion/text object, not a key table:
;; `d3w`, `2dd`, `ci(` all come out of the same three pieces.

(provide vim-key!
         vim-set-mode!
         vim-reset!
         vim-mode
         insert-text!
         delete-char-at-point!
         search-forward!
         goto-line!
         line-range-for-operator
         apply-operator-to-range!
         range-text
         set-ex-command!
         set-search-commands!
         set-tab-command!)

(require racket/list
         racket/string
         "buffer.rkt"
         "keys.rkt"
         "state.rkt")

;; The ex command handler is installed by editor.rkt.
(define ex-command! (make-parameter void))
(define (set-ex-command! proc) (ex-command! proc))

;; `/` and `?` start the core's incremental search rather than a second copy of
;; it, so one command serves both grammars.
(define search-command! (make-parameter void))
(define search-backward-command! (make-parameter void))
(define (set-search-commands! forward backward)
  (search-command! forward)
  (search-backward-command! backward))

;; TAB is installed by editor.rkt for the same reason: indentation needs the
;; buffer, the option and the language, which this module does not own.
(define tab-command! (make-parameter void))
(define (set-tab-command! proc) (tab-command! proc))

;; Small string helpers: the exact set this module needs.
(define (trim-right s) (regexp-replace* #rx"[ \t]+$" s ""))
(define (trim-left s) (regexp-replace* #rx"^[ \t]+" s ""))
(define (trim-right-char s ch)
  (let loop ([i (string-length s)])
    (cond [(and (> i 0) (char=? (string-ref s (sub1 i)) ch)) (loop (sub1 i))]
          [else (substring s 0 i)])))
(define (buf ed) (editor-current-buffer ed))
(define (vm ed) (editor-vim ed))

;; ---- character walking ----

(define (char-at b pos)
  (define l (car pos)) (define c (cdr pos))
  (define s (buffer-line b l))
  (and (< c (string-length s)) (string-ref s c)))

(define (step b pos)
  ;; One character forward; a line end advances to the next line.
  (define l (car pos)) (define c (cdr pos))
  (cond
    [(< c (sub1 (buffer-line-length b l))) (cons l (add1 c))]
    [(< l (sub1 (buffer-line-count b))) (cons (add1 l) 0)]
    [else #f]))

(define (step-back b pos)
  (define l (car pos)) (define c (cdr pos))
  (cond
    [(> c 0) (cons l (sub1 c))]
    [(> l 0) (cons (sub1 l) (max 0 (sub1 (buffer-line-length b (sub1 l)))))]
    [else #f]))

(define (normal-col b line col)
  (min (max 0 col) (max 0 (sub1 (buffer-line-length b line)))))

(define (set-point! ed line col)
  (buffer-point-set! (buf ed) line (normal-col (buf ed) line col)))

(define (mode-set! ed m)
  (set-vim-state-mode! (vm ed) m))

(define (vim-set-mode! ed m) (mode-set! ed m))

(define (vim-reset! ed)
  (set-editor-vim! ed (vim-state 'normal #f #f #f #f #f #f #f #f #f #f))
  (buffer-mark-clear! (buf ed)))

(define (vim-mode ed) (vim-state-mode (vm ed)))

(define (clear-transient! ed)
  (define v (vm ed))
  (set-vim-state-count! v #f)
  (set-vim-state-op! v #f)
  (set-vim-state-textobj! v #f)
  (set-vim-state-pending! v #f)
  (set-vim-state-pending-char! v #f))

(define (count-of v) (or (vim-state-count v) 1))

;; ---- motions ----

(define (motion-result pos linewise? inclusive?) (vector pos linewise? inclusive?))

(define (first-non-blank b line)
  (define s (buffer-line b line))
  (let loop ([i 0])
    (cond [(>= i (string-length s)) 0]
          [(or (char=? (string-ref s i) #\space) (char=? (string-ref s i) #\tab)) (loop (add1 i))]
          [else i])))

(define (blank-line? b line) (string=? (buffer-line b line) ""))

(define (motion-line! ed cmd count)
  (define b (buf ed))
  (define p (buffer-point b))
  (define goal (editor-option-ref ed 'goal-col (cdr p)))
  (define target (case cmd
                   [(j) (min (sub1 (buffer-line-count b)) (+ (car p) count))]
                   [(k) (max 0 (- (car p) count))]
                   [else (car p)]))
  (motion-result (cons target (normal-col b target goal)) #t #f))

(define (motion-char! ed cmd count)
  (define b (buf ed))
  (define p (buffer-point b))
  (define (rep pos f n) (let loop ([pos pos] [n n]) (if (zero? n) pos (let ([q (f pos)]) (if q (loop q (sub1 n)) pos)))))
  (case cmd
    [(h) (motion-result (rep p (lambda (q) (step-back b q)) count) #f #f)]
    [(l) (motion-result (rep p (lambda (q) (step b q)) count) #f #f)]
    [(zero) (motion-result (cons (car p) 0) #f #f)]
    [(caret) (motion-result (cons (car p) (first-non-blank b (car p))) #f #f)]
    [(dollar) (motion-result (cons (car p) (normal-col b (car p) (max 0 (sub1 (buffer-line-length b (car p)))))) #f #t)]
    [(G) (define last (sub1 (buffer-line-count b)))
         (motion-result (cons last (normal-col b last (first-non-blank b last))) #t #f)]
    [(gg) (motion-result (cons 0 (normal-col b 0 (first-non-blank b 0))) #t #f)]
    [(w) (motion-result (rep p (lambda (q) (or (next-word-start b q) q)) count) #f #f)]
    [(W) (motion-result (rep p (lambda (q) (or (next-WORD-start b q) q)) count) #f #f)]
    [(e) (motion-result (rep p (lambda (q) (or (word-end b q) q)) count) #f #t)]
    [(E) (motion-result (rep p (lambda (q) (or (WORD-end b q) q)) count) #f #t)]
    [(b) (motion-result (rep p (lambda (q) (or (prev-word-start b q) q)) count) #f #f)]
    [(B) (motion-result (rep p (lambda (q) (or (prev-WORD-start b q) q)) count) #f #f)]
    [(close-brace) (motion-result (next-blank-line b p count) #t #f)]
    [(open-brace) (motion-result (prev-blank-line b p count) #t #f)]
    [else #f]))

(define (next-blank-line b pos count)
  (define n (buffer-line-count b))
  (let loop ([l (car pos)] [left count])
    (cond [(>= l (sub1 n)) (cons (sub1 n) 0)]
          [(blank-line? b (add1 l)) (if (= left 1) (cons (add1 l) 0) (loop (add1 l) (sub1 left)))]
          [else (loop (add1 l) left)])))

(define (prev-blank-line b pos count)
  (let loop ([l (car pos)] [left count])
    (cond [(<= l 0) (cons 0 0)]
          [(blank-line? b (sub1 l)) (if (= left 1) (cons (sub1 l) 0) (loop (sub1 l) (sub1 left)))]
          [else (loop (sub1 l) left)])))

(define (class-at b pos)
  (define ch (char-at b pos))
  (cond [(not ch) 'space]
        [else (char-class ch)]))

(define (spaces? ch) (or (not ch) (char=? ch #\space) (char=? ch #\tab)))

(define (next-word-start b pos)
  ;; Start of the next run of the same class, skipping whitespace.
  (define cls (class-at b pos))
  (let loop ([p pos])
    (define q (step b p))
    (cond [(not q) #f]
          [(eq? (class-at b q) 'space)
           (let skip ([r q])
             (define s (step b r))
             (cond [(not s) #f]
                   [(eq? (class-at b s) 'space) (skip s)]
                   [else s]))]
          [(eq? (class-at b q) cls) (loop q)]
          [else q])))

(define (next-WORD-start b pos)
  (let loop ([p pos])
    (define q (step b p))
    (cond [(not q) #f]
          [(eq? (class-at b q) 'space)
           (let skip ([r q])
             (define s (step b r))
             (cond [(not s) #f]
                   [(eq? (class-at b s) 'space) (skip s)]
                   [else s]))]
          [(eq? (class-at b p) 'space) q]
          [else (loop q)])))

(define (run-end b pos cls)
  ;; Last position of the run of class cls starting at pos.
  (let loop ([p pos])
    (define q (step b p))
    (if (and q (eq? (class-at b q) cls)) (loop q) p)))

(define (word-end b pos)
  (define cls (class-at b pos))
  (cond
    [(eq? cls 'space)
     (define q (next-word-start b pos))
     (and q (run-end b q (class-at b q)))]
    [else (run-end b pos cls)]))

(define (WORD-end b pos)
  (cond
    [(eq? (class-at b pos) 'space)
     (define q (next-WORD-start b pos))
     (and q (let loop ([p q])
              (define s (step b p))
              (if (and s (not (eq? (class-at b s) 'space))) (loop s) p)))]
    [else (let loop ([p pos])
            (define s (step b p))
            (if (and s (not (eq? (class-at b s) 'space))) (loop s) p))]))

(define (prev-word-start b pos)
  ;; Start of the current or previous word.
  (define cls (class-at b pos))
  (let* ([q (step-back b pos)]
         [q (if (and q (eq? (class-at b q) 'space) (not (eq? cls 'space)))
                (let skip ([r q])
                  (define s (step-back b r))
                  (if (and s (eq? (class-at b s) 'space)) (skip s) s))
                q)])
    (cond
      [(not q) pos]
      [else
       (define c (class-at b q))
       (let back ([p q])
         (define s (step-back b p))
         (if (and s (eq? (class-at b s) c)) (back s) p))])))

(define (prev-WORD-start b pos)
  (let* ([q (step-back b pos)]
         [q (if (and q (eq? (class-at b q) 'space) (not (eq? (class-at b pos) 'space)))
                (let skip ([r q])
                  (define s (step-back b r))
                  (if (and s (eq? (class-at b s) 'space)) (skip s) s))
                q)])
    (cond
      [(not q) pos]
      [else
       (let back ([p q])
         (define s (step-back b p))
         (if (and s (not (eq? (class-at b s) 'space))) (back s) p))])))

(define (find-char b pos ch dir count)
  (define l (car pos))
  (define s (buffer-line b l))
  (let loop ([i (+ (cdr pos) dir)] [n count] [last #f])
    (cond [(or (< i 0) (>= i (string-length s))) (and (positive? n) last)]
          [(char=? (string-ref s i) ch) (if (= n 1) i (loop (+ i dir) (sub1 n) i))]
          [else (loop (+ i dir) n last)])))

;; ---- text objects ----

(define (text-object-range b pos kind ch)
  (cond
    [(eq? ch 'w)
     (define line (car pos)) (define col (cdr pos))
     (define s (buffer-line b line))
     (cond
       [(zero? (string-length s)) #f]
       [(eq? (char-class (string-ref s col)) 'space) #f]
       [else
        (define cls (char-class (string-ref s col)))
        (define (scan i dir)
          (let loop ([i i])
            (cond [(< i 0) -1]
                  [(>= i (string-length s)) (string-length s)]
                  [(eq? (char-class (string-ref s i)) cls) (loop (+ i dir))]
                  [else i])))
        (define start (add1 (scan col -1)))
        (define end (sub1 (scan col 1)))
        (if (eq? kind 'inner)
            (cons (cons line start) (cons line (add1 end)))
            (let ([after (scan (add1 end) 1)])
              (if (> after (add1 end))
                  (cons (cons line start) (cons line after))
                  (cons (cons line (max 0 start)) (cons line (add1 end))))))])]

    [(eq? ch 'W)
     (define line (car pos))
     (define s (buffer-line b line))
     (define col (cdr pos))
     (cond
       [(zero? (string-length s)) #f]
       [(char=? (string-ref s col) #\space) #f]
       [else
        (define start (let loop ([i col]) (if (and (> i 0) (not (char=? (string-ref s (sub1 i)) #\space))) (loop (sub1 i)) i)))
        (define end (let loop ([i col]) (if (and (< (add1 i) (string-length s)) (not (char=? (string-ref s (add1 i)) #\space))) (loop (add1 i)) i)))
        (cons (cons line start) (cons line (add1 end)))])]

    [(memq ch '(doublequote singlequote backtick))
     (define q (case ch [(doublequote) #\"] [(singlequote) #\'] [else #\`]))
     (define line (car pos))
     (define s (buffer-line b line))
     (define left (let loop ([i (sub1 (cdr pos))]) (cond [(< i 0) #f] [(char=? (string-ref s i) q) i] [else (loop (sub1 i))])))
     (define right (let loop ([i (add1 (cdr pos))]) (cond [(>= i (string-length s)) #f] [(char=? (string-ref s i) q) i] [else (loop (add1 i))])))
     (and left right
          (if (eq? kind 'inner)
              (cons (cons line (add1 left)) (cons line right))
              (cons (cons line left) (cons line (add1 right)))))]

    [else
     (define pairs '((lparen rparen #\( #\))
                     (lbracket rbracket #\[ #\])
                     (lbrace rbrace #\{ #\})
                     (langle rangle #\< #\>)))
     (define pair (assq ch pairs))
     (and pair
          (let* ([open (caddr pair)] [close (cadddr pair)])
            (brace-range b pos kind open close)))]))

(define (brace-range b pos kind open close)
  (define line (car pos))
  (define s (buffer-line b line))
  (define (find-open)
    ;; The cursor may sit on the opening character itself, so start there.
    (let loop ([i (cdr pos)] [depth 0])
      (cond [(< i 0) #f]
            [(char=? (string-ref s i) close) (loop (sub1 i) (add1 depth))]
            [(char=? (string-ref s i) open) (if (zero? depth) i (loop (sub1 i) (sub1 depth)))]
            [else (loop (sub1 i) depth)])))
  (define (find-close from)
    (let loop ([i (add1 from)] [depth 0])
      (cond [(>= i (string-length s)) #f]
            [(char=? (string-ref s i) open) (loop (add1 i) (add1 depth))]
            [(char=? (string-ref s i) close) (if (zero? depth) i (loop (add1 i) (sub1 depth)))]
            [else (loop (add1 i) depth)])))
  (define o (find-open))
  (define c (and o (find-close o)))
  (and o c
       (if (eq? kind 'inner)
           (cons (cons line (add1 o)) (cons line c))
           (cons (cons line o) (cons line (add1 c))))))

;; ---- operators ----

(define (line-range-for-operator b a z)
  (define n (buffer-line-count b))
  (define z* (min z (sub1 n)))
  (cond
    [(< (add1 z*) n) (cons (cons a 0) (cons (add1 z*) 0))]
    [(zero? a) (cons (cons 0 0) (cons z* (buffer-line-length b z*)))]
    [else (cons (cons (sub1 a) (buffer-line-length b (sub1 a)))
                (cons z* (buffer-line-length b z*)))]))

(define (range-text b start end)
  (buffer-text-range b (buffer-position->index b start) (buffer-position->index b end)))

(define (indent-lines! b start end dir)
  ;; dir 1 inserts a tab stop of spaces, -1 removes up to one.
  (define width 4)
  (for ([line (in-range (car start) (add1 (car (if (pos<? start end) end start))))])
    (cond
      [(positive? dir)
       (buffer-insert! b line 0 (make-string width #\space))]
      [else
       (define s (buffer-line b line))
       (define n (let loop ([i 0])
                   (cond [(>= i (string-length s)) i]
                         [(>= i width) i]
                         [(char=? (string-ref s i) #\space) (loop (add1 i))]
                         [else i])))
       (buffer-delete! b line 0 n)])))

(define (apply-operator-to-range! ed op start end linewise?)
  (define b (buf ed))
  (define start* (if (pos<? start end) start end))
  (define end* (if (pos<? start end) end start))
  (define text (range-text b start* end*))
  (case op
    [(indent) (buffer-group b 'indent (lambda () (indent-lines! b start* end* 1)))
              (buffer-point-set! b (car start*) (cdr start*))]
    [(outdent) (buffer-group b 'indent (lambda () (indent-lines! b start* end* -1)))
               (buffer-point-set! b (car start*) (cdr start*))]
    [(yank)
     (editor-kill! ed (if (and linewise? (not (string-suffix? "\n" text)))
                          (string-append text "\n")
                          text))
     (buffer-point-set! b (car start*) (cdr start*))]
    [(delete change)
     (editor-kill! ed (if (and linewise? (not (string-suffix? "\n" text)))
                          (string-append text "\n")
                          text))
     (buffer-delete-region! b start* end*)
     (when (eq? op 'change)
       (mode-set! ed 'insert)
       (editor-echo ed "-- INSERT --"))])
  text)

(define (goto-result! b res)
  (define t (vector-ref res 0))
  (buffer-point-set! b (car t) (cdr t)))

(define (motion-range ed res)
  (define b (buf ed))
  (define p (buffer-point b))
  (define target (vector-ref res 0))
  (cond
    [(vector-ref res 1)
     (line-range-for-operator b (min (car p) (car target)) (max (car p) (car target)))]
    [else
     (define start (if (pos<? p target) p target))
     (define end (if (pos<? p target) target p))
     (define end* (if (vector-ref res 2) (inclusive-end b end) end))
     (cons start end*)]))

(define (inclusive-end b end)
  ;; An inclusive motion covers the character under its target, so the
  ;; exclusive range has to reach one past it.
  (cond
    [(< (cdr end) (buffer-line-length b (car end))) (cons (car end) (add1 (cdr end)))]
    [else (or (step b end) end)]))

(define (operator-apply! ed op res)
  (define r (motion-range ed res))
  (define text (apply-operator-to-range! ed op (car r) (cdr r) (vector-ref res 1)))
  (clear-transient! ed)
  text)

;; ---- insert ----

(define (insert-text! ed text)
  ;; A run of insertions shares one undo unit until the mode changes.
  (define b (buf ed))
  (buffer-group-begin! b 'typing)
  (buffer-insert! b (buffer-point-line b) (buffer-point-col b) text)
  (void))

(define (delete-char-at-point! ed)
  (define b (buf ed))
  (define p (buffer-point b))
  (cond
    [(< (cdr p) (buffer-line-length b (car p))) (buffer-delete! b (car p) (cdr p) 1)]
    [(< (car p) (sub1 (buffer-line-count b))) (buffer-join-lines! b (car p))]
    [else (void)]))

(define (insert-mode-key! ed k)
  (define v (vm ed))
  (define spec (key-event-spec k))
  (define text (key-event-text k))
  (define b (buf ed))
  (cond
    [(eq? spec 'escape)
     (buffer-group-end! b)
     (mode-set! ed 'normal)
     (when (> (buffer-point-col b) 0)
       (buffer-point-set! b (buffer-point-line b) (sub1 (buffer-point-col b))))
     (buffer-mark-clear! b)
     (editor-echo ed "")]
    [(eq? spec 'backspace)
     (define p (buffer-point b))
     (cond
       [(> (cdr p) 0) (buffer-group-begin! b 'typing) (buffer-delete! b (car p) (sub1 (cdr p)) 1)]
       [(> (car p) 0) (buffer-group-begin! b 'typing) (buffer-join-lines! b (sub1 (car p)))]
       [else (void)])]
    [(eq? spec 'delete) (buffer-group-begin! b 'typing) (delete-char-at-point! ed)]
    [(eq? spec 'return) (insert-text! ed "\n")]
    [(eq? spec 'tab) ((tab-command!) ed)]
    [(eq? spec 'left) (when (> (buffer-point-col b) 0)
                        (buffer-point-set! b (buffer-point-line b) (sub1 (buffer-point-col b))))]
    [(eq? spec 'right) (define p (buffer-point b))
     (when (< (cdr p) (buffer-line-length b (car p)))
       (buffer-point-set! b (car p) (add1 (cdr p))))]
    [(eq? spec 'up) (set-point! ed (max 0 (sub1 (buffer-point-line b))) (buffer-point-col b))]
    [(eq? spec 'down) (set-point! ed (min (sub1 (buffer-line-count b)) (add1 (buffer-point-line b))) (buffer-point-col b))]
    [(eq? spec 'home) (buffer-point-set! b (buffer-point-line b) 0)]
    [(eq? spec 'end) (buffer-point-set! b (buffer-point-line b) (buffer-line-length b (buffer-point-line b)))]
    [(not (string=? text "")) (insert-text! ed text)]
    [else (void)]))

;; ---- search ----

(define (search-forward! ed pattern [backward? #f] #:inclusive? [inclusive? #f])
  (define b (buf ed))
  (define start (buffer-position->index b (buffer-point b)))
  (define text (buffer-text b))
  (define len (string-length text))
  (define plen (string-length pattern))
  (define (matches-at? i)
    (and (>= i 0) (<= (+ i plen) len) (string=? (substring text i (+ i plen)) pattern)))
  (define hit
    (cond
      [backward? (let loop ([i (sub1 start)])
                   (cond [(< i 0) #f] [(matches-at? i) i] [else (loop (sub1 i))]))]
      ;; Inclusive recall restarts where a previous search began, which is what
      ;; incremental search needs while the pattern is still growing.
      [else (let loop ([i (if inclusive? start (min len (add1 start)))])
              (cond [(>= i len) #f] [(matches-at? i) i] [else (loop (add1 i))]))]))
  (cond
    [hit (define p (buffer-index->position b hit))
         (buffer-point-set! b (car p) (cdr p))
         (editor-echo ed (format "~a~a" (if backward? "/" "/") pattern))]
    [else (editor-echo ed (format "Pattern not found: ~a" pattern))])
  hit)

(define (goto-line! ed n)
  (define b (buf ed))
  (set-point! ed (max 0 (min (sub1 (buffer-line-count b)) (sub1 n))) 0))

;; ---- normal mode ----

(define (digit? spec) (and (symbol? spec) (regexp-match? #rx"^[0-9]$" (symbol->string spec))))
(define (digit-value spec) (- (char->integer (string-ref (symbol->string spec) 0)) 48))
(define (operator-spec? spec) (memq spec '(d c y > <)))

(define (normal-key! ed k)
  (define v (vm ed))
  (define spec (key-event-spec k))
  (define b (buf ed))
  (define text (key-event-text k))

  (define (finish!) (clear-transient! ed) (buffer-mark-clear! b))

  (cond
    ;; a character is awaited: f/t/r or a register name
    [(vim-state-pending-char v)
     (define pend (vim-state-pending v))
     (set-vim-state-pending-char! v #f)
     (set-vim-state-pending! v #f)
     (cond
       [(memq pend '(f t F T))
        (define ch (and (> (string-length text) 0) (string-ref text 0)))
        (when ch
          (define dir (if (memq pend '(f t)) 1 -1))
          (define col (find-char b (buffer-point b) ch dir (count-of v)))
          (when col
            (define hit (cons (car (buffer-point b)) (if (memq pend '(t T)) (- col dir) col)))
            (if (vim-state-op v)
                (operator-apply! ed (vim-state-op v) (motion-result hit #f (memq pend '(f F))))
                (buffer-point-set! b (car hit) (cdr hit)))))]
       [(eq? pend 'r)
        (when (and (> (string-length text) 0) (not (eq? spec 'escape)))
          (buffer-group b 'replace
                        (lambda ()
                          (define p (buffer-point b))
                          (for ([i (in-range (count-of v))])
                            (define col (+ (cdr p) i))
                            (when (< col (buffer-line-length b (car p)))
                              (buffer-delete! b (car p) col 1)
                              (buffer-insert! b (car p) col text))))))]
       [(eq? pend 'quote-reg)
        (when (> (string-length text) 0)
          (set-vim-state-register! v (string-ref text 0)))]
       [(eq? pend 'g)
        (when (eq? spec 'g)
          (define res (motion-char! ed 'gg (count-of v)))
          (if (vim-state-op v)
              (operator-apply! ed (vim-state-op v) res)
              (goto-result! b res)))]
       [else (void)])
     (clear-transient! ed)]

    [(eq? spec 'g)
     (set-vim-state-pending! v 'g)
     (set-vim-state-pending-char! v 'any)]

    [(eq? spec 'doublequote)
     (set-vim-state-pending! v 'quote-reg)
     (set-vim-state-pending-char! v 'any)]

    [(and (memq spec '(i a)) (vim-state-op v))
     (set-vim-state-textobj! v (if (eq? spec 'i) 'inner 'around))]

    [(and (digit? spec) (or (vim-state-count v) (not (eqv? spec '0))))
     (set-vim-state-count! v (+ (* 10 (or (vim-state-count v) 0)) (digit-value spec)))]

    [(eq? spec 'escape) (finish!) (editor-echo ed "")]

    [(operator-spec? spec)
     (cond
       [(vim-state-op v)
        (define op (vim-state-op v))
        (define line (car (buffer-point b)))
        (define r (line-range-for-operator b line (+ line (sub1 (count-of v)))))
        (apply-operator-to-range! ed op (car r) (cdr r) #t)
        (finish!)]
       [else
        (set-vim-state-op! v (case spec [(d) 'delete] [(c) 'change] [(y) 'yank] [(>) 'indent] [else 'outdent]))])]

    [(vim-state-textobj v)
     (define obj (case spec
                   [(w) 'w] [(W) 'W]
                   [(doublequote) 'doublequote] [(singlequote) 'singlequote] [(backtick) 'backtick]
                   [(lparen rparen) 'lparen] [(lbracket rbracket) 'lbracket]
                   [(lbrace rbrace) 'lbrace] [(langle rangle) 'langle]
                   [else #f]))
     (when obj
       (define r (text-object-range b (buffer-point b) (vim-state-textobj v) obj))
       (if r
           (apply-operator-to-range! ed (vim-state-op v) (car r) (cdr r) #f)
           (editor-echo ed "No text object here")))
     (finish!)]

    [(eq? spec 'v)
     (buffer-mark-set! b (buffer-point-line b) (buffer-point-col b))
     (set-vim-state-visual-anchor! v (buffer-point b))
     (mode-set! ed 'visual)]
    [(eq? spec 'V)
     (buffer-mark-set! b (buffer-point-line b) 0)
     (set-vim-state-visual-anchor! v (cons (buffer-point-line b) 0))
     (mode-set! ed 'visual-line)]

    [(eq? spec 'i) (mode-set! ed 'insert) (editor-echo ed "-- INSERT --")]
    [(eq? spec 'a)
     (when (< (buffer-point-col b) (buffer-line-length b (buffer-point-line b)))
       (buffer-point-set! b (buffer-point-line b) (add1 (buffer-point-col b))))
     (mode-set! ed 'insert) (editor-echo ed "-- INSERT --")]
    [(eq? spec 'I) (set-point! ed (buffer-point-line b) (first-non-blank b (buffer-point-line b)))
     (mode-set! ed 'insert) (editor-echo ed "-- INSERT --")]
    [(eq? spec 'A) (buffer-point-set! b (buffer-point-line b) (buffer-line-length b (buffer-point-line b)))
     (mode-set! ed 'insert) (editor-echo ed "-- INSERT --")]

    [(eq? spec 'o)
     (buffer-group b 'insert
                   (lambda () (buffer-insert! b (buffer-point-line b) (buffer-line-length b (buffer-point-line b)) "\n")))
     (mode-set! ed 'insert) (editor-echo ed "-- INSERT --")]
    [(eq? spec 'O)
     (buffer-group b 'insert
                   (lambda () (define line (buffer-point-line b)) (buffer-insert! b line 0 "\n") (buffer-point-set! b line 0)))
     (mode-set! ed 'insert) (editor-echo ed "-- INSERT --")]

    [(eq? spec 'x)
     (define p (buffer-point b))
     (buffer-group b 'delete
                   (lambda () (buffer-delete! b (car p) (cdr p) (min (count-of v) (- (buffer-line-length b (car p)) (cdr p))))))
     (buffer-point-set! b (car p) (normal-col b (car p) (cdr p)))
     (finish!)]

    [(eq? spec 'X)
     (define p (buffer-point b))
     (define start (max 0 (- (cdr p) (count-of v))))
     (buffer-group b 'delete (lambda () (buffer-delete! b (car p) start (- (cdr p) start))))
     (buffer-point-set! b (car p) start)
     (finish!)]

    [(eq? spec 'D)
     (define p (buffer-point b))
     (apply-operator-to-range! ed 'delete p (cons (car p) (buffer-line-length b (car p))) #f)
     (finish!)]
    [(eq? spec 'C)
     (define p (buffer-point b))
     (apply-operator-to-range! ed 'change p (cons (car p) (buffer-line-length b (car p))) #f)
     (finish!)]
    [(eq? spec 'Y)
     (define p (buffer-point b))
     (apply-operator-to-range! ed 'yank (cons (car p) 0) (cons (car p) (buffer-line-length b (car p))) #f)
     (finish!)]

    [(eq? spec 'u) (buffer-undo! b) (finish!)]
    [(eq? spec 'C-r) (buffer-redo! b) (finish!)]
    [(eq? spec 'p) (paste! ed #t (count-of v)) (finish!)]
    [(eq? spec 'P) (paste! ed #f (count-of v)) (finish!)]
    [(eq? spec 'J) (join-lines! ed (count-of v)) (finish!)]

    [(eq? spec '~)
     (define p (buffer-point b))
     (when (< (cdr p) (buffer-line-length b (car p)))
       (define ch (string-ref (buffer-line b (car p)) (cdr p)))
       (define new (if (char-upper-case? ch) (char-downcase ch) (char-upcase ch)))
       (buffer-group b 'replace
                     (lambda ()
                       (buffer-delete! b (car p) (cdr p) 1)
                       (buffer-insert! b (car p) (cdr p) (string new)))))
     (finish!)]

    ;; These wait for the character they act on.
    [(memq spec '(f F t T))
     (set-vim-state-pending! v spec)
     (set-vim-state-pending-char! v 'any)]
    [(eq? spec 'r)
     (set-vim-state-pending! v 'r)
     (set-vim-state-pending-char! v 'any)]

    [(eq? spec 'colon)
     (editor-minibuffer-start! ed ":" (lambda (ed text) ((ex-command!) ed text)) 'ex "")]
    [(eq? spec 'slash) ((search-command!) ed)]
    [(eq? spec 'question) ((search-backward-command!) ed)]
    [(eq? spec 'n)
     (define pat (editor-option-ref ed 'search ""))
     (unless (string=? pat "") (search-forward! ed pat))]

    [else
     (define res (apply-motion-key ed spec (count-of v)))
     (cond
       [res
        (if (vim-state-op v)
            (operator-apply! ed (vim-state-op v) res)
            (goto-result! b res))
        (clear-transient! ed)]
       [else (clear-transient! ed)])]))

(define (apply-motion-key ed spec count)
  (editor-option-set! ed 'goal-col (buffer-point-col (buf ed)))
  (cond
    [(eq? spec 'caret) (motion-char! ed 'caret count)]
    [(eq? spec 'dollar) (motion-char! ed 'dollar count)]
    [(equal? spec (string->symbol "0")) (motion-char! ed 'zero count)]
    [(memq spec '(h l w b e W B E)) (motion-char! ed spec count)]
    [(memq spec '(j k)) (motion-line! ed spec count)]
    [(eq? spec 'G) (motion-char! ed 'G count)]
    [(eq? spec 'rbrace) (motion-char! ed 'close-brace count)]
    [(eq? spec 'lbrace) (motion-char! ed 'open-brace count)]
    [else #f]))

(define (join-lines! ed count)
  (define b (buf ed))
  (buffer-group b 'delete
                (lambda ()
                  (for ([i (in-range (max 1 count))])
                    (define line (car (buffer-point b)))
                    (unless (>= line (sub1 (buffer-line-count b)))
                      (define left (trim-right (buffer-line b line)))
                      (define right (trim-left (buffer-line b (add1 line))))
                      (define joined (cond [(string=? left "") right]
                                           [(string=? right "") left]
                                           [else (string-append left " " right)]))
                      (buffer-delete-region! b (cons line 0) (cons (add1 line) (buffer-line-length b (add1 line))))
                      (buffer-insert! b line 0 joined)
                      (buffer-point-set! b line (normal-col b line (- (string-length left) 1))))))))

(define (paste! ed after? count)
  (define b (buf ed))
  (define text (editor-kill-ring-head ed))
  (unless (or (not text) (string=? text ""))
    (define linewise? (string-suffix? text "\n"))
    (cond
      [linewise?
       (define body (trim-right-char text #\newline))
       (define at (max 0 (+ (buffer-point-line b) (if after? 0 -1))))
       (buffer-group b 'insert
                     (lambda ()
                       (cond
                         [(and after? (= (add1 at) (buffer-line-count b)))
                          (buffer-insert! b at (buffer-line-length b at) (string-append "\n" body))]
                         [(not after?)
                          (buffer-insert! b at 0 (string-append body "\n"))]
                         [else (buffer-insert-lines! b at (string-split body "\n"))])))
       (set-point! ed (if after? (min (sub1 (buffer-line-count b)) (add1 at)) at) 0)]
      [else
       (buffer-group b 'insert
                     (lambda ()
                       (define p (buffer-point b))
                       (define pos (if after?
                                       (cons (car p) (min (buffer-line-length b (car p)) (add1 (cdr p))))
                                       p))
                       (buffer-insert! b (car pos) (cdr pos) (if (> count 1)
                                                                  (apply string-append (make-list count text))
                                                                  text))))
       (set-point! ed (buffer-point-line b) (buffer-point-col b))])))

;; ---- visual mode ----

(define (visual-key! ed k)
  (define v (vm ed))
  (define spec (key-event-spec k))
  (define b (buf ed))
  (define mode (vim-state-mode v))
  (define anchor (or (vim-state-visual-anchor v) (buffer-point b)))
  (define (range)
    (define p (buffer-point b))
    (if (eq? mode 'visual-line)
        (line-range-for-operator b (min (car anchor) (car p)) (max (car anchor) (car p)))
        (let* ([start (if (pos<? anchor p) anchor p)]
               [end (if (pos<? anchor p) p anchor)]
               [end* (step b end)])
          (cons start (or end* end)))))
  (cond
    [(eq? spec 'escape) (buffer-mark-clear! b) (mode-set! ed 'normal) (clear-transient! ed)]
    [(memq spec '(d x))
     (define r (range))
     (apply-operator-to-range! ed 'delete (car r) (cdr r) (eq? mode 'visual-line))
     (buffer-mark-clear! b) (mode-set! ed 'normal) (clear-transient! ed)]
    [(eq? spec 'c) (define r (range))
                   (apply-operator-to-range! ed 'change (car r) (cdr r) (eq? mode 'visual-line))
                   (buffer-mark-clear! b)]
    [(eq? spec 'y) (define r (range))
                   (apply-operator-to-range! ed 'yank (car r) (cdr r) (eq? mode 'visual-line))
                   (buffer-mark-clear! b) (mode-set! ed 'normal) (clear-transient! ed)]
    [(eq? spec 'v) (if (eq? mode 'visual)
                       (begin (buffer-mark-clear! b) (mode-set! ed 'normal))
                       (mode-set! ed 'visual))]
    [(eq? spec 'V) (if (eq? mode 'visual-line)
                       (begin (buffer-mark-clear! b) (mode-set! ed 'normal))
                       (mode-set! ed 'visual-line))]
    [(eq? spec 'o) (set-vim-state-visual-anchor! v (buffer-point b))
                   (buffer-point-set! b (car anchor) (cdr anchor))]
    [(eq? spec 'colon)
     (editor-minibuffer-start! ed ":" (lambda (ed text) ((ex-command! ) ed text)) 'ex "")]
    [else
     (define res (apply-motion-key ed spec (count-of v)))
     (when res
       (define t (vector-ref res 0))
       (buffer-point-set! b (car t) (cdr t)))
     (clear-transient! ed)]))

;; ---- entry ----

(define (vim-key! ed k)
  (define spec (key-event-spec k))
  (define text (key-event-text k))
  ;; A run of self-inserted characters is one undo unit. Any other key closes
  ;; the unit before it does its own work.
  (unless (and (eq? (vim-state-mode (vm ed)) 'insert) (key-printable? k))
    (buffer-group-end! (buf ed)))
  (cond
    [(editor-mini-active? ed)
     (define (changed!)
       (define hook (minibuffer-change-hook))
       (when hook (hook ed)))
     (cond
       [(eq? spec 'escape) (editor-minibuffer-cancel! ed)]
       [(eq? spec 'return) (editor-minibuffer-accept! ed)]
       [(eq? spec 'backspace)
        (define t (editor-mini-text ed))
        (when (not (string=? t ""))
          (set-editor-mini-text! ed (substring t 0 (sub1 (string-length t))))
          (set-editor-mini-pt! ed (string-length (editor-mini-text ed)))
          (changed!))]
       [(eq? spec 'tab)
        (define complete (minibuffer-complete-hook))
        (when complete (complete ed))]
       [(not (string=? text ""))
        (define t (editor-mini-text ed))
        (define p (min (editor-mini-pt ed) (string-length t)))
        (set-editor-mini-text! ed (string-append (substring t 0 p) text (substring t p)))
        (set-editor-mini-pt! ed (+ p (string-length text)))
        (changed!)]
       [(eq? spec 'left) (set-editor-mini-pt! ed (max 0 (sub1 (editor-mini-pt ed))))]
       [(eq? spec 'right) (set-editor-mini-pt! ed (min (string-length (editor-mini-text ed))
                                                       (add1 (editor-mini-pt ed))))]
       [else (void)])]
    [(eq? (vim-state-mode (vm ed)) 'insert) (insert-mode-key! ed k)]
    [(memq (vim-state-mode (vm ed)) '(visual visual-line))
     (set-vim-state-visual-anchor! (vm ed) (or (vim-state-visual-anchor (vm ed)) (buffer-point (buf ed))))
     (visual-key! ed k)]
    [else (normal-key! ed k)]))



