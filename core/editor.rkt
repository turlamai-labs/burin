#lang racket/base
;; The command layer: key dispatch, files, buffers, the minibuffer and the
;; ex commands. This is what the app and the tests drive.

(provide make-burin-editor
         editor-current-buffer
         editor-key!
         editor-key-string!
         editor-run!
         editor-open-file!
         editor-save!
         editor-save-as!
         editor-quit!
         editor-execute-ex!
         editor-switch-buffer!
         editor-kill-buffer!
         editor-buffers
         editor-buffer-name
         editor-mode-label
         editor-goto-position!
         editor-show-buffer!
         editor-replace-all!
         editor-last-message
         editor-pending-keys
         editor-run-hook!
         editor-fire-hook!
         editor-active-minor-modes
         editor-minor-mode-on?
         editor-toggle-minor-mode!
         editor-ensure-visible!
         editor-poll-terminal!
         editor-terminal-live?

         ;; commands usable by plugins and tests
         core-commands
         emacs-keymap
         global-keymap
         normal-keymap)

(require racket/file
         racket/list
         racket/path
         racket/port
         racket/string
         racket/system
         "buffer.rkt"
         "commands.rkt"
         "completion.rkt"
         "comment.rkt"
         ;; `git-status` is also a command name, so the function it calls is
         ;; imported under a different name.
         (rename-in "git.rkt" [git-status git-working-tree-status])
         "highlight.rkt"
         "indent.rkt"
         "keys.rkt"
         "keymap.rkt"
         "lsp.rkt"
         "modal.rkt"
         "modes.rkt"
         "plugin.rkt"
         "plugin-loader.rkt"
         "run.rkt"
         "search.rkt"
         "session.rkt"
         "state.rkt"
         "terminal.rkt"
         "tree.rkt"
         "outline.rkt"
         "sexp.rkt"
         "text.rkt")

(define (buf ed) (editor-current-buffer ed))

(define (editor-fire-hook! ed name . args)
  ;; Two tables, one order: hooks the editor added itself live in the editor's
  ;; state, plugin hooks in the plugin registry, and both run here so a caller
  ;; fires one name. Plugin hooks are last, and each one's failure stays its own
  ;; plugin's problem — see plugin-run-hook!.
  (apply editor-run-hook! ed name args)
  (apply plugin-run-hook! ed name args))

;; ---------------- buffers and files ----------------

(define (buffer-display-name b)
  (define p (buffer-path b))
  (if p (path->string (file-name-from-path p)) (buffer-name b)))

(define (editor-buffer-name ed) (buffer-display-name (buf ed)))

(define (editor-last-message ed) (editor-msg ed))
(define (editor-pending-keys ed) (reverse (editor-keys ed)))

(define (editor-mode-label ed)
  (define m (editor-option-ref ed 'major-mode fundamental-mode))
  (cond [(major-mode? m) (major-mode-label m)]
        [else (format "~a" m)]))

(define (dedupe-name ed name)
  (define taken (for/list ([b (in-list (editor-buffers ed))]) (buffer-display-name b)))
  (if (not (member name taken))
      name
      (let loop ([n 2])
        (define candidate (format "~a<~a>" name n))
        (if (member candidate taken) (loop (add1 n)) candidate))))

(define (editor-add-buffer! ed b)
  (set-editor-buffers! ed (cons b (editor-buffers ed)))
  (set-editor-cur! ed b)
  (editor-option-set! ed 'major-mode (mode-for-path (buffer-path b)))
  b)

(define (editor-open-file! ed path)
  (define p (path->complete-path path))
  (define existing (for/first ([b (in-list (editor-buffers ed))]
                               #:when (and (buffer-path b) (equal? (buffer-path b) p)))
                    b))
  (cond
    [existing (set-editor-cur! ed existing)
              (editor-option-set! ed 'major-mode (mode-for-path p))
              (editor-fire-hook! ed 'after-open existing)
              existing]
    [else
     (define text (if (file-exists? p) (file->string p) ""))
     (define b (make-buffer text #:name (path->string (file-name-from-path p)) #:path p))
     (editor-add-buffer! ed b)
     (editor-echo ed (format "~a~a" (if (file-exists? p) "Opened " "New file ") p))
     (when (file-exists? p) (remember-file! p))
     (editor-fire-hook! ed 'after-open b)
     b]))

(define (remember-file! path)
  ;; One small write per opened file: the recent list is what makes the editor
  ;; feel like it remembers where you were.
  (with-handlers ([exn:fail? (lambda (e) (void))])
    (recent-save! (recent-add (recent-load) (path->string (path->complete-path path))))))

(define (editor-save! ed [path #f])
  (define b (buf ed))
  (define target (or path (buffer-path b)))
  (cond
    [(not target)
     (editor-minibuffer-start!
      ed "Write file: "
      (lambda (ed text)
        (unless (string=? text "")
          (editor-save! ed (path->complete-path text))))
      'file "")]
    [else
     (define p (path->complete-path target))
     (make-parent-directory* p)
     ;; Before the file is written, so a hook can still change what lands on
     ;; disk: the write reads the buffer after the hooks have run.
     (editor-fire-hook! ed 'before-save b)
     (call-with-output-file p
       (lambda (o) (display (buffer-text b) o))
       #:exists 'truncate)
     (buffer-path-set! b p)
     (set-buffer-modified?! b #f)
     (editor-fire-hook! ed 'after-save b)
     (editor-echo ed (format "Wrote ~a (~a lines)" (path->string p) (buffer-line-count b)))
     #t]))

(define (editor-save-as! ed)
  (editor-minibuffer-start!
   ed "Write file: "
   (lambda (ed text) (unless (string=? text "") (editor-save! ed (path->complete-path text))))
   'file (if (buffer-path (buf ed)) (path->string (buffer-path (buf ed))) "")))

(define (editor-quit! ed [force? #f])
  (define dirty (for/list ([b (in-list (editor-buffers ed))] #:when (buffer-modified? b)) b))
  (cond
    [(and (pair? dirty) (not force?))
     (editor-echo ed "Unsaved buffers; use :q! to discard or :w to save")]
    [else
     (define quit (editor-option-ref ed 'quit-handler #f))
     ;; The session is written before the window goes away, and only on a quit
     ;; the user asked for: a crash leaves the previous session alone.
     (with-handlers ([exn:fail? (lambda (e) (void))])
       (session-save! (editor-file-paths ed)))
     (if quit (quit) (editor-echo ed "Quit requested"))]))

(define (editor-file-paths ed)
  (for/list ([b (in-list (editor-buffers ed))]
             #:when (buffer-path b))
    (path->string (buffer-path b))))

(define (editor-switch-buffer! ed [name #f])
  (cond
    [(not name)
     (editor-minibuffer-start!
      ed "Switch to buffer: "
      (lambda (ed text)
        (define hit (for/first ([b (in-list (editor-buffers ed))]
                                #:when (string=? (buffer-display-name b) text))
                      b))
        (if hit
            (begin (set-editor-cur! ed hit)
                   (editor-option-set! ed 'major-mode (mode-for-path (buffer-path hit)))
                   (editor-echo ed (format "Switched to ~a" text)))
            (editor-echo ed (format "No buffer named ~a" text))))
      'buffer "")]
    [else
     (define hit (for/first ([b (in-list (editor-buffers ed))]
                             #:when (string=? (buffer-display-name b) name))
                   b))
     (when hit (set-editor-cur! ed hit) (editor-option-set! ed 'major-mode (mode-for-path (buffer-path hit))))]))

(define (editor-kill-buffer! ed [name #f])
  (define target (or name (buffer-display-name (buf ed))))
  (define b (for/first ([x (in-list (editor-buffers ed))]
                        #:when (string=? (buffer-display-name x) target))
              x))
  (cond
    [(not b) (editor-echo ed (format "No buffer named ~a" target))]
    [(buffer-modified? b) (editor-echo ed (format "~a has unsaved changes" target))]
    [else
     (define rest (remove b (editor-buffers ed)))
     (set-editor-buffers! ed rest)
     (cond
       [(equal? b (editor-cur ed))
        (if (pair? rest)
            (begin (set-editor-cur! ed (car rest))
                   (editor-option-set! ed 'major-mode (mode-for-path (buffer-path (car rest)))))
            (editor-add-buffer! ed (make-buffer "" #:name (editor-scratch-name ed))))]
       [else (void)])
     (editor-echo ed (format "Killed ~a" target))]))

;; ---------------- positions and editing commands ----------------

(define (editor-goto-position! ed line col)
  (buffer-point-set! (buf ed) line col))

(define (editor-replace-all! ed from to)
  ;; Literal replacement over the whole buffer, as one undo unit.
  (define b (buf ed))
  (define text (buffer-text b))
  (define occurrences (let loop ([i 0] [n 0])
                        (cond [(> (+ i (string-length from)) (string-length text)) n]
                              [(string=? (substring text i (+ i (string-length from))) from) (loop (+ i (string-length from)) (add1 n))]
                              [else (loop (add1 i) n)])))
  (when (positive? occurrences)
    (define replaced
      (let loop ([i 0] [acc '()])
        (cond [(> (+ i (string-length from)) (string-length text))
               (string-join (reverse (cons (substring text i) acc)) "")]
              [(string=? (substring text i (+ i (string-length from))) from)
               (loop (+ i (string-length from)) (cons to acc))]
              [else (loop (add1 i) (cons (substring text i (add1 i)) acc))])))
    (buffer-group b 'replace
                  (lambda ()
                    (buffer-delete-region! b (cons 0 0)
                                           (cons (sub1 (buffer-line-count b))
                                                 (buffer-line-length b (sub1 (buffer-line-count b)))))
                    (buffer-insert! b 0 0 replaced))))
  occurrences)

;; ---------------- keymaps ----------------

(define global-keymap
  (make-keymap
   'global
   (list
    (cons 'C-x (make-keymap
                'C-x
                (list (cons 'C-s 'save-buffer)
                      (cons 'C-w 'write-file)
                      (cons 'C-c 'quit-editor)
                      (cons 'C-f 'find-file)
                      (cons 'b 'switch-buffer)
                      (cons 'k 'kill-buffer)
                      (cons 'u 'undo)
                      ;; Case, on the keys Emacs has always used for it.
                      (cons 'C-u 'upcase-region)
                      (cons 'C-l 'downcase-region)
                      ;; Keyboard macros, in the keys Emacs has always used.
                      (cons 'lparen 'start-kbd-macro)
                      (cons 'rparen 'end-kbd-macro)
                      (cons 'e 'call-last-kbd-macro)
                      ;; Resizing is the one thing a split cannot do by itself.
                      (cons 'caret 'enlarge-window)
                      (cons 'lbrace 'shrink-window-horizontally)
                      (cons 'rbrace 'enlarge-window-horizontally)
                      (cons '2 'split-window-below)
                      (cons '3 'split-window-right)
                      (cons 'o 'other-window)
                      (cons '0 'delete-window)
                      (cons '1 'delete-other-windows)
                      ;; Narrowing, on the keys Emacs has always used: C-x n n
                      ;; narrows, C-x n w widens.
                      (cons 'n (make-keymap 'C-x-n
                                            (list (cons 'n 'narrow-to-region)
                                                  (cons 'w 'widen)))))))
    ;; C-c C-c submits the line in a terminal buffer, and does nothing anywhere
    ;; else, which is why it is here rather than in a mode's keymap.
    (cons 'C-c (make-keymap 'C-c (list (cons 'C-c 'terminal-send))))
    (cons 'C-a 'beginning-of-line)    (cons 'C-e 'end-of-line)
    (cons 'C-b 'backward-char)
    (cons 'C-f 'forward-char)
    ;; The word keys: M-f, M-b, M-d, and the backspace that eats a word.
    (cons 'M-f 'forward-word)
    (cons 'M-b 'backward-word)
    (cons 'M-d 'kill-word)
    (cons 'M-backspace 'backward-kill-word)
    ;; Balanced forms: the four keys anyone editing Lisp reaches for.
    (cons 'C-M-f 'forward-sexp)
    (cons 'C-M-b 'backward-sexp)
    (cons 'C-M-k 'kill-sexp)
    (cons 'C-M-u 'backward-up-list)
    ;; C-j breaks the line and indents the new one, which is the key people use
    ;; when they are writing a form rather than typing prose.
    (cons 'C-j 'newline-and-indent)
    ;; M-; is the one comment key: it comments, or takes the comment back.
    ;; The key is written out because `;` cannot be part of a symbol in Racket.
    (cons (string->symbol "M-;") 'comment-dwim)
    ;; Case and transposition, on the keys Emacs put them.
    (cons 'M-u 'upcase-word)
    (cons 'M-l 'downcase-word)
    (cons 'M-c 'capitalize-word)
    (cons 'C-t 'transpose-chars)
    (cons 'M-t 'transpose-words)
    (cons 'C-M-t 'transpose-sexps)
    (cons 'C-n 'next-line)
    (cons 'C-p 'previous-line)
    (cons 'C-d 'delete-char)
    (cons 'C-k 'kill-line)
    (cons 'C-y 'yank)
    (cons 'M-y 'yank-pop)
    (cons 'C-w 'kill-region)
    (cons 'M-w 'copy-region)
    (cons 'C-space 'set-mark)
    (cons 'C-g 'keyboard-quit)
    (cons 'M-x 'execute-command)
    (cons 'M-g (make-keymap 'M-g (list (cons 'g 'goto-line)
                                       (cons 'n 'next-error)
                                       (cons 'p 'previous-error))))
    (cons 'M-< 'beginning-of-buffer)
    (cons 'M-> 'end-of-buffer)
    (cons 'C-_ 'undo)
    (cons 'C-s 'search)
    (cons 'M-% 'query-replace)
    (cons 'C-h (make-keymap 'C-h (list (cons 'f 'describe-command)))))))

;; Vim mode needs no keymap of its own: the grammar is the keymap. These bind
;; the few commands a modal user still reaches by name.
(define normal-keymap (make-keymap 'normal '()))

;; While a match is being asked about, four keys answer and everything else
;; falls through to the modal grammar.
(define query-replace-keymap
  (make-keymap 'query-replace
               (list (cons 'y 'query-replace-yes)
                     (cons 'n 'query-replace-no)
                     (cons '! 'query-replace-all)
                     (cons 'q 'query-replace-quit)
                     (cons 'return 'query-replace-quit)
                     (cons 'escape 'query-replace-quit)
                     (cons 'C-g 'query-replace-quit))))

(define (emacs-keymap)
  (make-keymap 'emacs
               (list (cons 'C-x (make-keymap 'C-x
                                             (list (cons 'C-s 'save-buffer)
                                                   (cons 'C-c 'quit-editor))))
                     ;; In a terminal buffer this is how a line is submitted.
                     (cons 'M-x 'execute-command))))

;; ---------------- commands ----------------

(define (with-buffer ed f)
  (f (buf ed)))

(define-command beginning-of-line (ed arg) "Move to the first column."
  (buffer-point-set! (buf ed) (buffer-point-line (buf ed)) 0))

(define-command end-of-line (ed arg) "Move past the last character of the line."
  (define b (buf ed))
  (buffer-point-set! b (buffer-point-line b) (buffer-line-length b (buffer-point-line b))))

(define-command backward-char (ed arg) "Move one character left."
  (define b (buf ed))
  (cond [(> (buffer-point-col b) 0) (buffer-point-set! b (buffer-point-line b) (sub1 (buffer-point-col b)))]
        [(> (buffer-point-line b) 0) (buffer-goto-line-end! b (sub1 (buffer-point-line b)))]
        [else (void)]))

(define-command forward-char (ed arg) "Move one character right."
  (define b (buf ed))
  (cond [(< (buffer-point-col b) (buffer-line-length b (buffer-point-line b)))
         (buffer-point-set! b (buffer-point-line b) (add1 (buffer-point-col b)))]
        [(< (buffer-point-line b) (sub1 (buffer-line-count b))) (buffer-point-set! b (add1 (buffer-point-line b)) 0)]
        [else (void)]))

(define-command next-line (ed arg) "Move one line down."
  (define b (buf ed))
  (buffer-point-set! b (min (sub1 (buffer-line-count b)) (add1 (buffer-point-line b))) (buffer-point-col b)))

(define-command previous-line (ed arg) "Move one line up."
  (define b (buf ed))
  (buffer-point-set! b (max 0 (sub1 (buffer-point-line b))) (buffer-point-col b)))

(define-command delete-char (ed arg) "Delete the character after point."
  (delete-char-at-point! ed))

(define-command kill-line (ed arg) "Kill from point to the end of the line."
  (define b (buf ed))
  (define line (buffer-point-line b))
  (define from (buffer-point-col b))
  (define to (buffer-line-length b line))
  (editor-kill! ed (buffer-text-range b (buffer-position->index b (cons line from))
                                      (buffer-position->index b (cons line to))))
  (buffer-delete! b line from (- to from)))

(define-command yank (ed arg) "Paste the most recent kill."
  (define b (buf ed))
  (define text (editor-kill-ring-head ed))
  (when text
    (buffer-group b 'insert
                  (lambda ()
                    (define p (buffer-point b))
                    (define start (buffer-position->index b p))
                    (buffer-insert! b (car p) (cdr p) text)
                    ;; Remembered so M-y can swap it for the kill before it.
                    (editor-option-set! ed 'last-yank (cons start (string-length text)))
                    (editor-option-set! ed 'yank-index 0)
                    (editor-option-set! ed 'yank-ring-length (max 1 (editor-kill-ring-length ed)))
                    (void)))))

(define-command yank-pop (ed arg) "Replace the last yank with the kill before it."
  (define b (buf ed))
  (define last (editor-option-ref ed 'last-yank #f))
  (define ring (editor-option-ref ed 'yank-ring-length 1))
  (define index (modulo (add1 (editor-option-ref ed 'yank-index 0)) ring))
  (define text (and last (editor-kill-ring-ref ed index)))
  (cond
    [(not last) (editor-echo ed "Nothing to rotate; yank first")]
    [else
     (define start (car last))
     (buffer-group b 'yank-pop
                   (lambda ()
                     (buffer-delete-region! b (buffer-index->position b start)
                                            (buffer-index->position b (+ start (cdr last))))
                     (define p (buffer-index->position b start))
                     (buffer-insert! b (car p) (cdr p) text)))
     (editor-option-set! ed 'last-yank (cons start (string-length text)))
     (editor-option-set! ed 'yank-index index)]))

;; ---- words ----
;;
;; M-f, M-b and M-d are the three keys a reader presses without thinking, and
;; the rules of a word live in text.rkt so that a test can state them. What is
;; here is only the translation between an index into the buffer's text and a
;; point: the buffer joins its lines with newlines, so a word may end on the next
;; line, which is what "M-d takes the word that continues below" means.

(define (point-index b) (buffer-position->index b (buffer-point b)))

(define (index-point! b index)
  (define p (buffer-index->position b index))
  (buffer-point-set! b (car p) (cdr p))
  (void))

(define (prefix-count arg) (if (and (integer? arg) (positive? arg)) arg 1))

(define (word-index-forward b count)
  (define text (buffer-text b))
  (for/fold ([i (point-index b)]) ([_ (in-range count)])
    (word-forward text i)))

(define (word-index-backward b count)
  (define text (buffer-text b))
  (for/fold ([i (point-index b)]) ([_ (in-range count)])
    (word-backward text i)))

(define (word-span-forward text start count)
  ;; The index count words after start, where start is already the first
  ;; character of a word.
  (for/fold ([i start]) ([_ (in-range count)])
    (word-forward text i)))

(define (point-word-forward! ed arg)
  (define b (buf ed))
  (index-point! b (word-index-forward b (prefix-count arg))))

(define-command forward-word (ed arg) "Move past the end of the next word."
  (point-word-forward! ed arg))

(define-command backward-word (ed arg) "Move to the start of the previous word."
  (define b (buf ed))
  (index-point! b (word-index-backward b (prefix-count arg))))

(define-command kill-word (ed arg) "Kill from point to the end of the next word."
  (define b (buf ed))
  (define from (point-index b))
  (define to (word-index-forward b (prefix-count arg)))
  (when (> to from)
    (editor-kill! ed (buffer-text-range b from to))
    (buffer-delete-region! b (buffer-index->position b from) (buffer-index->position b to))))

(define-command backward-kill-word (ed arg) "Kill from point back to the start of the word."
  (define b (buf ed))
  (define from (word-index-backward b (prefix-count arg)))
  (define to (point-index b))
  (when (> to from)
    (editor-kill! ed (buffer-text-range b from to))
    (buffer-delete-region! b (buffer-index->position b from) (buffer-index->position b to))))

;; ---- balanced forms ----
;;
;; The scanner in sexp.rkt knows what a bracket is worth; these are the keys that
;; use it. Keeping point and the pane honest is the same three lines every time:
;; move the index, then let the existing visibility code catch up.

(define (sexp-index-forward b count)
  (define text (buffer-text b))
  (for/fold ([i (point-index b)]) ([_ (in-range count)])
    (sexp-forward text i)))

(define-command forward-sexp (ed arg) "Move past the end of the next balanced form."
  (define b (buf ed))
  (index-point! b (sexp-index-forward b (prefix-count arg))))

(define-command backward-sexp (ed arg) "Move to the start of the previous balanced form."
  (define b (buf ed))
  (define text (buffer-text b))
  (define i (for/fold ([i (point-index b)]) ([_ (in-range (prefix-count arg))])
              (sexp-backward text i)))
  (index-point! b i))

(define-command kill-sexp (ed arg) "Kill from point past the next balanced form."
  (define b (buf ed))
  (define text (buffer-text b))
  (define from (skip-blanks text (point-index b)))
  (define to (sexp-index-forward b (prefix-count arg)))
  (when (> to from)
    (editor-kill! ed (buffer-text-range b from to))
    (buffer-delete-region! b (buffer-index->position b from) (buffer-index->position b to))))

(define-command backward-up-list (ed arg) "Move to the bracket that opens the list point is in."
  (define b (buf ed))
  (define start (enclosing-list-start (buffer-text b) (point-index b)))
  (cond
    [start (index-point! b start)]
    [else (editor-echo ed "Not inside a list")]))

;; ---- indentation ----
;;
;; TAB asks one question, and in a Lisp file the answer comes from indent.rkt:
;; how deep is this line. Anywhere else it is the four spaces it always was, so
;; that a buffer with no rules is not a buffer that refuses to type.

(define (editor-lisp-buffer? ed)
  (and (memq (language-for-path (buffer-path (buf ed))) '(racket lisp)) #t))

(define (editor-rewrite-indent! ed b line want)
  ;; Replace one line's leading whitespace, keeping point on the character it was
  ;; on. The caller has already decided that `want` differs from what is there.
  (define have (leading-space-count (buffer-line b line)))
  (define col (buffer-point-col b))
  (define new-col (if (>= col have) (+ want (- col have)) want))
  (buffer-group b 'indent
    (lambda ()
      (buffer-replace-region! b (cons line 0) (cons line have) (make-string want #\space))))
  (when (= (buffer-point-line b) line)
    (buffer-point-set! b line new-col)))

(define (editor-indent-line! ed line)
  ;; One line, one undo step. A line that begins inside a string or a comment is
  ;; left exactly as it is, which is why the pure function answers #f.
  (define b (buf ed))
  (define want (lisp-indent-for-line (buffer-text b) line (editor-option-ref ed 'indent-width 2)))
  (cond
    [(not want) (void)]
    [(= want (leading-space-count (buffer-line b line))) (void)]
    [else (editor-rewrite-indent! ed b line want)]))

(define (editor-indent-lines! ed from to)
  ;; A range of lines as one undo step, so `M-x indent-region` is undone whole.
  (define b (buf ed))
  (buffer-group b 'indent
    (lambda ()
      (for ([line (in-range from (min to (buffer-line-count b)))])
        (editor-indent-line! ed line)))))

(define (editor-indent-for-tab! ed)
  (cond
    [(editor-lisp-buffer? ed) (editor-indent-line! ed (buffer-point-line (buf ed)))]
    [else (insert-text! ed (make-string (editor-option-ref ed 'tab-width 4) #\space))]))

(void (set-tab-command! editor-indent-for-tab!))

(define-command indent-line (ed arg) "Indent the current line, or insert spaces where there are no rules."
  (editor-indent-for-tab! ed))

(define-command newline-and-indent (ed arg) "Break the line and indent the new one."
  (insert-text! ed "\n")
  (when (editor-lisp-buffer? ed)
    (editor-indent-line! ed (buffer-point-line (buf ed)))))

(define-command indent-region (ed arg) "Indent every line of the region."
  (define r (buffer-region (buf ed)))
  (cond
    [(not r) (editor-echo ed "No active region")]
    [(not (editor-lisp-buffer? ed)) (editor-echo ed "No indentation rule for this language")]
    [else (editor-indent-lines! ed (car (car r)) (add1 (car (cdr r))))]))

(define-command indent-buffer (ed arg) "Indent every line of the buffer."
  (cond
    [(not (editor-lisp-buffer? ed)) (editor-echo ed "No indentation rule for this language")]
    [else (editor-indent-lines! ed 0 (buffer-line-count (buf ed)))]))

;; ---- commenting ----
;;
;; One marker per language, taken from the colouring table so the two cannot
;; disagree, and one column rule: the comment goes where the code starts. That is
;; what keeps a commented block readable, since the shape of the indentation
;; survives being commented out and coming back.

(define (editor-comment-target ed)
  ;; (values from to): the region's lines if there is one, else point's line.
  (define b (buf ed))
  (define r (buffer-region b))
  (cond
    [r (values (car (car r)) (car (cdr r)))]
    [else (values (buffer-point-line b) (buffer-point-line b))]))

(define (editor-lines b from to)
  (for/list ([i (in-range from (add1 to))]) (buffer-line b i)))

(define (editor-blank-line? line)
  (for/and ([c (in-string line)]) (or (char=? c #\space) (char=? c #\tab))))

(define (editor-commented? lines prefix)
  ;; True when there is at least one line of code and every such line already
  ;; starts with the marker, which is when the same key means "take it back".
  (define code (filter-not editor-blank-line? lines))
  (and (pair? code)
       (for/and ([line (in-list code)])
         (define at (leading-space-count line))
         (define rest (substring line at))
         (and (>= (string-length rest) (string-length prefix))
              (string=? prefix (substring rest 0 (string-length prefix)))))))

(define (editor-comment-apply! ed from to comment?)
  ;; Rewrite a run of lines as one undo step, keeping point on the character it
  ;; was on by shifting it as far as the line grew or shrank.
  (define b (buf ed))
  (define prefix (line-comment-prefix-for-path (buffer-path b)))
  (cond
    [(not prefix) (editor-echo ed "No comment syntax for this language")]
    [else
     (define lines (editor-lines b from to))
     (define new (if comment? (comment-lines lines prefix) (uncomment-lines lines prefix)))
     (cond
       [(equal? new lines) (void)]
       [else
        (define at-point? (<= from (buffer-point-line b) to))
        (define delta (if at-point?
                          (- (string-length (list-ref new (- (buffer-point-line b) from)))
                             (string-length (list-ref lines (- (buffer-point-line b) from))))
                          0))
        (buffer-group b 'comment
          (lambda ()
            (buffer-replace-region! b
                                    (cons from 0)
                                    (cons to (string-length (buffer-line b to)))
                                    (string-join new "\n"))))
        (when at-point?
          (define line (buffer-line b (buffer-point-line b)))
          (buffer-point-set! b (buffer-point-line b) (max 0 (min (string-length line)
                                                                (+ (buffer-point-col b) delta)))))])]))

(define-command comment-dwim (ed arg)
  "Comment the region or the line, or take the comment back when it is all comments."
  (define-values (from to) (editor-comment-target ed))
  (define b (buf ed))
  (define prefix (line-comment-prefix-for-path (buffer-path b)))
  (cond
    [(not prefix) (editor-echo ed "No comment syntax for this language")]
    [else (editor-comment-apply! ed from to (not (editor-commented? (editor-lines b from to) prefix)))]))

(define-command comment-region (ed arg) "Comment the region, or the line point is on."
  (define-values (from to) (editor-comment-target ed))
  (editor-comment-apply! ed from to #t))

(define-command uncomment-region (ed arg) "Uncomment the region, or the line point is on."
  (define-values (from to) (editor-comment-target ed))
  (editor-comment-apply! ed from to #f))

;; ---- rewriting a region ----
;;
;; Case, order and lines are one shape of change: take the region's text, hand
;; it to a function from text to text, put the answer back as one undo unit with
;; point at the end of it. The region's own text is compared first, so a command
;; that changes nothing leaves an empty undo step behind instead of one that
;; looks like an edit.

(define (region-indices b)
  (define r (buffer-region b))
  (and r (cons (buffer-position->index b (car r)) (buffer-position->index b (cdr r)))))

(define (editor-rewrite-region! ed label f)
  ;; -> the number of characters the region changed by, or #f without a region.
  (define b (buf ed))
  (define bounds (region-indices b))
  (cond
    [(not bounds) (editor-echo ed "No active region") #f]
    [else
     (define from (car bounds))
     (define to (cdr bounds))
     (define text (buffer-text-range b from to))
     (define new (f text))
     (cond
       [(string=? text new) 0]
       [else
        (buffer-group b label
                      (lambda ()
                        (buffer-replace-region! b (buffer-index->position b from)
                                                (buffer-index->position b to) new)))
        (- (string-length new) (string-length text))])]))

(define (region-lines-rewrite! ed label f)
  ;; f : (listof string) (boolean) -> (listof string), on the region's lines.
  (editor-rewrite-region!
   ed label
   (lambda (text)
     (define-values (lines terminated?) (split-lines text))
     (join-lines (f lines terminated?) terminated?))))

(define (report-region-change! ed noun delta)
  (cond
    [(not delta) (void)]
    [(zero? delta) (editor-echo ed (format "No change to the ~a" noun))]
    [else (editor-echo ed (format "Rewrote the ~a" noun))]))

(define-command upcase-region (ed arg) "Capitalise every letter of the region."
  (report-region-change! ed "region" (editor-rewrite-region! ed 'upcase string-upcase)))

(define-command downcase-region (ed arg) "Lowercase every letter of the region."
  (report-region-change! ed "region" (editor-rewrite-region! ed 'downcase string-downcase)))

(define-command capitalize-region (ed arg) "Capitalise the first letter of every word in the region."
  (report-region-change! ed "region" (editor-rewrite-region! ed 'capitalize string-titlecase)))

(define-command sort-lines (ed arg) "Sort the region's lines."
  (report-region-change!
   ed "lines"
   (region-lines-rewrite! ed 'sort (lambda (lines terminated?)
                                     (sort lines string<? #:key string-downcase)))))

(define-command reverse-lines (ed arg) "Reverse the order of the region's lines."
  (report-region-change!
   ed "lines"
   (region-lines-rewrite! ed 'reverse (lambda (lines terminated?) (reverse lines)))))

(define-command delete-duplicate-lines (ed arg)
  "Remove lines of the region that repeat an earlier one."
  (report-region-change!
   ed "lines"
   (region-lines-rewrite! ed 'unique (lambda (lines terminated?) (remove-duplicates lines)))))

;; Deleting lines by what they say is two commands with one rule: the region's
;; lines are kept or dropped by whether they match, and the newline that ended
;; the region survives the filter.
(define (editor-filter-lines! ed prompt drop?)
  (editor-minibuffer-start!
   ed prompt
   (lambda (ed pattern)
     (define rx (with-handlers ([exn:fail? (lambda (e) #f)])
                  (pregexp pattern)))
     (cond
       [(not rx) (editor-echo ed (format "Bad regexp: ~a" pattern))]
       [else
        (report-region-change!
         ed "lines"
         (region-lines-rewrite!
          ed (if drop? 'flush 'keep)
          (lambda (lines terminated?)
            (filter (lambda (line) (eq? (regexp-match? rx line) (not drop?))) lines))))]))))

(define-command flush-lines (ed arg) "Delete the region's lines that match a regexp."
  (editor-filter-lines! ed "Flush lines matching: " #t))

(define-command keep-lines (ed arg) "Delete the region's lines that do not match a regexp."
  (editor-filter-lines! ed "Keep lines matching: " #f))

;; ---- case on words ----
;;
;; The three case commands are one shape with three functions. With a region they
;; act on it, which is what people expect after selecting; without one they take
;; the word after point and leave point after that word, so pressing M-c twice
;; capitalises two words in a row.

(define (editor-case-word! ed arg f)
  (define b (buf ed))
  (cond
    [(buffer-region b) (report-region-change! ed "region" (editor-rewrite-region! ed 'case f))]
    [else
     (define from (skip-blanks (buffer-text b) (point-index b)))
     (define to (word-span-forward (buffer-text b) from (prefix-count arg)))
     (cond
       [(<= to from) (editor-echo ed "No word after point")]
       [else
        (define text (buffer-text-range b from to))
        (define new (f text))
        (cond
          [(string=? text new) (index-point! b to)]
          [else
           (buffer-group b 'case
                         (lambda ()
                           (buffer-replace-region! b (buffer-index->position b from)
                                                   (buffer-index->position b to) new)))
           (index-point! b (+ from (string-length new)))])])]))

(define-command upcase-word (ed arg) "Capitalise the letters of the next word, or of the region."
  (editor-case-word! ed arg string-upcase))

(define-command downcase-word (ed arg) "Lowercase the letters of the next word, or of the region."
  (editor-case-word! ed arg string-downcase))

(define-command capitalize-word (ed arg) "Capitalise the first letter of the next word, or of the region."
  (editor-case-word! ed arg capitalize-string))

;; ---- transposing ----
;;
;; Transposition is the smallest kind of edit that is not a replacement: two
;; things swap places, and point ends up after the pair. Every one of these works
;; on indices first and writes once, so it is one undo step and cannot leave the
;; text half-swapped if a check fails in the middle.

(define (editor-swap-ranges! ed label a b separator)
  ;; -> #t when something was swapped. Ranges are index pairs; separator is the
  ;; text between them, kept where it is.
  (define buf* (buf ed))
  (define text (buffer-text buf*))
  (define first (buffer-text-range buf* (car a) (cdr a)))
  (define second (buffer-text-range buf* (car b) (cdr b)))
  (define new (string-append second separator first))
  (cond
    [(string=? new (string-append first separator second)) #f]
    [else
     (buffer-group buf* label
                   (lambda ()
                     (buffer-replace-region! buf* (buffer-index->position buf* (car a))
                                             (buffer-index->position buf* (cdr b)) new)))
     (index-point! buf* (+ (car a) (string-length new)))
     #t]))

(define (editor-inside-word? text i)
  (and (> i 0) (< i (string-length text))
       (name-char? (string-ref text (sub1 i)))
       (name-char? (string-ref text i))))

(define (editor-transpose-words! ed)
  ;; "The word before point" is the one point is in, or the one that ends where
  ;; the blank space before point begins; "the word after" is the next one. Point
  ;; ends up after the pair, which is what makes repeated M-t walk a line.
  (define b (buf ed))
  (define text (buffer-text b))
  (define point (point-index b))
  (define e1 (if (editor-inside-word? text point) (word-forward text point)
                 (skip-back-space text point)))
  (define s1 (word-backward text e1))
  (define s2 (skip-blanks text (max e1 point)))
  (define e2 (word-forward text s2))
  (cond
    [(or (= s1 e1) (= s2 e2) (> e1 s2)) (editor-echo ed "Nothing to transpose")]
    [else
     (define between (buffer-text-range b e1 s2))
     (unless (editor-swap-ranges! ed 'transpose (cons s1 e1) (cons s2 e2) between)
       (editor-echo ed "Nothing to transpose"))]))

(define-command transpose-words (ed arg) "Swap the word before point with the one after it."
  (editor-transpose-words! ed))

(define-command transpose-sexps (ed arg) "Swap the balanced form before point with the one after it."
  (define b (buf ed))
  (define text (buffer-text b))
  (define point (point-index b))
  (define e1 (skip-back-space text point))
  (define s1 (sexp-backward text e1))
  (define s2 (skip-blanks text (max e1 point)))
  (define e2 (sexp-forward text s2))
  (cond
    [(or (= s1 e1) (= s2 e2) (> e1 s2)) (editor-echo ed "Nothing to transpose")]
    [else
     (define between (buffer-text-range b e1 s2))
     (unless (editor-swap-ranges! ed 'transpose (cons s1 e1) (cons s2 e2) between)
       (editor-echo ed "Nothing to transpose"))]))

(define-command transpose-chars (ed arg) "Swap the two characters before point."
  (define b (buf ed))
  (define line (buffer-point-line b))
  (define col (buffer-point-col b))
  (define len (buffer-line-length b line))
  (cond
    [(< len 2) (void)]
    [else
     (define at (cond [(zero? col) 0] [(>= col len) (- len 2)] [else (sub1 col)]))
     (define chars (buffer-line b line))
     (define a (string (string-ref chars at)))
     (define c (string (string-ref chars (add1 at))))
     (buffer-group b 'transpose
                   (lambda ()
                     (buffer-replace-region! b (cons line at) (cons line (+ at 2)) (string-append c a))))
     (buffer-point-set! b line (min len (+ at 2)))]))

;; ---- checking brackets ----

(define-command check-parens (ed arg) "Report the first unbalanced bracket in the buffer."
  (define b (buf ed))
  (define text (buffer-text b))
  (define problem (bracket-problem text))
  (cond
    [(not problem) (editor-echo ed "Brackets are balanced")]
    [else
     (define kind (car problem))
     (define at (cadr problem))
     (define line (add1 (car (buffer-index->position b at))))
     (define ch (string (string-ref text at)))
     (editor-echo ed
                  (case kind
                    [(unclosed) (format "Unclosed ~a at line ~a" ch line)]
                    [(unmatched-close) (format "Unmatched ~a at line ~a" ch line)]
                    [else (format "Mismatched ~a at line ~a" ch line)]))]))

;; ---- git ----
;;
;; The editor asks git and shows the answer in a buffer. Two commands cover the
;; daily loop: what is modified, and what changed in this file.

(define (buffer-or-cwd ed)
  (or (buffer-path (buf ed)) (current-directory)))

(define (buffer-directory ed)
  ;; Where to run a program for this buffer: its own folder. `buffer-or-cwd` is
  ;; the file itself, which is a fine place to start looking for a repository and
  ;; the wrong place to start a process.
  (define path (buffer-path (buf ed)))
  (cond
    [(not path) (current-directory)]
    [(directory-exists? path) path]
    [else (or (path-only path) (current-directory))]))

(define-command git-status (ed arg) "Show the working tree status in a buffer."
  (define root (git-root (buffer-or-cwd ed)))
  (cond
    [(not (git-executable)) (editor-echo ed "Git needs git on PATH")]
    [(not root) (editor-echo ed "Not inside a git repository")]
    [else
     (define entries (git-working-tree-status root))
     (define header (format "~a: ~a changed file~a"
                            (path->string root)
                            (length entries) (if (= 1 (length entries)) "" "s")))
     (editor-show-buffer! ed "*Git*"
                          (string-join
                           (cons header
                                 (if (null? entries)
                                     (list "" "Working tree clean")
                                     (map status-line entries)))
                           "\n"))
     (editor-echo ed header)]))

(define-command git-diff-buffer (ed arg) "Show the diff of the current file."
  (define path (buffer-path (buf ed)))
  (cond
    [(not (git-executable)) (editor-echo ed "Git needs git on PATH")]
    [(not path) (editor-echo ed "This buffer has no file")]
    [else
     (define root (git-root path))
     (cond
       [(not root) (editor-echo ed "Not inside a git repository")]
       [else
        (define diff (git-diff root (path->string (find-relative-path root path))))
        (cond
          [(string=? (string-trim diff) "") (editor-echo ed (format "No changes in ~a" (path->string path)))]
          [else
           (editor-show-buffer! ed "*Diff*" (string-trim diff #:right? #t))
           (editor-echo ed (format "Diff of ~a" (path->string (file-name-from-path path))))])])]))

;; ---------------- running commands ----------------
;;
;; Build and run are the same job: start a program, show what it printed, and
;; keep the places it named so M-g n can walk them. Diagnostics go into the
;; search list, so there is one error list in the editor, whichever tool filled
;; it.

(define (editor-run-command! ed label command [dir (current-directory)])
  (define result (run-capture command dir))
  (cond
    [(hash-ref result 'error #f) (editor-echo ed (hash-ref result 'error))]
    [else
     ;; What was run is worth running again: newest first, no duplicates.
     (define words (if (string? command) command (string-join command " ")))
     (editor-option-set! ed 'run-history
                         (cons words (remove (lambda (h) (string=? h words))
                                             (editor-option-ref ed 'run-history '()))))
     (define out (hash-ref result 'stdout ""))
     (define err (hash-ref result 'stderr ""))
     (define text (string-append out err))
     (define diagnostics (parse-diagnostics text dir))
     (define status (hash-ref result 'exit))
     (editor-show-buffer! ed label
                          (string-join
                           (append (list (format "$ ~a" (if (string? command) command
                                                            (string-join command " ")))
                                         "")
                                   (string-split (string-trim text #:right? #t) "\n")
                                   (list "" (if (zero? status) "Exited 0" (format "Exited ~a" status))))
                           "\n"))
     ;; One list, in the order the tool printed it.
     (when (pair? diagnostics)
       (editor-option-set! ed 'search-matches
                           (for/list ([d (in-list diagnostics)]) (list (car d) (cadr d) (cadddr d))))
       (editor-option-set! ed 'search-root dir)
       (editor-option-set! ed 'search-buffer #f)
       (editor-option-set! ed 'search-index -1))
     (editor-echo ed
                  (cond
                    [(and (zero? status) (null? diagnostics)) "Ok"]
                    [(null? diagnostics) (format "Failed with ~a; no file:line errors" status)]
                    [else (format "~a diagnostic~a" (length diagnostics)
                                  (if (= 1 (length diagnostics)) "" "s"))]))]))

(define-command compile (ed arg) "Run the project's build command."
  (define dir (buffer-directory ed))
  (define suggested (default-build-command dir))
  (editor-minibuffer-start!
   ed (if suggested (format "Compile (~a): " suggested) "Compile: ")
   (lambda (ed text)
     (define command (if (string=? text "") (or suggested "") text))
     (cond
       [(string=? command "") (editor-echo ed "No command")]
       [else (editor-run-command! ed "*Compile*" command dir)]))
   'compile (or suggested "")))

(define-command shell-command (ed arg) "Run a command and show its output."
  (define dir (buffer-directory ed))
  (editor-minibuffer-start!
   ed "Shell command: "
   (lambda (ed text)
     (unless (string=? text "") (editor-run-command! ed "*Shell*" text dir)))
   'shell ""))

;; ---------------- a terminal ----------------
;;
;; The program is a real one on the other end of pipes, and the buffer is its
;; screen. Nothing is read while waiting: output is taken when the frame is
;; built, so a program that prints slowly cannot stall the editor.

(define (terminal-buffer ed)
  (findf (lambda (b) (string=? (buffer-name b) "*Terminal*")) (editor-buffers ed)))

(define (editor-terminal-live? ed)
  (define t (editor-option-ref ed 'terminal #f))
  (and t (terminal-alive? t) #t))

(define (editor-poll-terminal! ed)
  ;; Called before every frame: take whatever the program wrote and append it.
  (define t (editor-option-ref ed 'terminal #f))
  (when t
    (define text (terminal-poll! t))
    (define b (terminal-buffer ed))
    (when (and b (not (string=? text "")))
      (define before (buffer-point b))
      (define at-end? (equal? before
                              (let ([last (sub1 (buffer-line-count b))])
                                (cons last (buffer-line-length b last)))))
      (buffer-goto-buffer-end! b)
      (buffer-insert! b (car (buffer-point b)) (cdr (buffer-point b)) text)
      (if at-end?
          (buffer-goto-buffer-end! b)
          (buffer-point-set! b (car before) (min (cdr before) (buffer-line-length b (car before))))))
    (define code (terminal-exit t))
    (when (and code (not (editor-option-ref ed 'terminal-reported? #f)))
      (editor-option-set! ed 'terminal-reported? #t)
      (editor-echo ed (format "Terminal exited ~a" code)))))

(define (editor-start-terminal! ed shell)
  ;; One terminal at a time: a second start would have nowhere to draw.
  (cond
    [(editor-terminal-live? ed)
     (editor-switch-buffer! ed "*Terminal*")
     (editor-echo ed "Terminal")]
    [else
     (with-handlers ([exn:fail? (lambda (e) (editor-echo ed (exn-message e)))])
       (define t (terminal-spawn shell (buffer-directory ed)))
       (editor-option-set! ed 'terminal t)
       (editor-option-set! ed 'terminal-reported? #f)
       (editor-show-buffer! ed "*Terminal*" "")
       (editor-echo ed (format "Terminal: ~a" (string-join shell " "))))]))

(define-command terminal (ed arg) "Start a shell in a buffer."
  (editor-start-terminal! ed (terminal-default-shell)))

(define-command racket-repl (ed arg) "Start a Racket REPL in the terminal buffer."
  (define racket-exe (or (find-executable-path "racket") (find-executable-path "racket.exe") "racket"))
  (editor-start-terminal! ed (list racket-exe "-i")))

(define-command terminal-send (ed arg) "Send the current line to the terminal."
  (define t (editor-option-ref ed 'terminal #f))
  (cond
    [(not (and t (terminal-alive? t))) (editor-echo ed "No terminal is running")]
    [else
     (define b (buf ed))
     (define text (string-trim (buffer-line b (buffer-point-line b))))
     (terminal-send! t text)
     (editor-echo ed (if (string=? text "") "Sent an empty line" (format "Sent: ~a" text)))]))

;; ---------------- language servers ----------------
;;
;; One server per editor. It is started on demand from `BURIN_LSP` (or the
;; `lsp-command` option), told about the buffer before every question, and asked
;; only the two things the editor can show without a UI of its own: where a name
;; is defined, and what it means.

(define (editor-lsp-command ed)
  (or (editor-option-ref ed 'lsp-command #f) (getenv "BURIN_LSP") #f))

(define (editor-lsp-live? ed)
  (define l (editor-option-ref ed 'lsp #f))
  (and l (lsp-alive? l) #t))

(define (editor-lsp-start! ed command)
  (define words (if (string? command) (split-command-line command) command))
  (cond
    [(null? words) (editor-echo ed "No language server command")]
    [else
     (with-handlers ([exn:fail? (lambda (e) (editor-echo ed (exn-message e)) #f)])
       (define l (lsp-start words (buffer-directory ed)))
       (editor-option-set! ed 'lsp l)
       (editor-option-set! ed 'lsp-open '())
       (lsp-request! l "initialize"
                     (hasheq 'processId #f
                             'rootUri (path->uri (buffer-directory ed))
                             'capabilities (hasheq)))
       (lsp-notify! l "initialized" (hasheq))
       l)]))

(define (editor-lsp-sync! ed l)
  ;; The server is told the whole buffer each time: the editor has no incremental
  ;; story worth the extra protocol, and a full replace is always correct.
  (define b (buf ed))
  (define path (buffer-path b))
  (when path
    (define uri (path->uri path))
    (define text (buffer-text b))
    (cond
      [(member uri (editor-option-ref ed 'lsp-open '()))
       (lsp-notify! l "textDocument/didChange"
                    (hasheq 'textDocument (hasheq 'uri uri)
                            'contentChanges (list (hasheq 'text text))))]
      [else
       (editor-option-set! ed 'lsp-open (cons uri (editor-option-ref ed 'lsp-open '())))
       (lsp-notify! l "textDocument/didOpen"
                    (hasheq 'textDocument (hasheq 'uri uri 'languageId (symbol->string
                                                                        (language-for-path path))
                                                  'version 1 'text text)))])))

(define (editor-lsp-position ed)
  (define b (buf ed))
  (hasheq 'line (buffer-point-line b) 'character (buffer-point-col b)))

(define (editor-lsp-absorb! ed l)
  ;; A server publishes diagnostics whenever it likes, not only in answers. What
  ;; arrived goes into the same error list a build fills, so M-g n walks it. The
  ;; server counts lines and columns from zero; that list counts lines from one.
  (define ds (lsp-take-diagnostics! l))
  (when (pair? ds)
    (define root (buffer-directory ed))
    (define shown (for/list ([d (in-list ds)])
                    (list (car d) (add1 (cadr d)) (add1 (caddr d)) (cadddr d))))
    (editor-option-set! ed 'diagnostics shown)
    (editor-option-set! ed 'search-matches
                        (for/list ([d (in-list shown)]) (list (car d) (cadr d) (cadddr d))))
    (editor-option-set! ed 'search-root root)
    (editor-option-set! ed 'search-buffer #f)
    (editor-option-set! ed 'search-index -1))
  ds)

(define (editor-lsp-request ed method)
  ;; -> the answer, or #f with the reason already in the echo area.
  (define command (editor-lsp-command ed))
  (define l (or (and (editor-lsp-live? ed) (editor-option-ref ed 'lsp #f))
                (and command (editor-lsp-start! ed command))))
  (cond
    [(not l)
     (editor-echo ed "No language server: set BURIN_LSP or M-x language-server")
     #f]
    [(not (buffer-path (buf ed)))
     (editor-echo ed "This buffer has no file")
     #f]
    [else
     (with-handlers ([exn:fail? (lambda (e) (editor-echo ed (exn-message e)) #f)])
       (editor-lsp-sync! ed l)
       (define answer
         (lsp-request! l method
                       (hasheq 'textDocument (hasheq 'uri (path->uri (buffer-path (buf ed))))
                               'position (editor-lsp-position ed))))
       (editor-lsp-absorb! ed l)
       answer)]))

(define-command language-server (ed arg) "Start a language server."
  (define suggested (or (editor-lsp-command ed) ""))
  (editor-minibuffer-start!
   ed (format "Language server (~a): " suggested)
   (lambda (ed text)
     (define command (if (string=? text "") suggested text))
     (unless (string=? command "")
       (when (editor-lsp-live? ed) (lsp-stop! (editor-option-ref ed 'lsp #f)))
       (editor-option-set! ed 'lsp-command command)
       (when (editor-lsp-start! ed command) (editor-echo ed "Language server started"))))
   'shell suggested))

(define-command lsp-definition (ed arg) "Go to where the name under point is defined."
  (define result (editor-lsp-request ed "textDocument/definition"))
  (when result
    (define where (location-of result))
    (cond
      [(not where) (editor-echo ed "No definition found")]
      [else
       (define-values (path line col) (values (car where) (cadr where) (caddr where)))
       (editor-open-file! ed path)
       (buffer-point-set! (buf ed) line (min col (buffer-line-length (buf ed) line)))
       (editor-ensure-visible! ed)
       (editor-echo ed (format "~a:~a" (path->string (file-name-from-path path)) (add1 line)))])))

(define-command lsp-hover (ed arg) "Show what the name under point means."
  (define result (editor-lsp-request ed "textDocument/hover"))
  (when result
    (define text (string-trim (hover-text result)))
    (cond
      [(string=? text "") (editor-echo ed "Nothing to say about that")]
      [else
       ;; The answer is worth keeping, but not worth leaving the file for.
       (define back (buffer-name (editor-current-buffer ed)))
       (editor-show-buffer! ed "*Hover*" text)
       (editor-switch-buffer! ed back)
       (editor-echo ed (car (string-split text "\n")))])))

(define-command lsp-diagnostics (ed arg) "List what the language server complains about."
  (define ds (editor-option-ref ed 'diagnostics '()))
  (cond
    [(null? ds) (editor-echo ed "No diagnostics")]
    [else
     (editor-show-buffer! ed "*Diagnostics*"
                          (string-join
                           (for/list ([d (in-list ds)]) (diagnostic-line d))
                           "\n"))
     (editor-echo ed (format "~a diagnostic~a" (length ds) (if (= 1 (length ds)) "" "s")))]))

(define-command lsp-stop (ed arg) "Stop the language server."
  (define l (editor-option-ref ed 'lsp #f))
  (cond
    [l (lsp-stop! l)
        (editor-option-set! ed 'lsp #f)
        (editor-option-set! ed 'lsp-open '())
        (editor-echo ed "Language server stopped")]
    [else (editor-echo ed "No language server is running")]))

(define-command kill-region (ed arg) "Kill the active region."
  (define b (buf ed))
  (define r (buffer-region b))
  (cond
    [r (editor-kill! ed (range-text b (car r) (cdr r)))
        (buffer-delete-region! b (car r) (cdr r))
        (buffer-mark-clear! b)]
    [else (editor-echo ed "No active region")]))

(define-command copy-region (ed arg) "Copy the active region to the kill ring."
  (define b (buf ed))
  (define r (buffer-region b))
  (cond
    [r (editor-kill! ed (range-text b (car r) (cdr r)))
        (buffer-mark-clear! b)
        (editor-echo ed "Copied")]
    [else (editor-echo ed "No active region")]))

(define-command set-mark (ed arg) "Start a region at point."
  (define b (buf ed))
  (buffer-mark-set! b (buffer-point-line b) (buffer-point-col b))
  (editor-echo ed "Mark set"))

(define-command keyboard-quit (ed arg) "Cancel the current operation."
  (editor-clear-pending! ed)
  (buffer-mark-clear! (buf ed))
  (when (editor-mini-active? ed) (editor-minibuffer-cancel! ed))
  (editor-echo ed "Quit"))

(define-command undo (ed arg) "Undo the last change."
  (buffer-undo! (buf ed)))

(define-command redo (ed arg) "Redo the last undone change."
  (buffer-redo! (buf ed)))

(define-command save-buffer (ed arg) "Save the current buffer."
  (editor-save! ed))

(define-command write-file (ed arg) "Save the current buffer under a new name."
  (editor-save-as! ed))

;; ---- looking at results ----
;;
;; *Search*, *Git* and *Diff* are plain buffers, so the thing that makes them
;; useful is one command that reads the line under point and goes there.

(define (line-at-point ed)
  (define b (buf ed))
  (buffer-line b (buffer-point-line b)))

(define (open-result-line! ed root line)
  ;; "path:line: text" (search), " M path" (git status) or an indented tree
  ;; entry. Anything else is left alone with a message rather than a guess.
  (define search (regexp-match #rx"^(.+):([0-9]+):" line))
  (define status (regexp-match #rx"^([ MADRCU?!])([ MADRCU?!])[ \t]+(.+)$" line))
  (define (open! path echoed)
    (cond
      [(directory-exists? path) (editor-echo ed (format "~a is a directory" echoed))]
      [else
       (editor-open-file! ed path)
       (editor-echo ed echoed)]))
  (cond
    [search
     (define named (string->path (cadr search)))
     ;; A panel may name a file by a path from anywhere, so an absolute one is
     ;; taken as given instead of being joined onto the root.
     (define path (if (absolute-path? named) named (build-path root named)))
     (editor-open-file! ed path)
     (editor-goto-position! ed (sub1 (string->number (caddr search))) 0)
     (editor-ensure-visible! ed)
     (editor-echo ed (format "~a:~a" (cadr search) (caddr search)))]
    [status (open! (build-path root (cadddr status)) (cadddr status))]
    ;; A tree line is indentation plus a path; a recent-files line is a whole
    ;; path. Either way it has to name a file that is there.
    [else
     (define trimmed (string-trim line #px"^\\s+|\\s+$"))
     (define candidate (and (not (string=? trimmed "")) (string->path trimmed)))
     (define path (and candidate
                      (if (absolute-path? candidate) candidate (build-path root candidate))))
     (cond
       [(and path (file-exists? path)) (open! path trimmed)]
       [else (editor-echo ed "No file named on this line")])]))

(define-command open-at-point (ed arg) "Open the file named on the current line."
  (define root (editor-option-ref ed 'search-root (project-root)))
  ;; In the tree the line is only a basename, so the row it came from is what
  ;; names the file.
  (define rows (and (string=? (buffer-name (buf ed)) "*Tree*")
                    (editor-option-ref ed 'tree-rows #f)))
  (define line (buffer-point-line (buf ed)))
  (cond
    [(and rows (< line (length rows)))
     (define path (build-path root (car (list-ref rows line))))
     (cond
       [(directory-exists? path) (editor-echo ed "That is a directory")]
       [else (editor-open-file! ed path) (editor-echo ed (car (list-ref rows line)))])]
    [else (open-result-line! ed root (line-at-point ed))]))

(define (tree-root ed) (editor-option-ref ed 'search-root (project-root)))

(define (tree-row-path ed)
  ;; The row under point, as (list relative-path directory?), or #f when point
  ;; is not on a row of the tree. Everything that edits the tree starts here,
  ;; so a command run in another buffer never guesses at a name.
  (define rows (editor-option-ref ed 'tree-rows #f))
  (define line (buffer-point-line (buf ed)))
  (and rows
       (string=? (buffer-name (buf ed)) "*Tree*")
       (< line (length rows))
       (list (car (list-ref rows line)) (caddr (list-ref rows line)))))

(define (tree-redraw! ed)
  ;; Redraw the tree in place. It stays text, so nothing has to learn a widget.
  (define root (tree-root ed))
  (define rows (tree-rows root))
  (editor-option-set! ed 'tree-rows rows)
  (define existing (findf (lambda (w) (string=? (buffer-name (window-buffer w)) "*Tree*"))
                          (editor-windows ed)))
  (when existing
    (define prev (editor-cur-window ed))
    (set-editor-cur-window! ed existing)
    (editor-show-buffer! ed "*Tree*" (tree-text rows))
    (set-editor-cur-window! ed prev))
  rows)

(define (tree-report! ed what)
  (tree-redraw! ed)
  (editor-echo ed what))

(define (tree-prompt ed label initial handle)
  ;; A tree edit asks for a name with the row's own path already in it, so
  ;; renaming is edit-the-leaf rather than type-the-path.
  (editor-minibuffer-start! ed label handle 'file initial))

(define (within-path? dir p)
  ;; Is p inside dir? Compared as text with one separator so "a/b" is not seen as
  ;; inside "a", and case-insensitively because Windows is.
  (define (flat x) (string-replace (path->string (path->complete-path x)) "\\" "/"))
  (define d (flat dir))
  (define s (flat p))
  (define d* (if (regexp-match? #rx"/$" d) d (string-append d "/")))
  (and (> (string-length s) (string-length d*))
       (string-ci=? d* (substring s 0 (string-length d*)))))

(define (editor-repath-buffers! ed old new)
  ;; Buffers keep pointing at the file they came from, so they follow a rename
  ;; instead of saving to a name that no longer exists.
  (for ([b (in-list (editor-buffers ed))])
    (define p (buffer-path b))
    (when p
      (define p* (path->complete-path p))
      (define moved
        (cond
          [(same-path? p* old) new]
          [(within-path? old p*) (build-path new (find-relative-path (path->complete-path old) p*))]
          [else #f]))
      (when moved
        (buffer-path-set! b moved)
        (set-buffer-name! b (path->string (file-name-from-path moved)))))))

(define (tree-shown root path)
  ;; Everything in a tree edit is reported relative to the root, because that is
  ;; how the row was named.
  (tree-relative root path))

(define (tree-initial row)
  ;; A new name starts from the row: inside a directory row, or editing the leaf
  ;; of a file row.
  (cond
    [(not row) ""]
    [(cadr row) (string-append (car row) "/")]
    [else (car row)]))

(define (tree-new-file-handler ed root text)
  (define result (tree-new-file! root text))
  (cond
    [(error-result? result) (editor-echo ed (cdr result))]
    [else
     (tree-redraw! ed)
     (editor-open-file! ed result)
     (editor-echo ed (format "Created ~a" (tree-shown root result)))]))

(define (tree-new-directory-handler ed root text)
  (define result (tree-new-directory! root text))
  (cond
    [(error-result? result) (editor-echo ed (cdr result))]
    [else (tree-report! ed (format "Created ~a/" (tree-shown root result)))]))

(define (tree-leaf path)
  (last (string-split path "/")))

(define (tree-in-directory path)
  ;; The directory part of a row, with a trailing slash, or "" at the root.
  (define parts (string-split path "/"))
  (if (> (length parts) 1) (string-append (string-join (drop-right parts 1) "/") "/") ""))

(define (tree-target row text)
  ;; A rename names the leaf; a name with a separator in it is taken as a path
  ;; from the root, which is how a file is moved to another directory.
  (define trimmed (string-trim text))
  (if (regexp-match? #rx"[/\\\\]" trimmed)
      trimmed
      (string-append (tree-in-directory (car row)) trimmed)))

(define (tree-rename-handler ed root row text)
  (define target (tree-target row text))
  (define result (tree-rename! root (car row) target))
  (cond
    [(error-result? result) (editor-echo ed (cdr result))]
    [else
     (editor-repath-buffers! ed (build-path (path->complete-path root) (car row)) result)
     (tree-report! ed (format "Renamed ~a to ~a" (car row) (tree-shown root result)))]))

(define (tree-delete-handler ed root row text)
  (cond
    [(not (string=? (string-downcase (string-trim text)) "yes"))
     (editor-echo ed (format "Kept ~a" (car row)))]
    [else
     (define result (tree-delete! root (car row)))
     (cond
       [(error-result? result) (editor-echo ed (cdr result))]
       [else (tree-report! ed (format "Deleted ~a" (car row)))])]))

(define-command tree-new-file (ed arg) "Create a file, in the tree's directory."
  (define root (tree-root ed))
  (tree-prompt ed "New file: " (tree-initial (tree-row-path ed))
               (lambda (ed text) (tree-new-file-handler ed root text))))

(define-command tree-new-directory (ed arg) "Create a directory in the project tree."
  (define root (tree-root ed))
  (define row (tree-row-path ed))
  (define initial (if (and row (cadr row))
                      (string-append (car row) "/")
                      (if row (path->string (path-only (string->path (car row)))) "")))
  (tree-prompt ed "New directory: " initial
               (lambda (ed text) (tree-new-directory-handler ed root text))))

(define-command tree-rename (ed arg) "Rename the file or directory on the tree row."
  (define root (tree-root ed))
  (define row (tree-row-path ed))
  (cond
    [(not row) (editor-echo ed "Point is not on a tree row")]
    [else
     (tree-prompt ed (format "Rename ~a to: " (car row)) (tree-leaf (car row))
                  (lambda (ed text) (tree-rename-handler ed root row text)))]))

(define-command tree-delete (ed arg) "Delete the tree row, after being told yes."
  (define root (tree-root ed))
  (define row (tree-row-path ed))
  (cond
    [(not row) (editor-echo ed "Point is not on a tree row")]
    [else
     (define what (if (cadr row) (format "~a and everything in it" (car row)) (car row)))
     (tree-prompt ed (format "Delete ~a? Type yes: " what) ""
                  (lambda (ed text) (tree-delete-handler ed root row text)))]))

(define (outline-label root path)
  ;; A path that is inside the project is shown relative to it, the way the tree
  ;; shows it; one that is not is shown whole, because a short label that does
  ;; not resolve is worse than a long one that does.
  (define rel (tree-relative root path))
  (if (string-prefix? rel "..")
      (path->string (path->complete-path path))
      rel))

(define (outline-line label row)
  (define-values (line kind name) (apply values row))
  (if label (format "~a:~a: ~a ~a" label line kind name) (format "  ~a ~a" line name)))

(define-command outline (ed arg) "List what the current buffer defines."
  ;; The list is "path:line: kind name", which is the shape `open-at-point`
  ;; already knows how to follow, so a definition is one command away.
  (define b (buf ed))
  (define path (buffer-path b))
  (define root (project-root))
  (define label (and path (outline-label root path)))
  (define rows (outline-rows (buffer-text b)))
  (define text (if (null? rows)
                   (format "No definitions in ~a" (buffer-name b))
                   (string-join (for/list ([r (in-list rows)]) (outline-line label r)) "\n")))
  (editor-option-set! ed 'search-root (or (and path (if (string-prefix? (tree-relative root path) "..")
                                                        (path-only (path->complete-path path))
                                                        root))
                                          root))
  (define existing (findf (lambda (w) (string=? (buffer-name (window-buffer w)) "*Outline*"))
                          (editor-windows ed)))
  (cond
    [existing
     (define prev (editor-cur-window ed))
     (set-editor-cur-window! ed existing)
     (editor-show-buffer! ed "*Outline*" text)
     (set-editor-cur-window! ed prev)]
    [else
     (when (= (length (editor-windows ed)) 1) (editor-split-window! ed 'h))
     (editor-show-buffer! ed "*Outline*" text)
     (editor-other-window! ed)])
  (editor-echo ed (format "~a definition~a" (length rows) (if (= 1 (length rows)) "" "s"))))

(define-command project-tree (ed arg) "Show the project's files in a pane."
  ;; The tree is a buffer of indented paths, so `open-at-point` on a line is how
  ;; you get from the tree to the file. Running this again redraws it in place.
  (define root (project-root))
  (define rows (tree-rows root))
  (editor-option-set! ed 'search-root root)
  (editor-option-set! ed 'tree-rows rows)
  (define existing (findf (lambda (w) (string=? (buffer-name (window-buffer w)) "*Tree*"))
                          (editor-windows ed)))
  (cond
    [existing
     (define prev (editor-cur-window ed))
     (set-editor-cur-window! ed existing)
     (editor-show-buffer! ed "*Tree*" (tree-text rows))
     (set-editor-cur-window! ed prev)]
    [else
     (when (= (length (editor-windows ed)) 1) (editor-split-window! ed 'h))
     (editor-show-buffer! ed "*Tree*" (tree-text rows))
     (editor-other-window! ed)])           ; the tree opens beside the code, not on it
  (editor-echo ed (format "~a entries under ~a" (length rows) (path->string root))))

(define-command panels (ed arg) "List the panels plugins offer."
  (define slots (plugin-slots))
  (editor-show-buffer! ed "*Panels*"
                       (if (null? slots)
                           "No plugin offers a panel"
                           (string-join (for/list ([s (in-list slots)])
                                          (format "~a  ~a" (car s) (cadr s)))
                                        "\n")))
  (editor-echo ed (format "~a panel~a" (length slots) (if (= 1 (length slots)) "" "s"))))

(define (panel-buffer-name name) (format "*Panel: ~a*" name))

(define (editor-draw-panel! ed name)
  ;; A panel is text: the plugin computes it, the editor puts it in a buffer.
  ;; A renderer that throws costs its own panel and nothing else.
  (define renderer (plugin-slot-renderer name))
  (cond
    [(not renderer) (editor-echo ed (format "No plugin offers a panel called ~a" name))]
    [else
     (define text
       (with-handlers ([exn:fail? (lambda (e) (format "Panel error: ~a" (exn-message e)))])
         (define drawn (renderer ed))
         (cond
           [(string? drawn) drawn]
           [(list? drawn) (string-join (map (lambda (l) (if (string? l) l (format "~a" l))) drawn) "\n")]
           [else (format "~a" drawn)])))
     ;; A panel's lines are read by `open-at-point`, so the root it resolves
     ;; against is the project's: a panel may say "core/one.rkt:12: ...".
     (editor-option-set! ed 'search-root (project-root))
     (define existing (findf (lambda (w) (string=? (buffer-name (window-buffer w)) (panel-buffer-name name)))
                             (editor-windows ed)))
     (cond
       [existing
        (define prev (editor-cur-window ed))
        (set-editor-cur-window! ed existing)
        (editor-show-buffer! ed (panel-buffer-name name) text)
        (set-editor-cur-window! ed prev)]
       [else
        (when (= (length (editor-windows ed)) 1) (editor-split-window! ed 'h))
        (editor-show-buffer! ed (panel-buffer-name name) text)
        (editor-other-window! ed)])
     (editor-echo ed (format "Panel ~a" name))]))

(define-command show-panel (ed arg) "Show a panel a plugin offers."
  (cond
    [(null? (plugin-slots)) (editor-echo ed "No plugin offers a panel")]
    [else
     (editor-minibuffer-start!
      ed "Panel: "
      (lambda (ed text)
        (unless (string=? text "")
          (editor-draw-panel! ed (string->symbol text))))
      'panel "")]))

(define-command refresh-panel (ed arg) "Redraw the panel in this buffer."
  (define name (buffer-name (buf ed)))
  (define m (regexp-match #rx"^\\*Panel: (.+)\\*$" name))
  (cond
    [m (editor-draw-panel! ed (string->symbol (cadr m)))]
    [else (editor-echo ed "This buffer is not a panel")]))

;; ---- minor modes ----
;;
;; A minor mode is on per buffer, beside whatever major mode the file chose, and
;; the only thing the editor has to do about it is remember which ones are on:
;; the keymap comes from the mode itself, through editor-keymaps.

(define (editor-active-minor-modes ed) (editor-option-ref ed 'active-minor-modes '()))

(define (editor-minor-mode-on? ed name)
  (and (for/or ([m (in-list (editor-active-minor-modes ed))])
         (eq? (minor-mode-name m) name))
       #t))

(define (editor-set-minor-mode! ed name on?)
  ;; Idempotent: turning on one that is on, or off one that is off, is a no-op
  ;; with a message, because that is what a keypress should do.
  (define m (find-minor-mode name))
  (cond
    [(not m)
     (editor-echo ed (format "No minor mode called ~a" name))
     #f]
    [else
     (define active (editor-active-minor-modes ed))
     (editor-option-set! ed 'active-minor-modes
                         (if on?
                             (if (editor-minor-mode-on? ed name)
                                 active
                                 (append active (list m)))
                             (filter (lambda (x) (not (eq? (minor-mode-name x) name))) active)))
     (editor-echo ed (format "~a ~a" (minor-mode-label m) (if on? "on" "off")))
     on?]))

(define (editor-toggle-minor-mode! ed name)
  (editor-set-minor-mode! ed name (not (editor-minor-mode-on? ed name))))

(define-command toggle-minor-mode (ed arg) "Turn a minor mode on or off."
  (cond
    [(null? (all-minor-modes)) (editor-echo ed "No minor mode is on offer")]
    [else
     (editor-minibuffer-start!
      ed "Minor mode: "
      (lambda (ed text)
        (unless (string=? text "")
          (editor-toggle-minor-mode! ed (string->symbol text))))
      'mode "")]))

(define-command minor-modes (ed arg) "List the minor modes and which are on."
  (define rows
    (for/list ([m (in-list (all-minor-modes))])
      (format "~a~a  ~a"
              (if (editor-minor-mode-on? ed (minor-mode-name m)) "* " "  ")
              (minor-mode-name m)
              (minor-mode-label m))))
  (editor-show-buffer! ed "*Minor modes*"
                       (if (null? rows) "No minor mode is on offer" (string-join rows "\n")))
  (editor-echo ed (format "~a minor mode~a" (length rows) (if (= 1 (length rows)) "" "s"))))

(define-command recent-files (ed arg) "Show the files opened lately."
  (define paths (recent-load))
  (editor-show-buffer! ed "*Recent*"
                       (if (null? paths)
                           "No recent files yet"
                           (string-join paths "\n")))
  (editor-echo ed (format "~a recent file~a" (length paths) (if (= 1 (length paths)) "" "s"))))

(define-command revert-buffer (ed arg) "Reload the current file from disk."
  (define b (buf ed))
  (define path (buffer-path b))
  (cond
    [(not path) (editor-echo ed "This buffer has no file")]
    [(not (file-exists? path)) (editor-echo ed (format "~a is gone" (path->string path)))]
    [else
     (define text (file->string path))
     (buffer-group b 'revert
                  (lambda ()
                    (define last-line (sub1 (buffer-line-count b)))
                    (buffer-delete-region! b (cons 0 0)
                                           (cons last-line (buffer-line-length b last-line)))
                    (buffer-insert! b 0 0 text)))
     (set-buffer-modified?! b #f)
     (buffer-point-set! b 0 0)
     (editor-echo ed (format "Reverted ~a" (path->string path)))]))

(define-command list-buffers (ed arg) "List the open buffers."
  (define rows
    (for/list ([b (in-list (editor-buffers ed))])
      (format "~a  ~a  ~a"
              (buffer-display-name b)
              (if (buffer-modified? b) "modified" "        ")
              (if (buffer-path b) (path->string (buffer-path b)) "[no file]"))))
  (editor-show-buffer! ed "*Buffers*"
                       (string-join (cons (format "~a buffer~a" (length rows)
                                                  (if (= 1 (length rows)) "" "s"))
                                          rows)
                                    "\n"))
  (editor-echo ed (format "~a buffers" (length rows))))

(define-command find-file (ed arg) "Open a file."
  (editor-minibuffer-start! ed "Find file: "
                            (lambda (ed text) (unless (string=? text "") (editor-open-file! ed text)))
                            'file ""))

(define-command switch-buffer (ed arg) "Switch to another buffer."
  (editor-switch-buffer! ed))

;; ---- windows ----
;;
;; Splits show the current buffer twice; the second pane is where you put the
;; other file. Everything about layout is in the window tree, so these commands
;; are the only place the rest of the editor notices that windows exist.

(define-command split-window-below (ed arg) "Split the window, one pane above the other."
  (editor-split-window! ed 'v)
  (editor-echo ed "Split below"))

(define-command split-window-right (ed arg) "Split the window, one pane beside the other."
  (editor-split-window! ed 'h)
  (editor-echo ed "Split right"))

(define-command other-window (ed arg) "Move to the next window."
  (editor-other-window! ed)
  (editor-ensure-visible! ed)
  (editor-echo ed (format "Window ~a of ~a"
                          (add1 (or (index-of (editor-windows ed) (editor-cur-window ed) eq?) 0))
                          (length (editor-windows ed)))))

(define-command delete-window (ed arg) "Close this window."
  (if (editor-delete-window! ed)
      (begin (editor-ensure-visible! ed) (editor-echo ed "Window closed"))
      (editor-echo ed "Only one window")))

(define-command delete-other-windows (ed arg) "Close every window but this one."
  (editor-delete-other-windows! ed)
  (editor-ensure-visible! ed)
  (editor-echo ed "One window"))

;; A resize moves cells between the current pane and its neighbour in the split
;; that holds them. A prefix count is how many cells; negative shrinks.
(define (resize-arg ed arg)
  (cond [(and (number? arg) (not (zero? arg))) arg]
        [(and (number? arg) (zero? arg)) 1]
        [else 1]))

(define (editor-resize-report! ed delta direction)
  (define n (resize-arg ed delta))
  (if (editor-resize-window! ed n direction)
      (begin (editor-ensure-visible! ed)
             (editor-echo ed (format "~a by ~a cell~a"
                                     (if (> n 0) "Enlarged" "Shrank")
                                     (abs n) (if (= 1 (abs n)) "" "s"))))
      (editor-echo ed (cond
                        [(and (> n 0) (eq? direction 'v)) "No pane to take rows from"]
                        [(> n 0) "No pane to take columns from"]
                        [(eq? direction 'v) "No rows to give"]
                        [else "No columns to give"]))))

(define-command enlarge-window (ed arg) "Make this pane taller, taking rows from its neighbour."
  (editor-resize-report! ed arg 'v))

(define-command shrink-window (ed arg) "Make this pane shorter, giving rows to its neighbour."
  (editor-resize-report! ed (- (resize-arg ed arg)) 'v))

(define-command enlarge-window-horizontally (ed arg)
  "Make this pane wider, taking columns from its neighbour."
  (editor-resize-report! ed arg 'h))

(define-command shrink-window-horizontally (ed arg)
  "Make this pane narrower, giving columns to its neighbour."
  (editor-resize-report! ed (- (resize-arg ed arg)) 'h))

(define-command kill-buffer (ed arg) "Close the current buffer."
  (editor-kill-buffer! ed))

(define-command quit-editor (ed arg) "Quit Burin."
  (editor-quit! ed))

;; ---- incremental search ----
;;
;; The point jumps while the pattern is still being typed, and ESC puts it back
;; where the search started. Both need a hook below the command layer: the
;; minibuffer changes and cancels in `modal.rkt`.

(define (editor-isearch! ed text [backward? #f])
  (define origin (editor-option-ref ed 'isearch-origin (cons 0 0)))
  (define b (buf ed))
  (buffer-point-set! b (car origin) (cdr origin))
  (unless (string=? text "")
    (search-forward! ed text backward? #:inclusive? #t)))

(minibuffer-change-hook
 (lambda (ed)
   (define m (editor-mini ed))
   (when (and m (eq? (minibuffer-kind m) 'search))
     (editor-isearch! ed (editor-mini-text ed)
                      (editor-option-ref ed 'isearch-backward? #f)))))

(minibuffer-cancel-hook
 (lambda (ed)
   (define m (editor-mini ed))
   (when (and m (eq? (minibuffer-kind m) 'search))
     (define origin (editor-option-ref ed 'isearch-origin #f))
     (when origin (buffer-point-set! (buf ed) (car origin) (cdr origin))))))

(define (isearch-accept! ed text direction)
  ;; Vim's `/` finds the *next* occurrence, so a match already under the caret
  ;; is skipped when the search is accepted without moving.
  (define origin (editor-option-ref ed 'isearch-origin #f))
  (editor-option-set! ed 'search text)
  (when (and (not (string=? text "")) origin
             (equal? (buffer-point (buf ed)) origin))
    (search-forward! ed text direction)))

(define-command search (ed arg) "Search forward as you type."
  (editor-option-set! ed 'isearch-origin (buffer-point (buf ed)))
  (editor-option-set! ed 'isearch-backward? #f)
  (editor-minibuffer-start! ed "I-search: "
                            (lambda (ed text) (isearch-accept! ed text #f))
                            'search ""))

(define-command search-backward (ed arg) "Search backward as you type."
  (editor-option-set! ed 'isearch-origin (buffer-point (buf ed)))
  (editor-option-set! ed 'isearch-backward? #t)
  (editor-minibuffer-start! ed "I-search backward: "
                            (lambda (ed text) (isearch-accept! ed text #t))
                            'search ""))

(define-command goto-line (ed arg) "Go to a line by number."
  (editor-minibuffer-start! ed "Goto line: "
                            (lambda (ed text)
                              (define n (string->number (string-trim text)))
                              (if n (goto-line! ed n)
                                  (editor-echo ed (format "Not a line number: ~a" text))))
                            'read ""))

(define-command beginning-of-buffer (ed arg) "Go to the first line."
  (buffer-point-set! (buf ed) 0 0))

(define-command end-of-buffer (ed arg) "Go to the last line."
  (define b (buf ed))
  (define last (sub1 (buffer-line-count b)))
  (buffer-point-set! b last (buffer-line-length b last)))

;; ---- project search ----
;;
;; ripgrep does the walking; the core shows the matches in a buffer and keeps
;; them as a list so M-g n walks the results without touching rg again.

(define (project-root)
  (let loop ([dir (current-directory)])
    (cond
      [(directory-exists? (build-path dir ".git")) dir]
      [(equal? dir (path-only dir)) (current-directory)]
      [else (loop (path-only dir))])))

(define (rg-run root pattern)
  ;; rg's exit code is 1 when it simply found nothing, so the code is ignored
  ;; and the output decides.
  (parameterize ([current-directory root])
    (with-output-to-string
      (lambda ()
        (apply system*/exit-code (rg-executable) (rg-command-line pattern '()))))))

(define (match-count-label n)
  (format "~a match~a" n (if (= n 1) "" "es")))

(define (editor-project-search! ed pattern)
  (cond
    [(not (rg-executable)) (editor-echo ed "Project search needs ripgrep (rg) on PATH")]
    [else
     (define root (project-root))
     (define all (parse-rg-output (rg-run root pattern)))
     (define matches (if (> (length all) 500) (take all 500) all))
     (cond
       [(null? matches) (editor-echo ed (format "No matches for ~a" pattern))]
       [else
        (editor-option-set! ed 'search-matches matches)
        (editor-option-set! ed 'search-root root)
        (editor-option-set! ed 'search-buffer #f)
        (editor-option-set! ed 'search-index 0)
        (define header (format "~a for ~a in ~a" (match-count-label (length matches))
                               pattern (path->string root)))
        (editor-show-buffer! ed "*Search*"
                             (string-join (cons header (map format-match-line matches)) "\n"))
        (editor-jump-to-match! ed 0)
        (editor-echo ed (match-count-label (length matches)))])]))

(define (editor-jump-to-match! ed index)
  (define matches (editor-option-ref ed 'search-matches '()))
  (define root (editor-option-ref ed 'search-root (current-directory)))
  (define same (editor-option-ref ed 'search-buffer #f))
  (when (and (pair? matches) (>= index 0) (< index (length matches)))
    (define m (list-ref matches index))
    ;; A match from `occur` is in this buffer, which may have no file at all; one
    ;; from ripgrep or a build is in a file to open.
    (cond
      [same (when (for/or ([b (in-list (editor-buffers ed))]) (equal? (buffer-name b) same))
              (editor-switch-buffer! ed same))]
      [else (define path (car m))
            (editor-open-file! ed (if (absolute-path? path) path (build-path root path)))])
    (define p (match-position m))
    (buffer-point-set! (buf ed) (car p) (cdr p))
    (editor-ensure-visible! ed)
    (editor-option-set! ed 'search-index index)
    (editor-echo ed (format "~a of ~a: ~a:~a"
                            (add1 index) (length matches) (car m) (cadr m)))))

(define-command project-search (ed arg) "Search the project with ripgrep."
  (editor-minibuffer-start! ed "Search project: "
                            (lambda (ed text)
                              (unless (string=? text "") (editor-project-search! ed text)))
                            'read ""))

(define-command next-error (ed arg) "Go to the next search result."
  (define index (add1 (editor-option-ref ed 'search-index 0)))
  (define matches (editor-option-ref ed 'search-matches '()))
  (cond
    [(null? matches) (editor-echo ed "No search results; run project-search first")]
    [(>= index (length matches)) (editor-echo ed "No more matches")]
    [else (editor-jump-to-match! ed index)]))

(define-command previous-error (ed arg) "Go to the previous search result."
  (define index (sub1 (editor-option-ref ed 'search-index 0)))
  (define matches (editor-option-ref ed 'search-matches '()))
  (cond
    [(null? matches) (editor-echo ed "No search results; run project-search first")]
    [(< index 0) (editor-echo ed "No previous match")]
    [else (editor-jump-to-match! ed index)]))

;; ---------------- occur: this buffer, line by line ----------------
;;
;; ripgrep answers "where in the project"; occur answers "where in this file".
;; The lines go into `*Occur*` and join the same list M-g n walks, with one
;; difference: the places are in a buffer that may have no file at all, so the
;; jump stays inside the buffer it came from rather than opening a path.

(define (regexp-or-false text)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (regexp text)))

(define (number-padded n width)
  (define s (number->string n))
  (string-append (make-string (max 0 (- width (string-length s))) #\space) s))

(define (editor-occur! ed pattern)
  (define rx (regexp-or-false pattern))
  (cond
    [(not rx) (editor-echo ed (format "Not a regular expression: ~a" pattern))]
    [else
     (define b (buf ed))
     (define name (buffer-name b))
     (define found (for/list ([i (in-range (buffer-line-count b))]
                              #:when (regexp-match? rx (buffer-line b i)))
                     i))
     (cond
       [(null? found) (editor-echo ed (format "No line matches ~a" pattern))]
       [else
        (define header (format "~a line~a in ~a"
                               (length found) (if (= 1 (length found)) "" "s") name))
        (editor-option-set! ed 'search-matches
                            (for/list ([i (in-list found)]) (list name (add1 i) 0)))
        (editor-option-set! ed 'search-root (buffer-directory ed))
        (editor-option-set! ed 'search-buffer name)
        (editor-option-set! ed 'search-index 0)
        (editor-show-buffer! ed "*Occur*"
                             (string-join
                              (cons header
                                    (for/list ([i (in-list found)])
                                      (format "~a: ~a" (number-padded (add1 i) 5) (buffer-line b i))))
                              "\n"))
        (editor-switch-buffer! ed name)
        (editor-jump-to-match! ed 0)
        (editor-echo ed (format "~a line~a" (length found)
                                (if (= 1 (length found)) "" "s")))])]))

(define-command occur (ed arg) "List the lines of this buffer that match a regexp."
  (editor-minibuffer-start! ed "List lines matching: "
                            (lambda (ed text)
                              (unless (string=? text "") (editor-occur! ed text)))
                            'read ""))

(define-command replace (ed arg) "Replace every literal occurrence."
  (editor-minibuffer-start!
   ed "Replace: " (lambda (ed from)
                    (unless (string=? from "")
                      (editor-minibuffer-start!
                       ed (format "Replace ~a with: " from)
                       (lambda (ed to)
                         (define n (editor-replace-all! ed from to))
                         (editor-echo ed (format "Replaced ~a occurrence~a" n (if (= n 1) "" "s"))))
                       'read "")))
   'read ""))

;; ---- query replace ----
;;
;; The question is asked once per match and the answer is a key, not a line: y
;; replaces and goes on, n skips this one, ! takes the rest, q stops. A key is
;; what a reader wants to press, so while the question is open the four keys are
;; bound by a minor keymap — the mechanism exists for modes — and every other key
;; falls through to the modal grammar, so a stray "dd" is not swallowed by a
;; prompt. When the walk ends the keymap is taken away again.

(define (find-literal text from start)
  ;; Index of `from` at or after `start`, or #f.
  (define n (string-length text))
  (define m (string-length from))
  (let loop ([i start])
    (cond
      [(> (+ i m) n) #f]
      [(string=? (substring text i (+ i m)) from) i]
      [else (loop (add1 i))])))

(define (query-replace-state ed) (editor-option-ref ed 'query-replace #f))

(define (query-replace-start! ed from to)
  (cond
    [(string=? from "") (editor-echo ed "Nothing to replace")]
    [else
     (editor-option-set! ed 'query-replace (hasheq 'from from 'to to 'done 0 'stopped #f))
     ;; What was there before is what goes back, even when it was nothing.
     (editor-option-set! ed 'query-replace-keymaps (editor-option-ref ed 'minor-keymaps '()))
     (editor-option-set! ed 'minor-keymaps
                         (cons query-replace-keymap (editor-option-ref ed 'minor-keymaps '())))
     (query-replace-step! ed)]))

(define (query-replace-step! ed)
  (define state (query-replace-state ed))
  (define b (buf ed))
  (define at (find-literal (buffer-text b) (hash-ref state 'from) (point-index b)))
  (cond
    [(not at) (query-replace-finish! ed)]
    [else
     (index-point! b at)
     (editor-echo ed (format "Replace ~a with ~a? (y n ! q)"
                             (hash-ref state 'from) (hash-ref state 'to)))]))

(define (query-replace-put! ed state)
  ;; Swap the match under point for the replacement, as one undo step.
  (define b (buf ed))
  (define at (point-index b))
  (define from (hash-ref state 'from))
  (buffer-group b 'query-replace
                (lambda ()
                  (buffer-replace-region! b (buffer-index->position b at)
                                          (buffer-index->position b (+ at (string-length from)))
                                          (hash-ref state 'to)))))

(define (query-replace-finish! ed)
  (define state (query-replace-state ed))
  (when state
    (define done (hash-ref state 'done 0))
    (editor-option-set! ed 'query-replace #f)
    (editor-option-set! ed 'minor-keymaps (editor-option-ref ed 'query-replace-keymaps '()))
    (editor-option-set! ed 'query-replace-keymaps #f)
    (editor-echo ed
                 (cond
                   [(and (hash-ref state 'stopped #f) (zero? done)) "Quit; nothing replaced"]
                   [(hash-ref state 'stopped #f)
                    (format "Stopped, having replaced ~a occurrence~a" done (if (= done 1) "" "s"))]
                   [else (format "Replaced ~a occurrence~a" done (if (= done 1) "" "s"))]))))

(define-command query-replace (ed arg) "Replace occurrences, asking about each one."
  (editor-minibuffer-start!
   ed "Query replace: " (lambda (ed from)
                          (cond
                            [(string=? from "") (editor-echo ed "Nothing to replace")]
                            [else
                             (editor-minibuffer-start!
                              ed (format "Replace ~a with: " from)
                              (lambda (ed to) (query-replace-start! ed from to))
                              'read "")]))
   'read ""))

(define-command query-replace-yes (ed arg) "Replace this match and find the next."
  (define state (query-replace-state ed))
  (when state
    (query-replace-put! ed state)
    (editor-option-set! ed 'query-replace (hash-update state 'done add1))
    (query-replace-step! ed)))

(define-command query-replace-no (ed arg) "Keep this match and find the next."
  (define state (query-replace-state ed))
  (when state
    ;; One character past the match, so the next search cannot find it again.
    (define b (buf ed))
    (index-point! b (min (add1 (point-index b)) (buffer-length b)))
    (query-replace-step! ed)))

(define-command query-replace-all (ed arg) "Replace this match and every one after it."
  (define state (query-replace-state ed))
  (when state
    (define b (buf ed))
    (define from (hash-ref state 'from))
    (define done
      (let loop ([n (hash-ref state 'done 0)])
        (define at (find-literal (buffer-text b) from (point-index b)))
        (cond
          [(not at) n]
          [else
           (index-point! b at)
           (query-replace-put! ed state)
           (loop (add1 n))])))
    (editor-option-set! ed 'query-replace (hash-set state 'done done))
    (query-replace-finish! ed)))

(define-command query-replace-quit (ed arg) "Stop the walk and keep what was replaced."
  (define state (query-replace-state ed))
  (when state
    (editor-option-set! ed 'query-replace (hash-set state 'stopped #t))
    (query-replace-finish! ed)))

;; ---- narrowing ----
;;
;; Narrowing is a promise that the rest of the file is out of the way, not that
;; it is gone: the text is untouched, point may not leave the range, the pane
;; draws only the range, and the mode line says Narrow so the reader knows why
;; the end of the buffer arrived early. The buffer itself holds the range;
;; everything else follows from `buffer-bounds`.

(define-command narrow-to-region (ed arg)
  "Show only the active region, and keep point inside it."
  (define b (buf ed))
  (define r (buffer-region b))
  (cond
    [(not r) (editor-echo ed "No active region")]
    [else
     (define bounds (cons (car (car r)) (car (cdr r))))
     (buffer-narrow-set! b bounds)
     (buffer-mark-clear! b)
     (buffer-goto! b (car bounds) 0)
     (set-editor-top! ed (car bounds))
     (editor-echo ed (format "Narrowed to line~a ~a-~a; C-x n w widens"
                             (if (= (car bounds) (cdr bounds)) "" "s")
                             (add1 (car bounds)) (add1 (cdr bounds))))]))

(define-command widen (ed arg) "Show the whole buffer again."
  (define b (buf ed))
  (cond
    [(not (buffer-narrow? b)) (editor-echo ed "Not narrowed")]
    [else
     (buffer-narrow-set! b #f)
     (editor-echo ed "Widened")]))

(define-command execute-command (ed arg) "Run a command by name."
  (editor-minibuffer-start!
   ed "M-x " (lambda (ed text)
               (define name (string->symbol text))
               (cond [(command-exists? name) (run-command ed name)
                      (editor-echo ed (format "~a" name))]
                     [else (editor-echo ed (format "No command named ~a" text))]))
   'command ""))

(define-command describe-command (ed arg) "Show a command's documentation."
  (editor-minibuffer-start!
   ed "Describe command: " (lambda (ed text)
                             (define d (command-doc (string->symbol text)))
                             (editor-echo ed (or d (format "No command named ~a" text))))
   'command ""))

;; ---------------- completion ----------------
;;
;; TAB in the minibuffer completes against the kind of thing that minibuffer
;; asks for, so M-x completes command names, C-x C-f completes paths and C-x b
;; completes buffer names — one key, no per-prompt code.

(define ex-command-names
  (list "w" "wq" "q" "q!" "x" "e " "set nu" "set nonu" "set ts="))

(define (minibuffer-candidates ed kind text)
  (case kind
    [(command) (map symbol->string (map command-name (all-commands)))]
    [(buffer) (map buffer-display-name (editor-buffers ed))]
    [(file) (path-candidates text)]
    [(ex) ex-command-names]
    [(panel) (map (lambda (s) (symbol->string (car s))) (plugin-slots))]
    [(mode) (map (lambda (m) (symbol->string (minor-mode-name m))) (all-minor-modes))]
    [(plugin) (plugin-names)]
    [(compile shell) (editor-option-ref ed 'run-history '())]
    [else '()]))

(define (completion-report ed text candidates n)
  ;; One line, cut to the window: what is on offer and how much of it.
  (define hits (matching-candidates text candidates))
  (define width (max 20 (editor-width ed)))
  (define shown (take hits (min 6 (length hits))))
  (define line (format "~a candidate~a  ~a~a"
                       n (if (= n 1) "" "s")
                       (string-join shown "  ")
                       (if (> (length hits) (length shown)) "  ..." "")))
  (if (> (string-length line) width)
      (string-append (substring line 0 (max 0 (- width 4))) " ...")
      line))

(define (editor-complete! ed)
  (define m (editor-mini ed))
  (when m
    (define kind (minibuffer-kind m))
    (define text (editor-mini-text ed))
    (define candidates (minibuffer-candidates ed kind text))
    (define-values (new-text done? n) (complete-text text candidates))
    (unless (string=? new-text text)
      (set-editor-mini-text! ed new-text)
      (set-editor-mini-pt! ed (string-length new-text)))
    (cond
      [(zero? n) (editor-echo ed "No completions")]
      [(and done? (string=? new-text text)) (editor-echo ed "Sole completion")]
      [else (editor-echo ed (completion-report ed new-text candidates n))])))

(minibuffer-complete-hook (lambda (ed) (editor-complete! ed)))

;; ---------------- plugins, from the user's side ----------------
;;
;; The plugin list is a buffer, not a special screen: it is text the core wrote,
;; and the same grid renders it. Refreshing replaces its contents instead of
;; making a second copy.

(define (editor-show-buffer! ed name text)
  (define existing (for/first ([b (in-list (editor-buffers ed))]
                               #:when (string=? (buffer-name b) name))
                    b))
  (cond
    [existing
     (define b existing)
     (define last-line (sub1 (buffer-line-count b)))
     (buffer-group b 'refresh
                  (lambda ()
                    (buffer-delete-region! b (cons 0 0)
                                           (cons last-line (buffer-line-length b last-line)))
                    (buffer-insert! b 0 0 text)))
     (buffer-point-set! b 0 0)
     (set-buffer-modified?! b #f)
     (set-editor-cur! ed b)
     b]
    [else (editor-add-buffer! ed (make-buffer text #:name name))]))

(define (extension-label pair)
  (format "~a ~a" (car pair) (cdr pair)))

(define (plugin-list-text)
  (define ps (plugins))
  (define rows
    (for/list ([p (in-list ps)])
      (define m (plugin-manifest p))
      (format "~a  ~a  ~a  ~a~a"
              (manifest-name m)
              (manifest-version m)
              (plugin-state p)
              (if (null? (manifest-extensions m))
                  "no extensions"
                  (string-join (map extension-label (manifest-extensions m)) ", "))
              (let ([perms (manifest-permissions m)])
                (if (null? perms)
                    ""
                    (format "  [~a]" (string-join (map symbol->string perms) " ")))))))
  (define errors (plugin-load-errors))
  (string-join
   (append
    (list (format "~a plugin~a in ~a"
                  (length ps) (if (= 1 (length ps)) "" "s")
                  (path->string (plugin-dir)))
          "")
    rows
    (if (null? errors)
        '()
        (append (list "" "Errors")
                (for/list ([e (in-list errors)]) (format "  ~a: ~a" (car e) (cdr e))))))
   "\n"))

(define-command plugin-list (ed arg) "List the installed plugins and their state."
  (editor-show-buffer! ed "*Plugins*" (plugin-list-text)))

(define-command describe-plugin (ed arg) "Describe one plugin: permissions and extensions."  (editor-minibuffer-start!
   ed "Describe plugin: "
   (lambda (ed text)
     (define p (plugin-find text))
     (cond
       [(not p) (editor-echo ed (format "No plugin named ~a" text))]
       [else
        (define m (plugin-manifest p))
        (editor-echo ed
                     (format "~a ~a  ~a  api ~a  needs ~a  wants ~a"
                             (manifest-name m) (manifest-version m) (plugin-state p)
                             (manifest-api m)
                             (let ([perms (manifest-permissions m)])
                               (if (null? perms) "nothing"
                                   (string-join (map symbol->string perms) " ")))
                             (if (null? (manifest-extensions m)) "nothing"
                                 (string-join (map extension-label (manifest-extensions m)) " "))))]))
   'read ""))

;; Reload, disable, enable: what a plugin author needs while writing one, and
;; what a user needs when one of them misbehaves. All three go through the same
;; registry: forget by owner, then run again.

(define-command reload-plugin (ed arg) "Reread a plugin and run it again."
  (cond
    [(null? (plugin-names)) (editor-echo ed "No plugin is installed")]
    [else
     (editor-minibuffer-start!
      ed "Reload plugin: "
      (lambda (ed text)
        (unless (string=? text "")
          (cond
            [(plugin-find text)
             (plugin-reload! text)
             (define p (plugin-find text))
             (editor-echo ed (if (eq? (plugin-state p) 'active)
                                 (format "Reloaded ~a" text)
                                 (format "~a: ~a" text (plugin-reason p))))]
            [else (editor-echo ed (format "No plugin named ~a" text))])))
      'plugin "")]))

(define-command disable-plugin (ed arg) "Forget what a plugin registered and turn it off."
  (cond
    [(null? (plugin-names)) (editor-echo ed "No plugin is installed")]
    [else
     (editor-minibuffer-start!
      ed "Disable plugin: "
      (lambda (ed text)
        (unless (string=? text "")
          (cond
            [(plugin-find text)
             (plugin-forget! text)
             (plugin-disable! text "disabled by request")
             (editor-echo ed (format "~a disabled" text))]
            [else (editor-echo ed (format "No plugin named ~a" text))])))
      'plugin "")]))

(define-command enable-plugin (ed arg) "Turn a disabled plugin back on."
  (cond
    [(null? (plugin-names)) (editor-echo ed "No plugin is installed")]
    [else
     (editor-minibuffer-start!
      ed "Enable plugin: "
      (lambda (ed text)
        (unless (string=? text "")
          (cond
            [(plugin-find text)
             (plugin-enable! text)
             (define p (plugin-find text))
             (editor-echo ed (if (eq? (plugin-state p) 'active)
                                 (format "~a enabled" text)
                                 (format "~a: ~a" text (plugin-reason p))))]
            [else (editor-echo ed (format "No plugin named ~a" text))])))
      'plugin "")]))

(define-command toggle-line-numbers (ed arg) "Show or hide line numbers."
  (editor-option-set! ed 'line-numbers? (not (editor-option-ref ed 'line-numbers? #f))))

(define-command save-and-quit (ed arg) "Save and quit."
  (when (editor-save! ed) (editor-quit! ed)))

(define core-commands
  '(beginning-of-line end-of-line backward-char forward-char next-line previous-line
    delete-char kill-line yank kill-region copy-region set-mark keyboard-quit
    undo redo save-buffer write-file find-file switch-buffer kill-buffer quit-editor
    yank-pop git-status git-diff-buffer
    open-at-point revert-buffer list-buffers
    project-tree recent-files outline
    tree-new-file tree-new-directory tree-rename tree-delete
    panels show-panel refresh-panel
    compile shell-command
    terminal terminal-send racket-repl
    language-server lsp-definition lsp-hover lsp-diagnostics lsp-stop
  occur start-kbd-macro end-kbd-macro call-last-kbd-macro
    split-window-below split-window-right other-window
  enlarge-window shrink-window enlarge-window-horizontally shrink-window-horizontally
    delete-window delete-other-windows
    search replace execute-command describe-command toggle-line-numbers save-and-quit
    narrow-to-region widen forward-word backward-word kill-word backward-kill-word
    forward-sexp backward-sexp kill-sexp backward-up-list
    indent-line newline-and-indent indent-region indent-buffer
    comment-dwim comment-region uncomment-region
    upcase-word downcase-word capitalize-word
    transpose-chars transpose-words transpose-sexps check-parens
    upcase-region downcase-region capitalize-region sort-lines reverse-lines
    delete-duplicate-lines flush-lines keep-lines
    query-replace query-replace-yes query-replace-no query-replace-all query-replace-quit
    search-backward goto-line beginning-of-buffer end-of-buffer
    project-search next-error previous-error
    plugin-list describe-plugin
    reload-plugin disable-plugin enable-plugin
    toggle-minor-mode minor-modes))

;; ---------------- ex commands ----------------

(define (editor-execute-ex! ed text)
  (define trimmed (string-trim text))
  (cond
    [(string=? trimmed "") (void)]
    [(regexp-match #rx"^[0-9]+$" trimmed) (goto-line! ed (string->number trimmed))]
    [(regexp-match #rx"^w$" trimmed) (editor-save! ed)]
    [(regexp-match #rx"^w (.+)$" trimmed)
     => (lambda (m) (editor-save! ed (path->complete-path (string-trim (cadr m)))))]
    [(regexp-match #rx"^wq$" trimmed) (when (editor-save! ed) (editor-quit! ed))]
    [(regexp-match #rx"^q!$" trimmed) (editor-quit! ed #t)]
    [(regexp-match #rx"^q$" trimmed) (editor-quit! ed)]
    [(regexp-match #rx"^x$" trimmed) (when (editor-save! ed) (editor-quit! ed))]
    [(regexp-match #rx"^e (.+)$" trimmed) => (lambda (m) (editor-open-file! ed (string-trim (cadr m))))]
    [(regexp-match #rx"^set nu$" trimmed) (editor-option-set! ed 'line-numbers? #t)]
    [(regexp-match #rx"^set nonu$" trimmed) (editor-option-set! ed 'line-numbers? #f)]
    [(regexp-match #rx"^set ts=([0-9]+)$" trimmed)
     => (lambda (m) (editor-option-set! ed 'tab-width (string->number (cadr m))))]
    [(regexp-match #rx"^%s/([^/]*)/([^/]*)/g$" trimmed)
     => (lambda (m)
          (define n (editor-replace-all! ed (cadr m) (caddr m)))
          (editor-echo ed (format "Replaced ~a occurrence~a" n (if (= n 1) "" "s"))))]
    [else (editor-echo ed (format "Not a command: ~a" text))]))

;; ---------------- key dispatch ----------------

(define (keymaps-for ed)
  (cons global-keymap (editor-keymaps ed)))

(define (editor-run! ed name)
  ;; A key can outlive the command it was bound to: a plugin that owned the
  ;; command was disabled, and the keymap that still names it is the one the
  ;; user pressed. That is a message, not an exception.
  (set-editor-last-cmd! ed name)
  (cond
    [(command-exists? name) (run-command ed name)]
    [else (editor-echo ed (format "~a is not a command any more" name))]))

;; ---------------- keyboard macros ----------------
;;
;; The keys themselves are recorded, not the commands they ran: a macro is the
;; typing, and replaying it goes through the same dispatch as a person would, so
;; a macro that opens the minibuffer still opens it on replay.

(define (editor-record-key! ed k)
  (define rec (editor-option-ref ed 'kbd-macro #f))
  (when (and rec (not (editor-mini-active? ed)))
    (editor-option-set! ed 'kbd-macro (append rec (list k)))))

(define (editor-macro-trim! ed n)
  ;; The keys that asked to stop are not part of the macro.
  (define rec (editor-option-ref ed 'kbd-macro #f))
  (when rec
    (editor-option-set! ed 'kbd-macro
                        (if (>= n (length rec)) '() (take rec (- (length rec) n))))))

(define-command start-kbd-macro (ed arg) "Record the keys you type until C-x )."
  (editor-option-set! ed 'kbd-macro '())
  (editor-echo ed "Recording; C-x ) ends it"))

(define-command end-kbd-macro (ed arg) "Stop recording and keep what you typed."
  (define rec (editor-option-ref ed 'kbd-macro #f))
  (cond
    [(not rec) (editor-echo ed "Not recording")]
    [else
     (editor-option-set! ed 'kbd-macro #f)
     (editor-option-set! ed 'kbd-last (if (null? rec) #f (list->vector rec)))
     (editor-echo ed (if (null? rec)
                         "An empty macro"
                         (format "Recorded ~a key~a" (length rec)
                                 (if (= 1 (length rec)) "" "s"))))]))

(define-command call-last-kbd-macro (ed arg) "Replay the keys of the last macro."
  (define keys (editor-option-ref ed 'kbd-last #f))
  (cond
    [(not keys) (editor-echo ed "No macro recorded; C-x ( starts one")]
    [else
     (define times (if (and (number? arg) (> arg 0)) arg 1))
     (define recording (editor-option-ref ed 'kbd-macro #f))
     (editor-option-set! ed 'kbd-macro #f)   ; replaying is not recording
     (for ([i (in-range times)])
       (for ([k (in-vector keys)]) (editor-key! ed k)))
     (when recording (editor-option-set! ed 'kbd-macro recording))
     (editor-echo ed (format "Ran ~a key~a~a"
                             (vector-length keys)
                             (if (= 1 (vector-length keys)) "" "s")
                             (if (> times 1) (format " x ~a" times) "")))]))

(define (editor-key! ed k)
  (define spec (key-event-spec k))
  (cond
    [(editor-mini-active? ed) (vim-key! ed k)]
    [else
     (define pending (reverse (editor-keys ed)))
     (define seq (append pending (list spec)))
     (define target (keymaps-lookup (keymaps-for ed) seq))
     (cond
       [(eq? target 'prefix)
        (editor-record-key! ed k)
        (set-editor-keys! ed (reverse seq))]
       [(symbol? target)
        (editor-clear-pending! ed)
        (editor-record-key! ed k)
        ;; Still-recording hands the stopping keys back before they are saved.
        (when (eq? target 'end-kbd-macro) (editor-macro-trim! ed (length seq)))
        (editor-run! ed target)]
       [else
        (editor-clear-pending! ed)
        (editor-record-key! ed k)
        ;; Not a keymap binding: the modal grammar gets it.
        (vim-key! ed k)])]))

(define (editor-key-string! ed str)
  ;; Test and script entry point: "C-x C-s", "dd", "ihello<escape>".
  (editor-key! ed (parse-key str)))

;; ---------------- construction ----------------

(define (make-burin-editor [buf (make-buffer "" #:name "*scratch*")] #:width [w 100] #:height [h 30])
  (define ed (make-editor buf #:width w #:height h))
  (editor-option-set! ed 'major-mode (mode-for-path (buffer-path buf)))
  (set-ex-command! (lambda (ed text) (editor-execute-ex! ed text)))
  (set-search-commands! (lambda (ed) (run-command ed 'search))
                        (lambda (ed) (run-command ed 'search-backward)))
  (editor-hook-add! ed 'after-init void)
  ;; What only the editor can answer, offered to plugins by name. Installed with
  ;; the editor, so a plugin never reaches into it.
  (plugin-services (hasheq 'project-root (lambda (ed) (project-root))
                           'show-panel (lambda (ed name) (editor-draw-panel! ed name))
                           ;; Writing from a plugin: the same buffer functions the
                           ;; editor's own commands use, so one undo step and one
                           ;; clamps point afterwards.
                           'insert-text (lambda (ed text) (insert-text! ed text))
                           'replace-buffer-text (lambda (ed text) (editor-replace-buffer-text! ed text))
                           'goto (lambda (ed line col) (buffer-goto! (editor-current-buffer ed) line col))
                           'point (lambda (ed)
                                    (define b (editor-current-buffer ed))
                                    (values (buffer-point-line b) (buffer-point-col b)))))
  (editor-echo ed "")
  ed)

(define (editor-replace-buffer-text! ed text)
  ;; A plugin or a command that rewrites the whole buffer: one undo step, and
  ;; point goes to the start, where the new text begins.
  (define b (buf ed))
  (buffer-group b 'replace-buffer
                (lambda ()
                  (buffer-replace-region! b (cons 0 0)
                                          (buffer-index->position b (buffer-length b))
                                          text)))
  (buffer-point-set! b 0 0))

(define (editor-ensure-visible! ed)
  ;; Keep the cursor inside the text rows of the window it belongs to. Scrolling
  ;; is the core's job, like everything else about the screen: the page gets
  ;; rows already chosen.
  (define text-h (max 1 (- (list-ref (editor-active-pane ed) 4) 1)))
  (define line (buffer-point-line (editor-current-buffer ed)))
  ;; A narrowed buffer scrolls inside its own range: the first visible row is
  ;; never above the range and never so far below it that the last line climbs
  ;; off the top.
  (define bounds (buffer-bounds (editor-current-buffer ed)))
  (define low (car bounds))
  (define high (max low (- (add1 (cdr bounds)) text-h)))
  (define top (min (max (editor-top ed) low) high))
  (define line* (min (max line low) (cdr bounds)))
  (cond
    [(< line* top) (set-editor-top! ed line*)]
    [(>= line* (+ top text-h))
     (set-editor-top! ed (max low (- (add1 line*) text-h)))]
    [else (set-editor-top! ed top)])
  ed)











