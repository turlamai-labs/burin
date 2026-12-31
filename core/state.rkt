#lang racket/base
;; Editor state, kept in one place so the modal engine, the command layer and
;; the renderer can all reach it without depending on each other.

(provide (struct-out editor)
         (struct-out vim-state)
         (struct-out minibuffer)
         make-editor
         editor-current-buffer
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
         "keymap.rkt")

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

(struct editor (buffers        ; (listof buffer), most recent first
                cur            ; buffer
                kill           ; kill ring, (listof string)
                registers      ; hash char -> string
                msg            ; echo area text, #f to clear
                mini           ; #f or minibuffer
                mini-text      ; string being typed in the minibuffer
                mini-pt        ; caret index into mini-text
                width          ; cells
                height         ; rows, including mode line and echo area
                top            ; first visible line
                keys           ; pending key specs, reversed
                vim            ; vim-state
                options        ; hash symbol -> value
                hooks          ; hash symbol -> (listof procedure)
                last-cmd       ; symbol or #f
                scratch-count) ; for *scratch* naming
  #:mutable
  #:transparent)

(define (make-editor [buf (make-buffer "")] #:width [w 100] #:height [h 30])
  (editor (list buf)
          buf
          '()
          (make-hasheq)
          #f
          #f
          ""
          0
          w
          h
          0
          '()
          (vim-state 'normal #f #f #f #f #f #f #f #f #f #f)
          (make-hasheq (list (cons 'tab-width 4)
                             (cons 'scroll-margin 3)
                             (cons 'line-numbers? #f)
                             (cons 'cursor-line? #t)))
          (make-hasheq)
          #f
          0))

(define (editor-current-buffer ed) (editor-cur ed))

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
  ;; In order of precedence: current minor modes, major mode, global.
  (define buf (editor-cur ed))
  (define major (hash-ref (editor-options ed) 'major-keymap #f))
  (define minors (hash-ref (editor-options ed) 'minor-keymaps '()))
  (append minors (if major (list major) '())))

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

