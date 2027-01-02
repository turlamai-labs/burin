#lang racket/base
;; Behavior tests for the modal grammar and the command layer, driven through
;; the same key entry point the page uses.

(require rackunit
         racket/file
         racket/list
         racket/path
         racket/runtime-path
         racket/string
         racket/system
         "../../core/buffer.rkt"
         "../../core/commands.rkt"
         "../../core/editor.rkt"
         "../../core/frame.rkt"
         "../../core/git.rkt"
         "../../core/plugin-loader.rkt"
         "../../core/keys.rkt"
         "../../core/modes.rkt"
         "../../core/plugin.rkt"
         "../../core/session.rkt"
         "../../core/state.rkt"
         "../../core/terminal.rkt"
         "../../core/tree.rkt")

(define-runtime-path repo-root "../..")

(define (new-ed [text ""])
  (make-burin-editor (make-buffer text #:name "test")))

(define (keys! ed . ks)
  (for ([k (in-list ks)]) (editor-key-string! ed k))
  (void))

(define (text ed) (buffer-text (editor-current-buffer ed)))
(define (point ed) (buffer-point (editor-current-buffer ed)))
(define (col ed) (cdr (point ed)))
(define (line ed) (car (point ed)))

(test-case
 "insert mode types text and escape returns to normal"
 (define ed (new-ed ""))
 (keys! ed "i" "h" "e" "l" "l" "o" "escape")
 (check-equal? (text ed) "hello")
 (check-equal? (point ed) (cons 0 4)))

(test-case
 "a appends after the cursor and A at the line end"
 (define ed (new-ed "abc"))
 (keys! ed "a" "X" "escape")
 (check-equal? (text ed) "aXbc")
 (keys! ed "A" "Y" "escape")
 (check-equal? (text ed) "aXbcY"))

(test-case
 "o opens a line below and O above"
 (define ed (new-ed "abc"))
 (keys! ed "o" "x" "escape")
 (check-equal? (text ed) "abc\nx")
 (keys! ed "O" "y" "escape")
 (check-equal? (text ed) "abc\ny\nx"))

(test-case
 "x deletes under the cursor and 3x deletes three"
 (define ed (new-ed "abcdef"))
 (keys! ed "x")
 (check-equal? (text ed) "bcdef")
 (keys! ed "3" "x")
 (check-equal? (text ed) "ef"))

(test-case
 "X deletes before the cursor"
 (define ed (new-ed "abcdef"))
 (keys! ed "l" "l" "X")
 (check-equal? (text ed) "acdef"))

(test-case
 "dw deletes a word and d dollar deletes to the line end"
 (define ed (new-ed "one two three"))
 (keys! ed "d" "w")
 (check-equal? (text ed) "two three")
 (keys! ed "d" "dollar")
 (check-equal? (text ed) ""))

(test-case
 "dd removes the whole line and 2dd removes two"
 (define ed (new-ed "a\nb\nc"))
 (keys! ed "d" "d")
 (check-equal? (text ed) "b\nc")
 (keys! ed "2" "d" "d")
 (check-equal? (text ed) ""))

(test-case
 "cw changes a word and leaves insert mode at the gap"
 (define ed (new-ed "one two"))
 (keys! ed "c" "w" "X" "escape")
 (check-equal? (text ed) "Xtwo"))

(test-case
 "yy then p pastes the line below"
 (define ed (new-ed "a\nb"))
 (keys! ed "y" "y" "p")
 (check-equal? (text ed) "a\na\nb"))

(test-case
 "a typing run undoes as one step"
 (define ed (new-ed ""))
 (keys! ed "i" "a" "b" "c" "escape")
 (keys! ed "u")
 (check-equal? (text ed) ""))

(test-case
 "undo and redo walk the edits"
 (define ed (new-ed "abc"))
 (keys! ed "x" "u")
 (check-equal? (text ed) "abc")
 (keys! ed "C-r")
 (check-equal? (text ed) "bc"))

(test-case
 "visual selection deletes what it covers"
 (define ed (new-ed "abcdef"))
 (keys! ed "v" "l" "l" "d")
 (check-equal? (text ed) "def"))

(test-case
 "ci( replaces the inside of parentheses"
 (define ed (new-ed "f(a, b)"))
 (keys! ed "f" "lparen" "c" "i" "lparen" "x" "escape")
 (check-equal? (text ed) "f(x)"))

(test-case
 "gg and G jump to the ends of the buffer"
 (define ed (new-ed "a\nb\nc"))
 (keys! ed "G")
 (check-equal? (line ed) 2)
 (keys! ed "g" "g")
 (check-equal? (line ed) 0))

(test-case
 "w and b move by words"
 (define ed (new-ed "one two"))
 (keys! ed "w")
 (check-equal? (col ed) 4)
 (keys! ed "b")
 (check-equal? (col ed) 0))

(test-case
 "emacs keys still work in normal mode"
 (define ed (new-ed "abcdef"))
 (keys! ed "C-e")
 (check-equal? (col ed) 6)
 (keys! ed "C-a")
 (check-equal? (col ed) 0))

(test-case
 "search finds the next occurrence"
 (define ed (new-ed "alpha beta alpha"))
 (keys! ed "slash" "a" "l" "p" "h" "a" "return")
 (check-equal? (col ed) 11))

(test-case
 "ex write saves the file and clears the modified flag"
 (define path (make-temporary-file "burin-~a.txt"))
 (define ed (make-burin-editor (make-buffer "hello" #:name "tmp" #:path path)))
 (keys! ed "x")
 (check-true (buffer-modified? (editor-current-buffer ed)))
 (editor-execute-ex! ed (format "w ~a" (path->string path)))
 (check-equal? (file->string path) "ello")
 (check-false (buffer-modified? (editor-current-buffer ed))))

(test-case
 "ex goto moves to a line"
 (define ed (new-ed "a\nb\nc"))
 (editor-execute-ex! ed "3")
 (check-equal? (line ed) 2))

(test-case
 "ex replace rewrites every occurrence"
 (define ed (new-ed "a b a b a"))
 (editor-execute-ex! ed "%s/a/x/g")
 (check-equal? (text ed) "x b x b x"))

(test-case
 "counts work with motions used as operators"
 (define ed (new-ed "one two three four"))
 (keys! ed "2" "d" "w")
 (check-equal? (text ed) "three four"))

(test-case
 "J joins the next line with one space"
 (define ed (new-ed "a\n   b"))
 (keys! ed "J")
 (check-equal? (text ed) "a b"))

(test-case
 "revert-buffer reloads the file and clears the modified flag"
 (define path (make-temporary-file "burin-revert-~a.txt"))
 (call-with-output-file path #:exists 'truncate (lambda (out) (display "one\ntwo\n" out)))
 (define ed (make-burin-editor (make-buffer "gone" #:name "r.txt" #:path path)))
 (buffer-insert! (editor-current-buffer ed) 0 0 "edit ")
 (check-true (buffer-modified? (editor-current-buffer ed)))
 (run-command ed 'revert-buffer)
 (check-equal? (text ed) "one\ntwo\n")
 (check-false (buffer-modified? (editor-current-buffer ed))))

(test-case
 "open-at-point follows a search result line"
 (define dir (make-temporary-file "burin-open-~a" 'directory))
 (define file (build-path dir "hit.txt"))
 (call-with-output-file file #:exists 'truncate
   (lambda (out) (display "a\nb\nneedle\n" out)))
 (define ed (new-ed "hit.txt:3: needle"))
 (editor-option-set! ed 'search-root dir)
 (run-command ed 'open-at-point)
 (check-equal? (buffer-name (editor-current-buffer ed)) "hit.txt")
 (check-equal? (line ed) 2))

(test-case
 "open-at-point follows a git status line, and says so otherwise"
 (define dir (make-temporary-file "burin-open-git-~a" 'directory))
 (define file (build-path dir "changed.txt"))
 (call-with-output-file file #:exists 'truncate (lambda (out) (display "x" out)))
 (define ed (new-ed " M changed.txt"))
 (editor-option-set! ed 'search-root dir)
 (run-command ed 'open-at-point)
 (check-equal? (buffer-name (editor-current-buffer ed)) "changed.txt")
 (define quiet (new-ed "nothing to see"))
 (run-command quiet 'open-at-point)
 (check-true (string-contains? (editor-last-message quiet) "No file")))

(test-case
 "list-buffers names every buffer once"
 (define ed (new-ed ""))
 (run-command ed 'list-buffers)
 (check-equal? (buffer-name (editor-current-buffer ed)) "*Buffers*")
 (check-true (string-contains? (text ed) "test"))
 (run-command ed 'list-buffers)
 (check-equal? (length (filter (lambda (b) (string=? (buffer-name b) "*Buffers*"))
                                (editor-buffers ed)))
               1))

(test-case
 "C-x 2 splits into two stacked panes"
 (define ed (make-burin-editor (make-buffer "one\ntwo\nthree" #:name "test") #:height 12))
 (keys! ed "C-x" "2")
 (check-equal? (length (editor-panes ed)) 2)
 (define panes (editor-panes ed))
 (check-equal? (map (lambda (r) (list-ref r 1)) panes) '(0 0))
 (check-equal? (list-ref (car panes) 2) 0)
 ;; The second pane starts below the first, and neither exceeds the grid.
 (check-equal? (list-ref (cadr panes) 2) (list-ref (car panes) 4))
 (check-equal? (+ (list-ref (cadr panes) 2) (list-ref (cadr panes) 4)) 11)
 ;; The new window is active, so C-x o comes back to the first one.
 (check-true (eq? (editor-cur-window ed) (cadr (editor-windows ed))))
 (keys! ed "C-x" "o")
 (check-true (eq? (editor-cur-window ed) (car (editor-windows ed)))))

(test-case
 "C-x 3 splits side by side and the panes share the width"
 (define ed (make-burin-editor (make-buffer "x" #:name "test") #:width 40 #:height 10))
 (keys! ed "C-x" "3")
 (define panes (editor-panes ed))
 (check-equal? (length panes) 2)
 (check-equal? (+ (list-ref (car panes) 3) 1 (list-ref (cadr panes) 3)) 40)
 (check-equal? (map (lambda (r) (list-ref r 2)) panes) '(0 0)))

(test-case
 "each pane shows its own buffer, and only the active one draws a cursor"
 (define ed (make-burin-editor (make-buffer "same text" #:name "left") #:width 40 #:height 10))
 (keys! ed "C-x" "2")
 (editor-open-file! ed (make-temporary-file "burin-pane-~a.txt"))
 (check-equal? (length (editor-panes ed)) 2)
 (define buffers (map (lambda (r) (window-buffer (car r))) (editor-panes ed)))
 (check-false (eq? (car buffers) (cadr buffers)))
 (define frame (render-frame ed))
 (define cursors (filter (lambda (r) (string=? (hash-ref r 'attr) "cursor"))
                         (hash-ref frame 'runs)))
 (check-equal? (length cursors) 1))

(test-case
 "C-x 0 and C-x 1 close windows, but the last one stays"
 (define ed (make-burin-editor (make-buffer "x" #:name "test") #:height 10))
 (keys! ed "C-x" "0")
 (check-equal? (length (editor-windows ed)) 1)
 (check-true (string-contains? (editor-last-message ed) "Only one"))
 (keys! ed "C-x" "2")
 (keys! ed "C-x" "2")
 (check-equal? (length (editor-windows ed)) 3)
 (keys! ed "C-x" "1")
 (check-equal? (length (editor-windows ed)) 1)
 (keys! ed "C-x" "3")
 (keys! ed "C-x" "0")
 (check-equal? (length (editor-panes ed)) 1))

(test-case
 "a pane can be resized, and never past its neighbour"
 (define ed (make-burin-editor (make-buffer "x" #:name "test") #:width 100 #:height 20))
 (define (widths) (map (lambda (r) (list-ref r 3)) (editor-panes ed)))
 (define (heights) (map (lambda (r) (list-ref r 4)) (editor-panes ed)))
 (run-command ed 'split-window-right)
 (check-equal? (widths) '(50 49))
 ;; The split's second pane is the current one, so it is the one that grows.
 (keys! ed "C-x" "}")
 (check-equal? (widths) '(49 50))
 (run-command ed 'enlarge-window-horizontally 4)
 (check-equal? (widths) '(45 54))
 (check-equal? (editor-last-message ed) "Enlarged by 4 cells")
 (run-command ed 'shrink-window-horizontally 2)
 (check-equal? (widths) '(47 52))
 (check-equal? (editor-last-message ed) "Shrank by 2 cells")
 ;; There is no vertical split, so there are no rows to take.
 (run-command ed 'enlarge-window)
 (check-equal? (editor-last-message ed) "No pane to take rows from")
 (run-command ed 'delete-window)
 (run-command ed 'split-window-below)
 (check-equal? (heights) '(10 9))
 (run-command ed 'enlarge-window 3)
 (check-equal? (heights) '(7 12))
 (run-command ed 'shrink-window 4)
 (check-equal? (heights) '(11 8))
 ;; The neighbour only has so much: asking for all of it is refused.
 (run-command ed 'shrink-window 100)
 (check-equal? (editor-last-message ed) "No rows to give")
 (check-equal? (heights) '(11 8)))

(test-case
 "M-x project-tree shows the tree beside the code and open-at-point follows it"
 (define dir (make-temporary-file "burin-tree-ed-~a" 'directory))
 (make-directory* (build-path dir "core"))
 (define file (build-path dir "core" "one.rkt"))
 (call-with-output-file file #:exists 'truncate (lambda (out) (display "hello\n" out)))
 (parameterize ([current-directory dir])
   (define ed (new-ed "code"))
   (run-command ed 'project-tree)
   (check-equal? (length (editor-windows ed)) 2)
   ;; Focus stays on the code pane; the tree is the other window.
   (check-equal? (buffer-name (editor-current-buffer ed)) "test")
   (define tree-win (findf (lambda (w) (string=? (buffer-name (window-buffer w)) "*Tree*"))
                           (editor-windows ed)))
   (check-true (and tree-win #t))
   (define tree (window-buffer tree-win))
   (check-true (string-contains? (buffer-text tree) "  one.rkt"))
   ;; Walking to it and opening the line under point opens the file.
   (set-editor-cur-window! ed tree-win)
   (buffer-point-set! tree 1 0)
   (run-command ed 'open-at-point)
   (check-equal? (buffer-name (editor-current-buffer ed)) "one.rkt")))

(test-case
 "the tree can make, rename and delete files, and says so before it deletes"
 (define dir (make-temporary-file "burin-tree-edit-~a" 'directory))
 (make-directory* (build-path dir "core"))
 (define one (build-path dir "core" "one.rkt"))
 (call-with-output-file one #:exists 'truncate (lambda (out) (display "hello\n" out)))
 (define (type! ed text)
   (for ([c (in-list (string->list text))]) (editor-key-string! ed (string c)))
   (editor-key-string! ed "return"))
 (define (retype! ed text)
   ;; A prompt that starts with a name is edited, not overwritten: rub it out
   ;; first, exactly as a person would.
   (for ([_ (in-range (string-length (editor-mini-text ed)))]) (editor-key-string! ed "backspace"))
   (type! ed text))
 (define (tree-window ed)
   (findf (lambda (w) (string=? (buffer-name (window-buffer w)) "*Tree*")) (editor-windows ed)))
 (define (point-at! ed rel)
   ;; Walk the tree to the row that names rel, since rows move when it changes.
   (define rows (editor-option-ref ed 'tree-rows '()))
   (define i (index-of (map car rows) rel))
   (check-not-false i)
   (buffer-point-set! (window-buffer (tree-window ed)) i 0))
 (parameterize ([current-directory dir])
   (define ed (new-ed "code"))
   (editor-open-file! ed one)
   (run-command ed 'project-tree)
   ;; A new file is made where the row says, and opens.
   (set-editor-cur-window! ed (tree-window ed))
   (run-command ed 'tree-new-file)
   ;; The prompt starts inside the row's directory, so the name alone is enough.
   (check-equal? (editor-mini-text ed) "core/")
   (type! ed "two.rkt")
   (check-true (file-exists? (build-path dir "core" "two.rkt")))
   (check-equal? (buffer-name (editor-current-buffer ed)) "two.rkt")
   (check-equal? (editor-last-message ed) "Created core/two.rkt")
   ;; Making it again is refused, in words.
   (run-command ed 'project-tree)
   (set-editor-cur-window! ed (tree-window ed))
   (point-at! ed "core/two.rkt")
   (run-command ed 'tree-rename)
   (check-equal? (editor-mini-text ed) "two.rkt")
   (retype! ed "core/one.rkt")
   (check-equal? (editor-last-message ed) "core/one.rkt is already there")
   ;; Renaming the row under point moves the file and the buffer with it.
   (point-at! ed "core/one.rkt")
   (run-command ed 'tree-rename)
   (retype! ed "core/uno.rkt")
   (check-equal? (editor-last-message ed) "Renamed core/one.rkt to core/uno.rkt")
   (check-true (file-exists? (build-path dir "core" "uno.rkt")))
   (define moved (findf (lambda (b) (string=? (buffer-name b) "uno.rkt")) (editor-buffers ed)))
   (check-true (and moved #t))
   (check-true (same-path? (buffer-path moved) (build-path dir "core" "uno.rkt")))
   ;; Deleting asks first, and anything but yes keeps the file.
   (point-at! ed "core/two.rkt")
   (run-command ed 'tree-delete)
   (type! ed "no")
   (check-equal? (editor-last-message ed) "Kept core/two.rkt")
   (check-true (file-exists? (build-path dir "core" "two.rkt")))
   (run-command ed 'tree-delete)
   (type! ed "yes")
   (check-equal? (editor-last-message ed) "Deleted core/two.rkt")
   (check-false (file-exists? (build-path dir "core" "two.rkt")))
   ;; A command outside the tree does not guess at a row.
   (set-editor-cur-window! ed (for/first ([w (in-list (editor-windows ed))]
                                          #:when (not (string=? (buffer-name (window-buffer w)) "*Tree*")))
                               w))
   (run-command ed 'tree-delete)
   (check-equal? (editor-last-message ed) "Point is not on a tree row")))

(test-case
 "a project tree redrawn after a change shows an empty directory too"
 (define dir (make-temporary-file "burin-tree-empty-~a" 'directory))
 (parameterize ([current-directory dir])
   (check-equal? (tree-rows dir) '())
   (tree-new-directory! dir "scratch")
   (check-equal? (map car (tree-rows dir)) '("scratch"))
   (check-equal? (tree-text (tree-rows dir)) "scratch/")))

(test-case
 "M-x outline lists definitions and open-at-point follows one"
 (define dir (make-temporary-file "burin-outline-~a" 'directory))
 (define file (build-path dir "one.rkt"))
 (call-with-output-file file #:exists 'truncate
   (lambda (out)
     (display "#lang racket/base\n(define x 1)\n\n(define (f a)\n  a)\n" out)))
 (parameterize ([current-directory dir])
   (define ed (new-ed "code"))
   (editor-open-file! ed file)
   (run-command ed 'outline)
   (check-equal? (editor-last-message ed) "2 definitions")
   (define out-win (findf (lambda (w) (string=? (buffer-name (window-buffer w)) "*Outline*"))
                          (editor-windows ed)))
   (check-true (and out-win #t))
   (check-equal? (buffer-text (window-buffer out-win)) "one.rkt:2: define x\none.rkt:4: define f")
   ;; Following the second line lands on the definition, not near it.
   (set-editor-cur-window! ed out-win)
   (buffer-point-set! (window-buffer out-win) 1 0)
   (run-command ed 'open-at-point)
   (check-equal? (buffer-name (editor-current-buffer ed)) "one.rkt")
   (check-equal? (buffer-point-line (editor-current-buffer ed)) 3)))

(test-case
 "outline answers for a buffer with no file, and for prose"
 (define ed (new-ed "This is a note.\n"))
 (run-command ed 'outline)
 (check-equal? (editor-last-message ed) "0 definitions")
 (define out-win (findf (lambda (w) (string=? (buffer-name (window-buffer w)) "*Outline*"))
                        (editor-windows ed)))
 (check-equal? (buffer-text (window-buffer out-win)) "No definitions in test"))

(test-case
 "a comment in a Racket file reaches the page as a coloured run"
 (define dir (make-temporary-file "burin-hl-~a" 'directory))
 (define path (build-path dir "hl.rkt"))
 (call-with-output-file path #:exists 'truncate
   (lambda (out) (display "(define x 1) ; note\n" out)))
 (define ed (make-burin-editor (make-buffer "(define x 1) ; note\n" #:name "hl.rkt" #:path path)))
 (define attrs (for/list ([r (in-list (hash-ref (render-frame ed) 'runs))])
                 (hash-ref r 'attr)))
 (check-not-false (member "comment" attrs))
 (check-not-false (member "keyword" attrs)))

(test-case
 "opening a file remembers it, and quitting saves the session"
 (define dir (make-temporary-file "burin-sess-~a" 'directory))
 (putenv "BURIN_STATE" (path->string dir))
 (define file (build-path dir "kept.rkt"))
 (call-with-output-file file #:exists 'truncate (lambda (out) (display "(define x 1)\n" out)))
 (define ed (new-ed "x"))
 (editor-open-file! ed file)
 (check-equal? (recent-load) (list (path->string (path->complete-path file))))
 (run-command ed 'recent-files)
 (check-equal? (buffer-name (editor-current-buffer ed)) "*Recent*")
 (editor-quit! ed #t)
 (check-equal? (session-load) (list (path->string (path->complete-path file)))))

(test-case
 "M-y rotates the kill ring"
 (define ed (new-ed ""))
 (editor-kill! ed "one")
 (editor-kill! ed "two")
 (run-command ed 'yank)
 (check-equal? (text ed) "two")
 (run-command ed 'yank-pop)
 (check-equal? (text ed) "one")
 (run-command ed 'yank-pop)
 (check-equal? (text ed) "two")
 ;; The ring wraps, like a ring should.
 (run-command ed 'yank-pop)
 (check-equal? (text ed) "one"))

(test-case
 "git status and diff land in buffers"
 (when (git-executable)
   (define dir (make-temporary-file "burin-git-ed-~a" 'directory))
   (define (sh . args)
     (parameterize ([current-directory dir]) (apply system*/exit-code (git-executable) args)))
   (parameterize ([current-directory dir])
     (sh "init" "-q")
     (sh "config" "user.email" "test@example.com")
     (sh "config" "user.name" "Test"))
   (define file (build-path dir "a.txt"))
   (call-with-output-file file #:exists 'truncate
     (lambda (out) (display "one\n" out)))
   (parameterize ([current-directory dir]) (sh "add" "a.txt") (sh "commit" "-q" "-m" "first"))
   (call-with-output-file file #:exists 'truncate
     (lambda (out) (display "two\n" out)))
   (define ed (new-ed ""))
   (parameterize ([current-directory dir])
     (run-command ed 'git-status))
   (check-equal? (buffer-name (editor-current-buffer ed)) "*Git*")
   (check-true (string-contains? (text ed) "a.txt"))
   (editor-open-file! ed (path->string file))
   (run-command ed 'git-diff-buffer)
   (check-equal? (buffer-name (editor-current-buffer ed)) "*Diff*")
   (check-true (string-contains? (text ed) "+two"))
   (delete-directory/files dir))
 (void))

(test-case
 "incremental search moves point while the pattern is typed"
 (define ed (new-ed "alpha beta alpha"))
 (keys! ed "slash")
 (keys! ed "b")
 (check-equal? (col ed) 6)
 (keys! ed "e" "t")
 (check-equal? (col ed) 6)
 (keys! ed "a")
 ;; "beta" is the match; the caret sits at its start, not past it.
 (check-equal? (col ed) 6)
 (keys! ed "return"))

(test-case
 "escape during incremental search puts point back"
 (define ed (new-ed "alpha beta"))
 (keys! ed "slash" "b" "e" "escape")
 (check-equal? (col ed) 0))

(test-case
 "goto-line and the buffer ends"
 (define ed (new-ed "a\nb\nc\nd"))
 (keys! ed "M-g" "g")
 (keys! ed "3" "return")
 (check-equal? (line ed) 2)
 (keys! ed "M-x")
 (for ([c (in-list '("e" "n" "d" "-" "o" "f" "-" "b" "u" "f" "f" "e" "r"))])
   (editor-key-string! ed c))
 (keys! ed "return")
 (check-equal? (line ed) 3)
 (keys! ed "M-<")
 (check-equal? (line ed) 0))

(test-case
 "project search lists the matches and M-g n walks them"
 (when (find-executable-path "rg")
   (define dir (make-temporary-file "burin-project-~a" 'directory))
   (define (spill name text)
     (call-with-output-file (build-path dir name) #:exists 'truncate
       (lambda (out) (display text out))))
   (make-directory* (build-path dir ".git"))
   (spill "one.txt" "needle here\n")
   (spill "two.txt" "nothing\nneedle again\n")
   (define ed (new-ed ""))
   (parameterize ([current-directory dir])
     (run-command ed 'project-search)
     (for ([c (in-list '("n" "e" "e" "d" "l" "e"))]) (editor-key-string! ed c))
     (editor-key-string! ed "return"))
   ;; ripgrep's file order is not part of the contract, so the test only
   ;; insists that the first match is one of the two files and that M-g n
   ;; moves to the other one.
   (define first-file (buffer-name (editor-current-buffer ed)))
   (check-true (and (member first-file '("one.txt" "two.txt")) #t))
   (check-true (string-contains? (editor-last-message ed) "matches"))
   (run-command ed 'next-error)
   (check-false (string=? (buffer-name (editor-current-buffer ed)) first-file))
   (check-true (string-contains? (editor-last-message ed) "of 2"))
   ;; Past the end there is nothing, and the message says so.
   (run-command ed 'next-error)
   (check-true (string-contains? (editor-last-message ed) "No more"))
   (delete-directory/files dir))
 (void))

(test-case
 "TAB in M-x completes a command name and runs it"
 (define ed (new-ed ""))
 (keys! ed "M-x")
 ;; "toggle-" is ambiguous now that several commands start that way, so this
 ;; narrows to the one it wants before asking for the completion.
 (keys! ed "t" "o" "g" "g" "l" "e" "-" "l" "tab")
 (check-equal? (editor-mini-text ed) "toggle-line-numbers")
 (keys! ed "return")
 (check-true (editor-option-ref ed 'line-numbers? #f)))

(test-case
 "TAB on an ambiguous prefix completes what they share"
 (define ed (new-ed ""))
 (keys! ed "M-x")
 (keys! ed "s" "a" "v" "tab")
 (check-equal? (editor-mini-text ed) "save-")
 (check-true (string-contains? (editor-last-message ed) "candidate")))

(test-case
 "TAB in switch-buffer completes a buffer name"
 (define dir (make-temporary-file "burin-tab-~a" 'directory))
 (define file (build-path dir "tabme.txt"))
 (display "x" (open-output-file file #:exists 'truncate))
 (define ed (new-ed ""))
 (editor-open-file! ed (path->string file))
 (check-equal? (buffer-name (editor-current-buffer ed)) "tabme.txt")
 (editor-switch-buffer! ed "test")
 (keys! ed "C-x" "b")
 (keys! ed "t" "a" "b" "tab")
 (check-equal? (editor-mini-text ed) "tabme.txt")
 (keys! ed "return")
 (check-equal? (buffer-name (editor-current-buffer ed)) "tabme.txt"))

(test-case
 "a dash is a key, not an empty modifier"
 (define ed (new-ed ""))
 (keys! ed "i" "-" "x" "escape")
 (check-equal? (text ed) "-x"))

(test-case
 "the plugin list is a buffer and refreshing it does not make a second copy"
 (define ed (new-ed ""))
 (run-command ed 'plugin-list)
 (check-equal? (buffer-name (editor-current-buffer ed)) "*Plugins*")
 (define first-text (text ed))
 (check-true (string-contains? first-text "plugin"))
 (run-command ed 'plugin-list)
 (check-equal? (length (filter (lambda (b) (string=? (buffer-name b) "*Plugins*"))
                                (editor-buffers ed)))
               1))

(test-case
 "M-x show-panel paints a plugin panel beside the code, and refresh redraws it"
 (reset-plugins!)
 (define shown '())
 (plugin-register-slot! "fixture" 'stats
                        (lambda (ed)
                          (set! shown (cons 1 shown))
                          (list "lines" "chars")))
 (define ed (new-ed "a\nb"))
 (run-command ed 'panels)
 (check-equal? (buffer-name (editor-current-buffer ed)) "*Panels*")
 (check-true (string-contains? (text ed) "stats"))
 (editor-switch-buffer! ed "test")
 ;; The minibuffer asks for a slot name, and TAB completes it.
 (run-command ed 'show-panel)
 (editor-key-string! ed "s")
 (editor-key-string! ed "tab")
 (check-equal? (editor-mini-text ed) "stats")
 (editor-key-string! ed "return")
 (check-equal? (buffer-name (editor-current-buffer ed)) "test")
 (define panel-win (findf (lambda (w) (string=? (buffer-name (window-buffer w)) "*Panel: stats*"))
                         (editor-windows ed)))
 (check-true (and panel-win #t))
 (check-equal? (buffer-text (window-buffer panel-win)) "lines\nchars")
 ;; Refreshing redraws through the plugin again instead of copying the text.
 (set-editor-cur-window! ed panel-win)
 (run-command ed 'refresh-panel)
 (check-equal? (length shown) 2)
 (check-equal? (buffer-text (window-buffer panel-win)) "lines\nchars")
 (reset-plugins!))

(test-case
 "the task-list plugin paints a navigable panel using only the public API"
 ;; The sample plugin asks the editor for the buffer's path and the project root,
;; paints a slot, and registers a command that shows that panel. Nothing here is
 ;; a special case in the editor: it is the same path a third-party package takes.
 (reset-plugins!)
 (define dir (make-temporary-file "burin-plugin-~a" 'directory))
 (make-directory* (build-path dir ".git"))
 (define file (build-path dir "one.rkt"))
 (call-with-output-file file #:exists 'truncate
   (lambda (out) (display "#lang racket/base\n(define x 1) ; TODO name this better\n" out)))
 (parameterize ([current-directory dir])
   (define plugins-dir (build-path repo-root "plugins"))
   (discover-plugins! (list (path->string plugins-dir)))
   (plugin-activate! "task-list")
   (define ed (new-ed "code"))
   (editor-open-file! ed file)
   (run-command ed 'tasks)
   (check-equal? (editor-last-message ed) "Panel tasks")
   (define panel-win (findf (lambda (w) (string=? (buffer-name (window-buffer w)) "*Panel: tasks*"))
                           (editor-windows ed)))
   (check-true (and panel-win #t))
   (check-true (string-contains? (buffer-text (window-buffer panel-win)) "one.rkt:2: TODO"))
   ;; The panel's lines are the shape open-at-point follows, and the editor set
   ;; the root when it painted the panel, so following one works.
   (set-editor-cur-window! ed panel-win)
   (buffer-point-set! (window-buffer panel-win) 0 0)
   (run-command ed 'open-at-point)
   (check-equal? (buffer-name (editor-current-buffer ed)) "one.rkt")
   (check-equal? (buffer-point-line (editor-current-buffer ed)) 1))
 (reset-plugins!))

(test-case
 "the trailing-space plugin rewrites the buffer through the public API"
 ;; The second worked example, and the first one that writes: it declares
 ;; buffer-write, reads the text, decides, and hands the whole answer back. One
 ;; undo step, because the editor's write path is the only one there is.
 (reset-plugins!)
 (define dir (make-temporary-file "burin-plugin-~a" 'directory))
 (define file (build-path dir "messy.txt"))
 (call-with-output-file file #:exists 'truncate
   (lambda (out) (display "one  \ntwo\nthree\t\n" out)))
 (parameterize ([current-directory dir])
   (define plugins-dir (build-path repo-root "plugins"))
   (discover-plugins! (list (path->string plugins-dir)))
   (plugin-activate! "trailing-space")
   (define ed (new-ed ""))
   (editor-open-file! ed file)
   (run-command ed 'strip-trailing-space)
   (check-equal? (text ed) "one\ntwo\nthree\n")
   (check-equal? (editor-last-message ed) "Stripped trailing space from 2 lines")
   (run-command ed 'undo)
   (check-equal? (text ed) "one  \ntwo\nthree\t\n")
   ;; A run with nothing to do says so instead of claiming an edit.
   (define ed2 (new-ed "clean\n"))
   (run-command ed2 'strip-trailing-space)
   (check-equal? (editor-last-message ed2) "No trailing space to strip"))
 (reset-plugins!))

(test-case
 "M-x compile runs the build, keeps its output, and M-g n walks what it named"
 (define dir (make-temporary-file "burin-compile-~a" 'directory))
 (define target (build-path dir "broken.rkt"))
 (call-with-output-file target #:exists 'truncate (lambda (out) (display "x\n" out)))
 (call-with-output-file (build-path dir "printer.rkt") #:exists 'truncate
   (lambda (out) (display "#lang racket/base\n(displayln \"broken.rkt:1: something is wrong\")\n" out)))
 (define ed (new-ed "code"))
 (parameterize ([current-directory dir])
   (run-command ed 'compile)
   ;; The minibuffer offers a default and takes what is typed.
   (define typed "racket printer.rkt")
   (for ([c (in-list (string->list typed))]) (editor-key-string! ed (string c)))
   (editor-key-string! ed "return")
   (check-equal? (buffer-name (editor-current-buffer ed)) "*Compile*")
   (check-true (string-contains? (text ed) "something is wrong"))
   (check-true (string-contains? (text ed) "Exited 0"))
   ;; The diagnostic is in the one error list, and M-g n goes there.
   (editor-switch-buffer! ed "code")
   (run-command ed 'next-error)
   (check-equal? (buffer-name (editor-current-buffer ed)) "broken.rkt")
   (check-equal? (line ed) 0)
   ;; What was run can be run again: it is offered as completion.
   (run-command ed 'compile)
   (editor-key-string! ed "tab")
   (check-equal? (editor-mini-text ed) typed)))

(test-case
 "a terminal buffer shows what the program prints, and C-c C-c sends the line"
 (define dir (make-temporary-file "burin-term-ed-~a" 'directory))
 (define prog (build-path dir "echo.rkt"))
 (call-with-output-file prog #:exists 'truncate
   (lambda (out)
     (display "#lang racket/base\n(define (say t) (displayln t) (flush-output))\n(say \"ready\")\n(let loop () (define l (read-line)) (unless (eof-object? l) (say (string-append \"got \" l)) (loop)))\n" out)))
 (define ed (new-ed "code"))
 (editor-option-set! ed 'terminal (terminal-spawn (list "racket" (path->string prog)) dir))
 (editor-option-set! ed 'terminal-reported? #f)
 (editor-show-buffer! ed "*Terminal*" "")
 (check-true (editor-terminal-live? ed))
 ;; The frame path polls; the test polls the same way.
 (define (settle! needle)
   (let loop ([i 0])
     (editor-poll-terminal! ed)
     (define b (for/first ([b (in-list (editor-buffers ed))]
                           #:when (string=? (buffer-name b) "*Terminal*"))
                  b))
     (cond
       [(string-contains? (buffer-text b) needle) (void)]
       [(>= i 200) (error 'settle! "no ~a in ~s" needle (buffer-text b))]
       [else (sleep 0.03) (loop (add1 i))])))
 (settle! "ready")
 (check-true (string-contains? (text ed) "ready"))
 ;; Type a line and submit it the documented way.
 (buffer-goto-buffer-end! (editor-current-buffer ed))
 (buffer-insert! (editor-current-buffer ed)
                 (car (buffer-point (editor-current-buffer ed)))
                 (cdr (buffer-point (editor-current-buffer ed)))
                 "ping\n")
 (buffer-point-set! (editor-current-buffer ed)
                    (for/first ([i (in-range (buffer-line-count (editor-current-buffer ed)))]
                                #:when (string=? "ping" (buffer-line (editor-current-buffer ed) i)))
                      i)
                    0)
 (keys! ed "C-c" "C-c")
 (check-true (string-contains? (editor-last-message ed) "Sent: ping"))
 (settle! "got ping")
 (terminal-close! (editor-option-ref ed 'terminal #f)))

(test-case
 "the REPL is a command, next to the terminal it runs in"
 (check-true (command-exists? 'racket-repl))
 (check-true (string-contains? (command-doc 'racket-repl) "REPL")))

(define-runtime-path lsp-data "data")

(test-case
 "a language server answers in the editor: hover, definition, diagnostics"
 (define dir (make-temporary-file "burin-lsp-ed-~a" 'directory))
 (define target (build-path dir "target.rkt"))
 (call-with-output-file target #:exists 'truncate
   (lambda (out)
     (display "#lang racket/base\n(define a 1)\n(define b 2)\n(define c 3)\n" out)))
 (define source (build-path dir "a.rkt"))
 (call-with-output-file source #:exists 'truncate
   (lambda (out) (display "#lang racket/base\n(a)\n" out)))
 (define ed (new-ed "code"))
 (editor-open-file! ed source)
 (check-equal? (buffer-name (editor-current-buffer ed)) "a.rkt")
 (editor-option-set! ed 'lsp-command
                     (list "racket" (path->string (build-path lsp-data "fake-lsp.rkt"))
                           (path->string dir)))
 ;; Hover says what the server said, in a buffer of its own.
 (run-command ed 'lsp-hover)
 (check-equal? (editor-last-message ed) "a value")
 (define hover (for/first ([b (in-list (editor-buffers ed))]
                           #:when (string=? (buffer-name b) "*Hover*"))
                 b))
 (check-true (string-contains? (buffer-text hover) "a value"))
 ;; Definition opens the file the server named, at the line it named.
 (run-command ed 'lsp-definition)
 (check-equal? (buffer-name (editor-current-buffer ed)) "target.rkt")
 (check-equal? (buffer-point-line (editor-current-buffer ed)) 2)
 ;; What the server published along the way is the editor's error list.
 (run-command ed 'lsp-diagnostics)
 (define diags (for/first ([b (in-list (editor-buffers ed))]
                           #:when (string=? (buffer-name b) "*Diagnostics*"))
                 b))
 (check-true (string-contains? (buffer-text diags) "a.rkt:2:1: this name means nothing"))
 ;; And it is a place to go: M-g n lands on the line the server counted from
 ;; zero and this editor counts from one.
 (run-command ed 'next-error)
 (check-equal? (buffer-name (editor-current-buffer ed)) "a.rkt")
 (check-equal? (buffer-point-line (editor-current-buffer ed)) 1)
 ;; The server is a program, so the test stops it rather than leaking it.
 (run-command ed 'lsp-stop))

(test-case
 "occur lists this buffer's lines, and M-g n walks them without a file"
 (define ed (new-ed "#lang racket/base\n(define foo 1)\nbar\n(define baz foo)\n"))
 (run-command ed 'occur)
 (for ([c (in-list '("f" "o" "o"))]) (editor-key-string! ed c))
 (editor-key-string! ed "return")
 (check-equal? (editor-last-message ed) "2 lines")
 ;; The list is in a buffer of its own...
 (define occur-buffer (for/first ([b (in-list (editor-buffers ed))]
                                 #:when (string=? (buffer-name b) "*Occur*"))
                       b))
 (check-true (string-contains? (buffer-text occur-buffer) "2 lines in test"))
 (check-true (string-contains? (buffer-text occur-buffer) "    2: (define foo 1)"))
 ;; ...and point is back on the first match, in the buffer occur came from.
 (check-equal? (buffer-name (editor-current-buffer ed)) "test")
 (check-equal? (line ed) 1)
 (run-command ed 'next-error)
 (check-equal? (line ed) 3)
 (run-command ed 'previous-error)
 (check-equal? (line ed) 1)
 ;; A pattern that is not a regexp is a message, not a crash.
 (run-command ed 'occur)
 (for ([c (in-list '("("))]) (editor-key-string! ed c))
 (editor-key-string! ed "return")
 (check-true (string-contains? (editor-last-message ed) "Not a regular expression")))

(test-case
 "a keyboard macro is the keys you typed, replayed through the same dispatch"
 (define ed (new-ed "abcdef"))
 (keys! ed "C-x" "(")
 (check-true (string-contains? (editor-last-message ed) "Recording"))
 ;; One key is enough to see the mechanism: x deletes the character under point.
 (keys! ed "x")
 (keys! ed "C-x" ")")
 (check-equal? (editor-last-message ed) "Recorded 1 key")
 (check-equal? (text ed) "bcdef")
 (keys! ed "C-x" "e")
 (check-equal? (text ed) "cdef")
 ;; And a count replays it that many times.
 (run-command ed 'call-last-kbd-macro 2)
 (check-equal? (text ed) "ef")
 (check-equal? (editor-last-message ed) "Ran 1 key x 2")
 ;; A count of one is not mentioned, because there is nothing to mention.
 (run-command ed 'call-last-kbd-macro)
 (check-equal? (editor-last-message ed) "Ran 1 key"))

;; ---- words and regions ----

(define (mark-region! ed from to)
  (define b (editor-current-buffer ed))
  (buffer-mark-set! b (car from) (cdr from))
  (buffer-point-set! b (car to) (cdr to))
  (void))

(test-case
 "M-f and M-b walk the words, and a count walks several"
 (define ed (new-ed "one two three"))
 (keys! ed "M-f")
 (check-equal? (col ed) 3)
 (keys! ed "M-b")
 (check-equal? (col ed) 0)
 (run-command ed 'forward-word 2)
 (check-equal? (col ed) 7)
 ;; A name written with a "?" is one word, not a word and a punctuation mark.
 (define ed2 (new-ed "even? set! x"))
 (keys! ed2 "M-f")
 (check-equal? (col ed2) 5)
 (keys! ed2 "M-d")
 (check-equal? (text ed2) "even? x"))

(test-case
 "M-d kills the word forward and the backspace key kills it backward"
 (define ed (new-ed "alpha beta"))
 (keys! ed "M-d")
 (check-equal? (text ed) " beta")
 (check-equal? (editor-kill-ring-head ed) "alpha")
 ;; The kill is on the ring, so it comes back with yank.
 (keys! ed "C-y")
 (check-equal? (text ed) "alpha beta")
 (buffer-goto-line-end! (editor-current-buffer ed) 0)
 (keys! ed "M-backspace")
 (check-equal? (text ed) "alpha ")
 (check-equal? (editor-kill-ring-head ed) "beta")
 ;; With nothing left to take, the command does nothing rather than looping.
 (buffer-goto-line-end! (editor-current-buffer ed) 0)
 (run-command ed 'kill-word)
 (check-equal? (text ed) "alpha "))

(test-case
 "case commands rewrite the region as one undo step"
 (define ed (new-ed "one Two\nthree"))
 (mark-region! ed (cons 0 0) (cons 1 5))
 (run-command ed 'upcase-region)
 (check-equal? (text ed) "ONE TWO\nTHREE")
 (run-command ed 'undo)
 (check-equal? (text ed) "one Two\nthree")
 (run-command ed 'capitalize-region)
 (check-equal? (text ed) "One Two\nThree")
 (run-command ed 'downcase-region)
 (check-equal? (text ed) "one two\nthree")
 ;; The keys Emacs has always used for case are bound to the same commands.
 (run-command ed 'upcase-region)
 (keys! ed "C-x" "C-l")
 (check-equal? (text ed) "one two\nthree")
 ;; Running a rewrite on text that is already in that case says so.
 (run-command ed 'downcase-region)
 (check-equal? (editor-last-message ed) "No change to the region")
 ;; Without a region the command says what is missing instead of guessing.
 (keys! ed "escape")
 (buffer-mark-clear! (editor-current-buffer ed))
 (run-command ed 'upcase-region)
 (check-equal? (editor-last-message ed) "No active region"))

(define (select-all! ed)
  (define b (editor-current-buffer ed))
  (buffer-mark-set! b 0 0)
  (buffer-goto-buffer-end! b)
  (void))

(test-case
 "the region's lines can be sorted, reversed and de-duplicated"
 (define sorted (new-ed "pear\nApple\npear"))
 (select-all! sorted)
 (run-command sorted 'sort-lines)
 (check-equal? (text sorted) "Apple\npear\npear")
 (define reversed (new-ed "one\ntwo\nthree"))
 (select-all! reversed)
 (run-command reversed 'reverse-lines)
 (check-equal? (text reversed) "three\ntwo\none")
 (define unique (new-ed "a\nb\na\nb"))
 (select-all! unique)
 (run-command unique 'delete-duplicate-lines)
 (check-equal? (text unique) "a\nb")
 ;; The newline that ended the region is not a line, and survives the rewrite.
 (define ended (new-ed "b\na\n"))
 (select-all! ended)
 (run-command ended 'sort-lines)
 (check-equal? (text ended) "a\nb\n"))

(test-case
 "M-x flush-lines and keep-lines drop lines by what they say"
 (define ed (new-ed "keep 1\ndrop\ndrop 2\nkeep 3"))
 (mark-region! ed (cons 0 0) (cons 3 6))
 (run-command ed 'flush-lines)
 (for ([c (in-string "drop")]) (editor-key-string! ed (string c)))
 (editor-key-string! ed "return")
 (check-equal? (text ed) "keep 1\nkeep 3")
 (run-command ed 'undo)
 (check-equal? (text ed) "keep 1\ndrop\ndrop 2\nkeep 3")
 (mark-region! ed (cons 0 0) (cons 3 6))
 (run-command ed 'keep-lines)
 (for ([c (in-string "keep")]) (editor-key-string! ed (string c)))
 (editor-key-string! ed "return")
 (check-equal? (text ed) "keep 1\nkeep 3")
 ;; A pattern that will not compile is a message, and the text is untouched.
 (run-command ed 'flush-lines)
 (editor-key-string! ed "(")
 (editor-key-string! ed "return")
 (check-true (string-contains? (editor-last-message ed) "Bad regexp")))

(define (type-string! ed str)
  ;; Type a line and accept it — the way a person drives the minibuffer.
  (for ([c (in-string str)]) (editor-key-string! ed (string c)))
  (editor-key-string! ed "return"))

;; ---- narrowing ----

(test-case
 "C-x n n shows the region and keeps point inside it"
 (define ed (new-ed "one\ntwo\nthree\nfour"))
 (mark-region! ed (cons 1 0) (cons 2 5))
 (keys! ed "C-x" "n" "n")
 (define b (editor-current-buffer ed))
 (check-equal? (buffer-bounds b) (cons 1 2))
 (check-equal? (buffer-point-line b) 1)
 (check-true (string-contains? (editor-last-message ed) "Narrowed to lines 2-3"))
 ;; The whole file is still there; only the view and the point shrank.
 (check-equal? (buffer-line-count b) 4)
 (run-command ed 'beginning-of-buffer)
 (check-equal? (buffer-point-line b) 1)
 (run-command ed 'end-of-buffer)
 (check-equal? (buffer-point-line b) 2)
 ;; A line that is above the range is reachable by number, but not by point:
 ;; the point lands on the first visible line instead of vanishing.
 (keys! ed "M-g" "g")
 (type-string! ed "1")
 (check-equal? (buffer-point-line b) 1)
 ;; Editing still writes to the real text at the real line.
 (buffer-goto-line-end! b 2)
 (keys! ed "a" "!" "escape")
 (check-equal? (text ed) "one\ntwo\nthree!\nfour")
 (keys! ed "C-x" "n" "w")
 (check-false (buffer-narrow? b))
 (check-equal? (editor-last-message ed) "Widened")
 (check-equal? (buffer-bounds b) (cons 0 3)))

(test-case
 "narrowing without a region, and widening a wide buffer, are messages"
 (define ed (new-ed "one\ntwo"))
 (run-command ed 'narrow-to-region)
 (check-equal? (editor-last-message ed) "No active region")
 (run-command ed 'widen)
 (check-equal? (editor-last-message ed) "Not narrowed")
 ;; One line is a range, not an error.
 (mark-region! ed (cons 1 0) (cons 1 3))
 (run-command ed 'narrow-to-region)
 (check-equal? (buffer-bounds (editor-current-buffer ed)) (cons 1 1))
 (check-true (string-contains? (editor-last-message ed) "Narrowed to line 2-2")))

(define (query-replace! ed from to)
  (run-command ed 'query-replace)
  (type-string! ed from)
  (type-string! ed to))

(test-case
 "M-% asks about each match, and y takes it and finds the next"
 (define ed (new-ed "one two one"))
 (query-replace! ed "one" "1")
 ;; The question is open, point is on the first match, and no return is needed:
 ;; y is a key.
 (check-equal? (editor-last-message ed) "Replace one with 1? (y n ! q)")
 (check-equal? (col ed) 0)
 (keys! ed "y")
 (check-equal? (text ed) "1 two one")
 (check-equal? (col ed) 6)
 (keys! ed "n")
 (check-equal? (text ed) "1 two one")
 (check-equal? (editor-last-message ed) "Replaced 1 occurrence")
 ;; The four keys are gone again, so an ordinary y is not a stale binding.
 (keys! ed "y")
 (check-false (string-contains? (editor-last-message ed) "Replace one")))

(test-case
 "! takes this match and every one after it, as one undo step per match"
 (define ed (new-ed "a a a a"))
 (query-replace! ed "a" "b")
 (keys! ed "!")
 (check-equal? (text ed) "b b b b")
 (check-equal? (editor-last-message ed) "Replaced 4 occurrences")
 ;; Undo walks back one replacement at a time, because each was its own step.
 (run-command ed 'undo)
 (check-equal? (text ed) "b b b a"))

(test-case
 "q stops the walk and says what it had already done"
 (define ed (new-ed "x x x"))
 (query-replace! ed "x" "y")
 (keys! ed "y")
 (keys! ed "q")
 (check-equal? (text ed) "y x x")
 (check-equal? (editor-last-message ed) "Stopped, having replaced 1 occurrence")
 ;; Quitting before any match is not a count of nothing.
 (define ed2 (new-ed "z"))
 (query-replace! ed2 "z" "w")
 (keys! ed2 "escape")
 (check-equal? (text ed2) "z")
 (check-equal? (editor-last-message ed2) "Quit; nothing replaced"))

(test-case
 "an empty search and a search that finds nothing are messages, not walks"
 (define ed (new-ed "text"))
 (run-command ed 'query-replace)
 (editor-key-string! ed "return")
 (check-equal? (editor-last-message ed) "Nothing to replace")
 (define ed2 (new-ed "text"))
 (query-replace! ed2 "absent" "here")
 (check-equal? (text ed2) "text")
 (check-equal? (editor-last-message ed2) "Replaced 0 occurrences")
 ;; The keymap is back to whatever it was, so typing still types.
 (check-equal? (editor-option-ref ed2 'minor-keymaps '()) '()))

;; ---- balanced forms ----

(test-case
 "C-M-f walks out of a list, over an atom, and past a string"
 (define ed (new-ed "(a (b c) \"d)\" e)"))
 (define b (editor-current-buffer ed))
 (check-equal? (col ed) 0)
 (keys! ed "C-M-f")
 (check-equal? (col ed) 16)                       ; past the whole form
 (buffer-point-set! b 0 1)                        ; inside the outer list, on "a"
 (keys! ed "C-M-f")
 (check-equal? (col ed) 2)                        ; past the atom
 (keys! ed "C-M-f")
 (check-equal? (col ed) 8)                        ; past (b c), not into it
 ;; A bracket inside a string does not help and does not hurt: the scanner sees
 ;; the string as one form, so this stops after the closing quote.
 (keys! ed "C-M-f")
 (check-equal? (col ed) 13))

(test-case
 "C-M-b comes back to the opening bracket, not to the last atom inside it"
 (define ed (new-ed "(a (b c) d)"))
 (define b (editor-current-buffer ed))
 (buffer-point-set! b 0 8)
 (keys! ed "C-M-b")
 (check-equal? (col ed) 3)                        ; the ( of (b c)
 ;; Standing on a bracket, back means the atom before it, then the bracket that
 ;; opens the list the atom is in.
 (keys! ed "C-M-b")
 (check-equal? (col ed) 1)
 (keys! ed "C-M-b")
 (check-equal? (col ed) 0)
 ;; At the very beginning it stays put rather than going negative.
 (keys! ed "C-M-b")
 (check-equal? (col ed) 0))

(test-case
 "C-M-k kills the whole form, one undo step for all of it"
 (define ed (new-ed "(a (b c)) tail"))
 (keys! ed "C-M-k")
 (check-equal? (text ed) " tail")
 (run-command ed 'undo)
 (check-equal? (text ed) "(a (b c)) tail"))

(test-case
 "C-M-u goes to the bracket that opens the list point is in"
 (define ed (new-ed "(a (b (c)) d)"))
 (define b (editor-current-buffer ed))
 (buffer-point-set! b 0 7)
 (keys! ed "C-M-u")
 (check-equal? (col ed) 6)
 (keys! ed "C-M-u")
 (check-equal? (col ed) 3)
 ;; At top level there is nothing to go up to, and it says so.
 (buffer-point-set! b 0 0)
 (run-command ed 'backward-up-list)
 (check-equal? (editor-last-message ed) "Not inside a list")
 (check-equal? (col ed) 0))

;; ---- indentation ----
;;
;; The language is decided by the buffer's path, so these open real files: a
;; .rkt file gets the Lisp rule, a .txt file keeps the four spaces it always had.

(define (open-rkt text)
  (define dir (make-temporary-file "burin-indent-~a" 'directory))
  (define file (build-path dir "code.rkt"))
  (call-with-output-file file #:exists 'truncate (lambda (out) (display text out)))
  (define ed (new-ed ""))
  (editor-open-file! ed file)
  ed)

(test-case
 "TAB indents the line to the depth of the form, and point rides along"
 (define ed (open-rkt "(define (f x)\n(if x\n(g x)\n(h x)))\n"))
 (editor-goto-position! ed 1 0)
 (keys! ed "i" "tab" "escape")
 ;; Inside (define, and (if opens after this line's atom: two spaces.
 (check-equal? (text ed) "(define (f x)\n  (if x\n(g x)\n(h x)))\n")
 ;; Point rode the two spaces and then Vim's escape put it on the last one.
 (check-equal? (col ed) 1))

(test-case
 "TAB presses twice is not a second step, and undo takes the line back"
 (define ed (open-rkt "(a\nb)\n"))
 (editor-goto-position! ed 1 0)
 (run-command ed 'indent-line)
 (check-equal? (text ed) "(a\n  b)\n")
 (run-command ed 'indent-line)                       ; already right: no edit
 (check-equal? (text ed) "(a\n  b)\n")
 (run-command ed 'undo)
 (check-equal? (text ed) "(a\nb)\n"))

(test-case
 "a line that starts inside a string keeps the indentation the author typed"
 (define ed (open-rkt "(display \"one\n     two\")\n"))
 (editor-goto-position! ed 1 0)
 (run-command ed 'indent-line)
 (check-equal? (text ed) "(display \"one\n     two\")\n"))

(test-case
 "C-j breaks the line and indents the new one"
 (define ed (open-rkt "(define (f x)"))
 (keys! ed "A" "C-j" "escape")
 (check-equal? (text ed) "(define (f x)\n  ")
 (check-equal? (line ed) 1)
 ;; Two spaces of indent written, and the normal-mode cursor on the last one.
 (check-equal? (col ed) 1))

(test-case
 "indent-buffer fixes the whole file as one undo step"
 (define ed (open-rkt "(define (f x)\n(if x\n(g x)\n(h x)))\n"))
 (run-command ed 'indent-buffer)
 (check-equal? (text ed) (string-append "(define (f x)\n"
                                        "  (if x\n"
                                        "    (g x)\n"
                                        "    (h x)))\n"))
 (run-command ed 'undo)
 (check-equal? (text ed) "(define (f x)\n(if x\n(g x)\n(h x)))\n"))

(test-case
 "indent-region needs a region, and a language with a rule"
 (define ed (open-rkt "(a\nb)\n"))
 (run-command ed 'indent-region)
 (check-equal? (editor-last-message ed) "No active region")
 (mark-region! ed (cons 0 0) (cons 1 1))
 (run-command ed 'indent-region)
 (check-equal? (text ed) "(a\n  b)\n")
 ;; A text file has no indentation rule, and says so instead of guessing.
 (define dir (make-temporary-file "burin-indent-~a" 'directory))
 (define file (build-path dir "notes.txt"))
 (call-with-output-file file #:exists 'truncate (lambda (out) (display "(a\nb)\n" out)))
 (define ed2 (new-ed ""))
 (editor-open-file! ed2 file)
 (run-command ed2 'indent-buffer)
 (check-equal? (editor-last-message ed2) "No indentation rule for this language")
 (check-equal? (text ed2) "(a\nb)\n"))

(test-case
 "TAB in a buffer with no rules still types the four spaces"
 (define dir (make-temporary-file "burin-indent-~a" 'directory))
 (define file (build-path dir "notes.txt"))
 (call-with-output-file file #:exists 'truncate (lambda (out) (display "" out)))
 (define ed (new-ed ""))
 (editor-open-file! ed file)
 (keys! ed "i" "tab" "escape")
 (check-equal? (text ed) "    "))

;; ---- commenting ----

(define (open-text name text)
  (define dir (make-temporary-file "burin-comment-~a" 'directory))
  (define file (build-path dir name))
  (call-with-output-file file #:exists 'truncate (lambda (out) (display text out)))
  (define ed (new-ed ""))
  (editor-open-file! ed file)
  ed)

(test-case
 "M-; comments the line where its code starts, and M-; again takes it back"
 (define ed (open-text "code.rkt" "(define (f x)\n  (g x))\n"))
 (editor-goto-position! ed 1 0)
 (keys! ed "M-;")
 (check-equal? (text ed) "(define (f x)\n  ; (g x))\n")
 ;; The cursor moved with the line, so the same key still applies to it.
 (keys! ed "M-;")
 (check-equal? (text ed) "(define (f x)\n  (g x))\n"))

(test-case
 "M-; over a region comments every line with code and leaves blank ones alone"
 (define ed (open-text "code.rkt" "(define (f x)\n\n  (g x))\n"))
 (mark-region! ed (cons 0 0) (cons 2 1))
 (keys! ed "M-;")
 (check-equal? (text ed) "; (define (f x)\n\n  ; (g x))\n")
 ;; One undo step for the whole region.
 (run-command ed 'undo)
 (check-equal? (text ed) "(define (f x)\n\n  (g x))\n"))

(test-case
 "the marker is the one the language already colours with"
 (define ed (open-text "script.py" "x = 1\n"))
 (keys! ed "M-;")
 (check-equal? (text ed) "# x = 1\n"))

(test-case
 "a buffer with no comment syntax says so instead of inventing one"
 (define ed (open-text "notes.txt" "plain\n"))
 (run-command ed 'comment-region)
 (check-equal? (editor-last-message ed) "No comment syntax for this language")
 (check-equal? (text ed) "plain\n"))

(test-case
 "uncomment-region takes the marker and the space after it"
 (define ed (open-text "code.rkt" "; (a)\n;  (b)\n"))
 (mark-region! ed (cons 0 0) (cons 1 1))
 (run-command ed 'uncomment-region)
 (check-equal? (text ed) "(a)\n (b)\n"))













;; ---- case on words, and transposing ----

(test-case
 "M-u and M-l act on the word after point and leave point after it"
 (define ed (new-ed "foo bar"))
 (keys! ed "M-u")
 (check-equal? (text ed) "FOO bar")
 (check-equal? (col ed) 3)
 (keys! ed "M-l")
 ;; Point is between the words, so M-l takes the next one: already lowercase.
 (check-equal? (text ed) "FOO bar")
 (check-equal? (col ed) 7))

(test-case
 "M-c capitalises one word, which is how a name gets typed"
 (define ed (new-ed "foo-x foo-y"))
 (keys! ed "M-c")
 (check-equal? (text ed) "Foo-x foo-y")
 (keys! ed "M-c")
 (check-equal? (text ed) "Foo-x Foo-y"))

(test-case
 "with a region the case commands take the region instead"
 (define ed (new-ed "(a) (b)"))
 (mark-region! ed (cons 0 0) (cons 0 7))
 (keys! ed "M-u")
 (check-equal? (text ed) "(A) (B)")
 (run-command ed 'undo)
 (check-equal? (text ed) "(a) (b)"))

(test-case
 "C-t swaps the two characters before point, and moves past them"
 (define ed (new-ed "ab"))
 (editor-goto-position! ed 0 1)
 (keys! ed "C-t")
 (check-equal? (text ed) "ba")
 (check-equal? (col ed) 2)
 ;; At the start of the line the first two swap; on an empty line nothing happens.
 (define ed2 (new-ed "xy"))
 (keys! ed2 "C-t")
 (check-equal? (text ed2) "yx")
 (define ed3 (new-ed ""))
 (run-command ed3 'transpose-chars)
 (check-equal? (text ed3) ""))

(test-case
 "M-t swaps the word before point with the one after it"
 (define ed (new-ed "one two"))
 (editor-goto-position! ed 0 3)
 (keys! ed "M-t")
 (check-equal? (text ed) "two one")
 ;; With only one word there is nothing to swap, and it says so.
 (define ed2 (new-ed "solo"))
 (keys! ed2 "M-t")
 (check-equal? (text ed2) "solo")
 (check-equal? (editor-last-message ed2) "Nothing to transpose"))

(test-case
 "C-M-t swaps the two forms around point, brackets and all"
 (define ed (new-ed "(a b) (c d)"))
 (editor-goto-position! ed 0 6)                    ; just after the first form
 (keys! ed "C-M-t")
 (check-equal? (text ed) "(c d) (a b)")
 (run-command ed 'undo)
 (check-equal? (text ed) "(a b) (c d)"))

(test-case
 "check-parens names the first bracket that does not add up"
 (define ed (new-ed "(define (f x)\n  (g x))\n"))
 (run-command ed 'check-parens)
 (check-equal? (editor-last-message ed) "Brackets are balanced")
 (define ed2 (new-ed "(a (b)\n"))
 (run-command ed2 'check-parens)
 (check-equal? (editor-last-message ed2) "Unclosed ( at line 1")
 (define ed3 (new-ed "(a)\n)\n"))
 (run-command ed3 'check-parens)
 (check-equal? (editor-last-message ed3) "Unmatched ) at line 2")
 (define ed4 (new-ed "(a]\n"))
 (run-command ed4 'check-parens)
 (check-equal? (editor-last-message ed4) "Mismatched ] at line 1"))

;; ---- hooks ----
;;
;; The editor fires named hooks at the points that matter, and a plugin can
;; hang work there. before-save is the one that earns its place: it runs before
;; the file is written, so what the hook leaves in the buffer is what lands on
;; disk.

(test-case
 "the save-cleanup plugin tidies a buffer on the way to disk"
 ;; A plugin whose only extension is a hook: it is asleep until the editor
 ;; fires before-save, which wakes it, which is the lazy path hooks share with
 ;; commands.
 (reset-plugins!)
 (define dir (make-temporary-file "burin-plugin-~a" 'directory))
 (define file (build-path dir "messy.txt"))
 (call-with-output-file file #:exists 'truncate
   (lambda (out) (display "one  \ntwo\nthree\t" out)))
 (parameterize ([current-directory dir])
   (define plugins-dir (build-path repo-root "plugins"))
   (discover-plugins! (list (path->string plugins-dir)))
   (define ed (new-ed ""))
   (editor-open-file! ed file)
   (editor-save! ed)
   ;; The file ends in one newline and no line ends in a blank: what the hook
   ;; left in the buffer is what was written.
   (check-equal? (file->string file) "one\ntwo\nthree\n")
   (check-equal? (text ed) "one\ntwo\nthree\n")
   ;; The save reports itself last, so the last message is the save, not the
   ;; hook that ran before it. Four lines because of the newline it added.
   (check-equal? (editor-last-message ed)
                 (format "Wrote ~a (4 lines)" (path->string (path->complete-path file)))))
 (reset-plugins!))

(test-case
 "after-open fires when a file is opened and when it is revisited"
 (reset-plugins!)
 (define dir (make-temporary-file "burin-plugin-~a" 'directory))
 (define file (build-path dir "note.txt"))
 (call-with-output-file file #:exists 'truncate (lambda (out) (display "hi\n" out)))
 (parameterize ([current-directory dir])
   (define seen '())
   (register-extension! 'hook 'after-open "test"
                        (lambda (ed b) (set! seen (cons (buffer-name b) seen))))
   (define ed (new-ed ""))
   (editor-open-file! ed file)
   (check-equal? (reverse seen) '("note.txt"))
   ;; Opening the same file again finds the buffer instead of making a second
   ;; one, and still says so through the hook.
   (editor-open-file! ed file)
   (check-equal? (length (editor-buffers ed)) 2)
   (check-equal? (reverse seen) '("note.txt" "note.txt")))
 (reset-plugins!))

(test-case
 "the word-count plugin is a switch: its key works only while the mode is on"
 ;; A minor mode is what most plugin features are: a switch, a key it brings,
 ;; and a word on the mode line. M-x toggle-minor-mode is the way in, and the
 ;; keymap it brings is consulted before the major mode's.
 (reset-plugins!)
 (define plugins-dir (build-path repo-root "plugins"))
 (discover-plugins! (list (path->string plugins-dir)))
 (plugin-activate! "word-count")
 (define ed (new-ed "one two three\nfour"))
 (check-false (editor-minor-mode-on? ed 'word-count-mode))
 (run-command ed 'toggle-minor-mode)
 (keys! ed "w" "tab" "return")
 (check-true (editor-minor-mode-on? ed 'word-count-mode))
 (check-equal? (editor-last-message ed) "Word count on")
 (keys! ed "C-c" "w")
 (check-equal? (editor-last-message ed) "4 words, 2 lines")
 (editor-toggle-minor-mode! ed 'word-count-mode)
 (check-false (editor-minor-mode-on? ed 'word-count-mode))
 (check-equal? (editor-last-message ed) "Word count off")
 ;; The key meant something a moment ago; now it means nothing, and the buffer
 ;; did not move.
 (keys! ed "C-c" "w")
 (check-equal? (editor-last-message ed) "Word count off")
 (check-equal? (text ed) "one two three\nfour")
 (reset-plugins!))

(test-case
 "reload-plugin, disable-plugin and enable-plugin move a plugin's extensions with it"
 ;; What a plugin author needs while writing one, and what a user needs when one
 ;; misbehaves: the registry forgets by owner, so the same package can be run
 ;; again without its commands stacking up.
 (reset-plugins!)
 (define plugins-dir (build-path repo-root "plugins"))
 (discover-plugins! (list (path->string plugins-dir)))
 (plugin-activate! "word-count")
 (define ed (new-ed "a b"))
 (editor-toggle-minor-mode! ed 'word-count-mode)
 (keys! ed "C-c" "w")
 (check-equal? (editor-last-message ed) "2 words, 1 line")
 ;; Reload: the prompt completes against plugin names, and the key still means
 ;; what it did a moment ago.
 (run-command ed 'reload-plugin)
 (keys! ed "w" "tab" "return")
 (check-equal? (editor-last-message ed) "Reloaded word-count")
 (check-true (command-exists? 'word-count))
 (keys! ed "C-c" "w")
 (check-equal? (editor-last-message ed) "2 words, 1 line")
 ;; Disabled: the command and the mode are gone, so the key means nothing.
 (run-command ed 'disable-plugin)
 (keys! ed "w" "tab" "return")
 (check-equal? (editor-last-message ed) "word-count disabled")
 (check-false (command-exists? 'word-count))
 (check-false (find-minor-mode 'word-count-mode))
 (keys! ed "C-c" "w")
 (check-equal? (editor-last-message ed) "word-count disabled")
 ;; Enabled: back, without the user having to turn the mode on again.
 (run-command ed 'enable-plugin)
 (keys! ed "w" "tab" "return")
 (check-equal? (editor-last-message ed) "word-count enabled")
 (keys! ed "C-c" "w")
 (check-equal? (editor-last-message ed) "2 words, 1 line")
 (reset-plugins!))
