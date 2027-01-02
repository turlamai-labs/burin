#lang racket/base
;; Frame tests: the grid, the runs and the diff. The page trusts all three,
;; so they are pinned here rather than in the page.

(require rackunit
         racket/string
         "../../core/buffer.rkt"
         "../../core/editor.rkt"
         "../../core/frame.rkt"
         "../../core/modes.rkt"
         "../../core/state.rkt")

(define (new-ed [text ""] [w 40] [h 8])
  (make-burin-editor (make-buffer text #:name "test") #:width w #:height h))

(define (row-text s y)
  (string-join (for/list ([x (in-range (screen-width s))])
                 (let ([ch (car (screen-cell s y x))])
                   (if (char=? ch #\nul) "" (string ch))))
               ""))

(define (runs-at s y)
  (filter (lambda (r) (= (run-y r) y)) (screen-runs s)))

(test-case
 "a plain line is one run plus the cursor cell"
 (define ed (new-ed "hello"))
 (define s (render-screen ed))
 (define runs (runs-at s 0))
 (check-equal? (string-trim (string-join (map run-text runs) "")) "hello")
 (check-equal? (length (filter (lambda (r) (eq? (run-attr r) 'cursor)) runs)) 1))

(test-case
 "CJK text takes two cells per character"
 (define ed (new-ed "中a"))
 (define s (render-screen ed))
 (check-equal? (car (screen-cell s 0 0)) #\中)
 (check-equal? (car (screen-cell s 0 1)) #\nul)   ; right half of the wide cell
 (check-equal? (car (screen-cell s 0 2)) #\a))

(test-case
 "the cursor sits after a wide character, not inside it"
 (define ed (new-ed "中文"))
 (editor-key-string! ed "l")                        ; normal mode: onto 文
 (define s (render-screen ed))
 (define cursor-run
   (for/first ([r (in-list (runs-at s 0))] #:when (eq? (run-attr r) 'cursor)) r))
 (check-equal? (run-x cursor-run) 2))

(test-case
 "tabs expand to the next eight-column stop"
 (define ed (new-ed "\tx"))
 (define s (render-screen ed))
 (check-equal? (car (screen-cell s 0 0)) #\space)
 (check-equal? (car (screen-cell s 0 8)) #\x))

(test-case
 "line numbers are a gutter on the left"
 (define ed (new-ed "a\nb"))
 (editor-option-set! ed 'line-numbers? #t)
 (define s (render-screen ed))
 (check-equal? (string-trim (substring (row-text s 0) 0 2)) "1")
 (check-equal? (car (screen-cell s 0 2)) #\a))

(test-case
 "the mode line and the echo line are the last two rows"
 (define ed (new-ed "x"))
 (editor-echo ed "saved")
 (define s (render-screen ed))
 (check-true (string-contains? (row-text s 6) "test"))
 (check-equal? (string-trim (row-text s 7)) "saved"))

(test-case
 "an unchanged frame produces no runs"
 (define ed (new-ed "abc"))
 (define s (render-screen ed))
 (check-equal? (screen-diff s s) '()))

(test-case
 "moving the cursor changes only a few runs"
 (define ed (new-ed "abc"))
 (define before (render-screen ed))
 (editor-key-string! ed "l")
 (define changed (screen-diff before (render-screen ed)))
 (check-true (>= (length changed) 1))
 (check-true (< (length changed) (length (screen-runs before)))))

(test-case
 "render-frame carries size, cursor and runs"
 (define ed (new-ed "ab"))
 (define f (render-frame ed))
 (check-equal? (hash-ref f 'width) 40)
 (check-equal? (hash-ref f 'height) 8)
 (check-equal? (hash-ref (hash-ref f 'cursor) 'mode) "normal")
 (check-true (> (length (hash-ref f 'runs)) 0)))

(test-case
 "the mode line reports the modified flag"
 (define ed (new-ed "a"))
 (editor-key-string! ed "x")
 (check-true (string-contains? (row-text (render-screen ed) 6) "*")))

(test-case
 "a narrowed buffer draws only its range, and says so"
 (define ed (new-ed "one\ntwo\nthree\nfour"))
 (define b (editor-current-buffer ed))
 (buffer-narrow-set! b (cons 1 2))
 (editor-ensure-visible! ed)   ; the scroll follows the range
 (define s (render-screen ed))
 (check-equal? (string-trim (row-text s 0)) "two")
 (check-equal? (string-trim (row-text s 1)) "three")
 ;; Past the range is the end of what this buffer shows, not of the file.
 (check-equal? (string-trim (row-text s 2)) "~")
 (check-true (string-contains? (row-text s 6) "Narrow")))

(test-case
 "the mode line names the minor modes that are on"
 ;; A minor mode is off until someone turns it on, so the mode line is where the
 ;; switch has to be visible: a key that suddenly means something else needs a
 ;; word on screen.
 (register-minor-mode! (minor-mode 'frame-lighter-test "Frame lighter" #f "FL"))
 (define ed (new-ed "x"))
 (check-false (string-contains? (row-text (render-screen ed) 6) "FL"))
 (editor-toggle-minor-mode! ed 'frame-lighter-test)
 (check-equal? (editor-last-message ed) "Frame lighter on")
 (check-true (string-contains? (row-text (render-screen ed) 6) "FL"))
 (editor-toggle-minor-mode! ed 'frame-lighter-test)
 (check-false (string-contains? (row-text (render-screen ed) 6) "FL")))
