#lang racket/base
;; Buffer behavior: editing, positions, undo, widths.

(require rackunit
         "../../core/buffer.rkt"
         "../../core/width.rkt")

(define (b [text ""]) (make-buffer text))

(test-case
 "a fresh buffer has one empty line and point at the start"
 (define x (b))
 (check-equal? (buffer-line-count x) 1)
 (check-equal? (buffer-line x 0) "")
 (check-equal? (buffer-point x) (cons 0 0))
 (check-false (buffer-modified? x)))

(test-case
 "text splits into lines and keeps a trailing empty line"
 (define x (b "a\nb\n"))
 (check-equal? (buffer-line-count x) 3)
 (check-equal? (buffer-line x 1) "b")
 (check-equal? (buffer-line x 2) "")
 (check-equal? (buffer-text x) "a\nb\n"))

(test-case
 "insert inside a line moves point after the text"
 (define x (b "hello"))
 (buffer-insert! x 0 2 "XY")
 (check-equal? (buffer-line x 0) "heXYllo")
 (check-equal? (buffer-point x) (cons 0 4))
 (check-true (buffer-modified? x)))

(test-case
 "insert with newlines splits the line and lands at the last part"
 (define x (b "hello"))
 (buffer-insert! x 0 2 "a\nb")
 (check-equal? (buffer-line-count x) 2)
 (check-equal? (buffer-line x 0) "hea")
 (check-equal? (buffer-line x 1) "bllo")
 (check-equal? (buffer-point x) (cons 1 1)))

(test-case
 "delete inside a line"
 (define x (b "abcdef"))
 (buffer-delete! x 0 2 3)
 (check-equal? (buffer-line x 0) "abf")
 (check-equal? (buffer-point x) (cons 0 2)))

(test-case
 "delete across lines removes the joint text"
 (define x (b "one\ntwo\nthree"))
 (buffer-delete-region! x (cons 0 2) (cons 1 1))
 (check-equal? (buffer-line-count x) 2)
 (check-equal? (buffer-line x 0) "onwo")
 (check-equal? (buffer-point x) (cons 0 2)))

(test-case
 "joining lines puts point at the join"
 (define x (b "ab\ncd"))
 (buffer-join-lines! x 0)
 (check-equal? (buffer-line-count x) 1)
 (check-equal? (buffer-line x 0) "abcd")
 (check-equal? (buffer-point x) (cons 0 2)))

(test-case
 "index conversion round-trips across newlines"
 (define x (b "abc\nde\nf"))
 (check-equal? (buffer-position->index x (cons 0 0)) 0)
 (check-equal? (buffer-position->index x (cons 1 0)) 4)
 (check-equal? (buffer-position->index x (cons 2 1)) 8)
 (check-equal? (buffer-length x) 8)
 (for ([i (in-range 0 9)])
   (check-equal? (buffer-position->index x (buffer-index->position x i))
                 (min i (buffer-length x)))))

(test-case
 "undo restores the text before the edit and redo puts it back"
 (define x (b "abc"))
 (buffer-insert! x 0 3 "d")
 (buffer-undo! x)
 (check-equal? (buffer-text x) "abc")
 (buffer-redo! x)
 (check-equal? (buffer-text x) "abcd"))

(test-case
 "a typing group undoes as one step"
 (define x (b ""))
 (buffer-group x 'typing (lambda () (for ([c (in-string "hello")]) (buffer-insert! x 0 (buffer-point-col x) (string c)))))
 (check-equal? (buffer-text x) "hello")
 (buffer-undo! x)
 (check-equal? (buffer-text x) ""))

(test-case
 "a group keeps only one snapshot even when nested edits record several"
 (define x (b ""))
 (buffer-group x 'typing
               (lambda ()
                 (buffer-insert! x 0 0 "a")
                 (buffer-insert! x 0 1 "b")
                 (buffer-insert! x 0 2 "c")))
 (buffer-group x 'other (lambda () (buffer-insert! x 0 3 "!")))
 (check-equal? (buffer-text x) "abc!")
 (buffer-undo! x)
 (check-equal? (buffer-text x) "abc")
 (buffer-undo! x)
 (check-equal? (buffer-text x) ""))

(test-case
 "a group that deletes and then inserts undoes to what was there before it"
 ;; A replace is two edits with two keys; the unit must remember the state
 ;; before the delete, not the state between the two.
 (define x (b "one two"))
 (buffer-group x 'upcase (lambda () (buffer-replace-region! x (cons 0 0) (cons 0 7) "ONE TWO")))
 (check-equal? (buffer-text x) "ONE TWO")
 (buffer-undo! x)
 (check-equal? (buffer-text x) "one two")
 (buffer-redo! x)
 (check-equal? (buffer-text x) "ONE TWO"))

(test-case
 "region is ordered whatever the mark order"
 (define x (b "abcdef"))
 (buffer-goto! x 0 1)
 (buffer-mark-set! x 0 4)
 (check-equal? (buffer-region x) (cons (cons 0 1) (cons 0 4)))
 (buffer-goto! x 0 5)
 (check-equal? (buffer-region x) (cons (cons 0 4) (cons 0 5))))

(test-case
 "setting point past the line end clamps to the line"
 (define x (b "abcdef"))
 (buffer-point-set! x 0 99)
 (check-equal? (buffer-point x) (cons 0 6))
 (buffer-point-set! x 0 -3)
 (check-equal? (buffer-point x) (cons 0 0)))

(test-case
 "width counts CJK as two cells and combining marks as none"
 (check-equal? (char-width #\a) 1)
 (check-equal? (char-width #\中) 2)
 (check-equal? (char-width #\、) 2)
 (check-equal? (char-width (integer->char #x0301)) 0)
 (check-equal? (string-width "a中b") 4))
