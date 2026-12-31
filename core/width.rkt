#lang racket/base
;; Display width of text in the cell grid.
;;
;; Editing counts characters; the renderer counts cells. A CJK ideograph,
;; a fullwidth form and an emoji occupy two cells, a combining mark occupies
;; none. The core needs this so the cursor lands where the user sees it and
;; so wrapped rows are computed in the core, not in the page.

(provide char-width string-width
         char-wide? char-zero-width?)

;; East Asian Width W and F. Sorted ranges, checked by binary search.
(define wide-ranges
  (list (cons #x1100 #x115F)   ; Hangul Jamo init
        (cons #x2E80 #x303E)   ; CJK radicals, Kangxi, CJK symbols
        (cons #x3041 #x33FF)   ; Hiragana .. CJK compatibility
        (cons #x3400 #x4DBF)   ; CJK ext A
        (cons #x4E00 #x9FFF)   ; CJK unified
        (cons #xA000 #xA4CF)   ; Yi
        (cons #xA960 #xA97F)   ; Hangul Jamo ext A
        (cons #xAC00 #xD7A3)   ; Hangul syllables
        (cons #xF900 #xFAFF)   ; CJK compatibility ideographs
        (cons #xFE10 #xFE19)   ; vertical forms
        (cons #xFE30 #xFE6F)   ; CJK compatibility forms
        (cons #xFF00 #xFF60)   ; fullwidth forms
        (cons #xFFE0 #xFFE6)   ; fullwidth signs
        (cons #x1F300 #x1F64F) ; emoji
        (cons #x1F900 #x1F9FF)
        (cons #x20000 #x2FFFD) ; CJK ext B and beyond
        (cons #x30000 #x3FFFD)))

;; Combining marks and other zero-width characters.
(define zero-ranges
  (list (cons #x0300 #x036F)
        (cons #x0483 #x0489)
        (cons #x0591 #x05BD)
        (cons #x0610 #x061A)
        (cons #x064B #x065F)
        (cons #x0E31 #x0E31)
        (cons #x0E34 #x0E3A)
        (cons #x0E47 #x0E4E)
        (cons #x200B #x200F)   ; zero width space .. RTL marks
        (cons #x202A #x202E)
        (cons #x2060 #x2064)
        (cons #x20D0 #x20F0)
        (cons #xFE00 #xFE0F)   ; variation selectors
        (cons #xFE20 #xFE2F)))

(define (in-ranges? code ranges)
  (let loop ([lo 0] [hi (sub1 (length ranges))])
    (and (<= lo hi)
         (let* ([mid (quotient (+ lo hi) 2)]
                [r (list-ref ranges mid)])
           (cond
             [(< code (car r)) (loop lo (sub1 mid))]
             [(> code (cdr r)) (loop (add1 mid) hi)]
             [else #t])))))

(define (char-wide? ch) (in-ranges? (char->integer ch) wide-ranges))
(define (char-zero-width? ch) (in-ranges? (char->integer ch) zero-ranges))

(define (char-width ch)
  (cond
    [(char-zero-width? ch) 0]
    [(char-wide? ch) 2]
    [else 1]))

(define (string-width s)
  (for/sum ([ch (in-string s)]) (char-width ch)))
