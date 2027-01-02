#lang racket/base
;; Commenting and uncommenting, decided from the lines and the marker.
;;
;; The rule that makes this feel right is about columns, not about text: a
;; comment goes where the line's own code begins, so a block of nested code keeps
;; its shape and the `;` marks line up. Blank lines get nothing at all, because a
;; run of comment characters on an empty line is noise. Uncommenting is the same
;; walk backwards, tolerating the one space Emacs inserts after the marker and
;; the version a person typed by hand.

(provide comment-lines
         uncomment-lines
         comment-marker-of)

(require racket/list
         racket/string
         "indent.rkt")

(define (comment-marker-of line)
  ;; How far in a comment goes on this line: the column of its first non-blank
  ;; character, or #f for a line with nothing on it.
  (define indent (leading-space-count line))
  (and (< indent (string-length line)) indent))

(define (comment-lines lines prefix)
  ;; lines with a prefix and a space in front of each one that has code.
  (for/list ([line (in-list lines)])
    (define at (comment-marker-of line))
    (cond
      [(not at) line]
      [else (string-append (substring line 0 at) prefix " " (substring line at))])))

(define (uncomment-lines lines prefix)
  ;; lines with one prefix removed from each one that starts with it, and the
  ;; single space after it when there is one.
  (for/list ([line (in-list lines)])
    (define at (leading-space-count line))
    (cond
      [(and (< at (string-length line))
            (let ([rest (substring line at)])
              (and (>= (string-length rest) (string-length prefix))
                   (string=? prefix (substring rest 0 (string-length prefix))))))
       (define after (+ at (string-length prefix)))
       (define body (if (and (< after (string-length line))
                             (char=? (string-ref line after) #\space))
                        (substring line (add1 after))
                        (substring line after)))
       (string-append (substring line 0 at) body)]
      [else line])))
