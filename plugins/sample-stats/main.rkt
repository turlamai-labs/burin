#lang racket/base
;; A panel plugin: it paints a slot and nothing else. The editor decides where
;; the text lands and how it is refreshed, so this file never touches a window,
;; a buffer or the renderer.
;;
;; Run the editor with BURIN_PLUGINS=<checkout>/plugins, then M-x show-panel
;; stats (or M-x panels to see what is on offer).

(provide activate)

(require racket/string)

(define (activate ctx)
  (define read-buffer (hash-ref ctx 'read-buffer))
  (define buffer-names (hash-ref ctx 'buffer-names))
  (define (count-lines text)
    (if (string=? text "") 0 (length (string-split text "\n"))))
  ((hash-ref ctx 'slot)
   'stats
   (lambda (ed)
     (define text (read-buffer ed))
     (list (format "bytes     ~a" (string-length text))
           (format "lines     ~a" (count-lines text))
           (format "buffers   ~a" (length (buffer-names ed)))))))
