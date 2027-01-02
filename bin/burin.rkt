#lang racket/base
;; The command-line entry: the editor without a window.
;;
;;   racket bin/burin.rkt frame FILE [--keys "ihello<escape>" --width 80 --height 24]
;;       render one frame of FILE as text, after typing the key script
;;   racket bin/burin.rkt frame FILE --dump text
;;       print the buffer text instead of the frame
;;   racket bin/burin.rkt info
;;       print the plugin API version and what the registry holds
;;
;; The window path stays in main.rkt (Glaze); this one exists so the core can
;; be driven and checked without a display, which is also how CI sees it.

(require racket/cmdline
         racket/list
         racket/path
         racket/string
         "../core/buffer.rkt"
         "../core/commands.rkt"
         "../core/editor.rkt"
         "../core/frame.rkt"
         "../core/plugin.rkt"
         "../core/state.rkt")

(define (die fmt . args)
  (eprintf (string-append fmt "\n") args)
  (exit 1))

(define (trim-right s)
  (let loop ([i (string-length s)])
    (cond [(and (> i 0) (char=? (string-ref s (sub1 i)) #\space)) (loop (sub1 i))]
          [else (substring s 0 i)])))

(define (index-of-char s ch from)
  ;; racket/string here has no string-index, so keep the search local.
  (let loop ([i from])
    (cond [(>= i (string-length s)) #f]
          [(char=? (string-ref s i) ch) i]
          [else (loop (add1 i))])))

(define (key-script str)
  ;; "ihello<escape>" style: literal characters, with <name> for named keys.
  (let loop ([i 0] [acc '()])
    (cond
      [(>= i (string-length str)) (reverse acc)]
      [(char=? (string-ref str i) #\<)
       (define close (index-of-char str #\> i))
       (unless close (die "unclosed < in key script"))
       (loop (add1 close) (cons (substring str (add1 i) close) acc))]
      [else
       (loop (add1 i) (cons (string (string-ref str i)) acc))])))

(define (apply-keys! ed keys)
  (for ([k (in-list keys)]) (editor-key-string! ed k))
  ed)

(define (frame-text s)
  (for/list ([y (in-range (screen-height s))])
    (trim-right
     (string-join (for/list ([x (in-range (screen-width s))])
                    (define ch (car (screen-cell s y x)))
                    (if (char=? ch #\nul) "" (string ch)))
                  ""))))

(define (main)
  (define mode 'frame)
  (define keys "")
  (define dump 'frame)
  (define width 80)
  (define height 24)
  ;; Flags may follow the file, so they are parsed here instead of by
  ;; racket/cmdline, which stops at the first positional argument.
  (define positionals
    (let loop ([argv (vector->list (current-command-line-arguments))] [pos '()])
      (cond
        [(null? argv) (reverse pos)]
        [else
         (define a (car argv))
         (cond
           [(member a '("--keys" "--width" "--height" "--dump")) 
            (define v (and (pair? (cdr argv)) (cadr argv)))
            (unless v (die "~a needs a value" a))
            (case (string->symbol a)
              [(--keys) (set! keys v)]
              [(--width) (set! width (string->number v))]
              [(--height) (set! height (string->number v))]
              [(--dump) (set! dump (string->symbol v))])
            (loop (cddr argv) pos)]
           [(string-prefix? a "--") (die "unknown flag: ~a" a)]
           [else (loop (cdr argv) (cons a pos))])])))
          (define first-arg (and (pair? positionals) (car positionals)))
  (define second-arg (and (pair? positionals) (pair? (cdr positionals)) (cadr positionals)))
  (define sub (and first-arg (string->symbol first-arg)))
  (define is-sub (and sub (memq sub '(frame info)) #t))
  (when is-sub (set! mode sub))
  (define file (if is-sub second-arg first-arg))
  (case mode
    [(frame)
     (define ed (make-burin-editor (make-buffer "" #:name "*scratch*")
                                   #:width width #:height height))
     (when file (editor-open-file! ed (path->complete-path file)))
     (apply-keys! ed (key-script keys))
     (cond
       [(eq? dump 'text) (display (buffer-text (editor-current-buffer ed)))]
       [else (for ([line (in-list (frame-text (render-screen ed)))]) (displayln line))])]
    [(info)
     (printf "plugin API ~a\n" current-plugin-api)
     (printf "extension points: ~a\n"
             (string-join (for/list ([(point schema) (in-hash (extension-points))])
                            (format "~a/~a" point schema))
                          ", "))
     (printf "commands: ~a\n" (length (all-commands)))]
    [else (die "unknown command: ~a" mode)]))

(module+ main (main))

