#lang racket/base
;; Syntax highlighting, kept deliberately small: comments, strings, numbers,
;; parens and a keyword list. A full grammar per language is a plugin's job; this
;; is the baseline that makes code readable without a parser.

(provide language-for-path
         line-comment-prefix-for-path
         highlight-line)

(require racket/list
         racket/path
         racket/string)

;; Which comment syntax a language uses, and whether ' starts a string.
(struct dialect (line-comments block-comments quoted?) #:transparent)

(define (dialect-for lang)
  (case lang
    [(racket scheme lisp)
     (dialect '(";") '(("/*" . "*/")) #f)]
    [(python yaml toml shell bash sh ruby makefile)
     (dialect '("#") '() #t)]
    [(c c++ cpp objc java javascript js typescript ts go rust)
     (dialect '("//") '(("/*" . "*/")) #t)]
    [else (dialect '("//") '(("/*" . "*/")) #t)]))

(define (language-for-path path)  (define name (cond [(path? path) (path->string path)]
                     [(string? path) path]
                     [else #f]))
  (define ext (and name (regexp-match #rx"\\.([A-Za-z0-9+]+)$" name)))
  (define suffix (and ext (string-downcase (cadr ext))))
  (case suffix
    [(#f) 'text]
    [else
     (cond
       [(member suffix '("rkt" "scrbl")) 'racket]
       [(member suffix '("scm" "ss" "lisp" "el")) 'lisp]
       [(member suffix '("c" "h")) 'c]
       [(member suffix '("cc" "cpp" "cxx" "hpp" "hh")) 'cpp]
       [(string=? suffix "java") 'java]
       [(member suffix '("js" "mjs" "cjs" "jsx")) 'javascript]
       [(member suffix '("ts" "tsx")) 'typescript]
       [(string=? suffix "go") 'go]
       [(string=? suffix "rs") 'rust]
       [(string=? suffix "py") 'python]
       [(member suffix '("sh" "bash" "zsh")) 'shell]
       [(member suffix '("yml" "yaml")) 'yaml]
       [(string=? suffix "toml") 'toml]
       [(string=? suffix "rb") 'ruby]
       [(string=? suffix "mk") 'makefile]
       [else 'text])]))

(define (line-comment-prefix-for-path path)
  ;; The marker a line comment starts with, or #f for a language whose files
  ;; have no line comments (plain text). The colouring table already knows this,
  ;; so a second table would only be a chance for the two to disagree.
  (define lang (language-for-path path))
  (cond
    [(eq? lang 'text) #f]
    [else
     (define marks (dialect-line-comments (dialect-for lang)))
     (and (pair? marks) (car marks))]))

;; One table for every dialect. A lisp word that is also a C word costs nothing
;; to colour twice, and one list is far easier to keep honest than ten.
(define keywords
  (make-hash
   (for/list ([w (in-list
                  '("define" "define-values" "define-syntax" "define-command" "define-struct"
                    "lambda" "let" "let*" "letrec" "if" "cond" "else" "when" "unless" "begin"
                    "quote" "quasiquote" "for" "for/list" "for/fold" "for/vector" "match"
                    "case" "require" "provide" "module" "struct" "import" "export" "send"
                    "class" "def" "defn" "fn" "function" "return" "print" "while" "do"
                    "new" "this" "self" "async" "await" "try" "catch" "throw" "switch"
                    "break" "continue" "const" "var" "type" "interface" "impl" "pub"
                    "func" "package" "defer" "go" "chan" "iface" "raise" "with" "as"
                    "and" "or" "not" "null" "none" "true" "false" "nil"))])
     (cons w #t))))

(define (digit? c) (and (char? c) (char-numeric? c)))

(define (word-char? c)
  (and (char? c) (or (char-alphabetic? c) (char-numeric? c)
                     (memv c '(#\- #\_ #\? #\! #\* #\+ #\/ #\= #\< #\>)))))

(define (highlight-line text [lang 'text])
  ;; Returns '(start end attr) triples in order, covering only the parts that
  ;; are not default text. Positions are character indices into `text`.
  (define d (dialect-for lang))
  (define len (string-length text))
  (define (comment-start i)
    ;; Longest prefix first, so "//" wins over "/".
    (for/first ([p (in-list (sort (dialect-line-comments d) > #:key string-length))]
                #:when (and (<= (+ i (string-length p)) len)
                            (string=? p (substring text i (+ i (string-length p))))))
      (string-length p)))
  (define (block-start i)
    (for/first ([b (in-list (dialect-block-comments d))]
                #:when (and (<= (+ i (string-length (car b))) len)
                            (string=? (car b) (substring text i (+ i (string-length (car b)))))))
      b))
  (let loop ([i 0] [out '()])
    (cond
      [(>= i len) (reverse out)]
      [else
       (define c (string-ref text i))
       ;; comment to end of line
       (define cl (comment-start i))
       (define bl (block-start i))
       (cond
         [cl (reverse (cons (list i len 'comment) out))]
         [bl
          (define end-token (cdr bl))
          (define stop (let search ([j (+ i (string-length (car bl)))])
                         (cond
                           [(> j len) len]
                           [(and (<= (+ j (string-length end-token)) len)
                                 (string=? end-token (substring text j (+ j (string-length end-token)))))
                            (+ j (string-length end-token))]
                           [else (search (add1 j))])))
          (loop stop (cons (list i stop 'comment) out))]
         [(char=? c #\")
          (define stop (string-end text (add1 i) #\"))
          (loop stop (cons (list i stop 'string) out))]
         [(and (dialect-quoted? d) (char=? c #\'))
          (define stop (string-end text (add1 i) #\'))
          (loop stop (cons (list i stop 'string) out))]
         [(member c '(#\( #\) #\[ #\] #\{ #\}))
          (loop (add1 i) (cons (list i (add1 i) 'paren) out))]
         [(digit? c)
          (define stop (let num ([j i])
                         (cond
                           [(>= j len) len]
                           [(or (digit? (string-ref text j))
                                (memv (string-ref text j) '(#\. #\_ #\x)))
                            (num (add1 j))]
                           [else j])))
          (loop stop (cons (list i stop 'number) out))]
         [(word-char? c)
          (define stop (let w ([j i])
                         (cond [(and (< j len) (word-char? (string-ref text j))) (w (add1 j))]
                               [else j])))
          (define word (substring text i stop))
          (loop stop (if (hash-has-key? keywords word)
                         (cons (list i stop 'keyword) out)
                         out))]
         [else (loop (add1 i) out)])])))

(define (string-end text from quote)
  ;; Index just past the closing quote, or the end of the line when the string
  ;; is unterminated: a half-typed string should not paint the rest of the file.
  (let loop ([i from])
    (cond
      [(>= i (string-length text)) (string-length text)]
      [(char=? (string-ref text i) #\\) (loop (+ i 2))]
      [(char=? (string-ref text i) quote) (add1 i)]
      [else (loop (add1 i))])))
