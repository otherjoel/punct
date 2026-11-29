#lang racket/base

;; Tests for how a Punct source becomes a document: the reader, the module that a source expands
;; to, and the reassembly of custom elements after the CommonMark parse.

(require punct/core
         punct/fetch
         punct/parse
         punct/private/reader-utils
         racket/file
         racket/port
         racket/string
         rackunit)

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; Elements through the parser

(define (parse . elems)
  (parse-markup-elements (hasheq) elems #:extract-inline? #f #:parse-footnotes? #t))

(define (body . elems) (document-body (apply parse elems)))

(test-case "#:extract-inline?"
  (check-equal? (parse-markup-elements (hasheq) '("hello *world*"))
                '(@ "hello " (italic "world")))
  (check-equal? (body "Before " (parse-markup-elements (hasheq) '("hello *world*")) " after")
                '((paragraph "Before hello " (italic "world") " after"))
                "the result is spliced into a document")
  (check-equal? (document-body (parse-markup-elements (hasheq) '("# Title")))
                '((heading ((level "1")) "Title"))
                "a block that is not a paragraph is not extracted")
  (check-equal? (document-body (parse-markup-elements (hasheq) '("a\n\nb")))
                '((paragraph "a") (paragraph "b")))
  (check-true (document? (parse-markup-elements (hasheq) '("a[^1]\n\n[^1]: note") #:parse-footnotes? #t))
              "a paragraph with footnotes is not extracted")
  (check-true (document? (parse-markup-elements (hasheq) '()))))

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; The reader

(define (modpaths str)
  (define in (open-input-string str))
  (port-count-lines! in)
  (list (map syntax->datum (read-line-modpaths 'test in)) (port->string in)))

(test-case "module paths on the #lang line"
  (check-equal? (modpaths " racket/list \"x.rkt\"\nBody") '((racket/list "x.rkt") "\nBody"))
  (check-equal? (modpaths "\nBody") '(() "\nBody"))
  (check-equal? (modpaths " racket/list") '((racket/list) ""))
  (check-equal? (modpaths "") '(() ""))
  (check-equal? (modpaths " racket/list ; comment\nBody") '((racket/list) "Body")
                "a comment ends the module paths, and the next line is not read as one")
  (check-equal? (modpaths " ; comment") '(() ""))
  (check-exn exn:fail:read? (λ () (modpaths " 42\n"))))

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; Sources

(define-syntax-rule (with-sources (dir) body ...)
  (let ([dir (make-temporary-directory)])
    (dynamic-wind void
                  (λ () body ...)
                  (λ () (delete-directory/files dir #:must-exist? #f)))))

(define (write-source dir name . lines)
  (define path (build-path dir name))
  (display-lines-to-file lines path #:exists 'truncate)
  path)

(test-case "module+ in a source"
  (with-sources (dir)
    (define src
      (write-source dir "modplus.rkt"
                    "#lang punct"
                    "Body"
                    "•(module+ test (provide in-test) (define in-test \"ok\"))"))
    (check-equal? (document-body (get-doc src)) '((paragraph "Body")))))

(test-case "definitions in a source can use its metas"
  (with-sources (dir)
    (define src
      (write-source dir "metas.rkt"
                    "#lang punct"
                    "---"
                    "title: Hello"
                    "---"
                    "•(define title (hash-ref (current-metas) 'title))"
                    "•(define-values () (begin (set-meta 'from-definition 1) (values)))"
                    "•(? author \"Me\")"
                    "Title: •title, also •(hash-ref metas 'title)"))
    (check-false (current-metas))
    (define doc (get-doc src))
    (check-equal? (document-body doc) '((paragraph "Title: Hello, also Hello")))
    (check-equal? (hash-remove (document-metas doc) 'here-path)
                  (hasheq 'title "Hello" 'from-definition 1 'author "Me"))
    (check-equal? (dynamic-require src 'metas) (document-metas doc)
                  "the metas export has the metas that the body set")
    (check-false (current-metas) "the metas of a source are current only while it is evaluated")))

(test-case "a source that loads another source"
  (with-sources (dir)
    (write-source dir "inner.rkt" "#lang punct" "---" "title: Inner" "---" "•(? shared 'inner)" "Inner body")
    (define outer
      (write-source dir "outer.rkt"
                    "#lang punct punct/fetch"
                    "---"
                    "title: Outer"
                    "---"
                    "•(? shared 'outer)"
                    "•(define-values (here-dir _name _dir?) (split-path (hash-ref (current-metas) 'here-path)))"
                    "•(define inner (get-doc (build-path here-dir \"inner.rkt\")))"
                    "Inner title: •(get-meta inner 'title). Shared: •(hash-ref (current-metas) 'shared)."))
    (define doc (get-doc outer))
    (check-equal? (document-body doc) '((paragraph "Inner title: Inner. Shared: outer.")))
    (check-equal? (get-meta doc 'title) "Outer")
    (check-false (current-metas))))

(test-case "line breaks and the metas block"
  (with-sources (dir)
    (define path (build-path dir "crlf.rkt"))
    (display-to-file "#lang punct\r\n\r\n---\r\ntitle: CRLF\r\ndraft?: '#t\r\n---\r\n\r\nLine one\r\nline two\r\n" path)
    (define doc (get-doc path))
    (check-equal? (document-body doc) '((paragraph "Line one\nline two")))
    (check-equal? (hash-remove (document-metas doc) 'here-path) (hasheq 'title "CRLF" 'draft? #t))))
