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

(test-case "line breaks and the metas block"
  (with-sources (dir)
    (define path (build-path dir "crlf.rkt"))
    (display-to-file "#lang punct\r\n\r\n---\r\ntitle: CRLF\r\ndraft?: '#t\r\n---\r\n\r\nLine one\r\nline two\r\n" path)
    (define doc (get-doc path))
    (check-equal? (document-body doc) '((paragraph "Line one\nline two")))
    (check-equal? (hash-remove (document-metas doc) 'here-path) (hasheq 'title "CRLF" 'draft? #t))))
