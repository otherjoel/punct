#lang racket/base

(require "doc.rkt"
         "private/reader-utils.rkt"
         racket/match)

(provide get-doc
         get-meta
         meta-ref
         read-source-metas)

(define (get-doc src [caller 'get-doc])
  (unless (file-exists? src)
    (raise-argument-error 'get-doc "path to existing file" src))
  (dynamic-require src 'doc))

(define (get-meta doc k [default (λ ()
                                   (define path (hash-ref (document-metas doc) 'here-path))
                                   (error 'get-meta "key ~s not found\n  document: ~a" k path))])
  (hash-ref (document-metas doc) k default))

(define (meta-ref doc k) (get-meta doc k #f))

;; Reads only the metas block of a Punct source, without compiling or evaluating
;; anything. Returns #f if the first line is not a #lang punct line.
(define (read-source-metas src)
  (unless (file-exists? src)
    (raise-argument-error 'read-source-metas "path to existing file" src))
  (call-with-input-file src
    (λ (in)
      (define lang-line (read-line in 'any))
      (and (string? lang-line)
           (regexp-match? #px"^#lang punct(?!\\S)" lang-line)
           (let ([kvs (parameterize ([read-accept-reader #f]
                                     [read-accept-lang #f]
                                     [read-accept-compiled #f]
                                     [current-readtable #f])
                        (or (read-metas-block src in #:tolerant? #t) '()))])
             ;; kvs is last-pair-first, so with hasheq the first line wins for duplicate keys
             (apply hasheq (for/list ([v (in-list kvs)])
                             (match v
                               [`(quote ,datum) datum]
                               [_ v]))))))))
