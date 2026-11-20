#lang racket/base

;; Tests for read-source-metas: reading a source's metas block without compiling it

(require punct/doc
         punct/fetch
         racket/file
         racket/runtime-path
         rackunit)

(define-runtime-path test-metas "test-metas.page.rkt")
(define-runtime-path test-metas-multibyte "test-metas-multibyte.page.rkt")

(define (compiled-metas src)
  (hash-remove (document-metas (get-doc src)) 'here-path))

;; Write bs to a temporary file, then call proc with its path
(define (with-source bs proc)
  (define p (make-temporary-file "punct-test-~a.rkt"))
  (dynamic-wind
   void
   (λ ()
     (call-with-output-file p #:exists 'truncate (λ (out) (write-bytes bs out)))
     (proc p))
   (λ () (delete-file p))))

(define (read-metas-of bs)
  (with-source bs read-source-metas))

(test-case "result equals the compiled doc's metas"
  (check-equal? (read-source-metas test-metas-multibyte) (compiled-metas test-metas-multibyte))
  (check-pred immutable? (read-source-metas test-metas-multibyte)))

(test-case "a value that needs a reader extension is skipped; all others match"
  (define k '|now you're just showing off|)
  (check-equal? (read-source-metas test-metas)
                (hash-remove (compiled-metas test-metas) k)))

(test-case "a '#reader value does not load its module"
  (define flag (make-temporary-file "punct-test-flag-~a"))
  (delete-file flag)
  (with-source
   (string->bytes/utf-8
    (format "#lang racket/base\n(call-with-output-file ~s void)\n" (path->string flag)))
   (λ (evil)
     (define src
       (string->bytes/utf-8
        (format "#lang punct\n---\ntitle: Hi\na: '#reader (file ~s) x\n---\n" (path->string evil))))
     (parameterize ([read-accept-reader #t]
                    [read-accept-lang #t])
       (check-equal? (read-metas-of src) #hasheq((title . "Hi"))))
     (check-false (file-exists? flag)))))

(test-case "a non-Punct source gives #f"
  (check-false (read-metas-of #"#lang racket/base\n---\ntitle: Hi\n---\n"))
  (check-false (read-metas-of #"#lang punctual\n---\ntitle: Hi\n---\n"))
  (check-false (read-metas-of #"#lang punct/x\n---\ntitle: Hi\n---\n"))
  (check-false (read-metas-of #"")))

(test-case "a Punct source with no block gives an empty hash"
  (check-equal? (read-metas-of #"#lang punct\n\nJust a body.\n") #hasheq()))

(test-case "a source that does not compile still gives its metas"
  (check-equal? (read-metas-of #"#lang punct no-such/module\n---\ntitle: Hi\n---\n\342\200\242(undefined-fn)\n")
                #hasheq((title . "Hi"))))

(test-case "a bad line is skipped, the others kept; the first duplicate wins"
  (check-equal? (read-metas-of #"#lang punct\r\n---\r\ntitle: One\r\nno colon\r\ntags: '(a b\r\ntitle: Two\r\ndraft?: '#t\r\n---\r\n")
                #hasheq((title . "One") (draft? . #t))))

(test-case "invalid UTF-8 does not raise"
  (check-equal? (read-metas-of #"#lang punct\n---\ntitle: \377\376\n---\n")
                #hasheq((title . "��"))))
