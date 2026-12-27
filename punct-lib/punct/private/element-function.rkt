#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; Functions that make elements from their arguments. Every Punct source depends on this module at
;; compile time (through punct/core): see the note in element-base.rkt before adding a dependency.

(require (for-syntax racket/base)
         punct/private/element-base
         racket/string)

(provide default-element-function
         define-element)

(module elemrx racket/base
  (define element-id-rx #rx"^([^¶§\\.]+)(§|¶|)(\\..+|)$")
  (provide element-id-rx))

(require 'elemrx (for-syntax 'elemrx)) ; how to use the same value at phases 1 and 0

;; '([[class "x"]] 1 2 3) → (values '[[class "x"]] '(1 2 3))
;; '(1 2 3) → (values '() '(1 2 3))
(define (parse-leading-attrs elems)
  (if (and (pair? elems) (attrs? (car elems)))
      (values (car elems) (cdr elems))
      (values '() elems)))

(define (keyword->symbol kw) (string->symbol (keyword->string kw)))

;; '(#:class #:id) '("x" "y") → '((class "x") (id "y"))
(define (keyword-pairs kws vals)
  (for/list ([kw (in-list kws)] [val (in-list vals)])
    (list (keyword->symbol kw) val)))

;; When a key occurs more than once, the last pair with that key is the one kept. A pair with a
;; value of #f is left out.
(define (resolve-attrs tag pairs)
  (let loop ([remaining pairs])
    (cond
      [(null? remaining) '()]
      [(assq (caar remaining) (cdr remaining)) (loop (cdr remaining))]
      [else
       (define pair (car remaining))
       (define val (cadr pair))
       (cond
         [(not val) (loop (cdr remaining))]
         [(string? val) (cons pair (loop (cdr remaining)))]
         [else (raise-arguments-error tag
                                      "attribute values must be strings or #f"
                                      "attribute" (car pair)
                                      "value" val)])])))

;; (Symbol [#:Keyword String ...])
;;   → (λ ([#:Keyword String ...] . elements) → '(Symbol [[Symbol String] ...] elements ...)
(define default-element-function
  (make-keyword-procedure
   (λ (init-kws init-kw-args id)
     (define-values (tag id-pairs) (parse-id id))
     (define default-pairs (append (keyword-pairs init-kws init-kw-args) id-pairs))
     (define element-function
       (make-keyword-procedure
        (λ (kws kw-args . xs)
          (define-values (leading-attrs elems) (parse-leading-attrs xs))
          (define kw-attrs (resolve-attrs tag (append default-pairs (keyword-pairs kws kw-args))))
          (define attrs (append kw-attrs leading-attrs))
          (if (null? attrs)
              (cons tag elems)
              (list* tag attrs elems)))))
     (procedure-rename element-function id))))

;; 'aside¶.info → (values 'aside '((block "single") (class "info")))
(define (parse-id id)
  (define parts (regexp-match element-id-rx (symbol->string id)))
  (unless parts
    (raise-argument-error 'default-element-function
                          "a tag name, optionally followed by § or ¶, then by .class names"
                          id))
  (define blockmark (caddr parts))
  (define class-str (cadddr parts))
  (values (string->symbol (cadr parts))
          (append (cond
                    [(equal? blockmark "¶") '((block "single"))]
                    [(equal? blockmark "§") '((block "root"))]
                    [else '()])
                  (if (non-empty-string? class-str)
                      (list (list 'class (string-normalize-spaces class-str ".")))
                      '()))))

(define-for-syntax (tag->id tag-stx)
  (define parts (regexp-match element-id-rx (symbol->string (syntax-e tag-stx))))
  (unless parts
    (raise-syntax-error 'define-element
                        "expected a tag name, optionally followed by § or ¶, then by .class names"
                        tag-stx))
  (datum->syntax tag-stx (string->symbol (cadr parts))))

(define-for-syntax (check-default-attrs! stx kvs)
  (unless kvs
    (raise-syntax-error #f "bad syntax" stx))
  (let loop ([kvs kvs])
    (cond
      [(null? kvs) (void)]
      [(not (keyword? (syntax-e (car kvs))))
       (raise-syntax-error #f "expected a keyword" stx (car kvs))]
      [(null? (cdr kvs))
       (raise-syntax-error #f "expected a string after the keyword" stx (car kvs))]
      [(not (string? (syntax-e (cadr kvs))))
       (raise-syntax-error #f "expected a string" stx (cadr kvs))]
      [else (loop (cddr kvs))])))

(define-syntax (define-element stx)
  (syntax-case stx ()
    [(_ id tag . kvs)
     (and (identifier? #'id) (identifier? #'tag))
     (begin
       (check-default-attrs! stx (syntax->list #'kvs))
       #'(define id (default-element-function 'tag . kvs)))]
    [(_ tag . kvs)
     (identifier? #'tag)
     (begin
       (check-default-attrs! stx (syntax->list #'kvs))
       (with-syntax ([id (tag->id #'tag)])
         #'(define id (default-element-function 'tag . kvs))))]))
