#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; Functions on elements. Every Punct source depends on this module at compile time (through
;; punct/core), so it requires nothing outside racket/base: each module in the dependencies of a
;; source is visited again for every source that is compiled. The match expanders for elements are
;; in element-match.rkt for that reason.

(provide (all-defined-out))

(define (->string v)
  (cond
    [(string? v) v]
    [(or (symbol? v) (number? v) (boolean? v) (char? v) (path? v)) (format "~a" v)]
    [(or (null? v) (void? v)) ""]
    [else (format "~v" v)]))

(define (element? v)
  (and (pair? v)
       (symbol? (car v))
       (list? v)))

(define (attr? v)
  (and (attr-shaped? v)
       (string? (cadr v))))

(define (attr-shaped? v)
  (and (pair? v)
       (symbol? (car v))
       (pair? (cdr v))
       (null? (cddr v))))

;; A list of attributes; the empty list is one
(define (attrs? v)
  (cond
    [(null? v) #t]
    [(pair? v) (and (attr? (car v)) (attrs? (cdr v)))]
    [else #f]))

(define (ref-attr attrs key [default #f])
  (define a (assq key attrs))
  (if (and a (pair? (cdr a)) (null? (cddr a)))
      (cadr a)
      default))

(define (set-attr attrs key val)
  (if (assq key attrs)
      (for/list ([a (in-list attrs)])
        (if (eq? (car a) key) (list key val) a))
      (append attrs (list (list key val)))))

(define (remove-attr attrs key)
  (filter (λ (a) (not (eq? (car a) key))) attrs))

(define (element-parts x)
  (define rest (cdr x))
  (if (and (pair? rest) (attrs? (car rest)))
      (values (car x) (car rest) (cdr rest))
      (values (car x) '() rest)))

(define (make-element tag [attrs '()] [kids '()])
  (if (null? attrs)
      (cons tag kids)
      (list* tag attrs kids)))

(define (element-tag x) (car x))

(define (element-attrs x)
  (define-values (_tag attrs _kids) (element-parts x))
  attrs)

(define (element-children x)
  (define-values (_tag _attrs kids) (element-parts x))
  kids)

(define (element-map f x)
  (cond
    [(element? x)
     (define-values (tag attrs kids) (element-parts x))
     (f (make-element tag attrs (for/list ([k (in-list kids)]) (element-map f k))))]
    [else (f x)]))

(define (element-find pred x)
  (let/ec return
    (element-walk (λ (e) (when (pred e) (return e))) x)
    #f))

(define (element-find* pred x)
  (define found '())
  (element-walk (λ (e) (when (pred e) (set! found (cons e found)))) x)
  (reverse found))

(define (element-walk proc x)
  (when (element? x)
    (proc x)
    (for ([k (in-list (element-children x))])
      (element-walk proc k))))

(define (attrs->hash attrs)
  (for/hasheq ([kvpair (in-list (reverse attrs))])
    (apply values kvpair)))
