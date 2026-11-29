#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; Core functions used by #lang punct sources
;;
;; Every Punct source depends on this module at compile time, so each module that it requires is
;; visited again for every source that is compiled. Keep its dependencies small: a require of
;; racket/match, syntax/parse or racket/contract here adds many milliseconds to the compile time
;; of every source.

(require (for-syntax racket/base)
         "doc.rkt"
         "private/element-base.rkt"
         "private/element-function.rkt")

(provide ref-attr
         default-element-function
         define-element
         (all-defined-out)
         (all-from-out "doc.rkt"))

(define current-metas (make-parameter #f))

(define (set-meta k v)
  (current-metas (hash-set (current-metas) k v)))

;; Shorthand macro for defining multiple metas
(define-syntax (? stx)
  (syntax-case stx ()
    [(_ . KEYSVALS)
     (let ([keys+vals (syntax->list #'KEYSVALS)])
       (unless (and keys+vals (even? (length keys+vals)))
         (raise-syntax-error #f "expected an equal number of keys and values" stx))
       (with-syntax
           ([(KVS ...)
             (for/list ([k/v (in-list keys+vals)] [i (in-naturals)])
               (if (even? i) #`(quote #,k/v) k/v))])
         #'(current-metas (hash-set* (current-metas) KVS ...))))]))

(define (update-meta key proc default)
  (let ([updated (proc (hash-ref (current-metas) key default))])
    (set-meta key updated)))

(define (cons-to-metas-list key val)
  (define consed (cons val (hash-ref (current-metas) key '())))
  (current-metas (hash-set (current-metas) key consed)))

(define (update-metas-subhash key subkey val [proc (λ (v) v)])
  (define metas (current-metas))
  (define subhash (hash-ref metas key hasheq))
  (set-meta key (hash-set subhash subkey (proc val))))

(define (get-metas-subhash key subkey)
  (hash-ref (hash-ref (current-metas) key #hasheq()) subkey #f))
