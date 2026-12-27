#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; Match expanders for elements. They are apart from element-base.rkt so that a Punct source,
;; which depends on that module, does not also depend on racket/match.

(require (for-syntax racket/base)
         punct/private/element-base
         racket/match)

(provide element element*)

(define-match-expander element
  (λ (stx)
    (syntax-case stx ()
      [(_ tag-pat attrs-pat kids-pat)
       #'(? element?
            (app (λ (v) (call-with-values (λ () (element-parts v)) list))
                 (list tag-pat attrs-pat kids-pat)))])))

;; An element pattern that binds attributes by name, some of them optional
;; Example:
;;  (element* 'img (id desc?) elems)
;; will match 'img element with just id attribute, or both id and desc attributes, but not
;; without id.
(define-match-expander element*
  (λ (stx)
    (syntax-case stx ()
      [(_ tag-pat (attr ...) elem-pat)
       (with-syntax ([(hash-key ...)
                      (map maybe-optional-key (syntax->list #'(attr ...)))])
         #'(element tag-pat (app attrs->hash (hash* hash-key ...)) elem-pat))]
      [(_ tag-pat elem-pat)
       #'(element tag-pat _ elem-pat)])))

;; Converts identifiers into hash* match patterns
;; id → ['id id]
;; id? → ['id id #:default #f]
(define-for-syntax (maybe-optional-key stx)
  (define optional (regexp-match #rx"^(.+)\\?$" (symbol->string (syntax-e stx))))
  (if optional
      (with-syntax ([attr (datum->syntax stx (string->symbol (cadr optional)) stx)])
        #'['attr attr #:default #f])
      #`['#,stx #,stx]))
