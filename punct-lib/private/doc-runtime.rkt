#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; Run-time support for the module that a Punct source expands to (see main.rkt).
;;
;; The parser is loaded with lazy-require, at the time the first source is evaluated. If this
;; module required it directly, then commonmark, racket/class and the rest of the parser's
;; dependencies would be visited again for every source that is compiled, which more than
;; doubles the time to compile a source.

(require "../core.rkt"
         racket/lazy-require)

(lazy-require ["../parse.rkt" (parse-markup-elements)])

(provide begin-doc!
         finish-doc)

;; Makes metas the current metas, for the definitions and expressions in the body of the source.
;; Returns the value to restore when the body is done.
(define (begin-doc! metas)
  (begin0 (current-metas)
          (current-metas metas)))

;; get-elements evaluates the expressions in the body of the source. The result is the document.
;; The current metas are restored in all cases: after an error too, so that in a long-running
;; process the metas of a broken source do not stay current.
(define (finish-doc previous-metas get-elements)
  (dynamic-wind
   void
   (λ ()
     ;; The expressions can set metas, so evaluate them before the current metas are read
     (define elements (get-elements))
     (parse-markup-elements (current-metas)
                            elements
                            #:extract-inline? #f
                            #:parse-footnotes? #t))
   (λ () (current-metas previous-metas))))
