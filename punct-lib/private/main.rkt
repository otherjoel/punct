#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; Main module expander for #lang punct

(require (for-syntax "constants.rkt"
                     racket/base)
         (prefix-in doclang: "doclang-raw.rkt")
         "../core.rkt"
         "../parse.rkt")

(provide punct-debug
         (except-out (all-from-out racket/base) #%module-begin)
         (rename-out [*module-begin #%module-begin]))

;; The reader gives the body of a source as
;;
;;   #:punct-source (meta-key meta-value ...) (module-path ...) form ...
;;
;; where each form is a string or an expression. Any other body is that of a submodule which was
;; written inside a source with module+ or (module* name #f ...): it is an ordinary module body.
(define-syntax (*module-begin stx)
  (define prev-metas-id (gensym))
  (syntax-case stx ()
    [(_ MARKER INIT-METAS MODULES EXPRS ...)
     (eq? (syntax-e #'MARKER) punct-source-marker)
     (with-syntax ([DOC punct-doc-id]
                   [METAS (datum->syntax stx punct-metas-id)]
                   [(METAS-KVS ...) (datum->syntax stx #'INIT-METAS)]
                   [PREV-METAS (datum->syntax stx prev-metas-id)]
                   [CORE (datum->syntax stx 'punct/core)]
                   [(EXTRA-MODULES ...) (datum->syntax stx #'MODULES)]
                   [ALL-DEFINED (datum->syntax stx '(all-defined-out))])
       #'(doclang:#%module-begin
          DOC
          ; Function to run after all expressions are evaluated
          (λ (xprs)
            (begin0 (parse-markup-elements (current-metas) xprs #:extract-inline? #f #:parse-footnotes? #t)
                    (set! METAS (current-metas))
                    (current-metas PREV-METAS)))
          (require CORE EXTRA-MODULES ...)
          (provide ALL-DEFINED)
          (define METAS (hasheq METAS-KVS ...))
          ; current-metas might have a value before running this module! It is set here, in a
          ; definition, because the definitions in the body are evaluated before its expressions.
          (define PREV-METAS (begin0 (current-metas) (current-metas METAS)))
          EXPRS ...))]
    [(_ . FORMS)
     #'(#%module-begin . FORMS)]))
