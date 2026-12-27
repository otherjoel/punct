#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; These two bindings ensure that when a Punct source is run as the main module, its doc is
;; displayed as output, but not otherwise. The configure-runtime submodule of a source (which is
;; instantiated only for the main module, before the module itself) calls set-main-source!; the
;; last expression in every source calls show.

(require racket/lazy-require)

(lazy-require [racket/pretty (pretty-print)])

(provide set-main-source! show)

(define main-source #f)

(define (set-main-source! variable-reference)
  (set! main-source (variable-reference->module-source variable-reference)))

(define (show doc variable-reference)
  (when (and main-source
             (equal? main-source (variable-reference->module-source variable-reference)))
    (pretty-print doc)))
