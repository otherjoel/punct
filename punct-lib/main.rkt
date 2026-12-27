#lang racket/base
; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; The module language, reader and indenter/color lexer for #lang punct
;;
;; When the compilation manager compiles a module, it records each module that the new module
;; requires, and for a dependency in a package like this one (a single collection in a directory
;; that does not have the name of the collection) that takes about 3 ms, because it reads the
;; package database again for each one. A Punct source thus depends on this file only: this
;; module is its module language, and the submodules are its reader, punct/core, and the module that
;; its configure-runtime submodule requires. See private/main.rkt for the module language itself.

(require "private/main.rkt")

(provide (all-from-out "private/main.rkt"))

;; punct/core for the body of a source, which requires it from here to add no dependency
(module core racket/base
  (require "core.rkt")
  (provide (all-from-out "core.rkt")))

(module main-source racket/base
  (require "private/configure-runtime.rkt")
  (provide set-main-source!))

(module reader racket/base
  (require "private/constants.rkt"
           "private/reader-utils.rkt"
           scribble/reader
           syntax/strip-context)
  (provide get-info (rename-out [*read-syntax read-syntax]))

  (define read-punct-syntax
    (make-at-reader #:command-char punct-command-char
                    #:syntax? #t
                    #:inside? #t))

  ;; "/site/blog/first-post.md.rkt" → 'first-post.md
  (define (module-name src)
    (define-values (_base name _dir?)
      (if (path? src) (split-path src) (values #f #f #f)))
    (if (path? name)
        (string->symbol (path->string (path-replace-extension name #"")))
        'punct-source))

  ;; The module's #%module-begin (see private/main.rkt) provides the document as `doc`
  (define (*read-syntax name inport)
    (port-count-lines! inport)
    (define source (if (syntax? name) (syntax-source name) name))
    (define extra-modules (read-line-modpaths name inport))
    (define meta-kvs
      `(',punct-here-path-key ,(format "~a" source) ,@(or (read-metas-block name inport) '())))
    (define exprs (read-punct-syntax name inport))

    (strip-context
     #`(module #,(module-name source) punct
         #,punct-source-marker
         #,meta-kvs
         #,extra-modules
         #,@exprs)))

  (define (get-info port src-mod src-line src-col src-pos)
    (λ (key default)
      (case key
        [(color-lexer)
         (with-handlers ([exn:missing-module? (λ (_) default)])
           (dynamic-require 'punct/private/color-lexer 'punct-color-lexer))]
        [(drracket:indentation)
         (with-handlers ([exn:missing-module?
                        (λ (x) (default key default))])
           (dynamic-require 'scribble/private/indentation 'determine-spaces))]
        [else default]))))