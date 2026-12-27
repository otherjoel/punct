#lang racket/base
; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; The module language, reader and indenter/color lexer for #lang punct
;;
;; When the compilation manager compiles a module, it finds the collection path of each module that
;; the new module requires. That is fast only if the path of the file ends with its collection path,
;; as punct/main.rkt does here. If the files were in punct-lib/ itself (a package with a single
;; collection), it would read the package database each time, which takes about 4 ms.
;;
;; A Punct source depends on this file only: this module is its module language, and the submodules
;; are its reader, punct/core, and the module that its configure-runtime submodule requires. See
;; private/main.rkt for the module language itself.

(require punct/private/main)

(provide (all-from-out punct/private/main))

;; punct/core for the body of a source, which requires it from here to add no dependency
(module core racket/base
  (require punct/core)
  (provide (all-from-out punct/core)))

(module main-source racket/base
  (require punct/private/configure-runtime)
  (provide set-main-source!))

(module reader racket/base
  (require punct/private/constants
           punct/private/reader-utils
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