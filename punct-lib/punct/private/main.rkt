#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; The module language of #lang punct: racket/base, with a #%module-begin that requires punct/core
;; and makes the document. Sources get it through punct/main.rkt (see the note there).
;;
;; punct/core is not provided here because a `require` silently shadows the bindings of a module
;; language. With a `require` of its own in the body, a source that imports the same name from
;; another module gets an error.
;;
;; Every Punct source depends on this module, and on each module it requires, at compile time:
;; all of them are visited again for every source that is compiled. See the note in
;; doc-runtime.rkt before adding a dependency here.

(require (for-syntax punct/private/constants
                     racket/base
                     syntax/kerncase)
         punct/core
         punct/private/configure-runtime
         punct/private/constants
         punct/private/doc-runtime)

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
  (syntax-case stx ()
    [(_ marker (meta-kv ...) (extra-module ...) . body)
     (eq? (syntax-e #'marker) punct-source-marker)
     (with-syntax ([doc (datum->syntax stx punct-doc-id)]
                   [metas (datum->syntax stx punct-metas-id)]
                   [core (datum->syntax stx '(submod punct core))]
                   [all-defined (datum->syntax stx '(all-defined-out))])
       #'(#%plain-module-begin
          (module configure-runtime '#%kernel
            (#%require (submod punct main-source))
            (set-main-source! (#%variable-reference)))
          (require core extra-module ...)
          (provide all-defined)
          (define metas (hasheq meta-kv ...))
          ; current-metas might have a value before running this module! It is set here, in a
          ; definition, because the definitions in the body are evaluated before its expressions.
          (define previous-metas (begin-doc! metas))
          (doc-body (doc metas previous-metas) . body)))]
    [(_ . forms)
     #'(#%module-begin . forms)]))

;; Forms that stay at the module level. Every other form is an expression, and its value becomes
;; part of the document.
(define-for-syntax module-level-forms
  (syntax->list #'(require
                   provide
                   define-values
                   define-syntaxes
                   begin-for-syntax
                   module
                   module*
                   #%require
                   #%provide
                   #%declare)))

(define-for-syntax (module-level-form? id)
  (for/or ([form-id (in-list module-level-forms)])
    (free-identifier=? id form-id)))

(define-for-syntax stop-forms
  (append (kernel-form-identifier-list)
          (syntax->list #'(provide require #%provide #%require))))

;; Adjacent strings are appended here and not when the source is evaluated. The result has the
;; lexical context of the first string, so that it gets the same #%datum.
(define-for-syntax (join-strings strs)
  (define first-str (car strs))
  (if (null? (cdr strs))
      first-str
      (datum->syntax first-str (apply string-append (map syntax-e strs)) first-str)))

;; (doc-body (doc-id metas-id previous-metas-id) form ...)
;;
;; Sorts the forms of the body into module-level forms, which stay where they are, and expressions,
;; which are collected and evaluated together after all the module-level forms. A definition later
;; in a source is thus available to an expression earlier in it.
;;
;; A form must be partially expanded to see which kind it is. A definition can change how the
;; forms after it expand, so the expander must see each module-level form before the forms that
;; follow it are examined: at each one, the macro expands to that form followed by a use of
;; doc-body-rest for the rest of the body. It takes that step only at module-level forms. In
;; scribble/doclang, from which this code descends, the macro expands to another use of itself
;; after every expression too, with the rest of the body as its argument. The expander then
;; applies scope operations to every remaining form again at each step, so the expansion time
;; grows with the square of the length of the source. That step does nothing else: the expander
;; expands a use of a macro until it gets a core form, so it returns to the body of the module
;; (where it puts lifted definitions and sees new bindings) only at a `begin`.
;;
;; The expansion of an expression is the form that is kept, as in scribble/doclang since 2021.
;; Each expression is thus expanded one time. A consequence is that a macro must be defined
;; before the first expression that uses it. A function or a variable can be defined later.
(define-syntax (doc-body stx)
  (syntax-case stx ()
    [(_ ids . body)
     (sort-body #'ids
                (map syntax-local-introduce (syntax->list #'body))
                '())]))

;; (doc-body-rest (doc-id metas-id previous-metas-id) key)
(define-syntax (doc-body-rest stx)
  (syntax-case stx ()
    [(_ ids key)
     (let ([rest (hash-ref pending-bodies (syntax-e #'key))])
       (sort-body #'ids (pending-forms rest) (pending-exprs rest)))]))

;; The rest of a body between two steps: the forms that are not yet sorted, and the expressions
;; found so far (last expression first). It is kept in this table, under a key that the use of
;; doc-body-rest holds, and not in the syntax that the macro returns: the expander would apply
;; scope operations to all of it at each step, which makes a source with many definitions slow.
;;
;; All syntax in a `pending` is as the reader gave it, without the scope that the expander adds
;; to the syntax a macro receives and removes from the syntax it returns. syntax-local-introduce
;; changes between the two forms: it is used on each form that goes into or comes out of the
;; table.
(begin-for-syntax
  (struct pending (forms exprs))
  (define pending-bodies (make-hasheq)))

(define-for-syntax (sort-body ids forms exprs)
  (syntax-case ids ()
    [(doc metas previous-metas)
     (let loop ([forms forms]
                [exprs exprs]
                [strs '()]) ; string literals since the last expression, last string first
       (define (exprs+strs)
         (cond
           [(null? strs) exprs]
           [(and (pair? exprs) (string? (syntax-e (car exprs))))
            (cons (join-strings (cons (car exprs) (reverse strs))) (cdr exprs))]
           [else (cons (join-strings (reverse strs)) exprs)]))
       (cond
         [(null? forms)
          (with-syntax ([(expr ...) (map syntax-local-introduce (reverse (exprs+strs)))])
            #'(begin
                (define doc (finish-doc previous-metas (λ () (list expr ...))))
                (set! metas (document-metas doc))
                (show doc (#%variable-reference))))]
         [(string? (syntax-e (car forms)))
          (loop (cdr forms) exprs (cons (car forms) strs))]
         [else
          (define expanded
            (local-expand (syntax-local-introduce (car forms)) 'module stop-forms))
          (syntax-case expanded (begin)
            [(begin sub-form ...)
             (loop (append (map syntax-local-introduce (syntax->list #'(sub-form ...)))
                           (cdr forms))
                   exprs
                   strs)]
            [(id . _)
             (and (identifier? #'id) (module-level-form? #'id))
             (let ([key (gensym 'body)])
               (hash-set! pending-bodies key (pending (cdr forms) (exprs+strs)))
               (with-syntax ([key key])
                 #`(begin
                     #,expanded
                     (doc-body-rest (doc metas previous-metas) key))))]
            [_
             (if (string? (syntax-e expanded))
                 (loop (cdr forms) exprs (cons (syntax-local-introduce expanded) strs))
                 (loop (cdr forms)
                       (cons (syntax-local-introduce expanded) (exprs+strs))
                       '()))])]))]))
