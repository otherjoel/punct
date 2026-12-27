#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; Parsing utility functions for #lang punct

(require commonmark
         commonmark/private/render
         punct/doc
         punct/private/constants
         punct/private/element-base
         punct/private/pack
         racket/class
         racket/list)

(provide punct-debug
         parse-markup-elements
         splice)

;;
;; ~~ Parsing functions ~~~~~~~~~~~~~~~~~~~~~~~~~~
;;

#| cm/punct-render%

A subclass of the abstract-render% class from commonmark/private/render that
simply renders the document to interpunct’s own document struct (see
private/doc for more info on the differences from the document struct
provided by commonmark).

Comments in commonmark/private/render indicate that abstract-render% is not
intended for public use “because some invariants are not checked”, but we
do so here anyways. All warnings given there apply, in particular that
instances of abstract-render% subclasses are stateful and should be discarded
after rendering a single document.
|#

(define cm/punct-render%
  (class abstract-render%
    (init metas packing)
    (define my-metas metas)
    (define my-packing packing)
    (define/override (render-document)
      (define-values [body footnotes] (super render-document))
      (define reassembled
        (restore-leaks (list (reassemble-sexprs body my-packing)
                             (reassemble-sexprs footnotes my-packing))
                       my-packing))
      (document my-metas
                (decode-single-blocks (car reassembled))
                (decode-single-blocks (cadr reassembled))))
    (define/override (render-thematic-break)
      '(thematic-break))
    (define/override (render-heading content level)
      `(heading ([level ,(number->string level)]) ,@content))
    (define/override (render-code-block content info)
      `(code-block ([info ,(or info "")]) ,content))
    (define/override (render-html-block content)
      `(html-block ,content))
    (define/override (render-paragraph content)
      `(paragraph ,@content))
    (define/override (render-blockquote blocks)
      `(blockquote ,@blocks))
    (define/override (render-itemization blockss style start-num)
      `(itemization ([style ,(symbol->string style)] [start ,(if start-num (number->string start-num) "")])
                    ,@(for/list ([blocks (in-list blockss)]) `(item ,@blocks))))
    (define/override (render-line-break)
      '(line-break))
    (define/override (render-bold content)
      `(bold ,@content))
    (define/override (render-italic content)
      `(italic ,@content))
    (define/override (render-code content)
      `(code ,content))
    (define/override (render-link content dest title)
      `(link [[dest ,dest] [title ,(or title "")]] ,@content))
    (define/override (render-image desc src title)
      `(image ([src ,src] [title ,(or title "")] [desc ,desc])))
    (define/override (render-html content)
      `(html ,content))
    (define/override (render-footnote-reference label defn-num ref-num)
      `(footnote-reference ([label ,label]
                            [defn-num ,(number->string defn-num)]
                            [ref-num ,(number->string ref-num)])))
    (define/override (render-footnote-definition blocks label ref-count)
      `(footnote-definition ([label ,label] [ref-count ,(number->string ref-count)]) ,@blocks))
    (super-new)))

(define (string->punct-doc str metas packing #:who [who 'string->punct-doc])
  (define intermediate-doc (string->document str))
  (send (new cm/punct-render% [metas metas] [packing packing] [doc intermediate-doc] [who who])
        render-document))

;; Processes a list of elements into an punct document struct. If
;; extract-inline? is #t and the resulting doc contains only a single paragraph
;; and no footnotes, only the inline content of the paragraph is returned, in
;; a splicing element: '(@ "inline " (italic "content")).
(define (parse-markup-elements metas elems
                               #:extract-inline? [extract-inline? #t]
                               #:parse-footnotes? [parse-fn? #f])
  (define-values (str packing) (flatpack-all (splice elems)))
  (define doc
    (parameterize ([current-parse-footnotes? parse-fn?])
      (string->punct-doc str metas packing #:who 'parse-markup-elements)))
  (define body (document-body doc))
  (if (and extract-inline?
           (null? (document-footnotes doc))
           (pair? body)
           (null? (cdr body))
           (pair? (car body))
           (eq? (caar body) 'paragraph))
      (cons punct-splicing-tag (cdar body))
      doc))

;; '(1 (@ 2 (3 4)) 5) → '(1 2 (3 4) 5)
(define (splice x)
  (let loop ([x x])
    (if (list? x)
        (append-map
         (λ (x)
           (define proc (if (and (list? x) (not (null? x)) (eq? punct-splicing-tag (car x))) rest list))
           (proc (loop x)))
         x)
        x)))

;; The attributes without the first (block "single"), or #f if there is none
(define (remove-single-block-attr attrs)
  (let loop ([attrs attrs])
    (cond
      [(not (pair? attrs)) #f]
      [(and (attr-shaped? (car attrs))
            (eq? (caar attrs) punct-block-attr)
            (equal? (cadar attrs) punct-block-single))
       (cdr attrs)]
      [else
       (define others (loop (cdr attrs)))
       (and others (cons (car attrs) others))])))

;; For '(paragraph (tag [[block "single"] attr ...] elem ...)): (values tag '[attr ...] '(elem ...)).
;; Otherwise (values #f #f #f).
(define (single-block-in-paragraph x)
  (define elem (and (pair? (cdr x)) (null? (cddr x)) (cadr x)))
  (define attrs
    (and (pair? elem)
         (symbol? (car elem))
         (list? elem)
         (pair? (cdr elem))
         (list? (cadr elem))
         (remove-single-block-attr (cadr elem))))
  (if (and attrs (attrs? attrs))
      (values (car elem) attrs (cddr elem))
      (values #f #f #f)))

;; '(paragraph (tag [[block "single"]] "hi")) → '(tag "hi")
(define (decode-single-blocks x)
  (cond
    [(not (pair? x)) x]
    [(not (list? x)) x]
    [(symbol? (car x))
     (define-values (tag attrs elems)
       (if (eq? (car x) 'paragraph)
           (single-block-in-paragraph x)
           (values #f #f #f)))
     (cond
       [tag
        (define decoded (map decode-single-blocks elems))
        (if (null? attrs) (cons tag decoded) (list* tag attrs decoded))]
       [(and (pair? (cdr x)) (attrs? (cadr x)))
        (list* (car x) (cadr x) (map decode-single-blocks (cddr x)))]
       [else (cons (car x) (map decode-single-blocks (cdr x)))])]
    [else (map decode-single-blocks x)]))
