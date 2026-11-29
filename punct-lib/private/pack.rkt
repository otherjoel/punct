#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

(require "constants.rkt"
         "element-base.rkt")

#| Flatpacking

…is my term for taking a (possibly nested) list and disassembling it into a flat structure in
a way that can survive some transformation, and so that the the original list can be reassembled
later. Here the transformation is the CommonMark parsing step.

 1: Initial                                2: Flatpack/concat
+------------------------+                +---------------------------+
| # Heading              |                | # Heading                 |
|                        |                |                           |
|Hi!                     |                |Hi!                        |
|                        |                |                           |
|> A blockquote          | String         |> A blockquote             |
|                        | content        |                           |
+------------------------+                |<P1-0>                     | String
|'(attrib [[block "root"]| List           |                           | content
|  "Buster Jones[^1]")   |         → → →  |Buster Jones[^1]           |
+------------------------+                |                           |
|                        |                |</P1-0>                    |
|Last line.              |                |                           |
|                        | String         |Last line.                 |
|[^1]: Questionable      | content        |                           |
+------------------------+                |[^1]: Questionable         |
                                          +---------------------------+

Each element becomes a pair of HTML tags (“markers”) around its flatpacked children, so that the
children are visible to the CommonMark parser. A marker holds only a number. The tag and
attributes of the element stay in a table (a “packing”) under that number, so they never pass
through the parser: any symbol is a valid tag or attribute name, and attribute values come back
exactly as they went in.

After the CommonMark parse pass produces an AST, the markers are preserved within 'html and
'html-block elements, that can be matched up to reproduce the original s-expressions:

3: CommonMark parse pass                     4: Un-flatpacked
════════════════════════                     ════════════════
((heading 1 "Heading")                       ((heading 1 "Heading")
 (para "Hi!")                                 (para "Hi!")
 (blockquote (para "A blockquote"))           (blockquote (para "A blockquote"))
 (html-block "<P1-0>")                ===>    (attrib
 (para                                          "Buster Jones"
   "Buster Jones"                               (footnote-ref "1"))
   (footnote-ref "1"))                        (para "Last line."))
 (html-block "</P1-0>")                      ((footnote-def "1" "Questionable"))
 (para "Last line."))
((footnote-def "1" "Questionable"))

|#

(provide flatpack
         flatpack-all
         reassemble-sexprs)

;; elements: number → (cons tag attrs)
(struct packing (elements))

(define (make-packing) (packing (make-hasheqv)))

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; Markers. The prefix keeps them distinct from any HTML originally present in the document.

(define marker-open "<P1-")
(define marker-close "</P1-")

(define rx:only-marker #rx"^[ \t]*<(/?)P1-([0-9]+)>[ \t]*$")

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; Flatpack

;; element-parts treats such a list as a child, so without this check it would become text
(define (check-attr-values tag elems)
  (when (and (pair? elems)
             (pair? (car elems))
             (list? (car elems))
             (andmap attr-shaped? (car elems)))
    (for ([a (in-list (car elems))] #:unless (string? (cadr a)))
      (raise-arguments-error tag
                             "attribute values must be strings"
                             "attribute" (car a)
                             "value" (cadr a)))))

(define (pack! v out pk)
  (cond
    [(string? v) (write-string v out)]
    [(element? v)
     (define-values (tag attrs elems) (element-parts v))
     (check-attr-values tag elems)
     (define elements (packing-elements pk))
     (define id (number->string (hash-count elements)))
     (hash-set! elements (hash-count elements) (cons tag attrs))
     (define block-delim?
       (equal? (ref-attr attrs punct-block-attr) punct-block-multi))
     (when block-delim? (write-string "\n\n" out))
     (write-string marker-open out)
     (write-string id out)
     (write-string ">" out)
     (when block-delim? (write-string "\n\n" out))
     (for ([e (in-list elems)]) (pack! e out pk))
     (when block-delim? (write-string "\n\n" out))
     (write-string marker-close out)
     (write-string id out)
     (write-string ">" out)
     (when block-delim? (write-string "\n\n" out))]
    [else (write-string (->string v) out)]))

;; Convert a value to a flat string, recording its elements in pk
(define (flatpack v [pk (make-packing)])
  (define out (open-output-string))
  (pack! v out pk)
  (get-output-string out))

;; Convert a list of values to one flat string and the packing needed to reassemble it
(define (flatpack-all vs)
  (define out (open-output-string))
  (define pk (make-packing))
  (for ([v (in-list vs)]) (pack! v out pk))
  (values (get-output-string out) pk))

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; Reassembly

(define (known-marker? digits pk)
  (and (hash-ref (packing-elements pk) (string->number digits) #f) #t))

(define (html-string v)
  (and (pair? v)
       (memq (car v) '(html html-block))
       (pair? (cdr v))
       (null? (cddr v))
       (string? (cadr v))
       (cadr v)))

;; For '(html "<P1-4>") or '(html-block "</P1-4>") when 4 is in the packing: (values closer? 4).
;; Otherwise (values #f #f).
(define (marker-of v pk)
  (define m (let ([str (html-string v)]) (and str (regexp-match rx:only-marker str))))
  (if (and m (known-marker? (caddr m) pk))
      (values (string=? (cadr m) "/") (string->number (caddr m)))
      (values #f #f)))

(define root-block-attr (list punct-block-attr punct-block-multi))

(define (assemble-sexpr n elems pk)
  (define entry (hash-ref (packing-elements pk) n))
  (define tag (car entry))
  (define attrs (cdr entry))
  ;; if this is a block-expression and the only element is a paragraph, shuck the paragraph
  (define new-elems
    (if (and (assq punct-block-attr attrs)
             (pair? elems)
             (null? (cdr elems))
             (pair? (car elems))
             (eq? (caar elems) 'paragraph))
        (cdar elems)
        elems))
  (define new-attrs
    (if (member root-block-attr attrs)
        (filter (λ (a) (not (equal? a root-block-attr))) attrs)
        attrs))
  (if (null? new-attrs)
      (cons tag new-elems)
      (list* tag new-attrs new-elems)))

(define (push/first v lst) (cons (cons v (car lst)) (cdr lst)))
(define (push/rest v lst) (cons (cons v (cadr lst)) (cddr lst)))

;; Performs Step 4 above: reassembling s-expressions within nested lists by
;; using html and html-block elements as delimiters.
(define (reassemble-sexprs v pk)
  (cond
    [(not (list? v)) v]
    [else
     (let loop ([accum '()]
                [remain v]
                [tag-stack '()]
                [nested-tag-stacks '()])
       (cond
         [(null? remain)
          (if (null? tag-stack)
              (reverse accum)
              (loop (cons (assemble-sexpr (car tag-stack) (reverse (car nested-tag-stacks)) pk) accum)
                    remain
                    (cdr tag-stack)
                    (cdr nested-tag-stacks)))]
         [else
          (define-values (closer? n) (marker-of (car remain) pk))
          (cond
            ; next elem is a closing marker and matches current tag
            [(and n closer? (pair? tag-stack) (eqv? n (car tag-stack)))
             (define closed-lst (assemble-sexpr n (reverse (car nested-tag-stacks)) pk))
             (define nested? (not (null? (cdr tag-stack))))
             (loop (if nested? accum (cons closed-lst accum))
                   (cdr remain)
                   (cdr tag-stack)
                   (if nested? (push/rest closed-lst nested-tag-stacks) nested-tag-stacks))]

            ; next elem is an opening marker → start a new list
            [(and n (not closer?))
             (loop accum
                   (cdr remain)
                   (cons n tag-stack)
                   (cons '() nested-tag-stacks))]

            ; next elem is a closing marker that had no opener (= no-op)
            [n (loop accum (cdr remain) tag-stack nested-tag-stacks)]

            ; next elem is a non-marker value and we are inside a tag
            [(not (null? tag-stack))
             (loop accum
                   (cdr remain)
                   tag-stack
                   (push/first (reassemble-sexprs (car remain) pk) nested-tag-stacks))]

            ; next elem is a non-marker value and we aren’t in a tag
            [else
             (loop (cons (reassemble-sexprs (car remain) pk) accum)
                   (cdr remain)
                   tag-stack
                   nested-tag-stacks)])]))]))
