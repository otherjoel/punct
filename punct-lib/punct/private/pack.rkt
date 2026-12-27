#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

(require punct/private/constants
         punct/private/element-base)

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
         reassemble-sexprs
         restore-leaks)

;; elements: number → (cons tag attrs)
;; openers, closers: how many markers of each kind the reassembly has found so far. A marker that
;; it does not find is in a string where CommonMark does not parse HTML (see restore-leaks).
(struct packing (elements [openers #:mutable] [closers #:mutable]))

(define (make-packing) (packing (make-hasheqv) 0 0))

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; Markers. The prefix keeps them distinct from any HTML originally present in the document.

(define marker-open "<P1-")
(define marker-close "</P1-")

(define rx:only-marker #rx"^[ \t]*<(/?)P1-([0-9]+)>[ \t]*$")
(define rx:leading-marker #rx"^[ \t]*</?P1-([0-9]+)>")
(define rx:marker #rx"<(/?)P1-([0-9]+)>")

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

;; Convert a list of values to one flat string and the packing needed to reassemble it.
;;
;; The string always ends with a line break. In CommonMark the end of the text ends the last line
;; in any case, so this changes nothing, but commonmark-lib raises an exception for an indented
;; code block followed by a last line of only spaces that has no line break ("    x\n  ").
(define (flatpack-all vs)
  (define out (open-output-string))
  (define pk (make-packing))
  (for ([v (in-list vs)]) (pack! v out pk))
  (define end (file-position out))
  (unless (or (zero? end)
              (eqv? (bytes-ref (get-output-bytes out #f (sub1 end) end) 0) 10))
    (write-string "\n" out))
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

;; An HTML block that begins with a marker but holds more than the marker: CommonMark made it an
;; HTML block only because of the marker (an element with no block attribute, at the start of a
;; line, whose content begins with a line break). Its text was not parsed as Markdown, but the
;; element can still be put back together around that text.
(define (marker-led-block? v pk)
  (define str (and (pair? v) (eq? (car v) 'html-block) (html-string v)))
  (define m (and str (regexp-match rx:leading-marker str)))
  (and m (known-marker? (cadr m) pk)))

;; "<P1-0>\ntext\n</P1-0>" → '((html "<P1-0>") "\ntext\n" (html "</P1-0>"))
(define (split-at-markers str pk)
  (define positions
    (for/list ([p (in-list (regexp-match-positions* rx:marker str #:match-select values))]
               #:when (known-marker? (substring str (car (caddr p)) (cdr (caddr p))) pk))
      (car p)))
  (let loop ([start 0] [positions positions])
    (cond
      [(null? positions)
       (if (< start (string-length str)) (list (substring str start)) '())]
      [else
       (define from (caar positions))
       (define to (cdar positions))
       (define more (cons (list 'html (substring str from to)) (loop to (cdr positions))))
       (if (< start from)
           (cons (substring str start from) more)
           more)])))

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

;; Performs Step 4 above on a list of sibling values: the markers found among them delimit the
;; elements. `accum` holds the finished siblings at the current depth, last first. Each frame of
;; `open` is an element whose closing marker has not been reached: its number, and the `accum` of
;; the depth that contains it.
;;
;; CommonMark does not always keep an opening marker and its closing marker as siblings (a blank
;; line or the end of an emphasis can come between them, for example). An element with no closing
;; marker among the siblings ends with the last of them. A closing marker with no opening marker
;; among the siblings is dropped.
(define (reassemble-siblings vs pk)
  (define (close-innermost accum open)
    (cons (assemble-sexpr (caar open) (reverse accum) pk) (cdar open)))
  (let loop ([remain vs] [accum '()] [open '()])
    (cond
      [(null? remain)
       (if (null? open)
           (reverse accum)
           (loop remain (close-innermost accum open) (cdr open)))]
      [else
       (define v (car remain))
       (define-values (closer? n) (marker-of v pk))
       (cond
         [(not n)
          (if (marker-led-block? v pk)
              (loop (append (split-at-markers (cadr v) pk) (cdr remain)) accum open)
              (loop (cdr remain) (cons (reassemble-sexprs v pk) accum) open))]
         [(not closer?)
          (set-packing-openers! pk (add1 (packing-openers pk)))
          (loop (cdr remain) '() (cons (cons n accum) open))]
         [(not (assv n open))
          (set-packing-closers! pk (add1 (packing-closers pk)))
          (loop (cdr remain) accum open)]
         [(eqv? n (caar open))
          (set-packing-closers! pk (add1 (packing-closers pk)))
          (loop (cdr remain) (close-innermost accum open) (cdr open))]
         [else
          ;; an element that was opened after this one has no closing marker here: end it first
          (loop remain (close-innermost accum open) (cdr open))])])))

;; Reassembles the elements inside v, which is a value from the CommonMark parse pass: an element,
;; a list of sibling values, or something else (returned as it is).
(define (reassemble-sexprs v pk)
  (cond
    [(not (pair? v)) v]
    [(symbol? (car v))
     (define rest (cdr v))
     (if (and (pair? rest) (attrs? (car rest)))
         (list* (car v) (car rest) (reassemble-siblings (cdr rest) pk))
         (cons (car v) (reassemble-siblings rest pk)))]
    [(list? v) (reassemble-siblings v pk)]
    [else v]))

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; Leaked markers
;;
;; CommonMark does not parse HTML everywhere. A marker inside a code span, a code block, an image
;; description or an HTML block that the author wrote stays in the text of that string, where the
;; reassembly does not find it. Call restore-leaks on the reassembled values so that no marker is
;; ever part of a document. A leaked marker is replaced with an HTML tag that has the tag and
;; attributes of its element when the string is itself HTML, and with nothing elsewhere. The
;; text content of the element is kept in both cases.

(define (leaks? pk)
  (define count (hash-count (packing-elements pk)))
  (not (and (= count (packing-openers pk))
            (= count (packing-closers pk)))))

(define (restore-leaks v pk)
  (if (leaks? pk)
      (let loop ([v v] [html? #f])
        (cond
          [(string? v) (if (regexp-match? rx:marker v) (replace-markers v html? pk) v)]
          [(and (pair? v) (list? v))
           (define in-html? (or html? (and (memq (car v) '(html html-block)) #t)))
           (for/list ([x (in-list v)]) (loop x in-html?))]
          [else v]))
      v))

(define (replace-markers str html? pk)
  (regexp-replace*
   rx:marker str
   (λ (all slash digits)
     (define entry (hash-ref (packing-elements pk) (string->number digits) #f))
     (cond
       [(not entry) all]
       [(not html?) ""]
       [(string=? slash "/") (string-append "</" (symbol->string (car entry)) ">")]
       [else (open-tag (car entry) (cdr entry))]))))

(define (open-tag tag attrs)
  (define out (open-output-string))
  (write-string "<" out)
  (write-string (symbol->string tag) out)
  (for ([a (in-list attrs)])
    (write-string " " out)
    (write-string (symbol->string (car a)) out)
    (write-string "=\"" out)
    (write-string (escape-attr-value (cadr a)) out)
    (write-string "\"" out))
  (write-string ">" out)
  (get-output-string out))

(define (escape-attr-value str)
  (regexp-replace* #rx"[&<\"]" str
                   (λ (c) (cond [(string=? c "&") "&amp;"]
                                [(string=? c "<") "&lt;"]
                                [else "&quot;"]))))
