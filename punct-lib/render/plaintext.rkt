#lang racket/base

; SPDX-License-Identifier: BlueOak-1.0.0
; This file is licensed under the Blue Oak Model License 1.0.0.

;; Renders punct documents to plain text

(require "base.rkt"
         net/uri-codec
         racket/class
         racket/format
         racket/list
         racket/string
         (only-in xml xexpr->string))

(provide doc->plaintext
         make-plaintext-fallback)

(define ($+ . vals)
  (string-append*
   (for/list ([v (in-list vals)])
     (cond [(list? v) (string-append* v)]
           [(string? v) v]
           [else (~a v)]))))

(define (wrap-text content width)
  (define lst-c (if (list? content) content (list content)))
  (define words (string-split (string-append* lst-c)))
  (define lines
    (let loop ([current-line '()]
               [lines '()]
               [remaining-width width]
               [w words])
      (cond
        [(null? w) (reverse (cons (reverse current-line) lines))]
        [else
         (let* ([word (car w)]
                [len (string-length word)])
           (if (> len remaining-width)
               (loop (list word) (cons (reverse current-line) lines) (- width len 1) (cdr w))
               (loop (cons word current-line) lines (- remaining-width len 1) (cdr w))))])))
  ($+ (for/list ([line (in-list lines)]) (string-join line #:after-last "\n"))
      "\n"))

(define min-block-width 10)

(define in-blockquote? (make-parameter #f))

(define (prefix-lines first-prefix rest-prefix str)
  (define lines (string-split (string-trim str "\n" #:left? #f #:repeat? #t) "\n" #:trim? #f))
  ($+ (for/list ([line (in-list (if (null? lines) '("") lines))]
                 [prefix (in-sequences (in-value first-prefix) (in-cycle (in-value rest-prefix)))])
        (string-append (string-trim (string-append prefix line) #:left? #f) "\n"))
      "\n"))

;; The base class renders children before their parent, so a block cannot know its width when it
;; is rendered. Every block therefore renders to a procedure of the available width, including
;; blocks that ignore the width: a list item treats any string in its content as inline text.
(define block? procedure?)
(define (layout v width) (if (block? v) (v width) v))
(define (layout* vs width) (for/list ([v (in-list vs)]) (layout v width)))

(define (layout-item elems width)
  (define-values (inline rest) (splitf-at elems (λ (v) (not (block? v)))))
  (cond [(pair? inline) (cons (wrap-text ($+ inline) width) (layout-item rest width))]
        [(pair? rest) (cons (layout (car rest) width) (layout-item (cdr rest) width))]
        [else '()]))

(define punct-plaintext-render%
  (class punct-abstract-render%
    (init line-width render-fallback)
    (define width line-width)
    (define inset-width (inexact->exact (floor (* width .75))))
    (define custom-fallback render-fallback)
    (define/override (render-document)
      (define-values [body-strs footnote-strs] (super render-document))
      (define body (string-append* (layout* body-strs width)))
      (if (null? footnote-strs)
          body
          (string-append* body
                          "--------------------\nFootnotes:\n\n"
                          footnote-strs)))
    
    (define/override (render-heading level elems)
      (define heading-str (string-append* elems))
      (define str
        (format "~a\n~a\n\n"
                heading-str
                (make-string (string-length heading-str) (if (equal? level "1") #\= #\-))))
      (λ (w) str))
    
    (define/override (render-thematic-break)
      (λ (w) ($+ (make-string 20 #\-) "\n\n")))
    
    (define/override (render-paragraph content)
      (λ (w) (wrap-text content w)))
    
    (define/override (render-blockquote blocks)
      (λ (w)
        (define prefix (if (in-blockquote?) "> " "  > "))
        (define inner (min inset-width (max min-block-width (- w (string-length prefix)))))
        (prefix-lines prefix prefix
                      (parameterize ([in-blockquote? #t]) ($+ (layout* blocks inner))))))

    (define/override (render-code-block info elems)
      (define str
        ($+ (map (λ (s) (format "    ~a\n" s))
                 (string-split (string-append* elems) "\n"))
            "\n"))
      (λ (w) str))

    (define/override (render-itemization style start elems)
      (λ (w)
        ($+ (for/list ([item (in-list elems)] [i (in-naturals (or (string->number start) 1))])
              (define marker (if (equal? start "") " * " (format "~a. " i)))
              (define inner (max min-block-width (- w (string-length marker))))
              (prefix-lines marker
                            (make-string (string-length marker) #\space)
                            (parameterize ([in-blockquote? #f]) (layout item inner)))))))

    (define/override (render-item elems) (λ (w) ($+ (layout-item elems w))))
    (define/override (render-bold elems) ($+ "**" elems "**"))
    (define/override (render-italic elems) ($+ "_" elems "_"))
    (define/override (render-code elems) ($+ "`" elems "`"))
    (define/override (render-link dest title elems)
      ($+ elems " (" dest ") "))

    (define/override (render-image src title desc elems)
      (format "(Image: ~a)\n\n" desc))
    (define/override (render-line-break) "\n")

    (define/override (render-html-block elem) (λ (w) ($+ elem "\n\n")))
    (define/override (render-html elem) "") ; strip inline HTML tags
    
    (define/override (render-footnote-reference label defnum refnum)
      (format "(~a)" defnum))

    (define footnote-count 1)
    (define/override (render-footnote-definition label refcount elems)
      (begin0
        (format "~a. ~a" footnote-count (string-append* (layout* elems width)))
        (set! footnote-count (add1 footnote-count))))
    
    (super-new
     [render-fallback
      (λ (tag attrs elems)
        (if (ormap block? elems)
            (λ (w) (custom-fallback tag attrs (layout* elems w)))
            (custom-fallback tag attrs elems)))])))

(define (make-plaintext-fallback width)
  (λ (tag attrs elems)
    (wrap-text (cons (format "[~a] " tag) elems) width)))

(define (doc->plaintext doc width [rules (make-plaintext-fallback width)])
  (send (new punct-plaintext-render% [doc doc] [line-width width] [render-fallback rules]) render-document))
