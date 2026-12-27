#lang racket/base

;; Tests for how a Punct source becomes a document: the reader, the module that a source expands
;; to, and the reassembly of custom elements after the CommonMark parse.

(require punct/core
         punct/fetch
         punct/parse
         (only-in punct/private/constants punct-source-marker)
         punct/private/reader-utils
         racket/file
         racket/port
         racket/string
         rackunit)

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; Elements through the parser

(define (parse . elems)
  (parse-markup-elements (hasheq) elems #:extract-inline? #f #:parse-footnotes? #t))

(define (body . elems) (document-body (apply parse elems)))

(test-case "a tag can be any symbol"
  (check-equal? (body '(my_tag "hi")) '((paragraph (my_tag "hi"))))
  (check-equal? (body '(foo.bar "hi")) '((paragraph (foo.bar "hi"))))
  (check-equal? (body '(café "hi")) '((paragraph (café "hi"))))
  (check-equal? (body '(svg:rect "hi")) '((paragraph (svg:rect "hi"))))
  (check-equal? (body '(|two words| "hi")) '((paragraph (|two words| "hi")))))

(test-case "an attribute name can be any symbol"
  (check-equal? (body "x " '(foo ((hidden? "yes") (data_x "1")) "hi"))
                '((paragraph "x " (foo ((hidden? "yes") (data_x "1")) "hi")))))

(test-case "attribute values come back exactly as given"
  (for ([val (in-list '("a b" "a\rb" "a\r\nb" "line 1\nline 2" "para 1\n\npara 2" "  pad  "
                        "a \"q\" & <b> 'c' > d" "&amp;" "a\tb" "" "<P1-0>" "*not emphasis*"))])
    (check-equal? (body "x " `(foo ((alt ,val)) "hi"))
                  `((paragraph "x " (foo ((alt ,val)) "hi")))
                  (format "inline element, value ~s" val))
    (check-equal? (body `(foo ((block "root") (alt ,val)) "hi") "\n\nafter")
                  `((foo ((alt ,val)) "hi") (paragraph "after"))
                  (format "root block, value ~s" val))))

(test-case "attributes keep their order"
  (check-equal? (body '(photo ((source "a.png") (block "single") (alt "A") (width "wide"))))
                '((photo ((source "a.png") (alt "A") (width "wide")))))
  (check-equal? (body '(box ((title "T") (block "root") (class "c")) "x"))
                '((box ((title "T") (class "c")) "x")))
  (check-equal? (body "x " '(foo ((class "b") (id "i") (class "a"))))
                '((paragraph "x " (foo ((class "b") (id "i") (class "a")))))
                "two attributes with the same name"))

(test-case "block attributes"
  (check-equal? (body '(box ((block "root")) "one\n\ntwo") "\n\nafter")
                '((box (paragraph "one") (paragraph "two")) (paragraph "after")))
  (check-equal? (body '(box ((block "root")) "only"))
                '((box "only"))
                "a single paragraph in a block element is shucked")
  (check-equal? (body "> quote\n\n" '(fig ((block "single") (id "f")) "caption") "\n\nafter")
                '((blockquote (paragraph "quote")) (fig ((id "f")) "caption") (paragraph "after")))
  (check-equal? (body "see " '(fig ((block "single")) "caption"))
                '((paragraph "see " (fig ((block "single")) "caption")))
                "a single-type block that is not alone in its paragraph stays in it")
  (check-equal? (body '(box ((block "root")) (fig ((block "single")) "caption")))
                '((box (fig ((block "single")) "caption")))))

(test-case "Markdown inside and around elements"
  (check-equal? (body "x " '(foo "*em* and [link](http://x)") " y")
                '((paragraph "x "
                             (foo (italic "em") " and " (link ((dest "http://x") (title "")) "link"))
                             " y")))
  (check-equal? (body "*a " '(foo "b") " c*")
                '((paragraph (italic "a " (foo "b") " c"))))
  (check-equal? (body "a[^1]\n\n[^1]: note " '(foo "x"))
                '((paragraph "a" (footnote-reference ((label "1") (defn-num "1") (ref-num "1"))))))
  (check-equal? (document-footnotes (parse "a[^1]\n\n[^1]: note " '(foo "x")))
                '((footnote-definition ((label "1") (ref-count "1")) (paragraph "note " (foo "x"))))))

(test-case "values that are not elements become text"
  (check-equal? (body '(foo 1 2.5 #t sym) " " (void) '() '(1 2) #\c)
                '((paragraph (foo "12.5#tsym") " '(1 2)c")))
  (check-equal? (body "A " '(@ "one " (em "two") " three") " B")
                '((paragraph "A one " (em "two") " three B"))))

(test-case "attribute values must be strings"
  (check-exn #rx"foo: attribute values must be strings.*alt.*3"
             (λ () (body "x " '(foo ((alt 3)) "hi")))))

(test-case "an element that CommonMark makes an HTML block keeps its content"
  ;; no block attribute, at the start of a line, content that begins with a line break
  (check-equal? (body '(foo "\n" "text" "\n") "\n\n" "after")
                '((foo "\ntext\n") (paragraph "after")))
  (check-equal? (body '(foo "\n" (bar "inner") "\n") "\n\n" "after")
                '((foo "\n" (bar "inner") "\n") (paragraph "after"))))

(test-case "no marker stays in a document"
  (check-equal? (body "`" '(foo "x") "`") '((paragraph (code "x"))))
  (check-equal? (body "```\n" '(foo ((id "a")) "x") "\n```\n") '((code-block ((info "")) "x\n")))
  (check-equal? (body "para\n\n    " '(foo "x") "\n\nafter")
                '((paragraph "para") (code-block ((info "")) "x\n") (paragraph "after")))
  (check-equal? (body "![a " '(foo "b") " c](src)")
                '((paragraph (image ((src "src") (title "") (desc "a b c"))))))
  (check-equal? (body "<div>\n" '(foo ((id "a") (title "x \"y\" & <z>")) "bar") "\n</div>")
                '((html-block "<div>\n<foo id=\"a\" title=\"x &quot;y&quot; &amp; &lt;z>\">bar</foo>\n</div>"))
                "in HTML that the author wrote, the element is HTML too")
  (check-equal? (body "\\" '(foo "x")) '((paragraph "x"))))

(test-case "HTML in the source that looks like a marker is not one"
  (check-equal? (body "a <P1-0>b</P1-0> c")
                '((paragraph "a " (html "<P1-0>") "b" (html "</P1-0>") " c")))
  (check-equal? (body "a <P1-7>b</P1-7> " '(foo "c"))
                '((paragraph "a " (html "<P1-7>") "b" (html "</P1-7>") " " (foo "c")))))

(test-case "elements that CommonMark separates from their closing markers"
  ;; the heading ends at the line break: both elements end with it, the inner one inside the outer
  (check-equal? (body "# " '(a (b "x\ny")))
                '((heading ((level "1")) (a (b "x"))) (paragraph "y")))
  ;; the emphasis takes the closing marker of b: b ends where a ends
  (check-equal? (body '(a (b "x *y") " z*"))
                '((paragraph (a (b "x " (italic "y" " z"))))))
  ;; the emphasis takes the opening marker of b: its closing marker is dropped
  (check-equal? (body '(a "*" (b "x*") " z"))
                '((paragraph (a (italic (b "x")) " z"))))
  ;; a blank line in an element with no block attribute
  (check-equal? (body "start " '(a "one\n\ntwo") " end")
                '((paragraph "start " (a "one")) (paragraph "two" " end"))))

(test-case "text that ends in a line of spaces after an indented code block"
  ;; commonmark-lib raises an exception for this text when it has no last line break
  (check-equal? (body "    x\n    ") '((code-block ((info "")) "x\n")))
  (check-equal? (body "a\n\n    x\n  ") '((paragraph "a") (code-block ((info "")) "x\n")))
  (check-equal? (body "") '())
  (check-equal? (body "x") '((paragraph "x"))))

(test-case "#:extract-inline?"
  (check-equal? (parse-markup-elements (hasheq) '("hello *world*"))
                '(@ "hello " (italic "world")))
  (check-equal? (body "Before " (parse-markup-elements (hasheq) '("hello *world*")) " after")
                '((paragraph "Before hello " (italic "world") " after"))
                "the result is spliced into a document")
  (check-equal? (document-body (parse-markup-elements (hasheq) '("# Title")))
                '((heading ((level "1")) "Title"))
                "a block that is not a paragraph is not extracted")
  (check-equal? (document-body (parse-markup-elements (hasheq) '("a\n\nb")))
                '((paragraph "a") (paragraph "b")))
  (check-true (document? (parse-markup-elements (hasheq) '("a[^1]\n\n[^1]: note") #:parse-footnotes? #t))
              "a paragraph with footnotes is not extracted")
  (check-true (document? (parse-markup-elements (hasheq) '()))))

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; The reader

(define (modpaths str)
  (define in (open-input-string str))
  (port-count-lines! in)
  (list (map syntax->datum (read-line-modpaths 'test in)) (port->string in)))

(test-case "module paths on the #lang line"
  (check-equal? (modpaths " racket/list \"x.rkt\"\nBody") '((racket/list "x.rkt") "\nBody"))
  (check-equal? (modpaths "\nBody") '(() "\nBody"))
  (check-equal? (modpaths " racket/list") '((racket/list) ""))
  (check-equal? (modpaths "") '(() ""))
  (check-equal? (modpaths " racket/list ; comment\nBody") '((racket/list) "Body")
                "a comment ends the module paths, and the next line is not read as one")
  (check-equal? (modpaths " ; comment") '(() ""))
  (check-exn exn:fail:read? (λ () (modpaths " 42\n"))))

;; ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
;; Sources

(define-syntax-rule (with-sources (dir) body ...)
  (let ([dir (make-temporary-directory)])
    (dynamic-wind void
                  (λ () body ...)
                  (λ () (delete-directory/files dir #:must-exist? #f)))))

(define (write-source dir name . lines)
  (define path (build-path dir name))
  (display-lines-to-file lines path #:exists 'truncate)
  path)

(test-case "definitions in a source can use its metas"
  (with-sources (dir)
    (define src
      (write-source dir "metas.rkt"
                    "#lang punct"
                    "---"
                    "title: Hello"
                    "---"
                    "•(define title (hash-ref (current-metas) 'title))"
                    "•(define-values () (begin (set-meta 'from-definition 1) (values)))"
                    "•(? author \"Me\")"
                    "Title: •title, also •(hash-ref metas 'title)"))
    (check-false (current-metas))
    (define doc (get-doc src))
    (check-equal? (document-body doc) '((paragraph "Title: Hello, also Hello")))
    (check-equal? (hash-remove (document-metas doc) 'here-path)
                  (hasheq 'title "Hello" 'from-definition 1 'author "Me"))
    (check-equal? (dynamic-require src 'metas) (document-metas doc)
                  "the metas export has the metas that the body set")
    (check-false (current-metas) "the metas of a source are current only while it is evaluated")))

(test-case "the forms of a source"
  (with-sources (dir)
    (define src
      (write-source dir "forms.rkt"
                    "#lang punct racket/string ; a comment"
                    ""
                    "•(define-syntax-rule (bold x) (list 'b x))"
                    "Early: •later{x} •later-kw[#:pre \"k\"]{y} •later-var •bold{z}"
                    ""
                    "•(define (later . xs) `(em ,@xs))"
                    "•(define (later-kw #:pre pre . xs) (apply string-append pre xs))"
                    "•(define later-var \"var\")"
                    "•(begin (define one 1) (define two 2))"
                    "•(require racket/list)"
                    "•(provide (rename-out [one uno]))"
                    "•(struct point (x y))"
                    "•(module+ test (provide body-in-test) (define body-in-test (document-body doc)))"
                    "Sum: •(+ one two) •(first '(\"a\" \"b\")) •(string-upcase \"up\") •(point-x (point 7 8))"
                    "•(define-element note aside§.info #:title \"N\")"
                    ""
                    "•note{Noted.}"))
    (define expected
      '((paragraph "Early: " (em "x") " ky var " (b "z"))
        (paragraph "Sum: 3 a UP 7")
        (aside ((title "N") (class "info")) "Noted.")))
    (check-equal? (document-body (get-doc src)) expected)
    (check-equal? (dynamic-require src 'uno) 1)
    (check-equal? (dynamic-require src 'two) 2 "definitions are provided")
    (check-equal? (dynamic-require `(submod ,src test) 'body-in-test) expected
                  "module+ works in a source, and its body can use doc")))

(test-case "an import that conflicts with a punct/core name is an error"
  (with-sources (dir)
    (define (write-module name mod)
      (define path (build-path dir name))
      (call-with-output-file path (λ (out) (write mod out)))
      path)
    ;; The form that the reader makes from a source: see private/main.rkt
    (define (punct-module extra-modules . body)
      `(module source punct ,punct-source-marker () ,extra-modules ,@body))
    (write-module "conflict.rkt"
                  '(module conflict racket/base
                     (provide set-meta)
                     (define (set-meta . _) "not from punct/core")))
    (define on-lang-line
      (write-module "lang-line.rkt"
                    (punct-module '("conflict.rkt") "Hi " '(set-meta 'a 1))))
    (define in-body
      (write-module "in-body.rkt"
                    (punct-module '() '(require "conflict.rkt") "Hi " '(set-meta 'a 1))))
    (check-exn #rx"identifier already required.*set-meta" (λ () (get-doc on-lang-line)))
    (check-exn #rx"identifier already required.*set-meta" (λ () (get-doc in-body)))))

(test-case "a macro must be defined before its use"
  (with-sources (dir)
    (define src
      (write-source dir "macro.rkt"
                    "#lang punct"
                    "Early: •later-macro{y}"
                    "•(define-syntax-rule (later-macro x) (list 'b x))"))
    (check-exn #rx"later-macro" (λ () (get-doc src)))))

(test-case "each expression in a source is expanded one time"
  (with-sources (dir)
    (define macros
      (write-source dir "macros.rkt"
                    "#lang racket/base"
                    "(require (for-syntax racket/base))"
                    "(provide lifted run! runs)"
                    "(define count 0)"
                    "(define (run!) (set! count (add1 count)) \"x\")"
                    "(define (runs) count)"
                    ";; an expression that the expander lifts to the module level, once for each expansion"
                    "(define-syntax (lifted stx)"
                    "  (syntax-local-lift-expression #'(run!)))"))
    (define src (write-source dir "once.rkt" "#lang punct \"macros.rkt\"" "A •lifted B"))
    (check-equal? (document-body (get-doc src)) '((paragraph "A x B")))
    (check-equal? ((dynamic-require macros 'runs)) 1)))

(test-case "an error in a source does not leave its metas current"
  (with-sources (dir)
    (define src (write-source dir "error.rkt" "#lang punct" "before •(error \"boom\") after"))
    (check-exn #rx"boom" (λ () (get-doc src)))
    (check-false (current-metas))))

(test-case "a source that loads another source"
  (with-sources (dir)
    (write-source dir "inner.rkt" "#lang punct" "---" "title: Inner" "---" "•(? shared 'inner)" "Inner body")
    (define outer
      (write-source dir "outer.rkt"
                    "#lang punct punct/fetch"
                    "---"
                    "title: Outer"
                    "---"
                    "•(? shared 'outer)"
                    "•(define-values (here-dir _name _dir?) (split-path (hash-ref (current-metas) 'here-path)))"
                    "•(define inner (get-doc (build-path here-dir \"inner.rkt\")))"
                    "Inner title: •(get-meta inner 'title). Shared: •(hash-ref (current-metas) 'shared)."))
    (define doc (get-doc outer))
    (check-equal? (document-body doc) '((paragraph "Inner title: Inner. Shared: outer.")))
    (check-equal? (get-meta doc 'title) "Outer")
    (check-false (current-metas))))

(test-case "line breaks and the metas block"
  (with-sources (dir)
    (define path (build-path dir "crlf.rkt"))
    (display-to-file "#lang punct\r\n\r\n---\r\ntitle: CRLF\r\ndraft?: '#t\r\n---\r\n\r\nLine one\r\nline two\r\n" path)
    (define doc (get-doc path))
    (check-equal? (document-body doc) '((paragraph "Line one\nline two")))
    (check-equal? (hash-remove (document-metas doc) 'here-path) (hasheq 'title "CRLF" 'draft? #t))))

(test-case "the time to expand a source is in proportion to its length"
  ;; This source once took about 30 seconds to expand, and a source of half the length took a
  ;; quarter of that: the time grew with the square of the number of expressions and of the
  ;; number of definitions. It now takes about a quarter of a second. The limit is far above
  ;; that so that a slow computer does not fail the test.
  (with-sources (dir)
    (define src
      (apply write-source dir "long.rkt"
             "#lang punct"
             "•(define-element em2)"
             (for/list ([i (in-range 2000)])
               (format "Paragraph ~a has *emphasis* and •em2{custom ~a} text\nwith •em2[#:class \"x\"]{more} words.\n\n•(define v~a ~a)\n"
                       i i i i))))
    (define stx
      (parameterize ([read-accept-reader #t] [read-accept-lang #t])
        (call-with-input-file src (λ (in) (port-count-lines! in) (read-syntax src in)))))
    (define start (current-inexact-milliseconds))
    (parameterize ([current-namespace (make-base-namespace)])
      (void (expand stx)))
    (check-true (< (- (current-inexact-milliseconds) start) 10000))))
