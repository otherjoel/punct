#lang racket/base

;; Tests for the reader's metas block parser

(require punct/private/reader-utils
         racket/port
         rackunit)

;; The metas read from the start of str, and what the reader left unread
(define (read-metas #:tolerant? [tolerant? #f] . lines)
  (define in (open-input-string (apply string-append (map (λ (l) (string-append l "\n")) lines))))
  (port-count-lines! in)
  (define kvs (read-metas-block 'test in #:tolerant? tolerant?))
  (list kvs (port->string in)))

(test-case "a metas block reads as a flat list, last pair first"
  (check-equal? (read-metas "" "---" "title: Hi there" "draft?: '#t" "---" "Body")
                '(('draft? '#t 'title "Hi there") "Body\n")))

(test-case "no metas block"
  (check-equal? (read-metas "Body") '(#f "Body\n"))
  (check-equal? (read-metas #:tolerant? #t "Body") '(#f "Body\n")))

(test-case "a malformed line raises a read error"
  (for ([bad (in-list '("summary: " "no colon here" "tags: '(a b" "empty-datum: '"))])
    (check-exn exn:fail:read?
               (λ () (read-metas "---" "title: Hi" bad "---"))
               bad)))

(test-case "tolerant: malformed lines are skipped, the others kept"
  (check-equal? (read-metas #:tolerant? #t
                            "---"
                            "title: Hi"
                            "summary: "
                            "no colon here"
                            "tags: '(a b"
                            "empty-datum: '"
                            "date: 2026-11-09"
                            "---"
                            "Body")
                '(('date "2026-11-09" 'title "Hi") "Body\n")))

(test-case "a quoted #f is a value, in both modes"
  (for ([tolerant? (in-list '(#f #t))])
    (check-equal? (read-metas #:tolerant? tolerant? "---" "draft?: '#f" "title: Hi" "---")
                  '(('title "Hi" 'draft? '#f) ""))))

(test-case "tolerant: a block with no closing line reads to the end"
  (check-equal? (read-metas #:tolerant? #t "---" "title: Hi" "Some body text")
                '(('title "Hi") "")))

(test-case "invalid UTF-8 in a block does not raise a contract error"
  (for ([tolerant? (in-list '(#f #t))])
    (define in (open-input-bytes #"---\ntitle: \377\376\n---\nBody\n"))
    (check-equal? (read-metas-block 'test in #:tolerant? tolerant?)
                  '('title "��"))
    (check-equal? (port->string in) "Body\n")))
