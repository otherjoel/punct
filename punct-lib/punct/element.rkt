#lang racket/base

(require punct/private/element-base
         punct/private/element-function
         punct/private/element-match)

(provide default-element-function
         define-element
         element
         element?
         attr?
         element-parts
         make-element
         element-tag
         element-attrs
         element-children
         element-map
         element-find
         element-find*
         ref-attr
         set-attr
         remove-attr)
