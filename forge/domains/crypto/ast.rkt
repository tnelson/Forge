#lang racket/base

; Shared CPSA protocol definition AST

(provide (struct-out ast-text)
         (struct-out ast-key)
         (struct-out ast-enc)
         (struct-out ast-cat)
         (struct-out ast-role)
         (struct-out ast-vars)
         (struct-out ast-trace)
         (struct-out ast-event)
         (struct-out ast-listener)
         (struct-out ast-non-orig)
         (struct-out ast-uniq-orig)
         (struct-out ast-maplet)
         (struct-out ast-strand)
         decl-terms)

(struct ast-text (value) #:transparent)
(struct ast-key (value wrap) #:transparent)
(struct ast-enc (values key) #:transparent)
(struct ast-cat (values) #:transparent)
(struct ast-role (rname vars trace declarations) #:transparent)
(struct ast-vars (assoc-decls) #:transparent)
(struct ast-trace (events) #:transparent)
(struct ast-event (origstx type contents) #:transparent)
(struct ast-listener (values) #:transparent)
(struct ast-non-orig (data) #:transparent)
(struct ast-uniq-orig (data) #:transparent)
(struct ast-maplet (var value) #:transparent)
(struct ast-strand (role height maplets) #:transparent)

; The terms of a non-orig or uniq-orig declaration
(define (decl-terms d)
  (if (ast-non-orig? d) (ast-non-orig-data d) (ast-uniq-orig-data d)))
