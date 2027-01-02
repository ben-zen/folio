;; Copyright 2026 Ben Lewis

(define-module (folio util))

(export
 is-a
 is-any)

(define (is-a token param)
  "Check that param is a pair with 'token in its head position"
  (and (pair? param) (eq? (car param) token)))

(define (is-any tokens param)
  "Check param is a pair, and that any of tokens is in its head position"
  (and (pair? param) (memq (car param) tokens)))
