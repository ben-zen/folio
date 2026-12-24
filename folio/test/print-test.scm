;; Copyright 2026 Ben Lewis

(define-module (folio print test))
(use-modules (folio parse)
	     (folio print)      ;; account-def-less? should be in parse.
	     (srfi  srfi-19)
	     (srfi  srfi-64))

(define account-def       (@@ (folio parse) account-def))
(define account-def-less? (@@ (folio print) account-def-less?))
; (define account-less?     (@@ (folio print) account-less?) ;; this will exist separately eventually to support transaction rows

(test-begin "account-def-less? tests")
(define *test-account-assets-short* "account assets")
(define *test-account-assets-long*  "account assets:checking")
(define *test-account-equity*       "account equity")
(define *test-account-equity-open*  "account equity:opening-closing")
(define test-account-assets-short  (peg:tree (match-pattern account-def *test-account-assets-short*)))
(define test-account-assets-long   (peg:tree (match-pattern account-def *test-account-assets-long*)))
(define test-account-equity        (peg:tree (match-pattern account-def *test-account-equity*)))
(define test-account-equity-open   (peg:tree (match-pattern account-def *test-account-equity-open*)))

(test-assert "lexicographical matching on letters works" (account-def-less? test-account-assets-short test-account-equity))
(test-assert "an account is shorter than a subaccount of that account" (account-def-less? test-account-equity test-account-equity-open))

(test-end "account-def-less? tests")
