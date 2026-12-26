;; Copyright 2026 Ben Lewis

(define-module (folio print test))
(use-modules (folio parse)
	     (folio print)
	     (folio test resources)
	     (ice-9 peg)
	     (srfi  srfi-19)
	     (srfi  srfi-64))

;; (folio parse) internals
(define account       (@@ (folio parse) account))
(define account-def   (@@ (folio parse) account-def))
(define ledger        (@@ (folio parse) ledger))

;; (folio print) internals
(define acct-name-len (@@ (folio print) acct-name-len))
(define acct-name-max (@@ (folio print) acct-name-max))

(test-begin "acct-name-len tests")

(define test-assets-mmkt     (peg:tree (match-pattern account     *test-assets-mmkt*)))
(define test-assets-mmkt-def (peg:tree (match-pattern account-def *test-assets-mmkt-def*)))

(test-assert "length matches original string (2 level)"
  (eq? (string-length *test-assets-mmkt*)
       (acct-name-len test-assets-mmkt)))

(test-assert "account length is the same for the definition lines (2 level)"
  (eq? (acct-name-len test-assets-mmkt)
       (acct-name-len test-assets-mmkt-def)))

(define test-exp-rental
  (peg:tree (match-pattern account *test-exp-rental*)))
(define test-exp-rental-def
  (peg:tree (match-pattern account-def *test-exp-rental-def*)))
(test-assert "length matches original string (3 level)"
  (eq? (string-length *test-exp-rental*)
       (acct-name-len test-exp-rental)))

(test-assert "account length is the same for the definition lines (3 level)"
  (eq? (acct-name-len test-exp-rental)
       (acct-name-len test-exp-rental-def)))

(define test-ledger (peg:tree (match-pattern ledger *test-ledger*)))

(define max-acct-len (string-length *test-exp-rental*))
(test-eq "the maximum account name length is found by acct-name-max"
  (acct-name-max test-ledger)
  max-acct-len)

(test-end "acct-name-len tests")
