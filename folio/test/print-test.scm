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
(define acct-name-len      (@@ (folio print) acct-name-len))
(define decimal-places     (@@ (folio print) decimal-places))
(define decimal-places-max (@@ (folio print) decimal-places-max))
(define field-length-max   (@@ (folio print) field-length-max))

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

(test-end "acct-name-len tests")

(test-begin "decimal-places tests")
(let ((test-num-no-dec  '(test "5437289"))
      (test-num-3-dec   '(test "123.456"))
      (test-num-neg-dec '(test "-3424.12")))
  (test-eq "a no-decimals number will list zero decimal places"
    (decimal-places test-num-no-dec)
    0)
  (test-eq "a number with 3 decimal places will read correctly"
    (decimal-places test-num-3-dec)
    3)
  (test-eq "a negative number will read correctly"
    (decimal-places test-num-neg-dec)
    2))
(test-end "decimal-places tests")

(test-begin "ledger-searching function tests")
(define test-ledger (peg:tree (match-pattern ledger *test-ledger*)))

(define max-acct-len (string-length *test-exp-rental*))
(define max-cq-len   3) ;; "140"
(define max-csym-len 4) ;; "FAKE"
(define max-mv-len   6) ;; "-27.50"
(test-eq "the maximum account name length is found by (field-length-max 'account ...)"
  (field-length-max 'account test-ledger)
  max-acct-len)
(test-eq "the maximum commodity symbol name length is found by (field-length-max 'commodity-symbol ...)"
  (field-length-max 'commodity-symbol test-ledger)
  max-csym-len)
(test-eq "maximum commodity quantity length is found by (field-length-max 'commodity-quantity ...)"
  (field-length-max 'commodity-quantity test-ledger)
  max-cq-len)
(test-eq "maximum money value length is found by (field-length-max 'money-value ...)"
  (field-length-max 'money-value test-ledger)
  max-mv-len)
(test-eq "maximum decimal places can be found"
  (decimal-places-max 'money-value test-ledger)
  2)
(test-eq "maximum commodity decimal places"
  (decimal-places-max 'commodity-quantity test-ledger)
  0)
(test-end "ledger-searching function tests")
