#! /usr/bin/guile -s
!#
;; Copyright 2026 Ben Lewis

(add-to-load-path
 (dirname (or (current-filename)
	      (and=> (current-load-port) port-filename)
	      (getcwd))))

(define-module (test print-test))
(use-modules (folio parse)
	     (folio print)
	     (ice-9 peg)
	     (srfi  srfi-19)
	     (srfi  srfi-64)
	     (test  resources))

;; (folio parse) internals
(define account       (@@ (folio parse) account))
(define account-def   (@@ (folio parse) account-def))
(define ledger        (@@ (folio parse) ledger))
(define transaction   (@@ (folio parse) transaction))
(define txn-row       (@@ (folio parse) txn-row))

;; (folio print) internals
(define acct-name-len      (@@ (folio print) acct-name-len))
(define assemble-params    (@@ (folio print) assemble-params))
(define decimal-places     (@@ (folio print) decimal-places))
(define decimal-places-max (@@ (folio print) decimal-places-max))
(define field-length-max   (@@ (folio print) field-length-max))
(define write-txn          (@@ (folio print) write-txn))
(define write-txn-line     (@@ (folio print) write-txn-line))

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
  (test-equal "a no-decimals number will list zero decimal places"
    (decimal-places test-num-no-dec)
    '(7 . 0))
  (test-equal "a number with 3 decimal places will read correctly"
    (decimal-places test-num-3-dec)
    '(3 . 3))
  (test-equal "a negative number will read correctly"
    (decimal-places test-num-neg-dec)
    '(5 . 2)))
(test-end "decimal-places tests")

(define test-ledger        (peg:tree (match-pattern ledger *test-ledger*)))
(define test-ledger-params (assemble-params test-ledger))

(test-begin "ledger-searching function tests")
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
(test-equal "maximum decimal places can be found"
  (cons 4 2)
  (decimal-places-max 'money-value test-ledger))
(test-equal "maximum commodity decimal places"
  (cons 3 0)
  (decimal-places-max 'commodity-quantity test-ledger))

(test-eq "'account-name-max matches the expected one"
  max-acct-len
  (assq-ref test-ledger-params 'account-name-max))
(test-equal "'commodity-quantity-max matches its expected value"
  '(3 . 0)
  (assq-ref test-ledger-params 'commodity-quantity-max))
(test-eq "'commodity-symbol-max matches its expected value"
  max-csym-len
  (assq-ref test-ledger-params 'commodity-symbol-max))
(test-equal "'money-value-max matches its expected value"
  '(4 . 2)
  (assq-ref test-ledger-params 'money-value-max))
(test-eq "'money-value-max-length = 7"
  7
  (assq-ref test-ledger-params 'money-value-max-length))
(test-end "ledger-searching function tests")

(define test-txn-row (peg:tree (match-pattern txn-row     *test-txn-row*)))
(define test-txn     (peg:tree (match-pattern transaction *test-txn*)))
(test-begin "transaction printing")

(define example-printed-row "    expenses:groceries                       $  28.00\n")
(test-equal "for test-ledger, test-txn-row prints as expected"
  example-printed-row
  (write-txn-line #f test-txn-row test-ledger-params))

(define example-printed-txn "2025-07-18  Grocery store
    expenses:groceries                       $  28.00
    liabilities:credit card                  $ -28.00\n\n")
(test-equal "test-txn prints to format"
  example-printed-txn
  (call-with-output-string (lambda (out) (write-txn out test-txn test-ledger-params))))

(test-end "transaction printing")
