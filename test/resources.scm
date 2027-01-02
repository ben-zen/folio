;; Copyright 2026 Ben Lewis

(define-module (test resources))

(export
 *test-assets-mmkt*
 *test-assets-mmkt-def*
 *test-exp-rental*
 *test-exp-rental-def*
 *test-ledger*
 *test-liab-cc*
 *test-liab-cc-def*
 *test-mkt-price*
 *test-note-close*
 *test-note-one-line*
 *test-note-some-lines*
 *test-txn*
 *test-txn-row*
 )

(define *test-assets-mmkt*     "assets:money market")
(define *test-assets-mmkt-def* "account    assets:money market")
(define *test-exp-rental*      "expenses:travel:rental car")
(define *test-exp-rental-def*  "account expenses:travel:rental car")
(define *test-liab-cc*         "liabilities:credit card")
(define *test-liab-cc-def*     "account liabilities:credit card")

(define *test-note-one-line*   "; This is a one-line note.\n\n")
(define *test-note-some-lines* "; here's a note on a few lines.
; it will also allow for spaces,
   ; see??\n\n")
(define *test-note-close*      "; here's a note next to another declaration.
account  assets:money market\n")

(define *test-txn-row*         "    expenses:groceries  $28\n")

(define *test-txn*
  "2025-07-18  Grocery store
    expenses:groceries   $28
    liabilities:credit card  $-28
")

(define *test-mkt-price*       "P 2026-12-04 FAKE $13.37")

(define *test-ledger*
  "account  expenses:groceries
account  assets:money market
account  liabilities:credit card

2025-07-18  Coffee roaster  ; good local coffee
    expenses:groceries        $16
    liabilities:credit card  $-16

2025-07-18  Grocery store
    expenses:groceries        $28
    liabilities:credit card  $-28

2025-07-19  Stock trade
    assets:investments  140 FAKE @@ $27.00
    expenses:investing fees          $0.50
    assets:checking                $-27.50

P 2026-12-04 FAKE $13.37

2025-07-14  Renting a sedan
    expenses:travel:rental car   $800
    liabilities:credit card     $-800

")
