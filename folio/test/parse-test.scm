;; Copyright 2026 Ben Lewis

;; ensure load path is updated at file load time, as the file path is available at that time!
;; this, uh, doesn't work. Not sure yet why.
;; (eval-when (load) (let ((this-file (or (current-filename) (and=> (current-load-port) port-filename)))) (add-to-load-path (dirname this-file)) ))

(define-module (folio parse test))
(use-modules (folio parse)
	     (ice-9 peg)
	     (srfi  srfi-19)
	     (srfi  srfi-64))

(define account        (@@ (folio parse) account))
(define account-def    (@@ (folio parse) account-def))
(define amount         (@@ (folio parse) amount))
(define comment        (@@ (folio parse) comment))
(define commodity-def  (@@ (folio parse) commodity-def))
(define date           (@@ (folio parse) date))
(define ledger         (@@ (folio parse) ledger))
(define market-price   (@@ (folio parse) market-price))
(define money          (@@ (folio parse) money))
(define posting        (@@ (folio parse) posting))
(define transaction    (@@ (folio parse) transaction))

(test-begin "account tests")
(define *test-account-assets-short* "assets")
(define *test-account-assets-long*  "assets:checking")
(define *test-account-equity*       "equity")
(define *test-account-equity-open*  "equity:opening-closing")
(define test-account-assets-short  (peg:tree (match-pattern account *test-account-assets-short*)))
(define test-account-assets-long   (peg:tree (match-pattern account *test-account-assets-long*)))
(define test-account-equity        (peg:tree (match-pattern account *test-account-equity*)))
(define test-account-equity-open   (peg:tree (match-pattern account *test-account-equity-open*)))


(define *test-account* "expenses:travel:rental car")
(define test-account
  (peg:tree (match-pattern account *test-account*)))
(test-assert "the account directive parses *test-account*" test-account)

(define *test-account-def* "account    assets:money market")
(define test-account-def
  (peg:tree (match-pattern account-def *test-account-def*)))
(test-assert "the account-def directive matches *test-account-def*" test-account-def)


(test-assert "lexicographical sorting on letters works" (account<? test-account-assets-short test-account-equity))
(test-assert "an account is shorter than a subaccount of that account" (account<? test-account-equity test-account-equity-open))

(test-end "account tests")

(test-begin "commodity tests")

(define *test-commodity-def-eur* "commodity EUR\n")
(define *test-commodity-def-cad* "commodity CAD\n")

(define *test-commodity-def* "commodity $\n")
(define test-commodity-def
  (peg:tree (match-pattern commodity-def *test-commodity-def*)))
(define test-commodity-def-cad (peg:tree (match-pattern commodity-def *test-commodity-def-cad*)))
(define test-commodity-def-eur (peg:tree (match-pattern commodity-def *test-commodity-def-eur*)))
(test-assert "the commodity-def directive parses *test-commodity-def*" test-commodity-def)

(test-assert "commodity definitions are comparable" (commodity-def<? test-commodity-def test-commodity-def-eur))

(test-end "commodity tests")

(test-begin "transaction parsing tests")
(define *test-comment* "; comment")
(define test-comment
  (peg:tree (match-pattern comment *test-comment*)))
(test-assert "a comment with only whitespace before it passes" test-comment)

(define *test-money* "$  -300.15")
(define test-money
  (peg:tree (match-pattern money *test-money*)))
(test-assert "the money directive parses *test-money*" test-money)

(define test-amount-money
  (peg:tree (match-pattern amount *test-money*)))
(test-assert "the amount directive parses *test-money*" test-amount-money)

(define *test-amount-shares* "140 FAKE @@ $27.00")
(define test-amount-shares
  (peg:tree (match-pattern amount *test-amount-shares*)))
(test-assert "the amount directive parses *test-amount-shares*" test-amount-shares)

(define *test-date* "2026-10-07")
(define test-date
  (peg:tree (match-pattern date *test-date*)))
(test-assert "the date directive parses *test-date*" test-date)

(define date-test-date (extract-date *test-date*))
(test-assert "the year is 2026" (eq? 2026 (date-year date-test-date)))
(test-assert "the month is october" (eq? 10 (date-month date-test-date)))
(test-assert "the day is the 7th" (eq? 7 (date-day date-test-date)))

(define *test-mkt-price-alt* "P 2026-10-12 ALT $31.14")
(define *test-mkt-price-xlt* "P 2026-10-12 XLT $14.31")
(define *test-mkt-price* "P 2026-12-28 FAKE $0.01")
(define test-mkt-price
  (peg:tree (match-pattern market-price *test-mkt-price*)))
(define test-mkt-price-alt
  (peg:tree (match-pattern market-price *test-mkt-price-alt*)))
(define test-mkt-price-xlt
  (peg:tree (match-pattern market-price *test-mkt-price-xlt*)))
(define test-mkt-price-posting
  (peg:tree (match-pattern posting *test-mkt-price*)))
(test-assert "the market-price directive parses *test-mkt-price*" test-mkt-price)
(test-assert "two market-prices on the same date are ordered by their symbols" (market-price<? test-mkt-price-alt test-mkt-price-xlt))
(test-assert "the posting directive parses *test-mkt-price*" test-mkt-price-posting)

(define *test-txn*
  "2026-12-14 Dunn Bros Coffee
    expenses:food:coffee       $6.50
    liabilities:credit card   $-6.50
")
(define test-txn
  (peg:tree (match-pattern transaction *test-txn*)))
(test-assert "the transaction directive parses *test-txn*" test-txn)

(define *test-txn2*
  "2025-07-18 Grocery store
    expenses:groceries        $28
    liabilities:credit card  $-28
")
(define test-txn2 (peg:tree (match-pattern transaction *test-txn2*)))

(test-assert "dates sort transacations" (transaction<? test-txn2 test-txn))

(define *test-ledger*
  "account expenses:groceries

2025-07-18 Coffee roaster  ; good local coffee
    expenses:groceries        $16
    liabilities:credit card  $-16

2025-07-18 Grocery store
    expenses:groceries        $28
    liabilities:credit card  $-28

2025-07-19 Stock trade
    assets:investments  140 FAKE @@ $27.00
    expenses:investing fees          $0.50
    assets:checking                $-27.50

P 2026-12-04 FAKE $13.37

2025-07-14 Renting a sedan
    expenses:travel:rental car   $800
    liabilities:credit card     $-800

")

(define test-ledger
  (peg:tree (match-pattern ledger *test-ledger*)))
(test-assert "the ledger directive parses *test-ledger*" test-ledger)
(test-end "transaction parsing tests")
