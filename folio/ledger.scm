;; Copyright 2026 Ben Lewis

(define-module (folio ledger))

(export
 
 )

(use-modules (ice-9  textual-ports)
	     (srfi   srfi-9) ;; srfi-9: records
	     (folio  parse))

(define (is-a token param)
  "Check that param is a pair with 'token in its head position"
  (and (pair? param) (eq? (car param) token)))

;;; prelude

(define-record-type
    commodity
  (make-commodity symbol presentation?)
  commodity?
  (symbol        commodity-symbol)
  (presentation?  commodity-presentation))

;; commodity ... list?

;; an account is composed of an ordered list of names; the full set of accounts in a ledger forms a tree of nested accounts, and each directive declares an account as a path through that tree.
;; the more efficient approach would be an actual syntactic tree; see the to-do below 
(define-record-type
    account
  (make-account account-names)
  account?
  (names account-names))

;; (to-do account-map)
;; take the semantic tree described by account directives, and build the actual tree of accounts with it.

;; lists for the time being
(define commodities ())
(define accounts ())

(define (extract-account in)
  "Validate account structure & read in"
  (if (and (is-a 'account in) (cdr in))
      (make-account (cdr in))
      #f))

(define (extract-commodity in)
  "Validate commodity structure, then compose into a commodity prelude object"
  (if (is-a 'commodity in)
      (make-commodity (parse:extract-field 'symbol)  (parse:extract-field 'presentation))
      #f))

;;; postings

;; market price
(define-record-type market-price
  (make-market-price date symbol currency-symbol price)
  market-price?
  (date             market-price-date)
  (symbol           market-price-symbol) ;; stock ticker symbol or other commodity name. Commodities will become a reified type eventually.
  (currency-symbol  market-price-currency)
  (price            market-price-price))

;; transaction
(define-record-type txn-commodity
  (make-txn-commodity quantity symbol)
  txn-commodity?
  (quantity txn-commodity-quantity)
  (symbol   txn-commodity-symbol))

(define-record-type txn-line
  (make-txn-line account commodity? currency value)
  txn-line?
  (account     txn-line-account)
  (commodity?  txn-line-commodity?)
  (currency    txn-line-currency)
  (value       txn-line-value))

(define-record-type transaction
  (make-transaction date payee comment? lines)
  transaction?
  (date      transaction-date)
  (payee     transaction-payee)
  (comment?  transaction-comment?)
  (lines     transaction-lines))

;; future goal, once this turns into more than a ledger formatter:
;; transactions are stored in a three-level map, indexed by year, month, then day before reaching the list of that day's transactions
;; note that they will both present the date as a tree & have it as a field

