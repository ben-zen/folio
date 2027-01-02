;; Copyright 2026 Ben Lewis

(define-module (folio parse))

;; investigate module-private exports for most of these
(export
 account-def<?
 account<?
 commodity-def<?
 extract-date
 extract-field
 extract-ledger
 market-price<?
 note<?
 posting<?
 realize-quantity
 sieve-field
 transaction<?
 )

(use-modules (folio  util)
	     (ice-9  match)
	     (ice-9  peg)
	     (ice-9  peg            codegen)
	     (ice-9  textual-ports)
	     (srfi   srfi-1)
	     (srfi   srfi-2)
	     (srfi   srfi-9)
	     (srfi   srfi-19))

(define (extract-field field-name data)
  "Identify the first field in a list with that symbol, then return the value"
  (and-let* ((field (find (lambda (f) (is-a field-name f)) (keyword-flatten (list field-name) data)) ))
    (cadr field)))

(define (sieve-field field-name data)
  "Takes a nested structure of layered fields & extracts only matching fields."
  (let ((pred (if (pair? field-name)
		  is-any
		  is-a))
	(key  (if (pair? field-name)
		  field-name
		  (list field-name))))
    (filter (lambda (x) (pred field-name x))
	    (keyword-flatten key data))))

(define-peg-pattern space none (ignore " "))
(define-peg-pattern fieldsep none (and space (+ space)))
(define-peg-pattern newline none (ignore "\n"))

(define-peg-pattern comment-ident none (ignore ";"))
(define-peg-pattern comment all
  (and
   (* space)
   comment-ident
   (* space)
   (* (and
       (not-followed-by newline)
       peg-any))))

;; yes, the syntax is the same as for a comment. notes are all prelude material
(define-peg-pattern note all
  (and
   (+
    (and
     (* space)
     comment-ident
     (* space)
     (* (and
	 (not-followed-by newline)
	 peg-any))))
   newline))

(define (note<? l r)
  (< (length l) (length r)))

(define-peg-pattern
  text
  body
  (* (and
      (not-followed-by comment-ident)
      (not-followed-by newline)
      (not-followed-by fieldsep)
      peg-any)))

(define-peg-pattern acctsep none (ignore ":"))
(define-peg-pattern
  account-name
  all
  (+
   (and
    (not-followed-by comment-ident)
    (not-followed-by acctsep)
    (not-followed-by newline)
    (not-followed-by fieldsep)
    peg-any)))
(define-peg-pattern
  account
  all
  (and
   (*
    (and
     account-name  ; this is incomplete & needs to address starting spaces.
     (and
      (not-followed-by fieldsep)
      (not-followed-by newline)
      acctsep)))
   account-name)) ;; this is not collected into the same list as the account-names
(define-peg-pattern
  account-def
  all
  (and
   (ignore "account")
   (+ space)
   account
   (? (and
       fieldsep
       comment))
   (? (+ space))))

(define (account<? l r)
  "compare left & right to determine order, based on length & lexicography"
  (let ((left   (map (lambda (n) (cadr n)) (sieve-field 'account-name l)))
	(right  (map (lambda (n) (cadr n)) (sieve-field 'account-name r))))
      (let inner ((x left) (y right))
	(and (not (null? y)) ;; if we are here, and y is null, then x is equal or greater.
	     (or (null? x)   ;; x is shorter in elements
		 (string<? (car x) (car y))
		 (inner (cdr x) (cdr y)))))))
  

(define (account-def<? left right)
  "compare left & right to determine order, based on length & lexicography"
  (account<? (extract-field 'account left) (extract-field 'account right)))

;; ensure evaluation before (define-peg-pattern ...)
(eval-when (expand load eval)
  ;; extension: (is-unicode-char-in-classes? ch classes)
  ;; Sc: Currency symbols. L*: letters.
  (define (is-unicode-commodity-char? ch)
    "Commodities are either alphabetic or currency symbols"
    (memq (char-general-category ch) '(Sc Ll Lm Lo Lt Lu)))

  ;; in extension above, unicode-char takes a list or defaults to alphanumeric
  ;; commodity-symbol would become a PEG pattern.
  (define (compile-unicode-char args accum)
    "accumulate characters as long as they match (is-unicode-commodity-char? )"
    #`(lambda (str len pos)
	(if (and (< pos len)
		 (is-unicode-commodity-char? (string-ref str pos)))
	    #,(case (syntax->datum accum)
		((all)   #`(list (1+ pos) (list 'unicode-char (string (string-ref str pos)))))
		((name)  #`(list (1+ pos) 'unicode-char)) 
		((body)  #`(list (1+ pos) (string (string-ref str pos))))
		((none)  #`(list (1+ pos) '()))
		(else    (error "bad accum" accum)))
	    #f)))

  (add-peg-compiler! 'unicode-char compile-unicode-char))

;; extension: disentangle commodity & currency symbol for future features
(define-peg-pattern
  commodity-symbol
  all
  (+ (unicode-char))) ;; extend with the list of parameters when extended as noted above

(define-peg-pattern
  currency-symbol
  all
  (+ (unicode-char)))

(define-peg-pattern
  commodity-def
  all
  (and
   (ignore "commodity")
   (+ space)
   commodity-symbol
   newline))

(define (commodity-def<? left right)
  (string<? (extract-field 'commodity-symbol left) (extract-field 'commodity-symbol right)))

(define-peg-pattern number body (+ (range #\0 #\9)))
(define-peg-pattern quantity body (and (? "-") number (? (and "." (? number)))))
(define (realize-quantity quantity)
  "Convert quantity into a numeric type." ;; eventually I'll want fixed-point numbers
  (string->number (string-append "#e" quantity)))

(define-peg-string-patterns
  "year <- number
month <- number
day <- number
D <- '-'
date <-- year D month D day")
(define (extract-date ds)
  "Get an SRFI-19 date out of a YYYY-MM-DD date string."
  (string->date ds "~Y-~m-~d"))

(define-peg-string-patterns
  "money-value <-- quantity
commodity-quantity <-- quantity")
(define-peg-pattern money all (and currency-symbol (* space) money-value)) ;; currency needs greater support

(define-peg-pattern
  market-price
  all
  (and
   (ignore "P")
   space
   date
   space
   commodity-symbol
   space
   money
   (? (and fieldsep comment))))

(define (market-price<? left right)
  (or (time<? (date->time-utc (extract-date (extract-field 'date left)))
	       (date->time-utc (extract-date (extract-field 'date right))))
       (string<? (extract-field 'commodity-symbol left)
		 (extract-field 'commodity-symbol right)))) ;; multiple prices for the same commodity on the same date aren't valid, this is presumed to be the closing price.

(define-peg-pattern
  commodity-amount
  body
  (and commodity-quantity
       (+ space)
       commodity-symbol
       (+ space)
       (ignore "@@")
       (+ space)))

(define-peg-pattern
  amount
  all
  (and
   (? commodity-amount)
   money))

(define-peg-pattern
  balancing-row
  all
  (and (* space)
       account
       (? (and fieldsep
	       comment))
       newline))

(define-peg-pattern 
  txn-row
  all
  (and (* space)
       account
       fieldsep
       amount
       (? (and fieldsep
	       comment))
       newline))

(define-peg-pattern payee all text)
;; DATE Payee  ; comment
;;    a1:sa1:ssa1    $xx.yy
;;    a2:sa2:ssa2   $-xx.yy
;;
(define-peg-pattern
  transaction
  all
  (and
   date
   (+ space)
   payee
   (? (and
       fieldsep
       comment))
   newline
  (+ txn-row)
  (? balancing-row)))

;; for the purposes of early implementations, we'll start with date.
;; okay so you're sorting transactions
;; obviously first you sort on date. but there's 24 hours in the day & that's a lot of time in which to
;; make transactions. Next, sort by greatest deposit to asset accounts. If no asset accounts, sort by the
;; largest transaction value, then lexicographically by account names
(define (transaction<? left right)
  (or (time<? (date->time-utc (extract-date (extract-field 'date left)))
	      (date->time-utc (extract-date (extract-field 'date right))))
      #f))

(define-peg-pattern
  posting
  body
  (or
   account-def
   commodity-def
   market-price
   note
   transaction))

(define (posting<? left right)
  "One posting is always before the other by date, otherwise it depends on the type."
  (let ((left-time  (date->time-utc (extract-date (extract-field 'date left))))
	(right-time (date->time-utc (extract-date (extract-field 'date right)))))
    (or (time<? left-time right-time)
      (and (time=? left-time right-time)
	   (match `(,(car left) . ,(car right))
	     ('(transaction .  transaction)  (transaction<? left right))
	     ('(transaction .  market-price) #t)
	     ('(market-price . transaction)  #f)
	     ('(market-price . market-price) (market-price<? left right)))))))

(define-peg-pattern
  ledger
  body
  (* (or posting newline)))

(define (extract-ledger port)
  "Receive a ledger from the port, then build a parse tree."
  (peg:tree (match-pattern ledger (get-string-all port)))
)

