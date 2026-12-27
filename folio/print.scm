;; Copyright 2026 Ben Lewis

(define-module (folio print))
(use-modules (folio parse)
	     (folio util)     ;; is-a,
	     (ice-9 peg)
	     (srfi  srfi-1)   ;; map, partition, etc.
	     (srfi  srfi-8)   ;; receive
 )
(export
 ledger-sections
 section-symbols
 prepare-ledger)
;; filter prelude from postings, then filter categories of prelude while sorting
;; postings by date.

(define (is-prelude? elem)
  "Checks if a list element is a pair & if it is a prelude element."
  (and (pair? elem)
       (memq (car elem) '(account-def commodity-def))))


(define (partition-list list partitions)
  "Split list into an association list with keys in the list `partitions`, and values checked by `op`"
  (let loop ((rest list) (parts partitions) (acc '()))
    (if (pair? parts)
	(let ((part-name   (car parts))
	      (other-parts (cdr parts)))
	    (receive (these others) (partition (lambda (item) (is-a part-name item)) rest)
	      (loop others other-parts (cons (cons part-name these) acc))))
	(reverse (cons (cons '() rest) acc)))))

(define ledger-sections
  `((account-def    . ,account-def<?)
    (commodity-def  . ,commodity-def<?)
    (market-price   . ,market-price<?)
    (transaction    . ,transaction<?)))

(define section-symbols (map (lambda (c) (car c)) ledger-sections))

(define (print-account-def port acct-def)
  "write an account-def line"
  ;()
  )

;; we'll need to figure out a few points before writing this file back out
;; - longest account name
;; - longest quantity
;; - position of the quantity decimal point, if it exists
;; - longest symbol name
;; - longest monetary amount
;; - monetary decimal point, if it exists
;; - currency symbols & positions
;; - comments ???
;;
;; the goal is to align the following over the whole document:
;; 2026-07-13  Safeway
;;    expenses:groceries       $   38.14
;;    liabilities:credit card  $  -38.14

;; ... or at least the day? accounts would apply to all accounts, though.

(define (acct-name-len account)
  "pulls the account name length when written in colon-separated format"
  ;; works on parse-formatted accounts in this format.
  (let* ((acct-names (map (lambda (p) (cadr p))
			  (sieve-field 'account-name account)))
	 (name-count (length acct-names)))
    ;; I assume `apply` is good enough here,
    (apply + (1- name-count) (map (lambda (p) (string-length p)) acct-names))))

(define (shallow-field-len sym)
  "extracts a commodity symbol's length"
  (string-length (cadr sym)))

(define field-length-fns
  `((account            . ,acct-name-len)
    (commodity-quantity . ,shallow-field-len)
    (commodity-symbol   . ,shallow-field-len)
    (money-value        . ,shallow-field-len)))

(define (field-length-max field ledger)
  "finds the longest account name in the ledger"
  (let next ((rem     (map (assq-ref field-length-fns field) (sieve-field field ledger)))
	     (longest 0))
    (if (null? rem)
	longest
	(next (cdr rem) (max longest (car rem))))))

(define (decimal-places value)
  "Find the number of places the provided value has."
  (let* ((val      (cadr value))
	 (val-len  (string-length val))
	 (dp-index (string-rindex val #\.)))
    (if dp-index
	(cons dp-index (- val-len dp-index 1))
	(cons val-len  0))))

;; note that this is an alternate implementation of field-length-max & may result in an extension of the above
;; this is being used to identify the shape of a given numerical field
(define (decimal-places-max field ledger)
  "finds the largest post-decimal length of a field in the ledger"
  (let next ((rem      (sieve-field field ledger))
	     (max-lens '(0 . 0)))
    (if (null? rem)
	max-lens
	(let ((lengths (decimal-places (car rem))))
	  (next (cdr rem)
		(cons (max (car max-lens) (car lengths))
		      (max (cdr max-lens) (cdr lengths))))))))

(define formatting-params
  `((account-name-max       . ,(lambda (l) (field-length-max   'account            l)))
    (commodity-quantity-max . ,(lambda (l) (decimal-places-max 'commodity-quantity l)))
    (commodity-symbol-max   . ,(lambda (l) (field-length-max   'commodity-symbol   l)))
    (money-value-max        . ,(lambda (l) (decimal-places-max 'money-value        l)))))

(define (assemble-params ledger)
  "evaluates the parameters for a ledger"
  (let*
      ((param-list (map
		    (lambda (p)
		      (let ((param (car p))
			    (pfunc (cdr p)))
			(cons param
			      (pfunc ledger))))
		    formatting-params))
       (commodity-quantity-max (assq-ref param-list 'commodity-quantity-max))
       (money-value-max (assq-ref param-list 'money-value-max)))
    (set! param-list
	  (acons 'commodity-quantity-max-length
		 (if (or (not (zero? (car commodity-quantity-max))) (not (zero? (cdr commodity-quantity-max))))
		     (+ (car commodity-quantity-max) (cdr commodity-quantity-max) 1)
		     0)
		 param-list))
    (set! param-list
	  (acons 'money-value-max-length
		 (if (or (not (zero? (car money-value-max))) (not (zero? (cdr money-value-max))))
		     (+ (car money-value-max) (cdr money-value-max) 1)
		     0)
		 param-list))
    param-list))

(define (prepare-ledger ledger)
  "Divides & sorts ledger sections"
  (let ((parts (partition-list ledger section-symbols)))
    (let loop ((rest parts) (acc '()))
      (if (null? rest)
	  (reverse acc)
	  (loop (cdr rest)
		(let* ((sec  (car rest)) ;; ( sym . elems ... )
		       (less (assq-ref ledger-sections (car sec))))
		  (cons ;; return an alist of ledger sections, sorted
		   (cons (car sec)
			 (if less
			     (sort-list (cdr sec) (lambda (l r) (less l r)))
			     (cdr sec)))
		   acc)))))))

(define (assemble-account-name bag)
  (let ((account-vals (map (lambda (a) (cadr a)) (sieve-field 'account-name bag))))
    (string-join account-vals ":")))

(define (write-account-def port account-def)
  (let ((account-name (assemble-account-name account-def)))
    (format port "account  ~a\n" account-name)))

(define (write-currency-def port currency-def)
  (let ((currency-symbol (cadr (extract-field 'currency-symbol currency-def))))
    (format port "commodity  ~a\n" currency-symbol)))

;; needs to handle divergent formatting for lines with commodities & lines without
#;(define (write-txn-line port line params)
  "Formats a transaction line"
  (let* ((account            (assemble-account-name line))
	 (commodity-text     (if (extract-field 'commodity-quantity line)
				 (format #f "~vf ~s" (assq-ref params 'commodity-quantity-max) commodity-quantity commodity-symbol)))
 	 (commodity-quantity (realize-quantity      (cadr (extract-field 'commodity-quantity line))))
	 (commodity-symbol   (cadr (extract-field 'commodity-symbol line)))
	 (money-value        (realize-quantity      (cadr (extract-field 'money-value        line))))
	 (commodity-text     )
	 (value-field        (if commodity)))
    ;; account-name-max account commodity-quantity-max commodity-quantity commodity-symbol-max commodity-symbol @@ currency-symbol money-value-max money-value ;
    (format port "    ~va  ~va ~va "
	    (assq-ref params 'account-name-max)
	    account
	    (assq-ref params 'commodity-quantity-max)
	    )
    ))

;; group prelude as alist
;; merge postings in temporal order
(define (write-ledger ledger path)
  "Writes a ledger document in standard layout"
					;(call-with-output-file path (lambda (port)))
  )
