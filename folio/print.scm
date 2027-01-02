;; Copyright 2026 Ben Lewis

(define-module (folio print))
(use-modules (folio parse)
	     (folio util)     ;; is-a,
	     (ice-9 format)
	     (ice-9 match)
	     (ice-9 peg)
	     (srfi  srfi-1)   ;; map, partition, etc.
	     (srfi  srfi-2)   ;; and-let*
	     (srfi  srfi-8)   ;; receive
 )
(export
 ledger-sections
 section-symbols
 prepare-ledger
 write-ledger)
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
    (note           . ,note<?)
    (market-price   . ,market-price<?)
    (transaction    . ,transaction<?)))

(define section-symbols (map (lambda (c) (car c)) ledger-sections))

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

(define (decimal-field-width metric)
  "computes the overall character width of a given decimal field metric"
  (+ (car metric) (cdr metric) 1))

(define (decimal-field-places metric)
  "returns the places after the decimal point on a given field metric"
  (cdr metric))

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

(define (write-account-def port account-def . _)
  (let ((account-name (assemble-account-name account-def)))
    (format port "account  ~a\n" account-name)))

(define (write-currency-def port currency-def . _)
  (let ((currency-symbol (extract-field 'currency-symbol currency-def)))
    (format port "commodity  ~a\n" currency-symbol)))

(define (write-commodity-def port commodity-def . _)
  (let ((commodity-symbol (extract-field 'commodity-symbol commodity-def)))
    (format port "commodity  ~a\n" commodity-symbol)))

(define (write-note port note . _)
  (let ((comment (extract-field 'note note)))
    (format port "; ~a\n" comment)))

(define (write-market-price port market-price params)
  "writes a market price"
  (let ((date     (extract-field 'date             market-price))
	(symbol   (extract-field 'commodity-symbol market-price))
	(currency (extract-field 'currency-symbol  market-price))
	(price    (extract-field 'money-value      market-price)))
    (format port "P ~a ~va ~a~a"
	    date
	    (assq-ref params 'commodity-symbol-max)
	    symbol
	    currency
	    price)))

;; needs to handle divergent formatting for lines with commodities & lines without
(define (write-txn-line port line params)
  "Formats a transaction line"
  (let* ((account-name    (assemble-account-name line))
	 (commodity-text  (and-let*
			      ((commodity-quantity (extract-field 'commodity-quantity line))
			       (commodity-symbol   (extract-field 'commodity-symbol   line))
			       (quantity-metric    (assq-ref      params              'commodity-quantity-max)))
			    (format #f "~v,vf ~va"
				    (decimal-field-width  quantity-metric)
				    (decimal-field-places quantity-metric)
				    (realize-quantity     commodity-quantity)
				    (assq-ref params      'commodity-symbol-max)
				    commodity-symbol)))
	 (money-text      (and-let*
			      ((currency-symbol    (extract-field 'currency-symbol    line))
			       (money-value        (extract-field 'money-value        line))
			       (metric             (assq-ref      params              'money-value-max)))
			    (format #f "~a~v,vf"
				    currency-symbol
				    (decimal-field-width  metric)
				    (decimal-field-places metric)
				    (realize-quantity     money-value))))
	 )
    ;; (format #t "account-name:\t~a-\ncommodity-text:\t~a\nmoney-text:\t~a\n" account-name commodity-text money-text)
    ;; "    " account-name (padding?) "  " (commodity-text | (+ 'commodity-quantity-max 'commodity-symbol-max 1)) " @@ " money-text ;(& comment, eventually)
    (format port "    ~va  ~a~a~a\n"
	    (assq-ref params 'account-name-max)
	    account-name
	    (if commodity-text
		commodity-text
		(make-string (+ (decimal-field-width (assq-ref params 'commodity-quantity-max)) (assq-ref params 'commodity-symbol-max) 1) #\space))
	    (cond
	     ((and
	       commodity-text
	       money-text)                                        " @@ ")
	     ((and
	       money-text
	       (not
		(zero? (assq-ref params 'commodity-symbol-max)))) "    ") ; needed a line that just identifies
	     (else                                                ""))
	    (if money-text
		money-text
		""))))

(define (write-txn port txn params)
  "prints a whole transaction"
  (let ((date  (extract-field 'date    txn))
	(payee (extract-field 'payee   txn))
	(rows  (sieve-field   '(txn-row
				balancing-row) txn)))
    (format port "~a  ~a\n" date payee)
    (map (lambda (r) (write-txn-line port r params)) rows)
    (display "\n" port)))

(define (write-posting port posting params)
  (match (car posting)
    ('market-price (write-market-price port posting params))
    ('transaction  (write-txn          port posting params))))

;; taken from Olin Shivers' version from '98, now incorporated into SRFI-132
(define (list-merge <? a b)
  (cond
   ((not (pair? a)) b)
   ((not (pair? b)) a)
   (else (let loop ((x (car a)) (a a)  ;; keep the "a" list
		    (y (car b)) (b b)) ;; keep the "b" list
	   (if (<? y x)
	       (let ((b (cdr b)))
		 (if (pair? b)
		     (cons y (loop x a (car b) b))
		     (cons y a)))
	       (let ((a (cdr a)))
		 (if (pair? a)
		     (cons x (loop (car a) a y b))
		     (cons x b))))))))

(define (write-section port section params)
  (let ((writer (match (car section)
		  ('account-def   write-account-def)
		  ('commodity-def write-commodity-def)
		  ('note          write-note)
		  ('postings      write-posting))))
    (and (not (null? (cdr section)))
	 (format port "; ~a\n" (car section))
	 (map (lambda (x)
		(writer port x params)) (cdr section)))))

;; group prelude as alist
;; merge postings in temporal order
(define (write-ledger port l)
  "Writes a ledger document in standard layout"
  (let* ((ledger       (prepare-ledger      l))
	 (params       (assemble-params     ledger))
	 (accounts     (assq 'account-def   ledger))
	 (commodities  (assq 'commodity-def ledger))
	 (notes        (assq 'note          ledger))
	 (postings     (cons 'postings      (list-merge posting<? (cdr (assq 'transaction ledger)) (cdr (assq 'market-price ledger))))))
    (write-section port accounts    params)
    (write-section port commodities params)
    (write-section port notes       params)
    (write-section port postings    params)
    (display "\n" port)))
