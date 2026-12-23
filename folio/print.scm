;; Copyright 2026 Ben Lewis

(define-module (folio print))
(use-modules (folio parse)
	     (srfi  srfi-1)   ;; sort, partition, etc.
	     (srfi  srfi-8)   ;; receive
	     ;;(srfi  srfi-95)  ;; sort-merge
 )

;; filter prelude from postings, then filter categories of prelude while sorting
;; postings by date.

(define (is-prelude? elem)
  "Checks if a list element is a pair & if it is a prelude element."
  (and (pair? elem)
       (memq (car elem) '(account-def commodity-def))))


(define (partition-list list partitions)
  "Split list into an association list with keys in the list `partitions`, and values checked by `op`"
  (let loop ((rest list) (parts partitions) (acc '()))
    (if (null? parts)
	(reverse (cons (cons '() rest) acc))
	(receive (these others) (partition rest (lambda (item) (and (pair? item) (eq? (car item) (car parts)))))
	  (loop others (cdr parts) (cons (cons (car parts) these) acc))))))

(define ledger-sections
  '((account-def    . account-def<?)
    (commodity-def  . commodity-def<?)
    (market-price   . market-price<?)
    (transaction    . transaction<?)))

(define section-symbols (map (lambda (c) (car c)) ledger-sections))


(define (prepare-ledger ledger)
  "Divides & sorts ledger sections"
  ;; (let ;((parts (partition-list ledger '(account-def commodity-def market-price transaction))))
  ;; sort each of the parts
  ;; - just don't sort the list of leftovers, they do not have a defined sort order!
  ;; - consider how to find a sort function here. 
  ;; group prelude as alist
  ;; merge postings in temporal order
  ;; return each as a list value (consider retaining an association-list for prelude)
  ;; sort ledger sections using (assq-ref ledger-sections sym) to look up the section
					; )
  )

(define (write-ledger ledger path)
  "Writes a ledger document in standard layout"
  )
