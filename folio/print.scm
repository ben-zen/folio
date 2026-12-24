;; Copyright 2026 Ben Lewis

(define-module (folio print))
(use-modules (folio parse)
	     (folio util)     ;; is-a,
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
  '((account-def    . account-def<?)
    (commodity-def  . commodity-def<?)
    (market-price   . market-price<?)
    (transaction    . transaction<?)))

(define section-symbols (map (lambda (c) (car c)) ledger-sections))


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


  ;; group prelude as alist
  ;; merge postings in temporal order
(define (write-ledger ledger path)
  "Writes a ledger document in standard layout"
  )
