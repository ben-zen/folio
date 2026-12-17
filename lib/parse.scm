;; Copyright 2026 Ben Lewis

(use-modules (ice-9 peg))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-9))
(use-modules (srfi srfi-19))

(define (extract-field field-name) (find (lambda (field) (and (pair? field) (eq? (car field) field-name)))))

(define-peg-pattern space none (ignore " "))
(define-peg-pattern fieldsep none (and space (+ space)))
(define-peg-pattern newline none (ignore "\n"))

(define-peg-pattern comment-ident none (ignore ";"))
(define-peg-pattern comment all
  (and
   (* space)
   comment-ident
   (* (and
       (not-followed-by newline)
       peg-any))))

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
  (*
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
       comment))))

(define-peg-pattern number body (+ (range #\0 #\9)))
(define-peg-pattern quantity all (and (? "-") number (? (and "." number))))
(define-peg-string-patterns
  "year <- number
month <- number
day <- number
D <- '-'
date <-- year D month D day")
(define (extract-date ds)
  "Get an SRFI-19 date out of a YYYY-MM-DD date string."
  (string->date ds "~Y-~m-~d"))

(define-peg-pattern money all (and "$" (* space) quantity)) ;; currency needs greater support
(define-peg-pattern symbol all (+ (or (range #\A #\Z) (range #\a #\z))))

(define-peg-pattern
  market-price
  all
  (and
   (ignore "P")
   space
   date
   space
   symbol
   space
   money
   (? (and fieldsep comment))))

(define-peg-pattern
  amount
  all
  (and
   (? (and
       quantity
       (+ space)
       symbol
       (+ space)
       (ignore "@@")
       (+ space)))
   money))


 (define-peg-pattern 
   txn-row
   body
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
   (+ txn-row)))

(define-peg-pattern
  posting
  body
  (or
   account-def
   market-price
   transaction))

(define-peg-pattern
  ledger
  all
  (and (* (or posting newline))))
