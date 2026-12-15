(use-modules (ice-9 peg))

(define *test-ledger*
  "2025-07-18 Coffee roaster  ; good local coffee
    expenses:groceries        $16
    liabilities:credit card  $-16

2025-07-18 Grocery store
    expenses:groceries        $28
    liabilities:credit card  $-28

2025-07-19 Stock trade
    assets:investments  140 FAKE @@ $27.00
    expenses:investing fees          $0.50
    assets:checking                $-27.50

2025-07-14 Renting a sedan
    expenses:travel:rental car   $800
    liabilities:credit card     $-800

")

(define *test-account* "expenses:travel:rental car")

(define-peg-pattern space none " ")
(define-peg-pattern fieldsep none (and "  " (* space)))
(define-peg-pattern newline none (or "\r\n" "\n"))
(define-peg-pattern acctsep none ":")
(define-peg-pattern comment-ident none ";")
(define-peg-pattern
  text
  body
  (and
   (not-followed-by comment-ident)
   (not-followed-by newline)
   (not-followed-by fieldsep)
   peg-any))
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
     account-name
     (and
      (not-followed-by fieldsep)
      (not-followed-by newline)
      acctsep)))
   account-name ;; this is not collected into the same list as the account-names above.
   (or fieldsep newline (not-followed-by peg-any)))) ; this is incomplete & needs to address starting spaces.

(define-peg-pattern number body (+ (range #\0 #\9)))
(define-peg-pattern quantity all (and (? "-") number (? (and "." number))))
(define-peg-string-patterns
  "year <-- number
month <-- number
day <-- number
D < '-'
date <-- year D month D day")

(define-peg-pattern money all (and "$" (* space) quantity))
(define-peg-pattern symbol all (+ (range #\A #\Z)))
(define-peg-pattern
  amount
  all
  (and
   (? (and
       quantity
       (+ space)
       symbol
       (+ space)
       "@@"
       (+ space)))
   money))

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
   newline
   (* (and
       (+ space)
       account
       fieldsep
       amount
       newline))
   newline))

(define-peg-pattern
  posting
  body
  transaction)

(define-peg-pattern ledger all (and (* posting) (not-followed-by peg-any)))
 
