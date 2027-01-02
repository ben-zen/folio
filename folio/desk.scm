;; Copyright 2026 Ben Lewis
;; Artistic License 2.0

(define-module (folio desk))

(use-modules  (folio parse)
	      (folio print)
	      (ice-9 match)
	      (ice-9 pretty-print)
	      (srfi  srfi-2)) ;; and-let*

(define (format-action in-file out-file)
  (let* ((in-port   (open-input-file in-file))
 	 (out-port  (if out-file
			(open-output-file out-file)
			(current-output-port)))
	 (in-ledger (extract-ledger in-port)))
    (write-ledger out-port in-ledger)
    (close-port in-port)
    (close-port out-port)))


(define (write-help) ; optional parameters?
  (display "
folio format in-file out-file: reads a ledger file from `in-file`, reformats it in folio standard, & writes it to `out-file`\n
folio format in-file: reads a ledger file from in-file, and writes the formatted version to standard out\n\n"))

(define-public (run-app args)
  (pretty-print args)
  (match args
    (("format" in-file out-file) (format-action in-file out-file))
    (("format" in-file)          (format-action in-file #f)) ;; mode to write a ledger to stdout
    (_                          (write-help))))
