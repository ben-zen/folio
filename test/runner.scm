#! /usr/bin/guile -s
!#
;; Copyright 2026 Ben Lewis

;; these tests are expected to be run from the root folio directory. this is very fragile.

(define-module (test runner)
  #:declarative? #f)

(add-to-load-path
 (getcwd))

(use-modules (srfi   srfi-1)
	     (srfi   srfi-64)
	     (ice-9  ftw))

(define (summarize-results passing failing r)
  "prints details of the test results before returning the number of failing tests."
  (format #t "Passing tests: ~d.~%Failing tests: ~d.~%" passing failing)
  failing)

(define (make-ci-runner)
  "build a runner to capture the collected test results of the project's tests."
  (let ((runner (test-runner-simple))
	(passing 0)
	(failing 0))
    (test-runner-on-test-end! runner
      (lambda (r)
	(case (test-result-kind r)
	  ((pass xpass) (set! passing (+ 1 passing)))
	  ((fail xfail) (set! failing (+ 1 failing)))
	  (else         #t))))
    (test-runner-on-final! runner
      (lambda (r)
	(exit (summarize-results passing failing r))))
    runner))

(test-runner-factory (lambda () (make-ci-runner)))

(define (visit-test-files filename statinfo flag)
  "load a test file & run its tests. skips non-test files."
  (if (string-suffix-ci? "-test.scm" filename)
      (load filename))
  #t)

(test-begin "folio tests")

(ftw (getcwd) visit-test-files)

(test-end   "folio tests")
