;; Simple test suite
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-04
;;
;; Copyright 2026 Pierre C. Dussault. See LICENSE file for details.
;;
;; Code:
(define pcduss-test::failed-asserts '())


(define (reset-failed-asserts)
  (set! pcduss-test::failed-asserts '()))


(define (no-test-failures?)
  (equal? pcduss-test::failed-asserts '()))


(define (id-unique? id-string)
  (if (member id-string pcduss-test::failed-asserts) #f #t))


(define (assert pred id-string)
  (cond ((not (id-unique? id-string))
         (display (string-append "[ERROR] id-string: <"
                                 id-string
                                 "> is not unique! Another failed assertion has"
                                 " already used this id-string.\n"))
         (exit 1))
        (pred
         #t)
        (else
         (set! pcduss-test::failed-asserts (append pcduss-test::failed-asserts
                                                   (list id-string)))
         #f)))


(define (show-test-results)
  (let ((display-failed-tests (for-each
                               (lambda (id-string)
                                 (display
                                  (string-append "[TEST FAILED] The test for <"
                                                 id-string "> has failed to "
                                                 "pass.\n")))
                               pcduss-test::failed-asserts)))
    (cond ((no-test-failures?)
           (display "All tests passed.\n")
           #t)
          (else
           (display-failed-tests)
           #f))))
