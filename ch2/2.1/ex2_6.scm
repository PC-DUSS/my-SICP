;; Ex2.6
;;
;; Define one and two directly, not just in terms of zero and add-1. Then, give
;; a direct definition of the addition procedure (not in terms of repeated
;; applications of add-1).
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-07
;;
;; Copyright 2026 Pierre C. Dussault. See LICENSE file for details.
;;
;; Code:
(define zero (lambda (f) (lambda (x) x)))


(define (add-1 n)
  (lambda (f) (f ((n f) x))))


(define (add-2 n)
  (lambda (f) (f (((lambda (f) (f (((lambda (f) (lambda (x) x)) f) x))) f) x))))


(define (main)
  (display zero) (newline)
  (display (add-1 zero)) (newline)
  (display (add-2 zero)) (newline)
  (exit 0))


(main)


;; Let's examine what using these procedures would look like under the
;; substitution model.
;;
;; (add-1 zero)
;; (add-1 (lambda (f) (lambda (x) x)))
;; (lambda (f) (f ((lambda (f) (lambda (x) x)) x)))  ;; WTF is that. Can it be simplified? TODO
;;
;; I am guessing that add-2 would just put the body of add-1 nested inside
;; itself at the location where 'n' is located. Why? Because add-2 is simply
;; applying add-1 to its own result, a.k.a. applying add-1 twice, as in
;; (add-1 (add-1 n)). TODO it seems the point is to simplify the expression.
