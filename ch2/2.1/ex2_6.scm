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
  (lambda (f) (lambda (x) (f ((n f) x)))))


(define (add-2 n)
  (lambda (f) (lambda (x) (f (f ((n f) x))))))


(define (main)
  ;; HOWTO:
  ;; In the formula, we find expressions of the form "apply a function
  ;; that takes f and returns a function that takes x and returns x, and give it
  ;; f as argument", which simplifies the outermost function and we can simply
  ;; replace it by its return value, which is "a function that takes x and
  ;; returns x". This returned function is then applied and passed the argument
  ;; x, which means that it can be now itself be simplified to its return value,
  ;; which is x. This, of course, is with a starting value of zero. With a
  ;; different starting value, the simplified expression would assuredly be
  ;; different. We see that any natural number n can be written in
  ;; lambda-calculus as n-times the application of the function f over itself
  ;; from some starting input x. x is equivalent to 0, f(x) is equivalent to 1,
  ;; f(f(x)) is equivalent to two, etc.
  
  ;; (lambda (f) (lambda (x) x))
  (display zero) (newline)
  (display "0 = (lambda (f) (lambda (x) x))") (newline)

  ;; (lambda (f) (lambda (x) (f ((zero f) x))))
  ;; (lambda (f) (lambda (x) (f (((lambda (f) (lambda (x) x)) f) x))))
  ;; (lambda (f) (lambda (x) (f ((lambda (x) x) x))))
  ;; (lambda (f) (lambda (x) (f x)))
  (display (add-1 zero)) (newline)
  (display "0 + 1 = (lambda (f) (lambda (x) (f x)))") (newline)

  ;; (lambda (f) (lambda (x) (f (f ((zero f) x)))))
  ;; (lambda (f) (lambda (x) (f (f (((lambda (f) (lambda (x) x)) f) x)))))
  ;; (lambda (f) (lambda (x) (f (f ((lambda (x) x) x)))))
  ;; (lambda (f) (lambda (x) (f (f x))))
  (display (add-2 zero)) (newline)
  (display "0 + 2 = (lambda (f) (lambda (x) (f (f x))))") (newline)
  (exit 0))


(main)

