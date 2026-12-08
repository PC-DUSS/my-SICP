;; Ex2.7 - 2.16
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-08
;;
;; Copyright 2026 Pierre C. Dussault. See LICENSE file for details.
;;
;; Code:
(define (make-interval a b) (cons a b))


(define (upper-bound interval)
  ;; Ex2.7
  (cdr interval))


(define (lower-bound interval)
;; Ex2.7
  (car interval))


(define (print-interval itvl)
  (display "[") (display (lower-bound itvl)) (display ", ")
  (display (upper-bound itvl)) (display "]"))


(define (add-interval x y)
  (make-interval (+ (lower-bound x) (lower-bound y))
                 (+ (upper-bound x) (upper-bound y))))


(define (mul-interval x y)
  (let ((p1 (* (lower-bound x) (lower-bound y)))
    (p2 (* (lower-bound x) (upper-bound y)))
    (p3 (* (upper-bound x) (lower-bound y)))
    (p4 (* (upper-bound x) (upper-bound y))))
  (make-interval (min p1 p2 p3 p4)
                 (max p1 p2 p3 p4))))


(define (div-interval x y)
  (mul-interval x (make-interval (/ 1.0 (upper-bound y))
                                 (/ 1.0 (lower-bound y)))))


(define (sub-interval x y)
;; Ex2.8
  (make-interval (- (lower-bound x) (lower-bound y))
                 (- (upper-bound x) (upper-bound y))))


(define (width-of-add x y)
;; Ex2.9
  (let ((sum (add-interval x y)))
    (- (upper-bound sum) (lower-bound sum))))


(define (width-of-mul x y)
;; Ex2.9
  (let ((product (mul-interval x y)))
    (- (upper-bound product) (lower-bound product))))


(define (width-of-div x y)
;; Ex2.9
  (let ((quotient (div-interval x y)))
    (- (upper-bound quotient) (lower-bound quotient))))


(define (demo-widths)
  (let* ((itvl1 (make-interval 5 10))
         (itvl2 (make-interval 2 4))
         (itvl3 (make-interval 105 110))
         (itvl4 (make-interval 1 3))
         (sum-width1 (width-of-add itvl1 itvl2))
         (product-width1 (width-of-mul itvl1 itvl2))
         (quotient-width1 (width-of-div itvl1 itvl2))
         (sum-width2 (width-of-add itvl3 itvl4))
         (product-width2 (width-of-mul itvl3 itvl4))
         (quotient-width2 (width-of-div itvl3 itvl4)))
    (display "sum-width1 of ") (print-interval itvl1) (display " and ")
    (print-interval itvl2) (display " = " ) (display sum-width1)
    (newline)
    (display "product-width1 of ") (print-interval itvl1) (display " and ")
    (print-interval itvl2) (display " = " ) (display product-width1)
    (newline)
    (display "quotient-width1 of ") (print-interval itvl1) (display " and ")
    (print-interval itvl2) (display " = " ) (display quotient-width1)
    (newline)
    (newline)
    (display "sum-width2 of ") (print-interval itvl3) (display " and ")
    (print-interval itvl4) (display " = " ) (display sum-width2)
    (newline)
    (display "product-width2 of ") (print-interval itvl3) (display " and ")
    (print-interval itvl4) (display " = " ) (display product-width2)
    (newline)
    (display "quotient-width2 of ") (print-interval itvl3) (display " and ")
    (print-interval itvl4) (display " = " ) (display quotient-width2)
    (newline)
    (newline)
    (display "We can see that as the magnitude of the lower and upper bounds\n")
    (display "of two intervals vary, so does the result of their\n")
    (display "multiplication/division, whereas their magnitude has no\n")
    (display "effect on the result of their addition/subtraction. Therefore,\n")
    (display "the result of adding or subtracting two intervals is a function\n")
    (display "of their width, whereas the result of multiplying or dividing\n")
    (display "two intervals is a function of both their width and the\n")
    (display "magnitude of their bounds.\n")))


(define (main)
  (demo-widths)
  (exit 0))


(main)
