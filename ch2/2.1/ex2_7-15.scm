;; Ex2.7 - 2.16
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-08
;;
;; Copyright 2026 Pierre C. Dussault. See LICENSE file for details.
;;
;; Code:
(define INCLUDE_PATH "/home/pcduss/.local/lib/scheme/")
(load (string-append INCLUDE_PATH "pcduss-testlib.scm"))
(load (string-append INCLUDE_PATH "pcduss-stdlib.scm"))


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


(define (spans-zero itvl)
  ;; Ex2.10 check if an interval spans the value 0 across its domain.
  (and (< (lower-bound itvl) 0) (> (upper-bound itvl) 0)))


(define (division-by-zero-in-interval-error itvl)
  ;; Error-throwing procedure for ex2.10.
  (display "[ERROR] Cannot divide by interval ") (print-interval itvl)
  (display " that spans zero.") (newline)
  (exit 1))


(define (add-interval x y)
  (make-interval (+ (lower-bound x) (lower-bound y))
                 (+ (upper-bound x) (upper-bound y))))


(define (sub-interval x y)
;; Ex2.8
  (make-interval (- (lower-bound x) (lower-bound y))
                 (- (upper-bound x) (upper-bound y))))


(define (mul-interval x y)
  (let ((p1 (* (lower-bound x) (lower-bound y)))
        (p2 (* (lower-bound x) (upper-bound y)))
        (p3 (* (upper-bound x) (lower-bound y)))
        (p4 (* (upper-bound x) (upper-bound y))))
    (make-interval (min p1 p2 p3 p4)
                   (max p1 p2 p3 p4))))


(define (div-interval x y)
  ;; Ex2.10 Add input validation to ensure that we don't divide by an interval
  ;; that spans the value 0, because that implies that a portion of our division
  ;; would divide by the value 0 somewhere, which is an undefined result.
  ;; Therefore, dividing by an interval that spans 0 is undefined.
  (if (spans-zero y)
      (division-by-zero-in-interval-error y)
      (mul-interval x (make-interval (/ 1.0 (upper-bound y))
                                     (/ 1.0 (lower-bound y))))))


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
    (display "magnitude of their bounds.\n")
    (newline)))


(define (interval-division-by-zero)
  ;; Ex2.10
  (let* ((itvl1 (make-interval 5 10))
         (itvl2 (make-interval -2 2))
         (quotient (div-interval itvl1 itvl2)))
    (display "quotient of ") (print-interval itvl3) (display " divided by ")
    (print-interval itvl4) (display " = " ) (display quotient)
    (newline)))


(define (new-mul-interval x y)
  ;; Ex2.11
  ;; Break down the mul-interval procedure into nine cases, based on the sign
  ;; of each interval endpoint. Only one of the nine cases will require more
  ;; than two multiplications. Why? Because in most cases, the resulting
  ;; upper-bound will be the product of the upper-bounds, and the resulting
  ;; lower-bound will be the product of the lower-bounds. There should be 36
  ;; possibilities, which can likely be reduced down to a lower number of
  ;; multiplication profiles.
  ;;
  ;; ==========
  ;; NEW decision tree (14 distinct possible branches, if we specify cases with
  ;; zeroes):
  ;;
  ;; [-5, -1] * [-4, -2] => [upper-x * upper-y, lower-x * lower-y]
  ;;
  ;; [-5, 0] * [-4, -2]  => [0, lower-x * lower-y]
  ;; [-5, -1] * [-4, 0]  => [0, lower-x * lower-y]
  ;; [-5, 0] * [-4, 0]   => [0, lower-x * lower-y]
  ;;
  ;; [-5, 5] * [-4, -2]  => [upper-x * lower-y, lower-x * lower-y]
  ;; [-5, 5] * [-4, 0]   => [upper-x * lower-y, lower-x * lower-y]
  ;;
  ;; [0, 5] * [-4, -2]   => [upper-x * lower-y, 0]
  ;; [0, 5] * [-4, 0]    => [upper-x * lower-y, 0]
  ;; [1, 5] * [-4, 0]    => [upper-x * lower-y, 0]  **
  ;;
  ;; [1, 5] * [-4, -2]   => [upper-x * lower-y, lower-x * upper-y]
  ;;
  ;; [-5, -1] * [-4, 4]  => [lower-x * upper-y, lower-x * lower-y]
  ;; [-5, 0] * [-4, 4]   => [lower-x * upper-y, lower-x * lower-y]
  ;;
  ;; [-5, -1] * [2, 4]   => [lower-x * upper-y, upper-x * lower-y]
  ;;
  ;; [-5, 5] * [-4, 4]   => [min((lower-x * upper-y) (upper-x * lower-y)), max((lower-x * lower-y) (upper-x * upper-y))]
  ;;
  ;; [0, 5] * [-4, 4]    => [upper-x * lower-y, upper-x * upper-y]
  ;; [1, 5] * [-4, 4]    => [upper-x * lower-y, upper-x * upper-y]
  ;;
  ;; [-5, -1] * [0, 0]   => [0, 0]
  ;; [-5, 0] * [0, 0]    => [0, 0]
  ;; [-5, 5] * [0, 0]    => [0, 0]
  ;; [0, 5] * [0, 0]     => [0, 0]
  ;; [1, 5] * [0, 0]     => [0, 0]
  ;; [0, 0] * [0, 0]     => [0, 0]  All these can be simplified to [0, 0] * [x, y] and [x, y] * [0, 0]
  ;; [0, 0] * [-4, -2]   => [0, 0]
  ;; [0, 0] * [-4, 0]    => [0, 0]
  ;; [0, 0] * [-4, 4]    => [0, 0]
  ;; [0, 0] * [0, 4]     => [0, 0]
  ;; [0, 0] * [2, 4]     => [0, 0]
  ;;
  ;; [-5, -1] * [0, 4]   => [lower-x * upper-y, 0]
  ;; [-5, 0] * [0, 4]    => [lower-x * upper-y, 0]
  ;; [-5, 0] * [2, 4]    => [lower-x * upper-y, 0]
  ;;
  ;; [-5, 5] * [0, 4]    => [lower-x * upper-y, upper-x * upper-y]
  ;; [-5, 5] * [2, 4]    => [lower-x * upper-y, upper-x * upper-y]
  ;;
  ;; [0, 5] * [0, 4]     => [0, upper-x * upper-y]
  ;; [1, 5] * [0, 4]     => [0, upper-x * upper-y]
  ;; [0, 5] * [2, 4]     => [0, upper-x * upper-y]
  ;;
  ;; [1, 5] * [2, 4]     => [lower-x * lower-y, upper-x * upper-y]
  ;;
  ;; TODO validate if having more branches is more performant than having
  ;; redundant integer multiplication operations in some cases (see the
  ;; possibility-grid above).
  ;;
  ;; TODO create a condensed version of this function without making specific
  ;; cases for zeroes. Warning, some parts of the cases will collapse
  ;; differently than other members of their current case.
  (define (pos? num) (> num 0))
  (define (neg? num) (< num 0))
  (define (zero? num) (= num 0))

  (let* ((lower-x (lower-bound x))
         (lower-y (lower-bound y))
         (upper-x (upper-bound x))
         (upper-y (upper-bound y)))

    (cond ((and (neg? lower-x) (neg? upper-x) (neg? lower-y) (neg? upper-y))
           (make-interval (* upper-x upper-y) (* lower-x lower-y)))

          ((or (and (neg? lower-x) (zero? upper-x) (neg? lower-y) (neg?  upper-y))
               (and (neg? lower-x) (neg?  upper-x) (neg? lower-y) (zero? upper-y))
               (and (neg? lower-x) (zero? upper-x) (neg? lower-y) (zero? upper-y)))
           (make-interval 0 (* lower-x lower-y)))

          ((or (and (neg? lower-x) (pos? upper-x) (neg? lower-y) (neg?  upper-y))
               (and (neg? lower-x) (pos? upper-x) (neg? lower-y) (zero? upper-y)))
           (make-interval (* upper-x lower-y) (* lower-x lower-y)))

          ((or (and (zero? lower-x) (pos? upper-x) (neg? lower-y) (neg?  upper-y))
               (and (zero? lower-x) (pos? upper-x) (neg? lower-y) (zero? upper-y))
               (and (pos?  lower-x) (pos? upper-x) (neg? lower-y) (zero? upper-y)))
           (make-interval (* upper-x lower-y) 0))

          ((and (pos? lower-x) (pos? upper-x) (neg? lower-y) (neg? upper-y))
           (make-interval (* upper-x lower-y) (* lower-x upper-y)))

          ((or (and (neg? lower-x) (neg?  upper-x) (neg? lower-y) (pos? upper-y))
               (and (neg? lower-x) (zero? upper-x) (neg? lower-y) (pos? upper-y)))
           (make-interval (* lower-x upper-y) (* lower-x lower-y)))

          ((and (neg? lower-x) (neg?  upper-x) (pos? lower-y) (pos? upper-y))
           (make-interval (* lower-x upper-y) (* upper-x lower-y)))

          ((and (neg? lower-x) (pos? upper-x) (neg? lower-y) (pos? upper-y))
           (make-interval (min (* lower-x upper-y) (* upper-x lower-y)) (max (* lower-x lower-y) (* upper-x upper-y))))

          ((or (and (zero? lower-x) (pos? upper-x) (neg? lower-y) (pos? upper-y))
               (and (pos?  lower-x) (pos? upper-x) (neg? lower-y) (pos? upper-y)))
           (make-interval (* upper-x lower-y) (* upper-x upper-y)))

          ((or (and (zero? lower-x) (zero? upper-x))
               (and (zero? lower-y) (zero? upper-y)))
           (make-interval 0 0))

          ((or (and (neg? lower-x) (neg?  upper-x) (zero? lower-y) (pos? upper-y))
               (and (neg? lower-x) (zero? upper-x) (zero? lower-y) (pos? upper-y))
               (and (neg? lower-x) (zero? upper-x) (pos?  lower-y) (pos? upper-y)))
           (make-interval (* lower-x upper-y) 0))

          ((or (and (neg? lower-x) (pos? upper-x) (zero? lower-y) (pos? upper-y))
               (and (neg? lower-x) (pos? upper-x) (pos?  lower-y) (pos? upper-y)))
           (make-interval (* lower-x upper-y) (* upper-x upper-y)))

          ((or (and (zero? lower-x) (pos? upper-x) (zero? lower-y) (pos? upper-y))
               (and (pos?  lower-x) (pos? upper-x) (zero? lower-y) (pos? upper-y))
               (and (zero? lower-x) (pos? upper-x) (pos?  lower-y) (pos? upper-y)))
           (make-interval 0 (* upper-x upper-y)))

          ((and (pos? lower-x) (pos? upper-x) (pos? lower-y) (pos? upper-y))
           (make-interval (* lower-x lower-y) (* upper-x upper-y))))))


(define (test-new-mul-interval)
  (let ((i1-1 (make-interval -5 -1))  (i1-2 (make-interval -4 -2))
        (i2-1 (make-interval -5 0))   (i2-2 (make-interval -4 -2))
        (i3-1 (make-interval -5 5))   (i3-2 (make-interval -4 -2))
        (i4-1 (make-interval 0 0))    (i4-2 (make-interval -4 -2))
        (i5-1 (make-interval 0 5))    (i5-2 (make-interval -4 -2))
        (i6-1 (make-interval 1 5))    (i6-2 (make-interval -4 -2))
        (i7-1 (make-interval -5 -1))  (i7-2 (make-interval -4 0))
        (i8-1 (make-interval -5 0))   (i8-2 (make-interval -4 0))
        (i9-1 (make-interval -5 5))   (i9-2 (make-interval -4 0))
        (i10-1 (make-interval 0 0))   (i10-2 (make-interval -4 0))
        (i11-1 (make-interval 0 5))   (i11-2 (make-interval -4 0))
        (i12-1 (make-interval 1 5))   (i12-2 (make-interval -4 0))
        (i13-1 (make-interval -5 -1)) (i13-2 (make-interval -4 4))
        (i14-1 (make-interval -5 0))  (i14-2 (make-interval -4 4))
        (i15-1 (make-interval -5 5))  (i15-2 (make-interval -4 4))
        (i16-1 (make-interval 0 0))   (i16-2 (make-interval -4 4))
        (i17-1 (make-interval 0 5))   (i17-2 (make-interval -4 4))
        (i18-1 (make-interval 1 5))   (i18-2 (make-interval -4 4))
        (i19-1 (make-interval -5 -1)) (i19-2 (make-interval 0 0))
        (i20-1 (make-interval -5 0))  (i20-2 (make-interval 0 0))
        (i21-1 (make-interval -5 5))  (i21-2 (make-interval 0 0))
        (i22-1 (make-interval 0 0))   (i22-2 (make-interval 0 0))
        (i23-1 (make-interval 0 5))   (i23-2 (make-interval 0 0))
        (i24-1 (make-interval 1 5))   (i24-2 (make-interval 0 0))
        (i25-1 (make-interval -5 -1)) (i25-2 (make-interval 0 4))
        (i26-1 (make-interval -5 0))  (i26-2 (make-interval 0 4))
        (i27-1 (make-interval -5 5))  (i27-2 (make-interval 0 4))
        (i28-1 (make-interval 0 0))   (i28-2 (make-interval 0 4))
        (i29-1 (make-interval 0 5))   (i29-2 (make-interval 0 4))
        (i30-1 (make-interval 1 5))   (i30-2 (make-interval 0 4))
        (i31-1 (make-interval -5 -1)) (i31-2 (make-interval 2 4))
        (i32-1 (make-interval -5 0))  (i32-2 (make-interval 2 4))
        (i33-1 (make-interval -5 5))  (i33-2 (make-interval 2 4))
        (i34-1 (make-interval 0 0))   (i34-2 (make-interval 2 4))
        (i35-1 (make-interval 0 5))   (i35-2 (make-interval 2 4))
        (i36-1 (make-interval 1 5))   (i36-2 (make-interval 2 4)))
    (assert (equal? (new-mul-interval i1-1 i1-2) (mul-interval i1-1 i1-2)) "neg neg neg neg")
    (assert (equal? (new-mul-interval i2-1 i2-2) (mul-interval i2-1 i2-2)) "neg zero neg neg")
    (assert (equal? (new-mul-interval i3-1 i3-2) (mul-interval i3-1 i3-2)) "neg pos neg neg")
    (assert (equal? (new-mul-interval i4-1 i4-2) (mul-interval i4-1 i4-2)) "zero zero neg neg")
    (assert (equal? (new-mul-interval i5-1 i5-2) (mul-interval i5-1 i5-2)) "zero pos neg neg")
    (assert (equal? (new-mul-interval i6-1 i6-2) (mul-interval i6-1 i6-2)) "pos pos neg neg")
    (assert (equal? (new-mul-interval i7-1 i7-2) (mul-interval i7-1 i7-2)) "neg neg neg zero")
    (assert (equal? (new-mul-interval i8-1 i8-2) (mul-interval i8-1 i8-2)) "neg zero neg zero")
    (assert (equal? (new-mul-interval i9-1 i9-2) (mul-interval i9-1 i9-2)) "neg pos neg zero")
    (assert (equal? (new-mul-interval i10-1 i10-2) (mul-interval i10-1 i10-2)) "zero zero neg zero")
    (assert (equal? (new-mul-interval i11-1 i11-2) (mul-interval i11-1 i11-2)) "zero pos neg zero")
    (assert (equal? (new-mul-interval i12-1 i12-2) (mul-interval i12-1 i12-2)) "pos pos neg zero")
    (assert (equal? (new-mul-interval i13-1 i13-2) (mul-interval i13-1 i13-2)) "neg neg neg pos")
    (assert (equal? (new-mul-interval i14-1 i14-2) (mul-interval i14-1 i14-2)) "neg zero neg pos")
    (assert (equal? (new-mul-interval i15-1 i15-2) (mul-interval i15-1 i15-2)) "neg pos neg pos")
    (assert (equal? (new-mul-interval i16-1 i16-2) (mul-interval i16-1 i16-2)) "zero zero neg pos")
    (assert (equal? (new-mul-interval i17-1 i17-2) (mul-interval i17-1 i17-2)) "zero pos neg pos")
    (assert (equal? (new-mul-interval i18-1 i18-2) (mul-interval i18-1 i18-2)) "pos pos neg pos")
    (assert (equal? (new-mul-interval i19-1 i19-2) (mul-interval i19-1 i19-2)) "neg neg zero zero")
    (assert (equal? (new-mul-interval i20-1 i20-2) (mul-interval i20-1 i20-2)) "neg zero zero zero")
    (assert (equal? (new-mul-interval i21-1 i21-2) (mul-interval i21-1 i21-2)) "neg pos zero zero")
    (assert (equal? (new-mul-interval i22-1 i22-2) (mul-interval i22-1 i22-2)) "zero zero zero zero")
    (assert (equal? (new-mul-interval i23-1 i23-2) (mul-interval i23-1 i23-2)) "zero pos zero zero")
    (assert (equal? (new-mul-interval i24-1 i24-2) (mul-interval i24-1 i24-2)) "pos pos zero zero")
    (assert (equal? (new-mul-interval i25-1 i25-2) (mul-interval i25-1 i25-2)) "neg neg zero pos")
    (assert (equal? (new-mul-interval i26-1 i26-2) (mul-interval i26-1 i26-2)) "neg zero zero pos")
    (assert (equal? (new-mul-interval i27-1 i27-2) (mul-interval i27-1 i27-2)) "neg pos zero pos")
    (assert (equal? (new-mul-interval i28-1 i28-2) (mul-interval i28-1 i28-2)) "zero zero zero pos")
    (assert (equal? (new-mul-interval i29-1 i29-2) (mul-interval i29-1 i29-2)) "zero pos zero pos")
    (assert (equal? (new-mul-interval i30-1 i30-2) (mul-interval i30-1 i30-2)) "pos pos zero pos")
    (assert (equal? (new-mul-interval i31-1 i31-2) (mul-interval i31-1 i31-2)) "neg neg pos pos")
    (assert (equal? (new-mul-interval i32-1 i32-2) (mul-interval i32-1 i32-2)) "neg zero pos pos")
    (assert (equal? (new-mul-interval i33-1 i33-2) (mul-interval i33-1 i33-2)) "neg pos pos pos")
    (assert (equal? (new-mul-interval i34-1 i34-2) (mul-interval i34-1 i34-2)) "zero zero pos pos")
    (assert (equal? (new-mul-interval i35-1 i35-2) (mul-interval i35-1 i35-2)) "zero pos pos pos")
    (assert (equal? (new-mul-interval i36-1 i36-2) (mul-interval i36-1 i36-2)) "pos pos pos pos")))


(define (make-center-width c w)
  (make-interval (- c w) (+ c w)))


(define (center itvl)
  (/ (+ (lower-bound itvl) (upper-bound itvl)) 2))


(define (width itvl)
  ;; Thi procedure returns the nominal value of the tolerance, which is not
  ;; really the width of the interval...
  (/ (- (upper-bound itvl) (lower-bound itvl)) 2))


(define (make-center-percent c percent-tolerance)
  ;; Ex2.12
  (let* ((std-error (* c (/ percent-tolerance 100)))
         (lower (- c std-error))
         (upper (+ c std-error)))
    (make-interval lower upper)))


(define (test-make-center-percent)
  (assert (equal? (make-center-percent 10 50) (make-interval 5 15))
          "make-center-percent"))


(define (tolerance-ratio itvl)
  (/ (width itvl) (center itvl)))


(define (percent-tolerance itvl)
  (* 100.0 (tolerance-ratio itvl)))


(define (mul-tolerance itvl1 itvl2)
  ;; Ex2.13
  (+ (percent-tolerance itvl1) (percent-tolerance itvl2)))


(define (test-mul-tolerance)
  (let* ((itvl1 (make-center-percent 100 5))
         (itvl2 (make-center-percent 200 7))
         (normal-tol (mul-tolerance itvl1 itvl2))
         (heuristic-tol (percent-tolerance (mul-interval itvl1 itvl2))))
    (assert (= (round normal-tol) (round heuristic-tol)) "mul-tolerance")))


(define one (make-interval 1 1))


(define (par1 r1 r2)
  (div-interval (mul-interval r1 r2)
                (add-interval r1 r2)))

(define (par2 r1 r2)
  (let ((one (make-interval 1 1)))
    (div-interval
     one (add-interval (div-interval one r1)
                       (div-interval one r2)))))


(define (test-parallel-resistances)
  ;; Ex2.14
  (let* ((r1 (make-center-percent 16 5))
         (r2 (make-center-percent 12 10))
         (rp1 (par1 r1 r2))
         (rp2 (par2 r1 r2))
         (r1-over-r1 (div-interval r1 r1))
         (r1-over-r2 (div-interval r1 r2)))
    (display "R1 = ") (display (round-decimals (center r1) 4)) (display "+- ")
    (display (round-decimals (percent-tolerance r1) 4)) (display "% ohms")
    (newline)
    (display "R2 = ") (display (round-decimals (center r2) 4)) (display "+- ")
    (display (round-decimals (percent-tolerance r2) 4)) (display "% ohms")
    (newline)
    (display "Method #1: Rp = ") (display (round-decimals (center rp1) 4))
    (display "+- ") (display (round-decimals (percent-tolerance rp1) 4))
    (display "% ohms")
    (newline)
    (display "Method #2: Rp = ") (display (round-decimals (center rp2) 4))
    (display "+- ") (display (round-decimals (percent-tolerance rp2) 4))
    (display "% ohms")
    (newline)
    (display "R1/R1 = ") (display (round-decimals (center r1-over-r1) 4))
    (display "+- ") (display (round-decimals (percent-tolerance r1-over-r1) 4))
    (display "%")
    (newline)
    (display "R1/R2 = ") (display (round-decimals (center r1-over-r2) 4))
    (display "+- ") (display (round-decimals (percent-tolerance r1-over-r2) 4))
    (display "%")
    (newline)
    ;; Ex2.15
    ;; Based on the results from this procedure, we can see that par2 produces
    ;; tighter bounds than par1. It is therefore more accurate than par1. Why?
    ;; Because the more times you operate on an interval, the more the width
    ;; compounds. par2 has a tighter result because it operates fewer times on
    ;; intervals (here, we exluce the 'one' interval which has a width of zero).
    ))


(define (do-tests)
  (test-new-mul-interval)
  (test-make-center-percent)
  (test-mul-tolerance)
  (test-parallel-resistances)
  (show-test-results))


(define (main)
  (demo-widths)
  (do-tests)
  ;; (interval-division-by-zero)
  (exit 0))


(main)


;; Decision tree for ex2.11 (36 raw possibilities):
;; [-5, -1] * [-4, -2] => [upper-x * upper-y, lower-x * lower-y]
;; [-5, 0] * [-4, -2]  => [0, lower-x * lower-y]
;; [-5, 5] * [-4, -2]  => [upper-x * lower-y, lower-x * lower-y]
;; [0, 0] * [-4, -2]   => [0, 0]
;; [0, 5] * [-4, -2]   => [upper-x * lower-y, 0]
;; [1, 5] * [-4, -2]   => [upper-x * lower-y, lower-x * upper-y]
;; [-5, -1] * [-4, 0]  => [0, lower-x * lower-y]
;; [-5, 0] * [-4, 0]   => [0, lower-x * lower-y]
;; [-5, 5] * [-4, 0]   => [upper-x * lower-y, lower-x * lower-y]
;; [0, 0] * [-4, 0]    => [0, 0]
;; [0, 5] * [-4, 0]    => [upper-x * lower-y, 0]
;; [1, 5] * [-4, 0]    => [upper-x * lower-y, 0]
;; [-5, -1] * [-4, 4]  => [upper-x * upper-y, lower-x * lower-y]
;; [-5, 0] * [-4, 4]   => [lower-x * upper-y, lower-x * lower-y]
;; [-5, 5] * [-4, 4]   => [min((lower-x * upper-y) (upper-x * lower-y)), max((lower-x * lower-y) (upper-x * upper-y))]
;; [0, 0] * [-4, 4]    => [0, 0]
;; [0, 5] * [-4, 4]    => [upper-x * lower-y, upper-x * upper-y]
;; [1, 5] * [-4, 4]    => [upper-x * lower-y, upper-x * upper-y]
;; [-5, -1] * [0, 0]   => [0, 0]
;; [-5, 0] * [0, 0]    => [0, 0]
;; [-5, 5] * [0, 0]    => [0, 0]
;; [0, 0] * [0, 0]     => [0, 0]
;; [0, 5] * [0, 0]     => [0, 0]
;; [1, 5] * [0, 0]     => [0, 0]
;; [-5, -1] * [0, 4]   => [lower-x * upper-y, 0]
;; [-5, 0] * [0, 4]    => [lower-x * upper-y, 0]
;; [-5, 5] * [0, 4]    => [lower-x * upper-y, upper-x * upper-y]
;; [0, 0] * [0, 4]     => [0, 0]
;; [0, 5] * [0, 4]     => [0, upper-x * upper-y]
;; [1, 5] * [0, 4]     => [0, upper-x * upper-y]
;; [-5, -1] * [2, 4]   => [lower-x * upper-y, lower-x * lower-y]
;; [-5, 0] * [2, 4]    => [lower-x * upper-y, 0]
;; [-5, 5] * [2, 4]    => [lower-x * upper-y, upper-x * upper-y]
;; [0, 0] * [2, 4]     => [0, 0]
;; [0, 5] * [2, 4]     => [0, upper-x * upper-y]
;; [1, 5] * [2, 4]     => [lower-x * lower-y, upper-x * upper-y]
