;; Ex2.16: Non-error compounding package for interval arithmetic. Reuses
;; procedures implemented in ex2.7 up to ex2.15.
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-10
;;
;; Copyright 2026 Pierre C. Dussault. See LICENSE file for details.
;;
;; Code:
(define (make-interval a b) (cons a b))


(define (upper-bound interval)
  (cdr interval))


(define (lower-bound interval)
  (car interval))


(define (print-interval itvl)
  (display "[") (display (lower-bound itvl)) (display ", ")
  (display (upper-bound itvl)) (display "]"))


(define (add-interval x y)
  (make-interval (+ (lower-bound x) (lower-bound y))
                 (+ (upper-bound x) (upper-bound y))))


(define (sub-interval x y)
  (make-interval (- (lower-bound x) (lower-bound y))
                 (- (upper-bound x) (upper-bound y))))


(define (div-interval x y)
  (define (division-by-zero-in-interval-error itvl)
    (display "[ERROR] Cannot divide by interval ") (print-interval itvl)
    (display " that spans zero.") (newline)
    (exit 1))

  (define (spans-zero itvl)
    (and (< (lower-bound itvl) 0) (> (upper-bound itvl) 0)))

  (if (spans-zero y)
      (division-by-zero-in-interval-error y)
      (mul-interval x (make-interval (/ 1.0 (upper-bound y))
                                     (/ 1.0 (lower-bound y))))))


(define (mul-interval x y)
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


(define (make-center-width c w)
  (make-interval (- c w) (+ c w)))


(define (center itvl)
  (/ (+ (lower-bound itvl) (upper-bound itvl)) 2))


(define (width itvl)
  ;; Returns the nominal value of the tolerance, which isn't really the width of
  ;; the interval...
  (/ (- (upper-bound itvl) (lower-bound itvl)) 2))


(define (make-center-percent c percent-tolerance)
  (let* ((std-error (* c (/ percent-tolerance 100)))
         (lower (- c std-error))
         (upper (+ c std-error)))
    (make-interval lower upper)))


(define (tolerance-ratio itvl)
  (/ (width itvl) (center itvl)))


(define (percent-tolerance itvl)
  (* 100.0 (tolerance-ratio itvl)))


(define one (make-interval 1 1))


(define (par1 r1 r2)
  (div-interval (mul-interval r1 r2)
                (add-interval r1 r2)))

(define (par2 r1 r2)
  (let ((one (make-interval 1 1)))
    (div-interval
     one (add-interval (div-interval one r1)
                       (div-interval one r2)))))


(define (first-attempt)
  ;; Let's first try to see if we can find the correct resulting std-error by
  ;; making the std-error of a chain of operations be equal to a single addition
  ;; of the errors of the terms. Meaning, if we operate, multiple times on two
  ;; variable intervales, we would only add their errors once at the end, not
  ;; accumulate them on each operation. Let's see if this provides us with an
  ;; accurate result.
  ;;
  ;; TODO
  #f)


;; TODO


(define (main)
  (first-attempt)
  ;; TODO
  (exit 0))


(main)
