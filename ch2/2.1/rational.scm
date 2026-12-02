;; Representing rational numbers using data abstraction.
;;
;; Code:
(define (gcd x y)
  ;; TODO see Euclidian algorithm for GCD (or GCF).
  #t)


(define (make-rat n d)
  (cons n d))


(define (numer rat)
  (car x))


(define (denom rat)
  (cdr rat))


(define (inverse-rat rat)
  (make-rat (denom rat) (numer rat)))


(define (add-rat rat1 rat2)
  (make-rat (+ (* (numer rat1) (denom rat2)) (* (numer rat2) (denom rat1)))
            (* (denom rat1) (denom rat2))))


(define (sub-rat rat1 rat2)
  (make-rat (- (* (numer rat1) (denom rat2)) (* (numer rat2) (denom rat1)))
            (* (denom rat1) (denom rat2))))

(define (mul-rat rat1 rat2)
  (make-rat (* (numer rat1) (numer rat2))
            (* (denom rat1) (denom rat2))))


(define (div-rat rat1 rat2)
  (mul-rat (inverse-rat rat1) (inverse-rat rat2)))
