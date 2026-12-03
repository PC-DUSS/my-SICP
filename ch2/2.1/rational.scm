;; Representing rational numbers using data abstraction.
;;
;; Code:
(define (gcd a b)
  ;; Euclidian algorithm for GCD.
  (define abs-b (abs b))
  (define abs-a (abs a))
  (if (> abs-b abs-a)
      (begin (set! a abs-b) (set! b abs-a))
      (begin (set! a abs-a) (set! b abs-b)))
  (let ((r (abs (remainder a b))))
    (if (= 0 r)
        (begin (abs b))
        (begin (gcd b r)))))


(define (assert pred)
  (if pred #t (begin (display "Assert failed!") (exit 1))))


(define (test-gcd)
  (assert (= 5 (gcd 25 5)))
  (assert (= 5 (gcd 5 25)))
  (assert (= 5 (gcd -25 5)))
  (assert (= 5 (gcd 25 -5)))
  (assert (= 5 (gcd -5 25)))
  (assert (= 5 (gcd 5 -25)))
  (assert (= 2 (gcd 8 6)))
  (assert (= 2 (gcd 6 8)))
  (assert (= 1 (gcd 13 3)))
  (assert (= 1 (gcd -13 3)))
  (display "All tests passed.\n"))


(define (make-rat n d)
  (cons n d))


(define (make-rat-smpl n d)
  ;; This version of make-rat returns a factorized version of the rational
  ;; composed of the given numerator and denominator.
  ;; TODO
  #t)


(define (numer rat)
  (car rat))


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


(define (print-rat rat)
  (display (numer rat))
  (display "/")
  (display (denom rat)))


(define (print-rat-smpl rat)
  ;; This version of print-rat prints a factorized version of the rational
  ;; given to it, and makes sure that the numerator bears the negative sign
  ;; if the rational number is negative (don't leave negative signs on
  ;; denominators).
  ;; TODO
  (display (/ (numer rat) (gcd (numer rat) (denom rat))))
  (display "/")
  (display (/ (denom rat) (gcd (numer rat) (denom rat)))))


(define (main)
  ;; Main program
  ;;
  ;; Note that we can include the factorization simplification logic for
  ;; rationals either in the make-rat procedure or in the print-rat procedure,
  ;; depending on which one we expect to call most often. We might also bear
  ;; consideration for operations that would requireaccumulate to extremely
  ;; large numerators or denominators if we never simplify as long as we don't
  ;; print the rational, which could seriously affect performance. 
  (test-gcd)
  (print-rat (make-rat 4 6)) (newline))


(main)

