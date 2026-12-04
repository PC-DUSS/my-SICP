;; Representing rational numbers using data abstraction.
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-04
;;
;; Copyright 2026 Pierre C. Dussault. See the LICENSE file for details.
;;
;; Code:
(define (gcd a b)
  ;; Euclidian algorithm for finding the GCD of two integers.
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
  (if pred #t (begin (display "Assert failed!\n") (exit 1))))


(define (xor pred1 pred2)
  ;; 2-2 OAI gate.
  (not (and (or (not pred1) pred2) (or (not pred2) pred1))))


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
  (display "All GCD tests passed.\n"))


(define (test-xor)
  (assert (xor (= 1 0) (= 1 1)))
  (assert (xor (= 1 1) (= 1 0)))
  (assert (not (xor (= 1 1) (= 1 1))))
  (assert (not (xor (= 1 0) (= 1 0))))
  (display "All XOR tests passed.\n"))


(define (run-tests)
  (test-gcd)
  (test-xor))


(define (make-rat n d)
  (cons n d))


(define (numer rat)
  (car rat))


(define (denom rat)
  (cdr rat))


(define (make-rat-smpl n d)
  ;; This version of make-rat simplifies the fraction representing the rational
  ;; number and ensures only the numerator has a negative sign if the rational
  ;; is in fact a negative rational. It also ensures no negative sign appear if
  ;; both the numerator and denominator are negative (which means the rational
  ;; as a whole is positive).
  ;;
  ;; Note: applying absolute-value on the result of the division operation
  ;; ensure this procedure returns the correct value even if the gcd procedure
  ;; has a bug where it could return a negative integer (which it is not
  ;; supposed to do).
  (let ((g (gcd n d)))
    (if (xor (< n 0) (< d 0))
        (cons (- (abs (/ n g))) (abs (/ d g)))
        (cons (abs (/ n g)) (abs (/ d g))))))


(define (numer-smpl rat)
  ;; This version of numer simplifies the numerator, and ensures that it is the
  ;; numerator that carries the negative sign in case the rational is negative.
  ;; It also ensures no negative sign appear if both the numerator and
  ;; denominator are negative (which means the rational as a whole is positive).
  (let ((n (car rat))
        (d (cdr rat))
        (g (gcd (car rat) (cdr rat))))
    (if (xor (< n 0) (< d 0))
        (- (abs (/ n g)))
        (abs (/ n g)))))


(define (denom-smpl rat)
  ;; This version of denom simplifies the denominator in terms of the GCD of
  ;; both the numerator and denominator. It never returns a negative
  ;; denominator, since the numerator would be the one bearing the sign of the
  ;; given rational (no sign for positive, or negative sign for negative).
  (let ((n (car rat))
        (d (cdr rat))
        (g (gcd (car rat) (cdr rat))))
      (abs)))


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


(define (main)
  ;; Main program
  ;;
  ;; Note: we can include the factorization simplification logic for
  ;; rationals either when we create the rational or when we access it,
  ;; depending on which procedure we expect to call least often. We might also
  ;; bear consideration for operations that would cause the program to
  ;; accumulate to extremely large numerators or denominators if we never
  ;; simplify as long as we don't print the rational, which could seriously
  ;; affect performance.
  ;;
  ;; However, looking at our arithmetic operation procedures for rationals, we
  ;; can see that there are many more potential calls to numer and denom than to
  ;; make-rat. Therefore, it would be a safe bet to store this logic in make-rat
  ;; since it is likely to incur less of a computational cost in our program.
  (run-tests)
  (print-rat (make-rat 4 6)) (newline)
  (print-rat (make-rat-smpl 4 6)) (newline)
  (print-rat (make-rat-smpl -4 6)) (newline)
  (print-rat (make-rat-smpl 4 -6)) (newline)
  (print-rat (make-rat-smpl -4 -6)) (newline)
  (exit 0))



(main)
