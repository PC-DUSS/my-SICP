;; Ex2.5
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-07
;;
;; Copyright 2026 Pierre C. Dussault. See LICENSE file for details.
;;
;; Code:
(define (square x)
  (* x x))


(define (even? n)
  (= 0 (remainder n 2)))


(define (pow base n)
  (if (= 0 n) 1)
  (define (pow-iter base n adj)
    (cond ((= 1 n) (* base adj))
          ((even? n) (pow-iter (square base) (/ n 2) adj))
          (else (pow-iter (square base) (/ (- n 1) 2) (* base adj)))))
  (pow-iter base n 1))


(define (log-base base power)
  ;; Logarithm function change of base formula.
  (/ (log power) (log base)))


(define (cons x y)
  (* (pow 2 x) (pow 3 y)))


(define (car num)
  ;; Divide the pair-number by 3 until it is not possible to wholly divide
  ;; the quotient by 3 anymore (the division would have a remainder other than
  ;; 0). Then, calculate the logarithm base 2 of that latest number.
  (define (car-iter num)
    (if (= 0 (remainder num 3))
        (car-iter (/ num 3))
        (log-base 2 num)))
  (car-iter num))


(define (cdr num)
  ;; Divide the pair-number by 2 until it is not possible to wholly divide
  ;; the quotient by 2 anymore (the division would have a remainder other than
  ;; 0). Then, calculate the logarithm base 3 of that latest number.
  (define (car-iter num)
    (if (= 0 (remainder num 2))
        (car-iter (/ num 2))
        (log-base 3 num)))
  (car-iter num))


(define (main)
  (let* ((pair (cons 2 5))
         (first (car pair))
         (second (cdr pair)))
    (display pair) (newline)
    (display first) (newline)
    (display second) (newline))
  (exit 0))


(main)
