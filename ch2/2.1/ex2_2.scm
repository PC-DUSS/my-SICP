;; Construct a program that allows you to represent line segments on a x,y
;; coordinate plane. Define a make-segment constructor, and start-segment and
;; end-segment selectors that define the representation of a segment in terms of
;; points. Each point can be represented as a pair of numbers: the x-coordinate
;; and the y-coordinate. Specify a constructor make-point and selectors x-point
;; and y-point that define the representation of a point. Then, define a
;; procedure midpoint-segment that return the midpoint of a given segment (the
;; point that is the average of the start-point and the end-point).
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-07
;;
;; Copyright 2026 Pierre C. Dussault. See LICENSE file for details.
;;
;; Code:
(define INCLUDE_PATH "/home/pcduss/.local/lib/scheme/")
;;(define INCLUDE_PATH "/usr/local/lib/scheme/")
(load (string-append INCLUDE_PATH "pcduss-test.scm"))


(define (make-point x y)
  (cons x y))


(define (x-point point)
  (car point))


(define (y-point point)
  (cdr point))


(define (make-segment start end)
  (cons start end))


(define (start-segment segment)
  (car segment))


(define (end-segment segment)
  (cdr segment))


(define (average a b)
  (/ (+ a b) 2))


(define (average-point point1 point2)
  (cons (average (x-point point1) (x-point point2))
        (average (y-point point1) (y-point point2))))


(define (midpoint-segment segment)
  (average-point (start-segment segment) (end-segment segment)))


(define (test-make-point)
  (let ((expected (cons 1 1)))
    (assert (equal? (make-point 1 1) expected) "test-make-point")))


(define (test-x-point)
  (let ((point (make-point 1 2))
        (expected 1))
    (assert (= (x-point point) expected) "test-x-point")))


(define (test-y-point)
  (let ((point (make-point 1 2))
        (expected 2))
    (assert (= (y-point point) expected) "test-y-point")))


(define (test-make-segment)
  (let* ((point1 (make-point 1 1))
         (point2 (make-point 3 3))
         (expected (cons point1 point2)))
    (assert (equal? (make-segment point1 point2) expected) "make-segment")))


(define (test-start-segment)
  (let* ((point1 (make-point 1 1))
         (point2 (make-point 3 3))
         (segment (make-segment point1 point2))
         (expected point1))
    (assert (equal? (start-segment segment) expected) "start-segment")))


(define (test-end-segment)
  (let* ((point1 (make-point 1 1))
         (point2 (make-point 3 3))
         (segment (make-segment point1 point2))
         (expected point2))
    (assert (equal? (end-segment segment) expected) "end-segment")))


(define (test-average)
  (let ((a 5)
        (b 7)
        (expected 6))
    (assert (= (average a b) expected) "average")))


(define (test-average-point)
  (let* ((point1 (make-point 1 1))
         (point2 (make-point 3 3))
         (expected (make-point 2 2)))
    (assert (equal? (average-point point1 point2) expected) "average-point")))


(define (test-midpoint-segment)
  (let* ((point1 (make-point 1 1))
         (point2 (make-point 3 3))
         (segment (make-segment point1 point2))
         (expected (make-point 2 2)))
    (assert (equal? (midpoint-segment segment) expected) "midpoint-segment")))


(define (run-tests)
  (test-make-point)
  (test-x-point)
  (test-y-point)
  (test-make-segment)
  (test-start-segment)
  (test-end-segment)
  (test-average)
  (test-average-point)
  (test-midpoint-segment)
  (show-test-results))


(define (main)
  (run-tests)
  ;; TODO
  (exit 0))


(main)
