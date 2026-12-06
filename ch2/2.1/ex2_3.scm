;; Take the procedures and abstractions from ex2.2 and build upon them to
;; implement the representation of a rectangle. Implement procedures to compute
;; the perimeter and area of a rectangle. Then, write a new implementation of
;; rectangle by using a different representation that doesn't necessarily use
;; the same abstractions as in ex2.2. Can you devise suitable abstraction
;; barriers so that the same perimeter and area procedures can successfully work
;; with both the first and second implementation?
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-05
;;
;; Copyright 2026 Pierre C. Dussault. See LICENSE file for details.
;;
;; Code:
;; ====== DEPENDENCIES ======
(define PROJ_ROOT "/home/pcduss/Documents/education/computer_science/books/my-SICP/")
(load (string-append PROJ_ROOT "lib/pcduss-test.scm"))


;; ====== PROCEDURES ======
(define (is-main?)
  ;; Assumes we are launching the program with:
  ;;     "mit-scheme --quiet --load <filename>"
  (let ((filename "ex2_3.scm")
        (alt-filename "./ex2_3.scm")
        (loaded-file (car (cdr (cdr (cdr (command-line)))))))
    (or (equal? loaded-file filename)
        (equal? loaded-file alt-filename))))


(define (average a b)
  (/ (+ a b) 2))


(define (square x)
  (* x x))


(define (sqrt radicand)
  (define (guess-good? guess radicand)
    (< (abs (- (* guess guess) radicand)) 0.001))
  (define (better-guess guess radicand)
    (average guess (/ radicand guess)))
  (define (sqrt-iter guess radicand)
    (if (guess-good? guess radicand)
        guess
        (sqrt-iter (better-guess guess radicand) radicand)))
  (define (newton-sqrt radicand)
    (sqrt-iter (1.0 radicand) radicand))
  (newton-sqrt radicand))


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


(define (average-point point1 point2)
  (cons (average (x-point point1) (x-point point2))
        (average (y-point point1) (y-point point2))))


(define (midpoint-segment segment)
  (average-point (start-segment segment) (end-segment segment)))


(define (segment-length segment)
  (sqrt (+ (square (- (x-point (end-segment segment))
                      (x-point (start-segment segment))))
           (square (- (y-point (end-segment segment))
                      (y-point (start-segment segment)))))))

(define (make-rectangle variant args-list)
  ;; Return a rectangle, represented by one of three possible variants:
  ;;   1) Four corners, each arg in args-list is a corner.
  ;;   2) Four segments, each arg in args-list is a segment.
  ;;   3) Origin-vectors-angle representation, the args in args-list are:
  ;;      origin, width-vector, height-vector and angle.
  (let ((arg1 (car args-list))
        (arg2 (car (cdr args-list)))
        (arg3 (car (cdr (cdr args-list))))
        (arg4 (car (cdr (cdr (cdr args-list))))))
    (cond ((and (>= variant 1) (<= variant 3))
           (cons variant (cons arg1 (cons arg2 (cons arg3 arg4)))))
          (else
           (display "\nInvalid rectangle variant given for ")
           (display "(make-rectangle-variant variant args-list)\n")
           (display "                         ^^^\n")
           (exit 1)))))


(define (alt1-rectangle-width alt-rectangle)
  ;; For the four-corner variant.
  (let ((p1 (car (cdr rectangle)))
        (p2 (car (cdr (cdr rectangle)))))
    (segment-length (make-segment p1 p2))))


(define (alt1-rectangle-height alt-rectangle)
  ;; For the four-corner variant.
  (let ((p2 (car (cdr (cdr rectangle))))
        (p3 (car (cdr (cdr (cdr rectangle))))))
    (segment-length (make-segment p2 p3))))


(define (alt2-rectangle-width rectangle)
  ;; For the four-segment variant.
  (let ((seg1 (car (cdr rectangle))))
    (segment-length seg1)))


(define (alt2-rectangle-height rectangle)
  ;; For the four-segment variant.
  (let ((seg2 (car (cdr (cdr rectangle)))))
    (segment-length seg2)))


(define (alt3-rectangle-width rectangle)
  ;; For the origin-vectors-angle variant.
  (car (cdr (cdr rectangle))))


(define (alt3-rectangle-height rectangle)
  ;; For the origin-vectors-angle variant.
  (car (cdr (cdr (cdr rectangle)))))


(define (rectangle-width rectangle)
  (let ((variant (car rectangle)))
    (cond ((= 1 variant) (alt1-rectangle-width rectangle))
          ((= 2 variant) (alt2-rectangle-width rectangle))
          ((= 3 variant) (alt3-rectangle-width rectangle)))))


(define (rectangle-height rectangle)
  (let ((variant (car rectangle)))
    (cond ((= 1 variant) (alt1-rectangle-height rectangle))
          ((= 2 variant) (alt2-rectangle-height rectangle))
          ((= 3 variant) (alt3-rectangle-height rectangle)))))


(define (rectangle-perimeter rectangle)
  ;; Get the width and height of the rectangle. Return the sum of twice the
  ;; width and twice the height.
  (+ (* 2 (rectangle-width rectangle)) (* 2 (rectangle-height rectangle))))


(define (rectangle-area rectangle)
  ;; Get the width and the height of the rectangle. Return the product of the
  ;; width and the height.
  (* (rectangle-width rectangle) (rectangle-height rectangle)))


(define (display-point point)
  (display "(")
  (display (x-point point))
  (display ", ")
  (display (y-point point))
  (display ")"))


(define (display-segment segment)
  (display "[")
  (display-point (start-segment segment))
  (display ", ")
  (display-point (end-segment segment))
  (display "]"))


(define (display-alt1-rectangle rectangle)
  (let ((p1 (car (cdr rectangle)))
        (p2 (car (cdr (cdr rectangle))))
        (p3 (car (cdr (cdr (cdr rectangle)))))
        (p4 (cdr (cdr (cdr (cdr rectangle))))))
    (display "{") (display-point p1) (display ", ")
    (display-point p2) (display ", ")
    (display-point p3) (display ", ")
    (display-point p4) (display "}")))


(define (display-alt2-rectangle rectangle)
  (let* ((seg1 (car (cdr rectangle)))
	 (seg2 (car (cdr (cdr rectangle))))
	 (seg3 (car (cdr (cdr (cdr rectangle)))))
	 (seg4 (cdr (cdr (cdr (cdr rectangle))))))
    (display "{") (display-segment seg1) (display ", ")
    (display-segment seg2) (display ", ")
    (display-segment seg3) (display ", ")
    (display-segment seg4) (display "}")))


(define (display-alt3-rectangle rectangle)
  (let ((p0 (car (cdr rectangle)))
        (width-vector (car (cdr (cdr rectangle))))
	(height-vector (car (cdr (cdr (cdr rectangle)))))
	(angle (cdr (cdr (cdr (cdr rectangle))))))
    (display "{") (display-point p0) (display ", ")
    (display width-vector) (display ", ")
    (display height-vector) (display ", ")
    (display angle) (display "deg}")))


(define (display-rectangle rectangle)
  (let ((variant (car rectangle)))
    (cond ((= variant 1) (display-alt1-rectangle rectangle))
          ((= variant 2) (display-alt2-rectangle rectangle))
          ((= variant 3) (display-alt3-rectangle rectangle)))))


(define (points-demo)
  (display-point (make-point -2 1)) (newline)
  (display-point (make-point 4 5)) (newline))


(define (segments-demo)
  (let ((point1 (make-point -2 1))
        (point2 (make-point 4 5))
        (point3 (make-point -2 5))
        (point4 (make-point 4 1)))
    (display-segment (make-segment point1 point2)) (newline)
    (display-segment (make-segment point3 point4)) (newline)))


(define (rectangle-demo)
  (let* ((p1 (make-point 0 2)) (p2 (make-point 6 2))
         (p3 (make-point 6 0)) (p4 (make-point 0 0))
         (seg1 (make-segment p1 p2)) (seg2 (make-segment p2 p3))
         (seg3 (make-segment p3 p4)) (seg4 (make-segment p4 p1))
         (rect1 (make-rectangle 1 (list p1 p2 p3 p4)))
	 (rect2 (make-rectangle 2 (list seg1 seg2 seg3 seg4)))
	 (rect3 (make-rectangle 3 (list p1 6 2 0))))
    (display-rectangle rect1) (newline)
    (display-rectangle rect2) (newline)
    (display-rectangle rect3) (newline)))


;; ====== TESTS ======
(define (test-make-point)
  (let ((expected (cons 1 1)))
    (assert (equal? (make-point 1 1) expected) "make-point")))


(define (test-x-point)
  (let ((point (make-point 1 2))
        (expected 1))
    (assert (= (x-point point) expected) "x-point")))


(define (test-y-point)
  (let ((point (make-point 1 2))
        (expected 2))
    (assert (= (y-point point) expected) "y-point")))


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


(define (test-rectangle)
  (let* ((p1 (make-point 0 2)) (p2 (make-point 6 2))
         (p3 (make-point 6 0)) (p4 (make-point 0 0))
         (seg1 (make-segment p1 p2)) (seg2 (make-segment p2 p3))
         (seg3 (make-segment p3 p4)) (seg4 (make-segment p4 p1))
         (w-vector 6) (h-vector 2) (angle 0)
         (rect1 (make-rectangle 1 (list p1 p2 p3 p4)))
         (rect2 (make-rectangle 2 (list seg1 seg2 seg3 seg4)))
         (rect3 (make-rectangle 3 (list p1 w-vector h-vector angle)))
         (expected1 (cons 1 (cons p1 (cons p2 (cons p3 p4)))))
         (expected2 (cons 2 (cons seg1 (cons seg2 (cons seg3 seg4)))))
         (expected3 (cons 3 (cons p1 (cons w-vector (cons h-vector angle))))))
    (assert (equal? rect1 expected1) "test-rectangle1")
    (assert (equal? rect2 expected2) "test-rectangle2")
    (assert (equal? rect3 expected3) "test-rectangle3")))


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
  (test-rectangle)
  (show-test-results))


;; ====== MAIN PROGRAM ======
(define (main)
  (run-tests)
  (points-demo)
  (segments-demo)
  (rectangle-demo)
  (exit 0))


(if (is-main?) (main))
