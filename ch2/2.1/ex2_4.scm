;; Explore an alternate representation of pairs using procedures. For the given
;; representation below, verify that (car (cons x y)) yields x for any objects x
;; and y.
;;
;; Then, find the corresponding definition of cdr (the initial example only
;; provides the definition of car).
;;
;; Note that these definitions of car and cdr won't work properly in all cases.
;; For example, trying to capture the fourth argument of (command-line) using
;; (car (cdr (cdr (cdr (command-line))))) does not work, and yields:
;;
;; {
;;   The object ("mit-scheme" "--quiet" "--load" "ex2_4.scm") is not applicable.
;; }
;; by the interpreter. Basically, it seems like it doesn't work on lists.
;;
;; Author: Pierre C. Dussault
;; Date: 2026-12-05
;;
;; Copyright 2026 Pierre C. Dussault. See the LICENSE file for details.
;;
;; Code:
(define (cons x y)
  (lambda (m) (m x y)))


(define (car z)
  (z (lambda (p q) p)))


(define (cdr z)
  (z (lambda (p q) q)))


(define (main)
  (define my-pair (cons 2 3))
  (display my-pair) (newline)
  (define my-car (car my-pair))
  (display my-car) (newline)
  (define my-cdr (cdr my-pair))
  (display my-cdr) (newline)
  (exit 0))


(main)
