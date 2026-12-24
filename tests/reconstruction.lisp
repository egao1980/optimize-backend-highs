(in-package #:optimize-backend-highs/tests)

;;; Rational reconstruction: SIMPLEST-RATIONAL is the rule every number from
;;; HiGHS goes through. The fraction with the smallest denominator within
;;; TOLERANCE (absolute, the ends included) of the number; among several with
;;; that denominator the nearest, then the smaller absolute value.
;;;
;;; The expected values were computed apart from any implementation, by
;;; trying every denominator from 1 upwards.

(deftest-parametrize simplest-rational-of-a-number
    ((number tolerance expected)
     ;; what a double near a small fraction becomes
     (0.3333333333333333d0 1d-9 1/3)
     (0.6666666666666666d0 1d-9 2/3)
     (0.2857142857142857d0 1d-9 2/7)
     (0.142857142857d0 1d-9 1/7)
     (0.1d0 1d-9 1/10)
     (-0.75d0 1d-9 -3/4)
     ;; noise around an integer, and around zero
     (2.0000000001d0 1d-9 2)
     (5.999999999999998d0 1d-9 6)
     (1234567.0000001d0 1d-3 1234567)
     (1d-17 1d-9 0)
     (-1d-12 1d-9 0)
     ;; the interval is closed
     (1d-9 1d-9 0)
     ;; a wider tolerance gives a simpler fraction
     (3.14159d0 1/100 22/7)
     (3.14159d0 1/10 16/5)
     (0.3d0 1/2 0)
     (1000001/1000000 1/1000 1)
     ;; rationals are taken as they are, floats as (rational x)
     (1/3 1/100 1/3)
     (2/3 1/10 2/3)
     (-7/3 1/100 -7/3)
     (355/113 1/1000000 355/113)
     (7 1/1000 7)
     ;; tolerance 0: the number itself
     (0 0 0)
     (1/3 0 1/3)
     (0.5d0 0 1/2)
     (0.5 0 1/2)
     (0.1d0 0 3602879701896397/36028797018963968)
     ;; several fractions of the smallest denominator: the nearest,
     (13/5 7/10 3)
     ;; then the smaller absolute value
     (5/2 1/2 2)
     (-5/2 1/2 -2))
  (ok (eql (simplest-rational number tolerance) expected)))

(deftest simplest-rational-recovers-fractions-from-doubles
  ;; p/q with q <= 1000, through a double and back, at the backend's default
  ;; tolerance relative to the magnitude
  (let ((next (make-generator 7))
        (missed '()))
    (dotimes (k 300)
      (let* ((fraction (/ (- (funcall next 20001) 10000) (1+ (funcall next 1000))))
             (double (float fraction 1d0)))
        (unless (eql (simplest-rational double (* 1d-9 (max 1 (abs double)))) fraction)
          (push fraction missed))))
    (ok (null missed))))

(deftest simplest-rational-checks-its-arguments
  (ok (signals (simplest-rational "1/3" 0) 'type-error))
  (ok (signals (simplest-rational #c(1 2) 0) 'type-error))
  (ok (signals (simplest-rational 1/3 -1/100) 'type-error))
  (ok (signals (simplest-rational 1/3 nil) 'type-error)))
