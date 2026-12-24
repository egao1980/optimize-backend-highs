(in-package #:optimize-backend-highs)

;;; Rational reconstruction: the one rule by which a double from HiGHS becomes
;;; a rational.

(defun simplest-in (low high)
  "A fraction of the smallest denominator in the closed interval [LOW, HIGH]
of rationals, LOW <= HIGH. The continued-fraction descent: its depth is
logarithmic in the denominators."
  (declare (type rational low high))
  (let ((up (ceiling low)))
    (if (<= up high)
        up
        (let ((whole (floor low)))
          (+ whole (/ (simplest-in (/ (- high whole)) (/ (- low whole)))))))))

(defun simplest-rational (number tolerance)
  "The fraction with the smallest denominator in the closed interval
[NUMBER - TOLERANCE, NUMBER + TOLERANCE]. Among several of that denominator:
the nearest to NUMBER, then the one of smaller absolute value. NUMBER is a
real and TOLERANCE a non-negative real; a float is read as (RATIONAL x). With
tolerance 0 the value is the number itself."
  (check-type number real)
  (check-type tolerance (real 0))
  (let ((x (rational number))
        (tolerance (rational tolerance)))
    (if (zerop tolerance)
        x
        (let* ((low (- x tolerance))
               (high (+ x tolerance))
               (q (denominator (simplest-in low high)))
               ;; the two neighbours of X with denominator Q; the interval is
               ;; symmetric around X, so at least one of them is inside
               (below (/ (floor (* x q)) q))
               (above (/ (ceiling (* x q)) q)))
          (cond ((< below low) above)
                ((> above high) below)
                ((< (- x below) (- above x)) below)
                ((< (- above x) (- x below)) above)
                ((<= (abs below) (abs above)) below)
                (t above))))))
