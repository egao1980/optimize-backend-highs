(in-package #:optimize-backend-highs/tests)

;;; The exact simplex backend as oracle, on problems from the protocol's
;;; generator.

;;; Small problems: every vertex and dual has a denominator far below what
;;; the default tolerance separates (at most 51 on these seeds), so the
;;; answer is the exact one, certificate included.

(defun expect-the-exact-answer (problem)
  (let ((expected (solve problem :backend (exact-backend)))
        (solution (answer problem)))
    (expect-certified problem solution (solution-status expected))
    (ok (eql (solution-objective solution) (solution-objective expected)))))

(deftest-parametrize generated-problems-equal-the-exact-simplex
    ((seed) :rows (loop for seed from 0 below 40 collect (list seed)))
  (expect-the-exact-answer (random-problem seed :variables 4 :constraints 5)))

;;; Larger problems: the denominators grow (up to 5013 at 8 x 10, beyond
;;; 2^19 at 12 x 14 on these seeds) and the reconstruction need not hit the
;;; exact vertex. The status is still the exact backend's, the certificate
;;; is there and well formed whether or not the exact checker accepts it,
;;; and the objective is within 1/1000000 of the exact one, relative to its
;;; magnitude (at least 1).

(defun expect-the-answer-within-tolerance (problem)
  (let* ((expected (solve problem :backend (exact-backend)))
         (status (solution-status expected))
         (solution (answer problem))
         (certificate (solution-certificate solution)))
    (ok (eq (solution-status solution) status))
    (ok (not (solution-exact-p solution)))
    (ok (and (consp certificate) (eq (first certificate) status)))
    (multiple-value-bind (accepted reason) (check-certificate problem certificate)
      (ok (or (eq accepted t)
              (and (null accepted) (keywordp reason) (not (eq reason :malformed))))))
    (when (eq status :optimal)
      (ok (every #'rationalp (mapcar #'cdr (solution-values solution))))
      (let ((exact (solution-objective expected))
            (found (solution-objective solution)))
        (if exact
            (ok (<= (abs (- found exact)) (* 1/1000000 (max 1 (abs exact)))))
            (ok (null found)))))))

(deftest-parametrize generated-8x10-problems-agree-with-the-exact-simplex
    ((seed) :rows (loop for seed from 0 below 40 collect (list seed)))
  (expect-the-answer-within-tolerance (random-problem seed :variables 8 :constraints 10)))

(deftest-parametrize generated-12x14-problems-agree-with-the-exact-simplex
    ((seed) :rows (loop for seed from 0 below 30 collect (list seed)))
  (expect-the-answer-within-tolerance (random-problem seed :variables 12 :constraints 14)))
