(in-package #:optimize-backend-highs/tests)

;;; Integral problems: transportation and assignment. Their vertices and
;;; duals are integers, so the reconstruction is exact at any size and the
;;; protocol's exact checker accepts the certificate. The optimum and the
;;; only optimal point are known by construction (see problems.lisp).
;;;
;;; For scale, optimize-backend-simplex 0.1.0 on the same problems (SBCL
;;; 2.6.11, this machine): 600 variables in 0.06 s, 2400 in 1.2 s, 6000 in
;;; 7.5 s, and 15000 (100 x 150) not finished after 8 minutes.

(defparameter *seconds-for-hundreds* 20
  "The time bound, in seconds, of one solve of a problem of several hundred
variables.")

(defparameter *seconds-for-thousands* 60
  "The time bound, in seconds, of one solve of a problem of thousands of
variables.")

(defun expect-constructed (seconds kind seed &rest size)
  "The constructed problem is answered :OPTIMAL at its only optimal point,
with the objective known by construction and a certificate the exact checker
accepts, and the solve takes less than SECONDS."
  (multiple-value-bind (problem objective values) (apply #'constructed-problem kind seed size)
    (let* ((backend (new-backend))
           (start (get-internal-real-time))
           (solution (solve problem :backend backend))
           (elapsed (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
      (expect-certified problem solution :optimal)
      (ok (eql (solution-objective solution) objective))
      (ok (equal (solution-values solution) values))
      (ok (every #'integerp (mapcar #'cdr (solution-duals solution))))
      (ok (< elapsed seconds))
      (ok (eq (getf (highs-backend-statistics backend) :status) :optimal)))))

(deftest-parametrize the-fixtures-are-optimal-by-construction
    ((kind seed size)
     :rows '((:transportation 1 (3 4))
             (:transportation 1 (12 30))
             (:transportation 2 (20 25))
             (:transportation 3 (20 30))
             (:transportation 5 (40 60))
             (:assignment 1 (4))
             (:assignment 1 (20))
             (:assignment 2 (25))
             (:assignment 5 (50))))
  ;; No backend: the duals built with the problem prove its optimum to the
  ;; exact checker.
  (multiple-value-bind (problem objective values duals)
      (apply #'constructed-problem kind seed size)
    (ok (eq t (check-certificate problem (list :optimal :values values :duals duals))))
    (ok (eql objective
             (multiple-value-bind (sense terms constant) (problem-objective-terms problem)
               (declare (ignore sense))
               (+ constant (loop for (name . coefficient) in terms
                                 sum (* coefficient (cdr (assoc name values))))))))))

(deftest-parametrize small-constructed-problems-equal-the-exact-simplex
    ((kind seed size)
     :rows '((:transportation 1 (3 4))
             (:transportation 4 (6 8))
             (:assignment 1 (4))
             (:assignment 3 (7))))
  ;; The oracle agrees with the construction
  (multiple-value-bind (problem objective values) (apply #'constructed-problem kind seed size)
    (let ((expected (solve problem :backend (exact-backend))))
      (ok (eql (solution-objective expected) objective))
      (ok (equal (solution-values expected) values)))
    (apply #'expect-constructed *seconds-for-hundreds* kind seed size)))

(deftest-parametrize transportation-problems-of-several-hundred-variables
    ((seed sources sinks)
     (1 12 30)
     (2 20 25)
     (3 20 30))
  (expect-constructed *seconds-for-hundreds* :transportation seed sources sinks))

(deftest-parametrize assignment-problems-of-several-hundred-variables
    ((seed size)
     (1 20)
     (2 25))
  (expect-constructed *seconds-for-hundreds* :assignment seed size))

(deftest-parametrize constructed-problems-of-thousands-of-variables
    ((kind seed size)
     ;; the last is beyond the exact simplex: it did not finish it in 8 minutes
     :rows '((:transportation 5 (40 60))
             (:assignment 5 (50))
             (:transportation 7 (100 150))))
  (apply #'expect-constructed *seconds-for-thousands* kind seed size))
