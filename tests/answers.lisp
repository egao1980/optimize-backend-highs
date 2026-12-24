(in-package #:optimize-backend-highs/tests)

;;; Answers to fixed problems: statuses, values, duals and certificates. The
;;; numbers are exact rationals although HiGHS computed in doubles: each is
;;; the simplest rational within the tolerance of what HiGHS returned.

(defun expect-optimum (problem objective values duals)
  "The backend finds PROBLEM :OPTIMAL with OBJECTIVE at VALUES, its only
optimal point, with DUALS, its only dual solution, and a certificate the
exact checker accepts. Returns the solution."
  (let ((solution (answer problem)))
    (expect-certified problem solution :optimal)
    (ok (eql (solution-objective solution) objective))
    (ok (equal (solution-values solution) values))
    (ok (equal (solution-duals solution) duals))
    solution))

(deftest optimum-of-a-maximisation
  (expect-optimum (production-problem) 34 '((x . 6) (y . 4)) '((c1 . 7/3) (c3 . 2/3))))

(deftest optimum-of-a-minimisation-with-free-variables-and-a-constant
  (expect-optimum (free-problem) 19 '((x . 3) (y . 1)) '((e . 5/2) (h . -1/2))))

(deftest duals-of-bounds
  ;; HiGHS reports them as column duals; the protocol has them on the rows
  ;; (:lower x) and (:upper x)
  (expect-optimum (bounds-only-problem) 19 '((x . 4) (y . -2) (z . 5))
                  '(((:upper x) . 2) ((:lower y) . -3) ((:upper z) . 1)))
  (expect-optimum (row-and-bound-problem) 4 '((x . 2) (y . 2))
                  '((r . 1) ((:upper y) . -1))))

(deftest optimum-of-one-third
  (let ((solution (expect-optimum (thirds-problem) 2/3 '((x . 1/3) (y . 1/3))
                                  '((p . 1/3) (q . 1/3)))))
    (ok (eql (solution-value solution 'x) 1/3)))
  (expect-optimum (sevenths-problem) 1/3 '((x . 1/3)) '((a . 1/3))))

(deftest no-objective-is-feasibility
  (let* ((problem (make-problem :variables '((x :lower 1 :upper 2))
                                :constraints '((>= x 1))))
         (solution (answer problem)))
    (expect-certified problem solution :optimal)
    (ok (null (solution-objective solution)))
    (ok (<= 1 (solution-value solution 'x) 2))))

(deftest no-variables
  (let* ((problem (make-problem))
         (solution (answer problem)))
    (expect-certified problem solution :optimal)
    (ok (null (solution-values solution)))
    (ok (null (solution-duals solution)))))

(deftest answers-are-never-marked-exact
  (dolist (problem (list (production-problem) (thirds-problem) (three-rows-problem)
                         (crossed-bounds-problem) (half-line-problem)))
    (ok (not (solution-exact-p (answer problem)))))
  (ok (not (solution-exact-p (answer (production-problem) :budget 0)))))

;;; Infeasible: Farkas multipliers. The row multipliers are HiGHS's dual ray,
;;; negated and scaled so that the largest is 1 in absolute value; those of
;;; the bounds are what cancels them on each variable.

(defun expect-infeasible (problem multipliers)
  "The backend finds PROBLEM :INFEASIBLE with exactly MULTIPLIERS, the one
Farkas ray the problem has."
  (let ((solution (answer problem)))
    (expect-certified problem solution :infeasible)
    (ok (null (solution-values solution)))
    (ok (null (solution-objective solution)))
    (ok (null (solution-duals solution)))
    (ok (equal (solution-certificate solution)
               (list :infeasible :multipliers multipliers)))
    solution))

(deftest infeasible-rows
  (expect-infeasible (two-rows-problem) '((a . -1) (b . 1)))
  (expect-infeasible (three-rows-problem) '((a . 1) (b . -1) (c . -1/2))))

(deftest infeasible-row-against-bounds
  (expect-infeasible (row-against-bounds-problem)
                     '((c . -1) ((:upper x) . 1) ((:upper y) . 1)))
  ;; the scale is that of the rows: the multipliers of bounds follow
  (expect-infeasible (row-against-bounds-problem :scale 2)
                     '((c . -1) ((:upper x) . 2) ((:upper y) . 2))))

(deftest infeasible-without-highs
  ;; lower above upper
  (expect-infeasible (crossed-bounds-problem) '(((:lower x) . -1) ((:upper x) . 1)))
  ;; a constant row that is false: 0 <= -1, 0 >= 1, 0 = 1, 0 = -1
  (expect-infeasible (false-row-problem '(<= 1 0)) '((never . 1)))
  (expect-infeasible (false-row-problem '(>= 0 1)) '((never . -1)))
  (expect-infeasible (false-row-problem '(= (- x x) 1)) '((never . -1)))
  (expect-infeasible (false-row-problem '(= 1 0)) '((never . 1)))
  ;; both: the first in row order, and constraints come before bounds
  (expect-infeasible (make-problem :variables '((x :lower 3 :upper 1))
                                   :constraints '((:constraint never (<= 1 0))))
                     '((never . 1))))

(deftest core-by-the-default-method
  (multiple-value-bind (ids infeasible-p) (infeasible-core (two-rows-problem)
                                                           :backend (new-backend))
    (ok (eq infeasible-p t))
    (ok (equal ids '(a b))))
  (multiple-value-bind (ids infeasible-p) (infeasible-core (row-against-bounds-problem)
                                                           :backend (new-backend))
    (ok (eq infeasible-p t))
    (ok (equal ids '(c (:upper x) (:upper y)))))
  (multiple-value-bind (ids infeasible-p) (infeasible-core (production-problem)
                                                           :backend (new-backend))
    (ok (null infeasible-p))
    (ok (null ids))))

;;; Unbounded: a feasible point and a ray, the largest entry scaled to 1

(defun expect-unbounded (problem ray)
  "The backend finds PROBLEM :UNBOUNDED along exactly RAY, the one improving
direction the problem has, from a feasible point."
  (let* ((solution (answer problem))
         (certificate (solution-certificate solution)))
    (expect-certified problem solution :unbounded)
    (ok (null (solution-values solution)))
    (ok (null (solution-objective solution)))
    (ok (null (solution-duals solution)))
    (ok (feasible-point-p problem (getf (rest certificate) :values)))
    (ok (equal (getf (rest certificate) :ray) ray))
    solution))

(deftest unbounded-problems
  (expect-unbounded (half-line-problem) '((x . -1)))
  (expect-unbounded (line-problem) '((x . 1) (y . 1)))
  (expect-unbounded (line-problem :slope 2) '((x . 1) (y . 1/2))))

;;; Certificates are checked by the protocol, not trusted

(defun changed-certificate (certificate key function)
  "A copy of CERTIFICATE with the numbers under KEY replaced by FUNCTION of
each."
  (let ((copy (copy-list certificate)))
    (setf (getf (rest copy) key)
          (loop for (name . number) in (getf (rest certificate) key)
                collect (cons name (funcall function number))))
    copy))

(deftest tampered-certificates-are-refused
  (let* ((problem (production-problem))
         (certificate (solution-certificate (answer problem))))
    (ok (eq t (check-certificate problem certificate)))
    (ng (check-certificate problem (changed-certificate certificate :values #'1+)))
    (ng (check-certificate problem
                           (changed-certificate certificate :duals (lambda (y) (* 2 y))))))
  (let* ((problem (three-rows-problem))
         (certificate (solution-certificate (answer problem))))
    (ok (eq t (check-certificate problem certificate)))
    (ng (check-certificate problem (changed-certificate certificate :multipliers #'-))))
  (let* ((problem (line-problem :slope 2))
         (certificate (solution-certificate (answer problem))))
    (ok (eq t (check-certificate problem certificate)))
    (ng (check-certificate problem (changed-certificate certificate :ray #'-)))))

;;; The tolerance is the caller's. At 0 every double is taken as the
;;; rational it is: 1/3 is then not reached, the answer comes back all the
;;; same, and the exact checker says why it does not accept it.

(deftest tolerance-zero-takes-the-doubles-as-they-are
  (let* ((problem (thirds-problem))
         (solution (solve problem :backend (new-backend :tolerance 0)))
         (certificate (solution-certificate solution))
         (x (solution-value solution 'x)))
    (ok (eq (solution-status solution) :optimal))
    (ok (not (solution-exact-p solution)))
    (ok (rationalp x))
    (ok (not (eql x 1/3)))
    (ok (< (abs (- x 1/3)) 1/1000000000))
    (ok (< (abs (- (solution-objective solution) 2/3)) 1/1000000000))
    (ok (and (consp certificate) (eq (first certificate) :optimal)))
    (multiple-value-bind (accepted reason) (check-certificate problem certificate)
      (ok (null accepted))
      (ok (member reason '(:infeasible-point :dual-sign :stationarity :duality-gap))))))

(deftest a-coarse-tolerance-rounds-further
  ;; 1/3 is within 1/10 of itself, and nothing simpler is: 0 and 1/2 are not
  (let ((solution (solve (thirds-problem) :backend (new-backend :tolerance 1/10))))
    (ok (equal (solution-values solution) '((x . 1/3) (y . 1/3)))))
  ;; 2/7 is within 1/2 of 0
  (let* ((problem (make-problem :variables '(x)
                                :constraints '((>= (* 7 x) 2))
                                :objective '(:minimize x)))
         (solution (solve problem :backend (new-backend :tolerance 1/2))))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-value solution 'x) 0))
    (ok (null (check-certificate problem (solution-certificate solution))))))
