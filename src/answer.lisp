(in-package #:optimize-backend-highs)

;;; From HiGHS's doubles to a solution. Every number goes through
;;; SIMPLEST-RATIONAL; duals and multipliers of bounds are exact residuals
;;; over the reconstructed row numbers and the problem's own coefficients.
;;; Nothing here checks or repairs the answer: that is the protocol's checker.

(defun reconstruct-number (double tolerance)
  "DOUBLE as the simplest rational within TOLERANCE, relative to its
magnitude above 1."
  (let ((x (rational double)))
    (simplest-rational x (* tolerance (max 1 (abs x))))))

(defun reconstruct-values (lp doubles tolerance)
  "The alist of every variable of LP and its reconstructed value."
  (loop for name across (lp-names lp)
        for double across doubles
        collect (cons name (reconstruct-number double tolerance))))

(defun reconstruct-ray (ray tolerance negate)
  "RAY, doubles not all zero, divided in rationals by its largest absolute
entry, each entry then the simplest rational within TOLERANCE; negated when
NEGATE. A vector of rationals."
  (let* ((rationals (map 'vector #'rational ray))
         (largest (reduce #'max rationals :key #'abs))
         (scale (if negate (- largest) largest)))
    (map 'vector
         (lambda (entry) (simplest-rational (/ entry scale) tolerance))
         rationals)))

(defun row-entries (lp numbers)
  "The alist (row id . number) of the rows of LP with a non-zero number."
  (loop for row across (lp-rows lp)
        for number across numbers
        unless (zerop number)
          collect (cons (first row) number)))

(defun subtract-rows (lp numbers residuals)
  "Subtract from RESIDUALS, one rational per column, the combination of the
rows of LP with NUMBERS, one rational per row: r_j - sum_i y_i a_ij, with the
problem's own coefficients. One pass over the non-zeros. Returns RESIDUALS."
  (let ((index (lp-index lp)))
    (loop for row across (lp-rows lp)
          for number across numbers
          unless (zerop number)
            do (loop for (name . coefficient) in (third row)
                     do (decf (svref residuals (gethash name index))
                              (* number coefficient))))
    residuals))

(defun bound-entries (lp residuals lower-when-positive)
  "The alist of bound ids and non-zero RESIDUALS: a positive one goes to
(:lower x) when LOWER-WHEN-POSITIVE and to (:upper x) otherwise, a negative
one the other way. A residual whose variable has no bound on that side is
left out."
  (loop for name across (lp-names lp)
        for residual across residuals
        for low across (lp-lower lp)
        for high across (lp-upper lp)
        unless (zerop residual)
          append (if (eq (plusp residual) (and lower-when-positive t))
                     (and low (list (cons (list :lower name) residual)))
                     (and high (list (cons (list :upper name) residual))))))

(defun reconstruct (problem lp status values row-duals ray tolerance)
  "The solution of PROBLEM for STATUS, :OPTIMAL, :INFEASIBLE or :UNBOUNDED,
from what HiGHS gave for LP: the column VALUES, the ROW-DUALS and the RAY
(dual when infeasible, primal when unbounded), within TOLERANCE."
  (let ((tolerance (rational tolerance)))
    (ecase status
      (:optimal
       (let* ((duals (map 'vector
                          (lambda (double) (reconstruct-number double tolerance))
                          row-duals))
              ;; r_j = c_j - sum_i y_i a_ij
              (residuals (subtract-rows lp duals (copy-seq (lp-costs lp)))))
         (make-solution problem :optimal
                        :values (reconstruct-values lp values tolerance)
                        :duals (nconc (row-entries lp duals)
                                      (bound-entries lp residuals
                                                     (not (lp-maximize-p lp))))
                        :exact-p nil)))
      (:infeasible
       ;; the protocol's multipliers of rows are HiGHS's dual ray negated
       (let* ((multipliers (reconstruct-ray ray tolerance t))
              ;; w_j = - sum_i y_i a_ij
              (residuals (subtract-rows lp multipliers
                                        (copy-seq (lp-zero-costs lp)))))
         (make-solution problem :infeasible
                        :multipliers (nconc (row-entries lp multipliers)
                                            (bound-entries lp residuals nil))
                        :exact-p nil)))
      (:unbounded
       (let ((direction (reconstruct-ray ray tolerance nil)))
         (make-solution problem :unbounded
                        :values (reconstruct-values lp values tolerance)
                        :ray (loop for name across (lp-names lp)
                                   for entry across direction
                                   unless (zerop entry)
                                     collect (cons name entry))
                        :exact-p nil))))))
