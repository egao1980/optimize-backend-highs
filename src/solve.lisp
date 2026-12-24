(in-package #:optimize-backend-highs)

;;; BACKEND-SOLVE: the runs that decide a problem, the budget and the
;;; statistics.

(define-condition highs-undecided (optimize-error)
  ((status :initarg :status :reader highs-undecided-status))
  (:report (lambda (condition stream)
             (format stream "HiGHS did not decide the problem: its runs ended with the model status ~S and no answer with a certificate."
                     (highs-undecided-status condition))))
  (:documentation "HiGHS ended in a status that is not an answer, or gave an answer without
the numbers of its certificate, and the further runs did not resolve it."))

(define-condition highs-cost-range (optimize-error)
  ((variable :initarg :variable :reader highs-cost-range-variable)
   (cost :initarg :cost :reader highs-cost-range-cost)
   (largest :initarg :largest :reader highs-cost-range-largest))
  (:report (lambda (condition stream)
             (format stream "HiGHS cannot decide the problem: the objective coefficient ~A of ~S is beyond what it resolves next to ~A, the largest. It takes a cost below 1/10000000~:[ of the largest~;~] for zero."
                     (highs-cost-range-cost condition)
                     (highs-cost-range-variable condition)
                     (highs-cost-range-largest condition)
                     (<= 1/10000 (highs-cost-range-largest condition) 1000000))))
  (:documentation "The objective has a non-zero coefficient that HiGHS, computing in
doubles with an absolute tolerance, would take for zero: its optimum would be
that of another objective. Signalled before HiGHS is run."))

(defun usable-ray (ray)
  "RAY when it has a non-zero entry, else NIL: a ray of zeros proves nothing."
  (and ray (notevery #'zerop ray) ray))

(defun check-cost-range (backend lp)
  "Signal HIGHS-COST-RANGE when LP has a cost HiGHS cannot see. The statistics
of BACKEND are then those of a solve that did not run HiGHS."
  (let ((column (cost-below-resolution lp)))
    (when column
      (setf (slot-value backend 'statistics) (list :iterations 0 :status :notset))
      (error 'highs-cost-range
             :variable (svref (lp-names lp) column)
             :cost (svref (lp-costs lp) column)
             :largest (largest-magnitude (lp-costs lp))))))

(defun attempt (backend lp allowance)
  "Solve LP from the model with at most ALLOWANCE simplex iterations over all
its HiGHS runs, or without a limit when ALLOWANCE is NIL. Six values: true
when HiGHS answered, the model status of the last run, the iterations of all
runs, and for an answer the column values, the row duals and the ray. Not
answered: a run stopped at its limit, or a further run was needed with
nothing left. A status that is no answer and that the further runs do not
resolve is the error HIGHS-UNDECIDED."
  (let ((used 0)
        (status :notset))
    (labels ((undecided (last-status)
               (setf (slot-value backend 'statistics)
                     (list :iterations used :status last-status))
               (error 'highs-undecided :status last-status))
             (out ()
               (return-from attempt (values nil status used nil nil nil)))
             (answer (values row-duals ray)
               (return-from attempt (values t status used values row-duals ray)))
             (run (costs strategy &optional spanning-row)
               ;; four values: the status, the values, the row duals, the ray
               (let ((limit (and allowance (- allowance used))))
                 ;; never a run with limit 0: HiGHS answers a problem that
                 ;; needs no iteration whatever the limit
                 (when (eql limit 0)
                   (out))
                 (multiple-value-bind (last-status iterations values row-duals ray)
                     (highs-run lp costs strategy limit :spanning-row spanning-row)
                   (incf used iterations)
                   (setf status last-status)
                   (when (eq status :iteration-limit)
                     (if (and limit (>= iterations limit))
                         (out)
                         (undecided status)))
                   (unless (and (finite-doubles-p values)
                                (finite-doubles-p row-duals)
                                (finite-doubles-p ray))
                     (undecided status))
                   (values status values row-duals (usable-ray ray)))))
             (dual-run ()
               ;; infeasible without a ray: the same rows with zero costs and
               ;; the dual simplex, which ends with one
               (multiple-value-bind (status values row-duals ray)
                   (run (lp-zero-costs lp) 1)
                 (if (and (eq status :infeasible) ray)
                     (answer values row-duals ray)
                     (undecided status))))
             (primal-run ()
               ;; unbounded without a ray: the primal simplex gives the point
               ;; and the ray. A model without rows gets the spanning row,
               ;; else HiGHS would not run its simplex at all
               (multiple-value-bind (status values row-duals ray)
                   (run (lp-highs-costs lp) 4 t)
                 (if (and (eq status :unbounded) ray)
                     (answer values row-duals ray)
                     (undecided status)))))
      (multiple-value-bind (status values row-duals ray)
          (run (lp-highs-costs lp) nil)
        (case status
          (:optimal (answer values row-duals ray))
          (:infeasible (if ray (answer values row-duals ray) (dual-run)))
          (:unbounded (if ray (answer values row-duals ray) (primal-run)))
          (:unbounded-or-infeasible
           ;; the same rows with zero costs: feasible or not
           (multiple-value-bind (status values row-duals ray)
               (run (lp-zero-costs lp) nil)
             (case status
               (:optimal (primal-run))
               (:infeasible (if ray (answer values row-duals ray) (dual-run)))
               (t (undecided status)))))
          (t (undecided status)))))))

(defmethod backend-solve ((backend highs-backend) problem &key budget)
  (let* ((lp (problem-lp problem))
         (early (lp-answer lp))
         (tolerance (highs-backend-tolerance backend))
         ;; the budget, plus every number given to STORE-VALUE
         (allowance budget))
    ;; an answer without HiGHS does not depend on the objective
    (unless early
      (check-cost-range backend lp))
    (loop
      (multiple-value-bind (answered status iterations values row-duals ray)
          (cond ((eql allowance 0) (values nil :notset 0))
                (early (values t :notset 0))
                ;; every attempt starts from the model, so the iterations
                ;; are the problem's, however the steps were allowed
                (t (attempt backend lp allowance)))
        (setf (slot-value backend 'statistics)
              (list :iterations iterations :status status))
        ;; the iterations, plus one closing step
        (when (and answered
                   (or (null allowance) (>= allowance (1+ iterations))))
          (return (if early
                      (apply #'make-solution problem (first early)
                             :exact-p nil (rest early))
                      (reconstruct problem lp status values row-duals ray
                                   tolerance))))
        ;; no handle is open here: a handler may leave non-locally
        (let ((more (signal-budget-exceeded budget)))
          (if more
              (incf allowance more)
              (return (make-solution problem :budget :exact-p nil))))))))
