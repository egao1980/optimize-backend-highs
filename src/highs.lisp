(in-package #:optimize-backend-highs)

;;; The seam to HiGHS: one run of the simplex on a fresh handle. Nothing
;;; else in this system solves through the binding, and nothing here catches
;;; its conditions: a CL-STACK-HIGHS:HIGHS-ERROR passes through as it is.

(defun finite-doubles-p (doubles)
  "True when no element of DOUBLES, a vector of doubles or NIL, is a NaN or an
infinity. Compared with traps masked, so that the test itself cannot trap."
  (cl-stack-highs:without-float-traps
    (every (lambda (v)
             (and (= v v) (<= (abs v) most-positive-double-float)))
           doubles)))

(defun highs-run (lp costs strategy limit &key spanning-row)
  "Solve LP with COSTS (one real per column) by the HiGHS simplex, presolve
off, from the model. STRATEGY is HiGHS's simplex_strategy or NIL for its
default; LIMIT the most iterations allowed or NIL. Five values: the model
status, the simplex iterations made, and as HiGHS gave them, else NIL: the
column values (:OPTIMAL, and :UNBOUNDED with a ray), the row duals
(:OPTIMAL), and the dual ray (:INFEASIBLE) or the primal ray (:UNBOUNDED).

HiGHS answers a model without non-zeros by inspection, without its simplex
and so without a ray. With SPANNING-ROW such a model is given one row, the
sum of the columns with no bound on either side: it constrains nothing and
makes HiGHS run the simplex. The row duals of that run are not returned."
  (cl-stack-highs:with-highs (highs)
    (setf (cl-stack-highs:string-option highs "presolve") "off"
          (cl-stack-highs:string-option highs "solver") "simplex")
    (when strategy
      (setf (cl-stack-highs:int-option highs "simplex_strategy") strategy))
    ;; 2^31 - 1 is HiGHS's own default: no limit
    (when (and limit (< limit 2147483647))
      (setf (cl-stack-highs:int-option highs "simplex_iteration_limit") limit))
    (let ((spanning (and spanning-row (zerop (length (lp-rows lp)))))
          (columns (length (lp-names lp)))
          (sense (if (lp-maximize-p lp) :maximize :minimize)))
      (if spanning
          (cl-stack-highs:load-lp highs
                                  :col-cost costs
                                  :col-lower (lp-lower lp)
                                  :col-upper (lp-upper lp)
                                  :row-lower '(nil)
                                  :row-upper '(nil)
                                  :a-start '(0)
                                  :a-index (loop for j below columns collect j)
                                  :a-value (make-list columns :initial-element 1)
                                  :format :rowwise
                                  :sense sense)
          (cl-stack-highs:load-lp highs
                                  :col-cost costs
                                  :col-lower (lp-lower lp)
                                  :col-upper (lp-upper lp)
                                  :row-lower (lp-row-lower lp)
                                  :row-upper (lp-row-upper lp)
                                  :a-start (lp-starts lp)
                                  :a-index (lp-indices lp)
                                  :a-value (lp-coefficients lp)
                                  :format :rowwise
                                  :sense sense))
      (let ((status (cl-stack-highs:run highs))
            ;; read before a ray is asked for
            (iterations (or (cl-stack-highs:simplex-iteration-count highs) 0)))
        (case status
          (:optimal
           (multiple-value-bind (values column-duals row-values row-duals)
               (cl-stack-highs:solution highs)
             (declare (ignore column-duals row-values))
             (values status iterations values (if spanning nil row-duals) nil)))
          (:infeasible
           (values status iterations nil nil
                   (if spanning nil (values (cl-stack-highs:dual-ray highs)))))
          (:unbounded
           (let ((ray (cl-stack-highs:primal-ray highs)))
             (values status iterations
                     (and ray (values (cl-stack-highs:solution highs)))
                     nil ray)))
          (t
           (values status iterations nil nil nil)))))))
