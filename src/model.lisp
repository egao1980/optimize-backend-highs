(in-package #:optimize-backend-highs)

;;; From a problem to the linear program HiGHS takes: columns are the
;;; variables in declaration order with their bounds, rows the constraint
;;; rows that have terms. The protocol's bound rows are not HiGHS rows. All
;;; numbers stay the problem's rationals; the binding turns them into the
;;; nearest doubles. Costs, and the numbers of a row, that HiGHS would call
;;; excessive go to it divided, in rationals, by the largest of them
;;; (MAGNITUDE-SCALE).

(defstruct (lp (:constructor make-lp) (:copier nil) (:predicate nil))
  "A problem as columns and rows, and its answer when HiGHS is not needed."
  ;; columns
  (names #() :type simple-vector)
  (index nil :type (or null hash-table)) ; name -> column
  (lower #() :type simple-vector)        ; rationals or NIL
  (upper #() :type simple-vector)
  (costs #() :type simple-vector)        ; rationals, 0 without an objective
  (zero-costs #() :type simple-vector)
  ;; the costs HiGHS is given, COSTS divided by COST-SCALE; COSTS itself
  ;; when the scale is 1
  (highs-costs #() :type simple-vector)
  (cost-scale 1 :type (rational (0)))
  (maximize-p nil)
  ;; rows, compressed by rows
  (rows #() :type simple-vector)         ; the protocol's rows (id relation terms rhs)
  (row-lower #() :type simple-vector)
  (row-upper #() :type simple-vector)
  ;; one positive rational per row: what the row was divided by
  (row-scales #() :type simple-vector)
  (starts #() :type simple-vector)
  (indices #() :type simple-vector)
  (coefficients #() :type simple-vector)
  ;; (status . arguments of MAKE-SOLUTION) when answered without HiGHS
  (answer nil :type list))

(defun constant-row-holds-p (relation rhs)
  "True when the row 0 RELATION RHS holds."
  (ecase relation
    (<= (<= 0 rhs))
    (>= (>= 0 rhs))
    (= (zerop rhs))))

(defun false-row-multiplier (relation rhs)
  "The Farkas multiplier that makes the false row 0 RELATION RHS read 0 < 0."
  (ecase relation
    (<= 1)
    (>= -1)
    (= (if (plusp rhs) -1 1))))

(defun answer-without-highs (false-row names lower upper)
  "The answer of a problem that needs no solver, or NIL: a false constant row
(FALSE-ROW, an entry (id . multiplier)), then the first variable whose lower
bound is above its upper bound, then a problem with no variables."
  (cond (false-row
         (list :infeasible :multipliers (list false-row)))
        ((loop for name across names
               for low across lower
               for high across upper
               when (and low high (> low high))
                 return (list :infeasible
                              :multipliers (list (cons (list :lower name) -1)
                                                 (cons (list :upper name) 1)))))
        ((zerop (length names))
         (list :optimal :values '() :duals '()))))

(defun magnitude-scale (largest)
  "The positive rational that the costs, or the numbers of one row, are
divided by before they go to HiGHS, given LARGEST, the largest absolute cost
or coefficient among them. 1 when LARGEST is 0 or lies in [1/10000, 1000000],
the range HiGHS itself accepts without calling the numbers excessively small
or large: such costs and rows go to HiGHS as they are. Otherwise LARGEST, so
that the largest HiGHS sees is 1 or -1.

HiGHS computes with absolute tolerances. It reads a cost of 1e20 and more as
infinite, its ratio test fails from about 1e18, it refuses a coefficient
above 1e15, and under costs far below 1 every basis looks optimal to it. The
scale is exact and so is the way back: the feasible and the optimal points
are the same, and a dual of what HiGHS solved, times the cost scale and
divided by the scale of its row, is a dual of the problem. What scaling
cannot give is range: see COST-BELOW-RESOLUTION."
  (if (or (zerop largest) (<= 1/10000 largest 1000000))
      1
      largest))

(defun largest-magnitude (numbers)
  "The largest absolute value in NUMBERS, a sequence of rationals; 0 when
empty."
  (reduce #'max numbers :key #'abs :initial-value 0))

(defun cost-below-resolution (lp)
  "The column of a cost of LP that HiGHS cannot see, or NIL: a non-zero cost
that, as HiGHS is given it, is below 1/10000000 in absolute value. That is
HiGHS's dual feasibility tolerance, under which it takes a reduced cost for
zero; with such a cost its optimum is that of another objective. The first
such column in declaration order."
  (position-if (lambda (cost) (< 0 (abs cost) 1/10000000))
               (lp-highs-costs lp)))

(defun problem-lp (problem)
  "PROBLEM as an LP."
  (let* ((variables (problem-variables problem))
         (n (length variables))
         (names (make-array n))
         (lower (make-array n))
         (upper (make-array n))
         (index (make-hash-table :test 'eq :size (max 16 n)))
         (costs (make-array n :initial-element 0))
         (kept '())
         (nonzeros 0)
         (false-row nil))
    (loop for variable in variables
          for j from 0
          for name = (variable-name variable)
          do (setf (svref names j) name
                   (svref lower j) (variable-lower variable)
                   (svref upper j) (variable-upper variable)
                   (gethash name index) j))
    ;; the constraint rows come first in PROBLEM-ROWS, the bound rows after
    (loop for row in (problem-rows problem)
          repeat (length (problem-constraints problem))
          do (destructuring-bind (id relation terms rhs) row
               (cond (terms
                      (push row kept)
                      (incf nonzeros (length terms)))
                     ((and (null false-row)
                           (not (constant-row-holds-p relation rhs)))
                      (setf false-row
                            (cons id (false-row-multiplier relation rhs)))))))
    (multiple-value-bind (sense terms) (problem-objective-terms problem)
      (loop for (name . coefficient) in terms
            do (setf (svref costs (gethash name index)) coefficient))
      (let* ((rows (coerce (nreverse kept) 'simple-vector))
             (m (length rows))
             (row-lower (make-array m :initial-element nil))
             (row-upper (make-array m :initial-element nil))
             (starts (make-array m))
             (indices (make-array nonzeros))
             (coefficients (make-array nonzeros))
             (row-scales (make-array m :initial-element 1))
             (position 0))
        (loop for row across rows
              for i from 0
              do (destructuring-bind (id relation terms rhs) row
                   (declare (ignore id))
                   (let* ((scale (magnitude-scale
                                  (largest-magnitude (mapcar #'cdr terms))))
                          (rhs (/ rhs scale)))
                     (setf (svref row-scales i) scale)
                     (ecase relation
                       (<= (setf (svref row-upper i) rhs))
                       (>= (setf (svref row-lower i) rhs))
                       (= (setf (svref row-lower i) rhs
                                (svref row-upper i) rhs)))
                     (setf (svref starts i) position)
                     (loop for (name . coefficient) in terms
                           do (setf (svref indices position) (gethash name index)
                                    (svref coefficients position)
                                    (/ coefficient scale))
                              (incf position)))))
        (let ((scale (magnitude-scale (largest-magnitude costs))))
          (make-lp :names names :index index :lower lower :upper upper
                   :costs costs
                   :zero-costs (make-array n :initial-element 0)
                   :highs-costs (if (eql scale 1)
                                    costs
                                    (map 'simple-vector
                                         (lambda (cost) (/ cost scale))
                                         costs))
                   :cost-scale scale
                   :maximize-p (eq sense :maximize)
                   :rows rows :row-lower row-lower :row-upper row-upper
                   :row-scales row-scales
                   :starts starts :indices indices :coefficients coefficients
                   :answer (answer-without-highs false-row names lower upper)))))))
