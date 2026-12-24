(in-package #:optimize-backend-highs/tests)

;;; Budget. A step is one HiGHS simplex iteration, plus one closing step:
;;; a solve that HiGHS finishes in N iterations takes N + 1 steps, whatever
;;; the budget was and however the steps were allowed.

(defun budget-run (problem budget allowance)
  "PROBLEM solved on a fresh backend under BUDGET; each time it runs out
ALLOWANCE more steps are allowed with STORE-VALUE, or none when ALLOWANCE is
NIL. Three values: the solution, the budgets the condition reported, first
signal first, and the backend."
  (let ((backend (new-backend))
        (reported '()))
    (values (handler-bind ((optimize-budget-exceeded
                             (lambda (condition)
                               (push (optimize-budget-exceeded-budget condition) reported)
                               (when allowance
                                 (store-value allowance condition)))))
              (solve problem :backend backend :budget budget))
            (reverse reported)
            backend)))

(defun expect-out-of-budget (solution)
  (ok (eq (solution-status solution) :budget))
  (ok (null (solution-values solution)))
  (ok (null (solution-objective solution)))
  (ok (null (solution-duals solution)))
  (ok (null (solution-certificate solution)))
  (ok (not (solution-exact-p solution))))

(deftest budget-zero-runs-out
  ;; every solve takes the closing step, also one answered without HiGHS
  (dolist (problem (list (production-problem) (three-rows-problem) (half-line-problem)
                         (crossed-bounds-problem) (false-row-problem)
                         (make-problem :variables '(x)) (make-problem)))
    (multiple-value-bind (solution reported backend) (budget-run problem 0 nil)
      (expect-out-of-budget solution)
      (ok (eq (solution-problem solution) problem))
      (ok (equal reported '(0)))
      ;; HiGHS was not run
      (ok (equal (highs-backend-statistics backend) '(:iterations 0 :status :notset))))))

(deftest budget-exceeded-is-signalled-not-an-error
  (ok (not (typep (make-condition 'optimize-budget-exceeded :budget 0) 'error)))
  ;; unhandled, the answer is a :budget solution
  (expect-out-of-budget (answer (production-problem) :budget 0)))

(deftest-parametrize budget-is-iterations-plus-one
    ((name) :rows '((production) (thirds) (three-rows) (row-against-bounds) (half-line)
                    (line) (bounds-only) (crossed-bounds) (false-row) (no-rows)
                    (transportation) (assignment)))
  (let* ((problem (ecase name
                    (production (production-problem))
                    (thirds (thirds-problem))
                    (three-rows (three-rows-problem))
                    (row-against-bounds (row-against-bounds-problem))
                    (half-line (half-line-problem))
                    (line (line-problem :slope 2))
                    (bounds-only (bounds-only-problem))
                    (crossed-bounds (crossed-bounds-problem))
                    (false-row (false-row-problem))
                    (no-rows (make-problem :variables '(x)))
                    (transportation (constructed-problem :transportation 2 4 5))
                    (assignment (constructed-problem :assignment 2 5))))
         (free-backend (new-backend))
         (status (solution-status (solve problem :backend free-backend)))
         (iterations (getf (highs-backend-statistics free-backend) :iterations))
         (steps (1+ iterations)))
    (ok (member status '(:optimal :infeasible :unbounded)))
    ;; a budget of exactly the steps is enough, and the count is the same
    (multiple-value-bind (solution reported backend) (budget-run problem steps nil)
      (ok (eq (solution-status solution) status))
      (ok (null reported))
      (ok (eql (getf (highs-backend-statistics backend) :iterations) iterations)))
    ;; one below runs out, once
    (multiple-value-bind (solution reported) (budget-run problem (1- steps) nil)
      (expect-out-of-budget solution)
      (ok (equal reported (list (1- steps)))))
    ;; allowed one step at a time it runs out once per step, and reports the
    ;; budget it was given each time
    (multiple-value-bind (solution reported backend) (budget-run problem 0 1)
      (ok (eq (solution-status solution) status))
      (ok (= (length reported) steps))
      (ok (every #'zerop reported))
      (ok (eql (getf (highs-backend-statistics backend) :iterations) iterations)))
    ;; STORE-VALUE goes on to the same answer, certificate included
    (multiple-value-bind (solution reported) (budget-run problem (1- steps) 1)
      (ok (= (length reported) 1))
      (expect-certified problem solution status))
    (multiple-value-bind (solution reported) (budget-run problem 0 steps)
      (ok (= (length reported) 1))
      (expect-certified problem solution status))
    ;; more than enough changes nothing
    (multiple-value-bind (solution reported backend) (budget-run problem (+ steps 1000) nil)
      (ok (eq (solution-status solution) status))
      (ok (null reported))
      (ok (eql (getf (highs-backend-statistics backend) :iterations) iterations)))))

(deftest no-budget-is-no-limit
  (multiple-value-bind (solution reported)
      (budget-run (constructed-problem :transportation 1 12 30) nil nil)
    (ok (eq (solution-status solution) :optimal))
    (ok (null reported))))
