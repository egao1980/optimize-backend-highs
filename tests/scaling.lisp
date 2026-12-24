(in-package #:optimize-backend-highs/tests)

;;; Numbers outside what HiGHS takes. It reads a cost of 1e20 and more as
;;; infinite and ends :UNKNOWN, fails its ratio test from about 1e18, refuses
;;; a coefficient above 1e15, and a number beyond the doubles cannot be
;;; passed at all. The answer is the caller's problem's all the same: the
;;; expected numbers are worked out by hand, or come from the exact simplex.
;;; What no scaling gives is range: an objective HiGHS cannot tell from
;;; another is refused, not answered.

(defun scaled-objective (problem factor)
  "PROBLEM with its objective expression multiplied by FACTOR, a positive
rational: the same optimal points, the objective and every dual FACTOR times
as large."
  (let ((form (copy-list (problem-form problem))))
    (destructuring-bind (sense expression) (getf (rest form) :objective)
      (setf (getf (rest form) :objective)
            (list sense (list '* factor expression))))
    (read-problem form)))

(defun scaled-rows (problem factor &optional (ids nil some-p))
  "PROBLEM with both sides of its constraints multiplied by FACTOR, a
positive rational; with IDS, of those constraints only. The same points and
the same objective; the dual of a scaled row is FACTOR times smaller."
  (let ((form (copy-list (problem-form problem))))
    (setf (getf (rest form) :constraints)
          (loop for constraint in (getf (rest form) :constraints)
                collect (destructuring-bind (tag id (relation left right)) constraint
                          (if (or (not some-p) (member id ids))
                              (list tag id (list relation
                                                 (list '* factor left)
                                                 (list '* factor right)))
                              constraint))))
    (read-problem form)))

(defun same-entries-p (alist expected)
  "True when ALIST and EXPECTED hold the same (key . number) entries."
  (and (= (length alist) (length expected))
       (every (lambda (entry) (member entry alist :test #'equal)) expected)))

(defun times (factor alist)
  "ALIST with every number multiplied by FACTOR."
  (loop for (key . number) in alist collect (cons key (* factor number))))

(defun row-duals-over (factor alist)
  "ALIST with the number of every constraint id divided by FACTOR; the
entries of bounds, (:lower x) and (:upper x), as they are."
  (loop for (key . number) in alist
        collect (cons key (if (consp key) number (/ number factor)))))

(defparameter *cost-factors*
  (list (expt 10 7) (expt 10 19) (expt 10 30) (expt 10 400)
        (/ (expt 2 100) 3) (/ (expt 10 30)) (/ (expt 10 400)))
  "Factors that take the costs of the fixed problems out of HiGHS's range:
just past what it calls excessive, where its ratio test fails, past its
infinite cost, past the doubles; and as far below.")

(defun huge-costs-problem ()
  "Minimise 10^30 x + 2 10^30 y on x + y >= 4 (r), x - y <= 2 (h), both from
0. x is the cheaper, so as much x as h allows: x = y + 2 and x + y = 4, the
point (3, 1), 5 10^30. Duals: r + h = 10^30 (x) and r - h = 2 10^30 (y), so
r is 3/2 10^30 and h is -1/2 10^30."
  (make-problem :variables '((x :lower 0) (y :lower 0))
                :constraints '((:constraint r (>= (+ x y) 4))
                               (:constraint h (<= (- x y) 2)))
                :objective `(:minimize (+ (* ,(expt 10 30) x)
                                          (* ,(* 2 (expt 10 30)) y)))))

(defun mixed-costs-on-a-bound-problem (small)
  "Minimise 10^30 x + SMALL y on x + y >= 5 (r), x >= 0, 0 <= y <= 3, with
0 < SMALL < 10^30. y is the cheaper, so y = 3 and x = 2: 2 10^30 + 3 SMALL.
Duals: r is 10^30 (x is free to move), then 10^30 + yu = SMALL: (:upper y)
is SMALL - 10^30."
  (make-problem :variables '((x :lower 0) (y :lower 0 :upper 3))
                :constraints '((:constraint r (>= (+ x y) 5)))
                :objective `(:minimize (+ (* ,(expt 10 30) x) (* ,small y)))))

(defun mixed-costs-on-a-row-problem (small)
  "Minimise 10^30 x + SMALL y on x + y >= 4 (r), both from 0, with
0 < SMALL < 10^30: y = 4 and x = 0, 4 SMALL. Duals: r is SMALL (y is free to
move) and (:lower x) is 10^30 - SMALL."
  (make-problem :variables '((x :lower 0) (y :lower 0))
                :constraints '((:constraint r (>= (+ x y) 4)))
                :objective `(:minimize (+ (* ,(expt 10 30) x) (* ,small y)))))

(deftest huge-costs-by-hand
  (let ((scale (expt 10 30)))
    (expect-optimum (huge-costs-problem) (* 5 scale) '((x . 3) (y . 1))
                    `((r . ,(* 3/2 scale)) (h . ,(* -1/2 scale))))))

(deftest the-scale-of-the-objective-does-not-change-the-answer
  ;; each fixed problem with its objective times each factor: the point of
  ;; the problem as it was, the objective and the duals the factor times
  ;; those, an accepted certificate, and the same as the exact simplex on
  ;; the scaled problem itself
  (dolist (make (list #'production-problem #'free-problem #'bounds-only-problem
                      #'row-and-bound-problem #'thirds-problem
                      #'sevenths-problem))
    (let* ((plain (funcall make))
           (reference (solve plain :backend (exact-backend))))
      (dolist (factor *cost-factors*)
        (let* ((problem (scaled-objective plain factor))
               (solution (answer problem))
               (exact (solve problem :backend (exact-backend))))
          (expect-certified problem solution :optimal)
          (ok (equal (solution-values solution) (solution-values reference)))
          (ok (eql (solution-objective solution)
                   (* factor (solution-objective reference))))
          (ok (same-entries-p (solution-duals solution)
                              (times factor (solution-duals reference))))
          (ok (eq (solution-status exact) :optimal))
          (ok (equal (solution-values solution) (solution-values exact)))
          (ok (eql (solution-objective solution) (solution-objective exact)))
          (ok (same-entries-p (solution-duals solution)
                              (solution-duals exact))))))))

(deftest mixed-costs-within-range
  ;; 10^30 next to 10^27: a thousand to one, which a double solver resolves
  (let* ((large (expt 10 30))
         (small (expt 10 27)))
    (flet ((expect (problem objective values duals)
             (expect-optimum problem objective values duals)
             (let ((exact (solve problem :backend (exact-backend))))
               (ok (eql (solution-objective exact) objective))
               (ok (equal (solution-values exact) values))
               (ok (same-entries-p (solution-duals exact) duals)))))
      (expect (mixed-costs-on-a-bound-problem small)
              (+ (* 2 large) (* 3 small)) '((x . 2) (y . 3))
              `((r . ,large) ((:upper y) . ,(- small large))))
      (expect (mixed-costs-on-a-row-problem small)
              (* 4 small) '((x . 0) (y . 4))
              `((r . ,small) ((:lower x) . ,(- large small)))))))

(deftest costs-beyond-range-are-refused
  ;; 10^30 next to 1: HiGHS would take the 1 for zero and answer another
  ;; problem. The exact simplex answers; this backend says it cannot
  (dolist (problem (list (mixed-costs-on-a-bound-problem 1)
                         (mixed-costs-on-a-row-problem 1)
                         ;; the same with nothing scaled: 1 next to 10^-9
                         (make-problem
                          :variables '((x :lower 0) (y :lower 0))
                          :constraints '((:constraint r (>= (+ x y) 4)))
                          :objective '(:minimize (+ x (* 1/1000000000 y))))))
    (let ((backend (new-backend)))
      (ok (eq (solution-status (solve problem :backend (exact-backend))) :optimal))
      (ok (signals (solve problem :backend backend) 'optimize-error))
      ;; before HiGHS is run, whatever the budget
      (ok (equal (highs-backend-statistics backend)
                 '(:iterations 0 :status :notset)))
      (ok (signals (solve problem :backend backend :budget 0) 'optimize-error))))
  ;; a ratio of 10^7 is the last that is not refused
  (ok (eq (solution-status (answer (mixed-costs-on-a-row-problem (expt 10 23))))
          :optimal))
  (ok (signals (answer (mixed-costs-on-a-row-problem (1- (expt 10 23))))
               'optimize-error))
  ;; an answer that needs no solver does not depend on the objective
  (let ((solution (answer (make-problem
                           :variables '((x :lower 3 :upper 1) y)
                           :objective `(:minimize (+ (* ,(expt 10 30) x) y))))))
    (ok (eq (solution-status solution) :infeasible))
    (ok (eq t (check-certificate (solution-problem solution)
                                 (solution-certificate solution))))))

(deftest huge-costs-on-unbounded-and-infeasible-problems
  (dolist (factor *cost-factors*)
    (expect-unbounded (scaled-objective (half-line-problem) factor) '((x . -1)))
    (expect-unbounded (scaled-objective (line-problem :slope 2) factor)
                      '((x . 1) (y . 1/2))))
  ;; the rows of TWO-ROWS-PROBLEM under an objective HiGHS cannot take
  (expect-infeasible
   (make-problem :variables '(x y)
                 :constraints '((:constraint a (>= x 5))
                                (:constraint b (<= x 3))
                                (:constraint idle (<= y 10)))
                 :objective `(:minimize (* ,(expt 10 30) (+ x y))))
   '((a . -1) (b . 1))))

(deftest huge-costs-keep-the-budget-law
  ;; N of the scaled problem is its own, the same on every solve; a budget of
  ;; N + 1 answers and a budget of N does not
  (let* ((problem (huge-costs-problem))
         (backend (new-backend))
         (iterations (progn (solve problem :backend backend)
                            (getf (highs-backend-statistics backend) :iterations))))
    (ok (typep iterations '(integer 1)))
    (ok (equal (highs-backend-statistics backend)
               (list :iterations iterations :status :optimal)))
    (ok (eq (solution-status (solve problem :backend backend
                                            :budget (1+ iterations)))
            :optimal))
    (ok (eq (solution-status (solve problem :backend backend :budget iterations))
            :budget))))

(deftest the-scale-of-a-row-does-not-change-the-answer
  ;; each fixed problem with both sides of every row times each factor: the
  ;; same point and objective, the row duals the factor times smaller, the
  ;; bound duals as they were, an accepted certificate, and the same as the
  ;; exact simplex on the scaled problem itself
  (dolist (make (list #'production-problem #'free-problem
                      #'row-and-bound-problem #'thirds-problem
                      #'sevenths-problem))
    (let* ((plain (funcall make))
           (reference (solve plain :backend (exact-backend))))
      (dolist (factor *cost-factors*)
        (let* ((problem (scaled-rows plain factor))
               (solution (answer problem))
               (exact (solve problem :backend (exact-backend))))
          (expect-certified problem solution :optimal)
          (ok (equal (solution-values solution) (solution-values reference)))
          (ok (eql (solution-objective solution) (solution-objective reference)))
          (ok (same-entries-p (solution-duals solution)
                              (row-duals-over factor (solution-duals reference))))
          (ok (same-entries-p (solution-duals solution)
                              (solution-duals exact))))))))

(deftest huge-rows-by-hand
  ;; ROW-AND-BOUND-PROBLEM with r as 10^30 x + 2 10^30 y >= 6 10^30: the
  ;; point (2, 2) and 4 as before; r's dual is 1/10^30, (:upper y) still -1
  (let ((scale (expt 10 30)))
    (expect-optimum
     (make-problem :variables '((x :lower 0) (y :lower 0 :upper 2))
                   :constraints `((:constraint r (>= (+ (* ,scale x) (* ,(* 2 scale) y))
                                                     ,(* 6 scale))))
                   :objective '(:minimize (+ x y)))
     4 '((x . 2) (y . 2)) `((r . ,(/ scale)) ((:upper y) . -1)))
    ;; costs and rows at once: minimise 10^30 (x + y) on that row. r's dual
    ;; is 1 and (:upper y) is -10^30
    (expect-optimum
     (make-problem :variables '((x :lower 0) (y :lower 0 :upper 2))
                   :constraints `((:constraint r (>= (+ (* ,scale x) (* ,(* 2 scale) y))
                                                     ,(* 6 scale))))
                   :objective `(:minimize (* ,scale (+ x y))))
     (* 4 scale) '((x . 2) (y . 2)) `((r . 1) ((:upper y) . ,(- scale))))))

(deftest huge-rows-of-an-infeasible-problem
  ;; the multipliers are those of the problem's own rows, the largest 1.
  ;; THREE-ROWS-PROBLEM has a 1, b -1, c -1/2
  (dolist (factor (list (expt 10 30) (/ (expt 10 30))))
    (expect-infeasible (scaled-rows (three-rows-problem) factor)
                       '((a . 1) (b . -1) (c . -1/2))))
  ;; b alone 10^30 times larger: its multiplier is 10^30 times smaller
  (expect-infeasible (scaled-rows (three-rows-problem) (expt 10 30) '(b))
                     `((a . 1) (b . ,(/ -1 (expt 10 30))) (c . -1/2)))
  ;; b alone 10^30 times smaller: its multiplier would be 10^30 times
  ;; larger, so it is the 1 and the others are smaller
  (expect-infeasible (scaled-rows (three-rows-problem) (/ (expt 10 30)) '(b))
                     `((a . ,(/ (expt 10 30))) (b . -1)
                       (c . ,(/ -1/2 (expt 10 30))))))

(deftest weights-far-apart
  ;; protocol 0.2.0 solves strengths and :lex objectives by stages on this
  ;; backend. A stage's objective carries the weights, and a later stage
  ;; holds it at its optimum with a row of the same numbers.
  ;; 10^30 |x - 7| + 10^27 |x - 3| is least at 7
  (flet ((expect (problem values violations)
           (let ((solution (answer problem))
                 (exact (solve problem :backend (exact-backend))))
             (ok (eq (solution-status solution) :optimal))
             (ok (not (solution-exact-p solution)))
             (ok (equal (solution-values solution) values))
             (ok (equal (solution-violations solution) violations))
             (ok (equal (solution-values exact) values))
             (ok (equal (solution-violations exact) violations))
             (ok (equal (solution-objective solution)
                        (solution-objective exact))))))
    (expect (make-problem
             :variables '(x)
             :constraints `((:constraint a (= x 7) :strength (:weak ,(expt 10 30)))
                            (:constraint b (= x 3) :strength (:weak ,(expt 10 27)))))
            '((x . 7)) '((b . 4)))
    ;; a weight of 10^30 on its own, below a stronger level
    (expect (make-problem
             :variables '(x (y :lower 0))
             :constraints `((:constraint sum (= (+ x y) 10))
                            (:constraint big (= x 12) :strength (:weak ,(expt 10 30)))
                            (:constraint small (= y 4) :strength :strong)))
            '((x . 6) (y . 4)) '((big . 6)))
    ;; and above a weaker level and an objective, which hold it at 6 10^30
    (expect (make-problem
             :variables '(x (y :lower 0) (z :lower 0 :upper 9))
             :constraints `((:constraint sum (= (+ x y) 10))
                            (:constraint small (= y 4) :strength :strong)
                            (:constraint big (= x 12) :strength (:medium ,(expt 10 30)))
                            (:constraint less (<= z 5) :strength :weak))
             :objective '(:maximize z))
            '((x . 6) (y . 4) (z . 5)) '((big . 6)))
    ;; :lex: 10^30 x first, at its least 2 10^30, then as much y as fits
    (expect (make-problem
             :variables '((x :lower 0) (y :lower 0 :upper 5))
             :constraints '((:constraint r (>= x 2)))
             :objective `(:lex (:minimize (* ,(expt 10 30) x)) (:maximize y)))
            '((x . 2) (y . 5)) nil))
  ;; weights of one level too far apart for HiGHS: refused, not guessed
  (ok (signals (answer (make-problem
                        :variables '(x)
                        :constraints `((:constraint a (= x 7)
                                        :strength (:weak ,(expt 10 30)))
                                       (:constraint b (= x 3) :strength :weak))))
               'optimize-error)))
