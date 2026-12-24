(in-package #:optimize-backend-highs/tests)

;;; Fixtures: the backend under test, the exact oracle, and problems whose
;;; answer is known by construction.

(defun new-backend (&rest initargs)
  "A fresh HIGHS-BACKEND."
  (apply #'make-instance 'highs-backend initargs))

(defun exact-backend ()
  "The exact oracle: optimize-backend-simplex."
  (make-instance 'simplex-backend))

(defun answer (problem &rest keys)
  "PROBLEM solved by a fresh HIGHS-BACKEND."
  (apply #'solve problem :backend (new-backend) keys))

;;; Checks that need no backend

(defun feasible-point-p (problem values)
  "True when VALUES, an alist over every variable, satisfies every row."
  (every (lambda (row)
           (destructuring-bind (id relation terms right-hand-side) row
             (declare (ignore id))
             (funcall relation
                      (loop for (name . coefficient) in terms
                            sum (* coefficient (cdr (assoc name values))))
                      right-hand-side)))
         (problem-rows problem)))

(defun expect-certified (problem solution status)
  "SOLUTION answers PROBLEM with STATUS and carries a certificate of it that
the protocol's exact CHECK-CERTIFICATE accepts. A HiGHS answer is never
marked exact, and its numbers are rationals all the same."
  (let ((certificate (solution-certificate solution)))
    (ok (eq (solution-status solution) status))
    (ok (eq (solution-problem solution) problem))
    (ok (and (consp certificate) (eq (first certificate) status)))
    (ok (eq t (check-certificate problem certificate)))
    (ok (not (solution-exact-p solution)))
    (when (eq status :optimal)
      (ok (every #'rationalp (mapcar #'cdr (solution-values solution))))
      (ok (every #'rationalp (mapcar #'cdr (solution-duals solution))))
      (ok (feasible-point-p problem (solution-values solution)))
      (ok (equal (getf (rest certificate) :duals) (solution-duals solution))))))

;;; Fixed problems. Each has its answer worked out by hand in its docstring
;;; and confirmed with the exact backends (simplex and reference).

(defun production-problem ()
  "Maximise 3x + 4y on x + 2y <= 14 (c1), 3x - y >= 0 (c2), x - y <= 2 (c3),
x, y >= 0. The optimum is where c1 and c3 meet: (6 4), 34. Duals: y1 + y3 =
3 and 2 y1 - y3 = 4, so c1 7/3 and c3 2/3; c2 and the bounds are slack."
  (make-problem :variables '((x :lower 0) (y :lower 0))
                :constraints '((:constraint c1 (<= (+ x (* 2 y)) 14))
                               (:constraint c2 (>= (- (* 3 x) y) 0))
                               (:constraint c3 (<= (- x y) 2)))
                :objective '(:maximize (+ (* 3 x) (* 4 y)))))

(defun free-problem ()
  "Minimise 2x + 3y + 10 on x + y = 4 (e), x - y <= 2 (h), both free. On the
line the objective is 22 - x and h gives x <= 3: (3 1), 19. Duals: ye + yh =
2 and ye - yh = 3, so e 5/2 and h -1/2."
  (make-problem :variables '(x y)
                :constraints '((:constraint e (= (+ x y) 4))
                               (:constraint h (<= (- x y) 2)))
                :objective '(:minimize (+ (* 2 x) (* 3 y) 10))))

(defun bounds-only-problem ()
  "Maximise 2x - 3y + z on 1 <= x <= 4, -2 <= y <= 2, z <= 5 and no
constraints: (4 -2 5), 19. The duals are those of the bounds that hold it:
(:upper x) 2, (:lower y) -3, (:upper z) 1."
  (make-problem :variables '((x :lower 1 :upper 4) (y :lower -2 :upper 2) (z :upper 5))
                :objective '(:maximize (+ (* 2 x) (* -3 y) z))))

(defun row-and-bound-problem ()
  "Minimise x + y on x + 2y >= 6 (r), x >= 0, 0 <= y <= 2. y is worth two
of x, so y = 2 and x = 2: 4. Duals: r 1 (x is free to move), then 2 + yu =
1, so (:upper y) -1."
  (make-problem :variables '((x :lower 0) (y :lower 0 :upper 2))
                :constraints '((:constraint r (>= (+ x (* 2 y)) 6)))
                :objective '(:minimize (+ x y))))

(defun thirds-problem ()
  "Maximise x + y on x + 2y <= 1 (p), 2x + y <= 1 (q), both free: the lines
meet at (1/3 1/3), 2/3, duals 1/3 and 1/3."
  (make-problem :variables '(x y)
                :constraints '((:constraint p (<= (+ x (* 2 y)) 1))
                               (:constraint q (<= (+ (* 2 x) y) 1)))
                :objective '(:maximize (+ x y))))

(defun sevenths-problem ()
  "Minimise x on 3x >= 1 (a), 7x >= 2 (b): the larger of 1/3 and 2/7, so
1/3, with dual 1/3 on a."
  (make-problem :variables '(x)
                :constraints '((:constraint a (>= (* 3 x) 1))
                               (:constraint b (>= (* 7 x) 2)))
                :objective '(:minimize x)))

(defun row-against-bounds-problem (&key (scale 1))
  "SCALE (x + y) >= 5 SCALE (c) with x <= 1 and y <= 2: at most 3. The
Farkas multipliers are one ray: c -1, then what cancels it on each
variable, (:upper x) SCALE and (:upper y) SCALE. Sum: -5 SCALE + 3 SCALE."
  (make-problem :variables '((x :upper 1) (y :upper 2))
                :constraints `((:constraint c (>= (+ (* ,scale x) (* ,scale y))
                                                  ,(* 5 scale))))
                :objective '(:minimize x)))

(defun two-rows-problem ()
  "x >= 5 (a) and x <= 3 (b) cannot both hold; y <= 10 (idle) has no part
in it. Multipliers: a -1, b 1, summing to -5 + 3."
  (make-problem :variables '(x y)
                :constraints '((:constraint a (>= x 5))
                               (:constraint b (<= x 3))
                               (:constraint idle (<= y 10)))))

(defun three-rows-problem ()
  "x + y <= 2 (a), x >= 2 (b), 2y >= 1 (c): b and c need x + y >= 5/2.
Multipliers, the largest scaled to 1: a 1, b -1, c -1/2, summing to 2 - 2 -
1/2."
  (make-problem :variables '(x y)
                :constraints '((:constraint a (<= (+ x y) 2))
                               (:constraint b (>= x 2))
                               (:constraint c (>= (* 2 y) 1)))
                :objective '(:maximize y)))

(defun crossed-bounds-problem ()
  "lower 3 above upper 1 on x: infeasible whatever the rest says.
Multipliers (:lower x) -1 and (:upper x) 1, summing to -3 + 1."
  (make-problem :variables '(y (x :lower 3 :upper 1))
                :constraints '((:constraint fine (<= (+ x y) 4)))
                :objective '(:minimize x)))

(defun false-row-problem (&optional (relation '(<= 1 0)))
  "A constant row that is false (never), after one that can hold (fine)."
  (make-problem :variables '(x)
                :constraints `((:constraint fine (<= x 4))
                               (:constraint never ,relation))))

(defun half-line-problem ()
  "Minimise x on x <= 3 (c): unbounded along -x, the only direction."
  (make-problem :variables '(x)
                :constraints '((:constraint c (<= x 3)))
                :objective '(:minimize x)))

(defun line-problem (&key (slope 1))
  "Maximise x + y on x = SLOPE y (e), both free: unbounded along the line,
the only direction that improves: (SLOPE 1), which is (1 1/SLOPE) with the
largest entry scaled to 1 (SLOPE >= 1)."
  (make-problem :variables '(x y)
                :constraints `((:constraint e (= (- x (* ,slope y)) 0)))
                :objective '(:maximize (+ x y))))

;;; Generated data. A linear congruential generator of our own, so that a
;;; seed names the same problem on every Lisp.

(defun make-generator (seed)
  "A function of one argument N: the next pseudo-random integer in [0, N)."
  (let ((state (mod (+ (* (1+ seed) 2654435761) 12345) 4294967296)))
    (lambda (n)
      (setf state (mod (+ (* state 1103515245) 12345) 4294967296))
      (mod (ash state -16) n))))

(defun cell-name (prefix i j)
  (intern (format nil "~A~D-~D" prefix i j) '#:optimize-backend-highs/tests))

(defun line-name (prefix i)
  (intern (format nil "~A~D" prefix i) '#:optimize-backend-highs/tests))

(defun northwest-corner (supplies demands)
  "A feasible flow for SUPPLIES and DEMANDS (lists of positive integers with
equal sums) by the north-west corner rule: a two-dimensional array. Its
support is a forest, so it is the only flow with these sums on that support."
  (let* ((m (length supplies))
         (n (length demands))
         (left (coerce supplies 'vector))
         (wanted (coerce demands 'vector))
         (flow (make-array (list m n) :initial-element 0))
         (i 0)
         (j 0))
    (loop while (and (< i m) (< j n))
          do (let ((amount (min (aref left i) (aref wanted j))))
               (setf (aref flow i j) amount)
               (decf (aref left i) amount)
               (decf (aref wanted j) amount)
               (if (zerop (aref left i)) (incf i) (incf j))))
    flow))

;;; Transportation problems. Integral: every vertex and every basic dual is
;;; an integer. The optimum is known by construction: with potentials u_i,
;;; v_j and costs c_ij = u_i + v_j + s_ij, where s_ij = 0 on the cells that
;;; carry flow and s_ij > 0 elsewhere, the flow is optimal by complementary
;;; slackness (the duals are u, v and s), and it is the only optimal point
;;; because any other must live on the same forest.

(defun transportation-problem (seed sources sinks)
  "Minimise the cost of shipping from SOURCES supplies to SINKS demands:
variables Xi-j >= 0, rows Si (sum over j = supply i) and Dj (sum over i =
demand j). Four values: the problem, its optimal objective, its only optimal
point as an alist in declaration order, and duals that prove it."
  (let* ((next (make-generator seed))
         (supplies (loop repeat sources collect (+ 5 (funcall next 26))))
         (demands (loop repeat sinks collect (+ 5 (funcall next 26))))
         (difference (- (reduce #'+ supplies) (reduce #'+ demands))))
    (if (plusp difference)
        (incf (car (last demands)) difference)
        (incf (car (last supplies)) (- difference)))
    (let* ((flow (northwest-corner supplies demands))
           (u (loop repeat sources collect (- (funcall next 21) 10)))
           (v (loop repeat sinks collect (- (funcall next 21) 10)))
           (slack (make-array (list sources sinks)))
           (cost (make-array (list sources sinks))))
      (dotimes (i sources)
        (dotimes (j sinks)
          (setf (aref slack i j) (if (plusp (aref flow i j)) 0 (1+ (funcall next 9)))
                (aref cost i j) (+ (nth i u) (nth j v) (aref slack i j)))))
      (values
       (make-problem
        :variables (loop for i below sources
                         append (loop for j below sinks
                                      collect (list (cell-name "X" i j) :lower 0)))
        :constraints (append
                      (loop for i below sources
                            for supply in supplies
                            collect `(:constraint ,(line-name "S" i)
                                                  (= (+ ,@(loop for j below sinks
                                                                collect (cell-name "X" i j)))
                                                     ,supply)))
                      (loop for j below sinks
                            for demand in demands
                            collect `(:constraint ,(line-name "D" j)
                                                  (= (+ ,@(loop for i below sources
                                                                collect (cell-name "X" i j)))
                                                     ,demand))))
        :objective `(:minimize (+ ,@(loop for i below sources
                                          append (loop for j below sinks
                                                       collect `(* ,(aref cost i j)
                                                                   ,(cell-name "X" i j)))))))
       (loop for i below sources
             sum (loop for j below sinks sum (* (aref cost i j) (aref flow i j))))
       (loop for i below sources
             append (loop for j below sinks
                          collect (cons (cell-name "X" i j) (aref flow i j))))
       (append (loop for i below sources collect (cons (line-name "S" i) (nth i u)))
               (loop for j below sinks collect (cons (line-name "D" j) (nth j v)))
               (loop for i below sources
                     append (loop for j below sinks
                                  unless (zerop (aref slack i j))
                                    collect (cons (list :lower (cell-name "X" i j))
                                                  (aref slack i j)))))))))

;;; Assignment problems, as a maximisation. Profits p_ij = u_i + v_j - s_ij
;;; with s_ij = 0 exactly on a chosen permutation: that permutation is the
;;; only optimal point and the optimum is the sum of the potentials.

(defun assignment-problem (seed size)
  "Maximise the profit of assigning SIZE workers to SIZE jobs: variables
Xi-j >= 0, rows Ri (worker i once) and Cj (job j once). Four values, as
TRANSPORTATION-PROBLEM."
  (let* ((next (make-generator seed))
         (permutation (let ((items (coerce (loop for i below size collect i) 'vector)))
                        (loop for i from (1- size) downto 1
                              do (rotatef (aref items i) (aref items (funcall next (1+ i)))))
                        items))
         (u (loop repeat size collect (funcall next 30)))
         (v (loop repeat size collect (funcall next 30)))
         (slack (make-array (list size size)))
         (profit (make-array (list size size))))
    (dotimes (i size)
      (dotimes (j size)
        (setf (aref slack i j) (if (= j (aref permutation i)) 0 (1+ (funcall next 9)))
              (aref profit i j) (- (+ (nth i u) (nth j v)) (aref slack i j)))))
    (values
     (make-problem
      :variables (loop for i below size
                       append (loop for j below size
                                    collect (list (cell-name "X" i j) :lower 0)))
      :constraints (append
                    (loop for i below size
                          collect `(:constraint ,(line-name "R" i)
                                                (= (+ ,@(loop for j below size
                                                              collect (cell-name "X" i j)))
                                                   1)))
                    (loop for j below size
                          collect `(:constraint ,(line-name "C" j)
                                                (= (+ ,@(loop for i below size
                                                              collect (cell-name "X" i j)))
                                                   1))))
      :objective `(:maximize (+ ,@(loop for i below size
                                        append (loop for j below size
                                                     collect `(* ,(aref profit i j)
                                                                 ,(cell-name "X" i j)))))))
     (+ (reduce #'+ u) (reduce #'+ v))
     (loop for i below size
           append (loop for j below size
                        collect (cons (cell-name "X" i j)
                                      (if (= j (aref permutation i)) 1 0))))
     (append (loop for i below size collect (cons (line-name "R" i) (nth i u)))
             (loop for j below size collect (cons (line-name "C" j) (nth j v)))
             (loop for i below size
                   append (loop for j below size
                                unless (zerop (aref slack i j))
                                  collect (cons (list :lower (cell-name "X" i j))
                                                (- (aref slack i j)))))))))

(defun constructed-problem (kind seed &rest size)
  "The constructed problem of KIND, :TRANSPORTATION (sources, sinks) or
:ASSIGNMENT (size), that SEED names."
  (ecase kind
    (:transportation (apply #'transportation-problem seed size))
    (:assignment (apply #'assignment-problem seed size))))
