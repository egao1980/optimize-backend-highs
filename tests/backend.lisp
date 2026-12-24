(in-package #:optimize-backend-highs/tests)

;;; The backend object: capabilities, tolerance, what loading does not do,
;;; what SOLVE refuses for it, statistics.

(deftest capabilities
  ;; no :exact (doubles), no :integer (0.1.0 is linear), no :core (the
  ;; protocol's default core method)
  (ok (equal (backend-capabilities (new-backend)) '(:linear :duals :certificate))))

(deftest tolerance
  (ok (= (highs-backend-tolerance (new-backend)) 1d-9))
  (ok (eql (highs-backend-tolerance (new-backend :tolerance 1/1000)) 1/1000))
  (ok (eql (highs-backend-tolerance (new-backend :tolerance 0)) 0))
  (ok (signals (new-backend :tolerance -1d-9) 'type-error))
  (ok (signals (new-backend :tolerance "small") 'type-error))
  (ok (signals (new-backend :tolerance nil) 'type-error)))

(defun load-the-backend-again ()
  "Load every source file of optimize-backend-highs again, in order, so that
all its top-level forms run as they do when the system is first loaded.
Returns the number of files. (A forced ASDF operation is refused inside the
test-op.)"
  (let ((count 0))
    (labels ((walk (component)
               (typecase component
                 (asdf:cl-source-file
                  (handler-bind ((warning #'muffle-warning))
                    (load (asdf:component-pathname component)))
                  (incf count))
                 (asdf:parent-component
                  (mapc #'walk (asdf:component-children component))))))
      (walk (asdf:find-system "optimize-backend-highs")))
    count))

(deftest loading-leaves-the-default-backend-alone
  ;; The test system loads optimize-backend-highs before
  ;; optimize-backend-simplex, which sets a default only when there is none:
  ;; had this system set one, it would still be there.
  (ok (not (typep *optimize-backend* 'highs-backend)))
  ;; Loading again changes neither no default nor the caller's.
  (let ((*optimize-backend* nil))
    (ok (plusp (load-the-backend-again)))
    (ok (null *optimize-backend*)))
  (let* ((mine (exact-backend))
         (*optimize-backend* mine))
    (ok (plusp (load-the-backend-again)))
    (ok (eq *optimize-backend* mine)))
  ;; and the backend still works after it
  (ok (eq (solution-status (answer (production-problem))) :optimal)))

;;; :integer variables: SOLVE itself refuses, before the backend runs

(defclass integer-stub () ()
  (:documentation "A backend that claims :integer and answers :budget."))

(defmethod backend-capabilities ((backend integer-stub))
  '(:linear :integer))

(defmethod backend-solve ((backend integer-stub) problem &key budget)
  (declare (ignore budget))
  (make-solution problem :budget))

(deftest integer-variables-are-refused
  (let ((problem (make-problem :variables '((x :kind :integer :lower 0 :upper 3))
                               :objective '(:maximize x)))
        (backend (new-backend))
        (stub (make-instance 'integer-stub))
        (seen '()))
    (ok (signals (solve problem :backend backend) 'optimize-unsupported))
    ;; the restart goes on with another backend
    (let ((solution (handler-bind ((optimize-unsupported
                                     (lambda (condition)
                                       (setf seen (list (optimize-unsupported-backend condition)
                                                        (optimize-unsupported-missing condition)
                                                        (and (find-restart 'use-backend condition) t)))
                                       (use-backend stub condition))))
                      (solve problem :backend backend))))
      (ok (eq (first seen) backend))
      (ok (equal (second seen) '(:integer)))
      (ok (eq (third seen) t))
      (ok (eq (solution-status solution) :budget)))))

;;; Statistics: a plist for the last solve on the backend

(defun statistics-after (&rest problems)
  "The statistics of a fresh backend after solving PROBLEMS in order."
  (let ((backend (new-backend)))
    (dolist (problem problems)
      (solve problem :backend backend))
    (highs-backend-statistics backend)))

(defun counter-p (x)
  (typep x '(integer 0)))

(deftest statistics-before-a-solve
  (ok (null (highs-backend-statistics (new-backend)))))

(deftest-parametrize statistics-of-a-solve
    ((name status)
     :rows '((production :optimal)
             (bounds-only :optimal)
             (three-rows :infeasible)
             (half-line :unbounded)
             (transportation :optimal)))
  (let ((statistics (statistics-after
                     (ecase name
                       (production (production-problem))
                       (bounds-only (bounds-only-problem))
                       (three-rows (three-rows-problem))
                       (half-line (half-line-problem))
                       (transportation (constructed-problem :transportation 1 3 4))))))
    (ok (counter-p (getf statistics :iterations)))
    ;; HiGHS's model status of the run that gave the answer
    (ok (eq (getf statistics :status) status))))

(deftest statistics-count-simplex-iterations
  ;; equality rows cannot be met without pivots
  (ok (plusp (getf (statistics-after (constructed-problem :transportation 1 3 4))
                   :iterations)))
  (ok (plusp (getf (statistics-after (constructed-problem :assignment 1 4))
                   :iterations))))

(deftest statistics-of-an-answer-without-highs
  ;; crossed bounds and a constant false row are answered from the rows
  (dolist (problem (list (crossed-bounds-problem) (false-row-problem)))
    (let ((statistics (statistics-after problem)))
      (ok (eql (getf statistics :iterations) 0))
      (ok (eq (getf statistics :status) :notset)))))

(deftest statistics-are-of-the-last-solve
  (ok (equal (statistics-after (constructed-problem :transportation 1 3 4)
                               (production-problem))
             (statistics-after (production-problem))))
  (ok (equal (statistics-after (production-problem) (crossed-bounds-problem))
             (statistics-after (crossed-bounds-problem)))))

(deftest iterations-are-deterministic
  (dolist (problem (list (production-problem)
                         (constructed-problem :transportation 2 5 6)
                         (constructed-problem :assignment 2 6)))
    (let ((backend (new-backend))
          (counts '()))
      (dotimes (k 3)
        (solve problem :backend backend)
        (push (getf (highs-backend-statistics backend) :iterations) counts))
      (push (getf (statistics-after problem) :iterations) counts)
      (ok (counter-p (first counts)))
      (ok (every (lambda (count) (eql count (first counts))) counts)))))
