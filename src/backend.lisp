(in-package #:optimize-backend-highs)

;;; The backend object. It holds the tolerance and the statistics of the last
;;; solve; nothing native.

(defclass highs-backend ()
  ((tolerance :initarg :tolerance
              :initform 1d-9
              :reader highs-backend-tolerance
              :documentation "How far a double from HiGHS may be from the number it stands for: a
non-negative real, kept as given.")
   (statistics :initform nil
               :reader highs-backend-statistics
               :documentation "NIL before the first solve, then (:iterations n :status keyword) of the
last one."))
  (:documentation "An optimize-protocol backend for linear problems on the HiGHS simplex.
HiGHS computes in doubles; every number of an answer is the simplest rational
within the tolerance, and no answer is marked exact."))

(defmethod initialize-instance :after ((backend highs-backend) &key)
  (let ((tolerance (slot-value backend 'tolerance)))
    (unless (typep tolerance '(real 0))
      (error 'type-error :datum tolerance :expected-type '(real 0)))))

(defmethod backend-capabilities ((backend highs-backend))
  (list :linear :duals :certificate))
