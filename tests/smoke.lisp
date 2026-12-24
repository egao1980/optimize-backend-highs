(in-package #:optimize-backend-highs/tests)

;;; Stage A: the systems load and the package exists.

(deftest smoke
  (ok (find-package '#:optimize-backend-highs))
  (ok (find-package '#:cl-stack-highs)))
