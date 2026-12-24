(in-package #:optimize-backend-highs/tests)

;;; The test-op: this package's tests, then the protocol's conformance suite,
;;; unmodified, on a HIGHS-BACKEND.

(defun run-with-highs ()
  "Run the tests of this package, then the optimize-protocol conformance
suite on a HIGHS-BACKEND with the default tolerance. True only when both
passed. The test-op of optimize-backend-highs/tests calls this."
  (let ((own (rove:run-suite '#:optimize-backend-highs/tests))
        (conformance (run-conformance (make-instance 'highs-backend))))
    (and own conformance t)))
