(defpackage #:optimize-backend-highs/tests
  (:use #:cl #:rove #:optimize-protocol #:optimize-backend-highs)
  (:import-from #:optimize-protocol/conformance
                #:run-conformance
                #:random-problem)
  (:import-from #:optimize-backend-simplex
                #:simplex-backend)
  (:export #:run-with-highs))
