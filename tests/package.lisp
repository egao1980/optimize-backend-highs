(defpackage #:optimize-backend-highs/tests
  (:use #:cl #:rove #:optimize-protocol #:optimize-backend-highs)
  (:import-from #:optimize-protocol/conformance
                #:reference-backend
                #:run-conformance
                #:random-problem)
  (:import-from #:optimize-backend-simplex
                #:simplex-backend))
