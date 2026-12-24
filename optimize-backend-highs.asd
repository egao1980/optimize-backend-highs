(defsystem "optimize-backend-highs"
  :version "0.1.0"
  :description "optimize-protocol backend on the HiGHS solver (native, linear problems)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "optimize-protocol" "0.2.0")
               (:version "cl-stack-highs" "1.16.1.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "rational")
               (:file "backend")
               (:file "model")
               (:file "highs")
               (:file "answer")
               (:file "solve"))
  :in-order-to ((test-op (test-op "optimize-backend-highs/tests"))))

(defsystem "optimize-backend-highs/tests"
  :version "0.1.0"
  :description "Tests of optimize-backend-highs, and the optimize-protocol conformance suite on it"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("optimize-backend-highs"
               "optimize-protocol/conformance"
               (:version "optimize-backend-simplex" "0.1.0")
               (:version "rove" "0.11.1"))
  :serial t
  :pathname "tests"
  :components ((:file "package")
               (:file "problems")
               (:file "reconstruction")
               (:file "backend")
               (:file "answers")
               (:file "scaling")
               (:file "generated")
               (:file "integral")
               (:file "budget")
               (:file "run"))
  :perform (test-op (o c)
                    (unless (symbol-call :optimize-backend-highs/tests
                                         :run-with-highs)
                      (error "tests failed for ~A" (component-name c)))))
