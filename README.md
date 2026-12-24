# optimize-backend-highs

[optimize-protocol](https://github.com/egao1980/optimize-protocol) backend on the [HiGHS](https://github.com/ERGO-Code/HiGHS) solver, through the binding [cl-stack-highs](https://github.com/egao1980/cl-stack-highs). Native, for linear problems too large for the exact Lisp simplex.

**Status:** 0.1.0 in progress (slice OP5a, Track L). Brief: [cl-stack/docs/capabilities/optimize.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/optimize.md), section "OP5a contract: optimize-backend-highs 0.1.0".

```lisp
(asdf:load-system "optimize-backend-highs")
(use-package :optimize-protocol)

(defvar *highs* (make-instance 'optimize-backend-highs:highs-backend))   ; &key (tolerance 1d-9)

(solve (make-problem :variables '((x :lower 0) (y :lower 0))
                     :constraints '((<= (+ x (* 2 y)) 14) (>= (- (* 3 x) y) 0) (<= (- x y) 2))
                     :objective '(:maximize (+ (* 3 x) (* 4 y))))
       :backend *highs*)
;; => a solution: :OPTIMAL, x = 6, y = 4, objective 34, with duals and a certificate

(optimize-backend-highs:highs-backend-statistics *highs*)
;; => (:ITERATIONS n :STATUS :OPTIMAL) of the last solve
```

- Capabilities: `(:linear :duals :certificate)`. HiGHS computes in doubles; `solution-exact-p` is false on every answer.
- Every number HiGHS returns becomes the simplest rational within the backend's tolerance of the double. Every `:optimal` answer has duals and a certificate, every `:infeasible` one Farkas multipliers, every `:unbounded` one a point and a ray. `optimize-protocol:check-certificate` checks them exactly, without the backend: it accepts the certificate when the reconstruction hit the true answer, and says why not otherwise.
- Loading the system does not change `optimize-protocol:*optimize-backend*`. Name the backend with `:backend`, or bind the variable.
- A missing native library is an error when `cl-stack-highs` loads. There is no fall-back to another backend.
- Budget: one step per HiGHS simplex iteration plus one closing step (`:budget`, `optimize-budget-exceeded`, `store-value`).

## License

MIT, see [LICENSE](LICENSE). HiGHS is MIT too; its notice ships with cl-stack-highs.
