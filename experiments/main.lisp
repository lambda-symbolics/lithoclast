(in-package #:lithoclast)

(-> main (list) null)
(defun main (arguments)
  "Run the selected experiment or classifier for ARGUMENTS."
  (destructuring-bind (mode &rest args) arguments
    (cond ((equal mode "fused-requests")
           (let ((*depths* '(34))) (requests (trial-groups))))
          ((equal mode "fused-benchmark")
           (apply #'run-trial args))
          ((equal mode "fused-sexp")
           (apply #'fused-stream args))
          ((equal mode "extra-requests")
           (requests (extra-splits)))
          ((equal mode "benchmark")
           (apply #'benchmark args))
          ((equal mode "compare")
           (destructuring-bind (file extra &optional prefix) args (benchmark file prefix extra)))
          ((member mode '("classify" "sexp") :test #'equal)
           (destructuring-bind (head probe model) args
             (classify head probe model :sexp (equal mode "sexp"))))
          ((equal mode "requests")
           (requests (splits)))
          (t
           (error 'invalid-operation)))))
