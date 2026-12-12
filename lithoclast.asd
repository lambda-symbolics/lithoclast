(asdf:defsystem #:lithoclast
  :description "A FLUNG classifier for destructive or malicious operations."
  :author      "Lambda Symbolics OÜ"
  :license     "COLL-Attribution"
  :version     "0.1.0"
  :depends-on  (#:serapeum #:yason)
  :serial      t
  :components  ((:module     "src"
                 :serial     t
                 :components ((:file "package")
                              (:file "conditions")
                              (:file "fit")
                              (:file "protocol")
                              (:file "tune")
                              (:file "evidence")
                              (:file "encode")
                              (:file "classify"))))
  :in-order-to ((asdf:test-op (asdf:test-op #:lithoclast/tests))))

(asdf:defsystem #:lithoclast/experiments
  :description "Synthetic data and experiments for Lithoclast."
  :depends-on  (#:lithoclast)
  :serial      t
  :components  ((:module     "experiments"
                 :serial     t
                 :components ((:file "data")
                              (:file "pairs")
                              (:file "storage")
                              (:file "effects")
                              (:file "blind")
                              (:file "baseline")
                              (:file "trial")
                              (:file "main")))))

(asdf:defsystem #:lithoclast/tests
  :description "CPU tests for Lithoclast."
  :depends-on  (#:lithoclast/experiments)
  :components  ((:file "tests/tests"))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:lithoclast '#:run-tests)))
