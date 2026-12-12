(defpackage #:lithoclast
  (:documentation "A classifier for destructive or malicious operations.")
  (:use #:cl)
  (:import-from #:serapeum #:->)
  (:export #:invalid-operation #:invalid-request #:invalid-record
           #:decision #:request-text #:fused-score #:read-fused #:write-fused
           #:train-fused #:fused-stream #:classify))
