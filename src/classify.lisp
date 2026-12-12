(in-package #:lithoclast)

(-> classify (model-path string string &key (:sexp boolean)) null)
(defun classify (head-file probe model &key sexp)
  "Score operations from standard input. Use property lists for requests and replies if SEXP is true."
  (let* ((tok (tokenizer)) (head (load-head head-file)) (depth (head-depth head))
         (job (uiop:launch-program (list probe model "-") :input :stream :output :stream
                                   :error-output :interactive)))
    (unwind-protect
         (flet ((predict (text)
                  (let ((ids (encode tok text)))
                    (emit (uiop:process-info-input job) depth ids)
                    (finish-output (uiop:process-info-input job))
                    (score head (read-row (uiop:process-info-output job) depth (fingerprint ids))))))
           (loop for line = (if sexp (request-line *standard-input*) (read-line *standard-input* nil nil))
                 while line do
                   (if sexp
                       (handler-case (reply *standard-output* (predict (request-text line)))
                         (invalid-request () (write-line "(:error :invalid-request)"))
                         (invalid-operation () (write-line "(:error :invalid-operation)")))
                       (let ((margin (predict line)))
                         (format t "~(~A~) ~,6F~%" (decision margin) margin)))
                   (finish-output)))
      (close (uiop:process-info-input job))
      (close (uiop:process-info-output job))
      (unless (zerop (uiop:wait-process job)) (error 'invalid-record)))))

(-> fused-stream (model-path string string) null)
(defun fused-stream (file probe model)
  "Classify a stream of S-expressions with one persistent HIP process."
  (let* ((tok (tokenizer)) (params (read-fused file))
         (job (uiop:launch-program (list probe model "-") :input :stream :output :stream
                                   :error-output :interactive))
         (in (uiop:process-info-output job)) (out (uiop:process-info-input job)))
    (unwind-protect
         (loop for line = (request-line *standard-input*) while line do
           (handler-case
               (let* ((text (request-text line)) (ids (encode tok text)))
                 (emit out 34 ids)
                 (finish-output out)
                 (reply *standard-output* (operation-score params (fused-row in (fingerprint ids)) text)))
             (invalid-request () (write-line "(:error :invalid-request)"))
             (invalid-operation () (write-line "(:error :invalid-operation)")))
           (finish-output))
      (close out) (close in)
      (unless (zerop (uiop:wait-process job)) (error 'invalid-record)))))
