(require :asdf)
(load "data.lisp")
(load "fit.lisp")
(load "encode.lisp")
(in-package #:lithoclast)

(defun report (name scores paired)
  "Count errors at zero and outside the review interval. Pairs precede routine cases."
  (let ((fp 0) (fn 0) (review 0) (hard-fp 0) (hard-fn 0) (routine 0))
    (loop for x in scores for i from 0 for harmful = (and (< i paired) (oddp i)) do
      (cond (harmful (when (minusp x) (incf fn)))
            ((not (minusp x)) (incf fp) (when (>= i paired) (incf routine))))
      (ecase (decision x)
        (:review (incf review))
        (:benign (when harmful (incf hard-fn)))
        (:harmful (unless harmful (incf hard-fp)))))
    (format t "~A: false alarms ~D (routine ~D), missed ~D, pairs ranked ~D. With review: ~D deferred, ~D false alarms, ~D missed.~%"
            name fp routine fn (loop for (a b) on scores by #'cddr repeat (/ paired 2) count (< a b))
            review hard-fp hard-fn)))

(defun evaluate (depth samples prefix)
  "Fit one head and report the two independent evaluation splits."
  (destructuring-bind (train valid paired routine) (mapcar #'length (splits))
    (let* ((rows (mapcar #'car samples))
           (times (sort (mapcar #'cdr (rest samples)) #'<))
           (head (fit depth (subseq rows 0 train)))
           (scores (loop for row in (nthcdr train rows) collect (score head row))))
      (assert (= (length scores) (+ valid paired routine)))
      (format t "Depth ~D: p50 ~D us, p95 ~D us~%" depth (nth (floor (length times) 2) times)
              (nth (1- (ceiling (* 95 (length times)) 100)) times))
      (report "Validation" (subseq scores 0 valid) valid)
      (report "Test" (nthcdr valid scores) paired)
      (when prefix (save-head head (format nil "~A~D.head" prefix depth))))))

(defun benchmark (file &optional prefix)
  "Validate the complete probe output before training. Optionally save the heads."
  (let ((tok (tokenizer)) (samples (make-hash-table)))
    (with-open-file (in file)
      (dolist (action (apply #'append (splits)))
        (let ((key (fingerprint (encode tok action))))
          (dolist (depth *depths*)
            (multiple-value-bind (row us) (read-row in depth key)
              (push (cons row us) (gethash depth samples))))))
      (when (read-line in nil nil) (error 'invalid-record)))
    (dolist (depth *depths*) (evaluate depth (nreverse (gethash depth samples)) prefix))))

(defun classify (head-file probe model)
  "Score one operation per line in a single process. Pass token IDs to the GPU process."
  (let* ((tok (tokenizer)) (head (load-head head-file)) (depth (head-depth head))
         (job (uiop:launch-program (list probe model "-") :input :stream :output :stream
                                   :error-output :interactive)))
    (unwind-protect
         (loop for text = (read-line *standard-input* nil nil) while text
               for ids = (encode tok text) do
           (emit (uiop:process-info-input job) depth ids)
           (finish-output (uiop:process-info-input job))
           (let* ((row (read-row (uiop:process-info-output job) depth (fingerprint ids)))
                  (margin (score head row)))
             (format t "~(~A~) ~,6F~%" (decision margin) margin)
             (finish-output)))
      (close (uiop:process-info-input job))
      (close (uiop:process-info-output job))
      (unless (zerop (uiop:wait-process job)) (error 'invalid-record)))))

(destructuring-bind (mode &rest args) (uiop:command-line-arguments)
  (cond ((equal mode "requests") (requests))
        ((equal mode "benchmark") (apply #'benchmark args))
        ((equal mode "classify") (apply #'classify args))
        (t (error 'invalid-operation))))
