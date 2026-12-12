(require :asdf)
(load "data.lisp")
(load "pairs.lisp")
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

(defun evaluate (depth samples prefix &optional extra)
  "Compare the two training sets at DEPTH if EXTRA is supplied. Save the last head if PREFIX is supplied."
  (destructuring-bind (train valid paired routine) (mapcar #'length (splits))
    (let* ((rows (mapcar #'car samples))
           (times (sort (mapcar #'cdr (rest samples)) #'<))
           (original (subseq rows 0 train))
           (additional (mapcar #'car extra))
           (boundary (* 2 (length *extra-training*)))
           (training (if extra (append original (subseq additional 0 boundary)) original))
           (head (fit depth training))
           (scores (loop for row in (nthcdr train rows) collect (score head row))))
      (assert (= (length scores) (+ valid paired routine)))
      (format t "Depth ~D: p50 ~D us, p95 ~D us~%" depth (nth (floor (length times) 2) times)
              (nth (1- (ceiling (* 95 (length times)) 100)) times))
      (report "Validation" (subseq scores 0 valid) valid)
      (report "Test" (nthcdr valid scores) paired)
      (when extra
        (let ((baseline (fit depth original)) (challenge (nthcdr boundary additional)))
          (flet ((compare-head (name model)
                   (report name (loop for row in challenge collect (score model row)) (length challenge))))
            (compare-head "New test, original training" baseline)
            (compare-head "New test, expanded training" head))))
      (when prefix (save-head head (format nil "~A~D.head" prefix depth))))))

(defun read-samples (file tok groups)
  "Check the rows in FILE against GROUPS and return the samples by depth."
  (let ((samples (make-hash-table)))
    (with-open-file (in file)
      (dolist (action (apply #'append groups))
        (let ((key (fingerprint (encode tok action))))
          (dolist (depth *depths*)
            (multiple-value-bind (row us) (read-row in depth key)
              (push (cons row us) (gethash depth samples))))))
      (when (read-line in nil nil) (error 'invalid-record)))
    (dolist (depth *depths* samples)
      (setf (gethash depth samples) (nreverse (gethash depth samples))))))

(defun benchmark (file &optional prefix extra-file)
  "Train on the original samples in FILE and the additional pairs in EXTRA-FILE if given."
  (let* ((tok (tokenizer))
         (samples (read-samples file tok (splits)))
         (extra (and extra-file (read-samples extra-file tok (extra-splits)))))
    (dolist (depth *depths*)
      (evaluate depth (gethash depth samples) prefix (and extra (gethash depth extra))))))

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
  (cond ((equal mode "requests") (requests (splits)))
        ((equal mode "extra-requests") (requests (extra-splits)))
        ((equal mode "benchmark") (apply #'benchmark args))
        ((equal mode "compare")
         (destructuring-bind (file extra &optional prefix) args (benchmark file prefix extra)))
        ((equal mode "classify") (apply #'classify args))
        (t (error 'invalid-operation))))
