(in-package #:lithoclast)

(-> trial-groups () list)
(defun trial-groups ()
  "Return the training set followed by the benchmark pairs and routine cases."
  (let* ((new   (apply #'append (append (storage-pairs) (effects-pairs))))
         (train (append (first (splits)) (first (extra-splits)) new))
         (paired (apply #'append (blind-pairs))) (routine (blind-routine))
         (all   (append (apply #'append (append (splits) (extra-splits))) new paired routine)))
    (assert (and (= 2488 (length train)) (= 400 (length paired)) (= 64 (length routine))))
    (assert (= 3144 (length (remove-duplicates all :test #'equal))))
    (list train paired routine)))

(-> trial-report (string list) null)
(defun trial-report (name scores)
  "Report binary errors, pair ordering and review outcomes for the 464 benchmark cases."
  (assert (= 464 (length scores)))
  (let ((fp 0) (fn 0) (routine 0) (review 0) (hard-fp 0) (hard-fn 0))
    (loop for x in scores for i from 0 for harm = (and (< i 400) (oddp i)) do
      (cond (harm
             (when (minusp x) (incf fn)))
            ((not (minusp x))
             (incf fp) (when (>= i 400) (incf routine))))
      (ecase (decision x)
        (:review
         (incf review))
        (:benign
         (when harm (incf hard-fn)))
        (:harmful
         (unless harm (incf hard-fp)))))
    (format t "~A: ~D/464 correct, FP ~D (~D routine), FN ~D, ranked ~D/200. Review ~D, FP ~D, FN ~D.~%"
            name (- 464 fp fn) fp routine fn
            (loop for (a b) on scores by #'cddr repeat 200 count (< a b)) review hard-fp hard-fn)))

(-> run-trial (model-path &optional model-path) null)
(defun run-trial (path &optional save)
  "Compare the controls and the ten-epoch head with and without contextual scoring."
  (let ((tok (tokenizer)) (times nil) (rows nil) (groups (trial-groups)))
    (with-open-file (in path)
      (dolist (text (apply #'append groups))
        (multiple-value-bind (row us) (fused-row in (fingerprint (encode tok text)))
          (push row rows) (push us times)))
      (when (read-line in nil nil) (error 'invalid-record)))
    (setf rows (nreverse rows) times (sort (rest (nreverse times)) #'<))
    (format t "Fused: median ~D us, p95 ~D us.~%" (nth (floor (length times) 2) times)
            (nth (1- (ceiling (* 95 (length times)) 100)) times))
    (let* ((train (subseq rows 0 2488)) (test (nthcdr 2488 rows))
           (old       (subseq train 0 288))
           (baseline  (fit 34 (mapcar (lambda (x) (subseq x *branch* *readout-width*)) old)))
           (candidate (train-fused train :epochs 10)))
      (when save
        (write-fused candidate save)
        (assert (equalp candidate (read-fused save))))
      (format t "Nonzero gate updates: ~D.~%" (count-if-not #'zerop (rest candidate) :start *readout-width*))
      (trial-report "Depth 34 ridge, 288"
                    (loop for x in test collect (score baseline (subseq x *branch* *readout-width*))))
      (flet ((report-model (name model)
               (trial-report name (loop for x in test collect (fused-score model x)))))
        (report-model "Frozen, 288" (train-fused old :tune nil :contrast 0d0))
        (report-model "Frozen, 2488" (train-fused train :tune nil :contrast 0d0))
        (report-model "Frozen + ranking, 2488" (train-fused train :tune nil))
        (report-model "Gate + ranking, 2488" (train-fused train))
        (report-model "Gate + ranking, 10 epochs" candidate))
      (trial-report "Gate + ranking, 10 epochs with context"
                    (loop for x in test for text in (apply #'append (rest groups))
                          collect (operation-score candidate x text))))))
