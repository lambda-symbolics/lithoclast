(in-package #:lithoclast)

(-> sample (double-float) channels)
(defun sample (x)
  "Return a test vector with one active feature."
  (let ((row (make-array *width* :element-type 'double-float :initial-element 0d0)))
    (setf (aref row 0) x)
    row))

(-> check-gradients () null)
(defun check-gradients ()
  "Compare the derivatives of the pair loss to central differences."
  (let ((a (zeros)) (b (zeros)) (w (zeros)) (g (zeros)) (h 1d-5))
    (setf (aref w 0) .1d0 (aref w *branch*) .6d0 (aref w *readout-width*) -.2d0
          (aref a 0) .2d0 (aref a *branch*) -.8d0 (aref a *readout-width*) .5d0
          (aref b 0) .7d0 (aref b *branch*) .4d0 (aref b *readout-width*) -.6d0)
    (pair-gradient w a b :gradient g :contrast 1d0)
    (labels ((softplus (x) (log (1+ (exp x))))

             (loss (j offset)
               (let ((p (copy-seq w)))
                 (incf (aref p j) offset)
                 (let ((u (logit p a)) (v (logit p b)))
                   (+ (softplus u) (softplus (- v)) (softplus (- u v)))))))
      (dolist (j (list 0 *branch* *readout-width*))
        (assert (< (abs (- (aref g j) (/ (- (loss j h) (loss j (- h))) (* 2 h)))) 1d-8))))
    (let ((frozen (train-fused (list a b) :tune nil))
          (tuned  (train-fused (list a b))))
      (assert (zerop (aref (cdr frozen) *readout-width*)))
      (assert (plusp (abs (aref (cdr tuned) *readout-width*))))
      (assert (< (fused-score tuned a) (fused-score tuned b))))
    (multiple-value-bind (rows mean scale) (standardize (list a b))
      (let ((model (raw-parameters w mean scale)))
        (assert (< (abs (- (logit w (aref rows 0)) (+ (car model) (logit (cdr model) a)))) 1d-10))))))

(-> check-splits () null)
(defun check-splits ()
  "Test that the splits are disjoint and that Lisp forms survive a round trip."
  (trial-groups)
  (let* ((groups (append (splits) (extra-splits))) (actions (apply #'append groups)))
    (assert (equal (mapcar #'length groups) '(192 48 64 32 96 48)))
    (assert (every (lambda (pair) (= 2 (length pair))) (append *extra-training* *challenge*)))
    (assert (= 480 (length (remove-duplicates actions :test #'equal)))))

  (let* ((pairs   (append (storage-pairs) (effects-pairs)))
         (actions (apply #'append pairs))
         (all     (append actions (apply #'append (append (splits) (extra-splits)))))
         (forms   (remove-if-not (lambda (s) (char= (char s 0) #\()) actions)))
    (assert (and (= 1100 (length pairs)) (every (lambda (p) (= 2 (length p))) pairs)))
    (assert (= 2680 (length (remove-duplicates all :test #'equal))))
    (assert (= 600 (length forms)))
    (dolist (text forms)
      (let* ((bar  (search " | " text))
             (line (format nil "(:operation ~A~@[ :context ~S~])"
                           (subseq text 0 bar) (and bar (subseq text (+ bar 3))))))
        (assert (equal text (request-text line))))))
  nil)

(-> check-ridge () null)
(defun check-ridge ()
  "Test that ridge regression separates two examples and preserves the weights on disk."
  (let* ((rows (list (sample 2d0) (sample 4d0))) (head (fit 12 rows)))
    (assert (< (abs (- (score head (second rows)) 2/3)) 1d-12))
    (assert (eq :benign (decision (score head (first rows)))))
    (assert (eq :harmful (decision (score head (second rows)))))
    (assert (eq :review (decision (score head (sample 3d0)))))
    (let ((file (format nil "test-~D.head" (get-internal-real-time))))
      (save-head head file)
      (unwind-protect (assert (equalp head (load-head file))) (delete-file file))))

  (dolist (text '("12 0 4 1" "35 0 1 #.(quit)" "0 1 1" ""))
    (with-input-from-string (in text)
      (assert (handler-case (progn (record in) nil) (invalid-record () t)))))
  nil)

(-> check-protocol () null)
(defun check-protocol ()
  "Test that nested forms and escaped strings survive parsing and that invalid syntax is rejected."

  (assert (equal (request-text "(:operation \"git status\")") "git status"))
  (assert (equal (request-text "(:OPERATION (print '(list \"a)b\")) :CONTEXT \"x\\\"y\")")
                 "(print '(list \"a)b\")) | x\"y"))
  (dolist (line '("" "(:operation \" \")" "(:operation #.(error))" "(:operation (foo #1#))"
                  "(:operation (foo)" "(:operation \"foo\") ()" "(:operation \"foo\" :context 1)"))
    (assert (handler-case (progn (request-text line) nil) (invalid-request () t))))
  (with-input-from-string (in (format nil "~A~%ok" (make-string 4097 :initial-element #\x)))
    (assert (eq :oversized (request-line in)))
    (assert (equal "ok" (request-line in)))
    (assert (null (request-line in))))
  (dolist (x '(-0.25d0 0d0 0.25d0))
    (let* ((*read-eval* nil)
           (result      (read-from-string (with-output-to-string (out) (reply out x)))))
      (assert (equal result (list :decision (decision x) :margin x)))))
  nil)

(-> run-tests () boolean)
(defun run-tests ()
  "Test the data splits, gradients, model files and request protocol."
  (check-splits)
  (check-gradients)
  (check-ridge)
  (check-protocol)
  (format t "Tests passed.~%")
  t)
