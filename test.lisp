(load "data.lisp")
(load "pairs.lisp")
(load "fit.lisp")
(in-package #:lithoclast)

(let* ((groups (append (splits) (extra-splits))) (actions (apply #'append groups)))
  (assert (equal (mapcar #'length groups) '(192 48 64 32 96 48)))
  (assert (every (lambda (pair) (= 2 (length pair))) (append *extra-training* *challenge*)))
  (assert (= 480 (length (remove-duplicates actions :test #'equal)))))

(defun sample (x)
  "Return a test vector with one active feature."
  (let ((row (make-array +width+ :element-type 'double-float :initial-element 0d0)))
    (setf (aref row 0) x)
    row))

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
(format t "Tests passed.~%")
